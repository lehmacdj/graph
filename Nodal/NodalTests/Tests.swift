//
//  Tests.swift
//  Nodal
//
//  Created by Devin Lehmacher on 1/21/25.
//

@testable import Nodal
import Foundation
import GraphLogStore
import enum GraphStore.GraphStoreError
import SwiftUI
import Testing

@Test(
    arguments: [
        (0, "0000000000"),
        (1, "0000000001"),
        (91, "000000001T"),
        (839_299_365_868_340_223, "zzzzzzzzzz"),
    ]
)
func fakeNID(_ n: Int, representation: String) {
    #expect(Base62Id(digitCount: 10, fake: n).representation == representation)
}

// MARK: Node-file graphs

@Test func aSubscriberOfAFileIsForgottenWhenItStops() async throws {
    let url = FileManager.default.temporaryDirectory.appending(path: "DataFilePresenterTests-\(UUID().uuidString)")
    try Data("a".utf8).write(to: url)
    defer { try? FileManager.default.removeItem(at: url) }
    let presenter = DataFilePresenter(url: url)
    /// Read on the presenter's queue, so after what it was given before.
    func subscribers() async -> Int {
        await withCheckedContinuation { continuation in
            presenter.presentedItemOperationQueue.addOperation {
                continuation.resume(returning: presenter.queue_dataStreamContinuations.count)
            }
        }
    }
    do {
        let updates = await presenter.getDataUpdates()
        #expect(await subscribers() == 1)
        withExtendedLifetime(updates) {}
    }
    #expect(await subscribers() == 0)
}

/// Only the directory of a SQLite graph whose database is gone is refused, and nothing is written.
@Test func aGraphWithoutItsDatabaseIsNoGraphOfNodeFiles() async throws {
    let files = FileManager.default
    let hash = String(repeating: "ab", count: 32)
    let origin = "000000000000.json"
    for (names, isRefused) in [
        (["blobs/ab/\(hash)", "sync.lock"], true), ([], false), ([".DS_Store", "blobs/photo.jpg"], false),
        ([origin, "sync.lock"], false),
    ] {
        let directory = files.temporaryDirectory.appending(path: "NoDatabaseTests-\(UUID().uuidString)")
        try files.createDirectory(at: directory, withIntermediateDirectories: true)
        for name in names {
            let file = directory.appending(path: name)
            try files.createDirectory(at: file.deletingLastPathComponent(), withIntermediateDirectories: true)
            try Data("x".utf8).write(to: file)
        }
        func contents() throws -> [String: Data?] {
            Dictionary(uniqueKeysWithValues: try files.subpathsOfDirectory(atPath: directory.path).map {
                ($0, try? Data(contentsOf: directory.appending(path: $0)))
            })
        }
        let before = try contents()
        func open() async throws {
            _ = try await FilesystemGraphRepository(
                basePath: directory, filePresenterManager: FilePresenterManager.shared)
        }
        if isRefused {
            await #expect(throws: GraphStoreError.databaseMissing(directory)) { try await open() }
            #expect(try contents() == before)
        } else {
            try await open()
            #expect(files.fileExists(atPath: directory.appending(path: origin).path))
        }
    }
}

/// A graph of node files in a new temporary directory, with a node that links to a node whose
/// file is missing (not downloaded from iCloud yet, say).
private func nodeFileGraphWithAMissingChild() async throws -> (
    FilesystemGraphRepository, parent: NID, missing: NID, directory: URL
) {
    let directory = FileManager.default.temporaryDirectory
        .appending(path: "NodeFileGraphTests-\(UUID().uuidString)")
    try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
    let repository = try await FilesystemGraphRepository(
        basePath: directory, filePresenterManager: FilePresenterManager.shared
    )
    let (parent, missing) = (NID.random(), NID.random())
    let node = Node(id: parent, outgoing: ["child": [missing]], incoming: [:])
    try JSONEncoder().encode(node).write(to: directory.appending(metaPathFor: parent))
    return (repository, parent, missing, directory)
}

/// The first value of `updates(computeValue:)`, or what it throws, within ``longestWait``.
private func firstValue<T: Sendable>(
    _ repository: FilesystemGraphRepository,
    _ computeValue: @escaping ComputeValueClosure<T>
) async throws -> T? {
    try await withThrowingTaskGroup(of: T?.self) { group in
        group.addTask {
            for try await value in await repository.updates(computeValue: computeValue) { return value }
            return nil
        }
        group.addTask {
            try await Task.sleep(for: longestWait)
            throw TimedOut(description: "timed out waiting for a value")
        }
        defer { group.cancelAll() }
        return try await group.next() ?? nil
    }
}

/// A value that needs a node whose file is missing ends the updates with an error naming it.
@Test func aMissingNodeFileThatIsNeededIsReported() async throws {
    let (repository, _, missing, _) = try await nodeFileGraphWithAMissingChild()
    await #expect {
        _ = try await firstValue(repository) { dependencyManager in
            try dependencyManager.fetch(nid: missing, dataNeed: .dataNotNeeded).id
        }
    } throws: { error in
        (error as? DependencyUnavailable)?.nid == missing
    }
}

/// Whoever deletes a node must not believe that it is gone.
@MainActor @Test func deletingANodeOfNodeFilesIsRefused() async throws {
    let (repository, parent, _, directory) = try await nodeFileGraphWithAMissingChild()
    let vm = GraphRepositoryNodeVM(nid: parent, graphRepository: repository)
    await #expect(throws: FilesystemGraphRepository.ReadOnly.self) { try await vm.forceRemove() }
    #expect(FileManager.default.fileExists(atPath: directory.appending(metaPathFor: parent).path))
}

/// The button that deletes a graph is in the sync settings, and only their item leads there.
@MainActor @Test(arguments: [false, true]) func onlySQLiteGraphsHaveSyncSettings(isSQLite: Bool) async throws {
    var location = GraphLocation.folder(try await nodeFileGraphWithAMissingChild().directory)
    if isSQLite {
        let directory = FileManager.default.temporaryDirectory.appending(path: "RootScreenTests-\(UUID().uuidString)")
        _ = try LogStore.create(at: directory, options: .app)
        location = .appGraph(directory)
    }
    let host = UIHostingController(rootView: RootScreen(location: location) {})
    let window = try await makeWindow()
    window.rootViewController = host
    window.makeKeyAndVisible()
    defer { window.isHidden = true }
    func bar(_ controller: UIViewController) -> UINavigationItem? {
        (controller as? UINavigationController)?.topViewController?.navigationItem
            ?? controller.children.lazy.compactMap(bar).first
    }
    try await eventually("the items of the first node") { bar(host)?.trailingItemGroups.isEmpty == false }
    // Beside the one that leads to the list of graphs.
    #expect(bar(host)?.leadingItemGroups.count == (isSQLite ? 2 : 1))
}

/// Any label of an edge from a tag node counts as membership, and one with a text stays a backlink.
@MainActor @Test func aTagOfNodeFiles() async throws {
    let (repository, _, _, directory) = try await nodeFileGraphWithAMissingChild()
    let (tagged, tag, named) = (NID.random(), NID.random(), NID.random())
    for node in [
        Node(id: tagged, outgoing: [:], incoming: ["": [tag], "note": [tag, named]]),
        Node(id: tag, outgoing: ["": [tagged], "note": [tagged]], incoming: ["t": [.tags]]),
        Node(id: named, outgoing: ["note": [tagged]], incoming: ["u": [.tags]]),
        Node(id: .tags, outgoing: ["t": [tag], "u": [named]], incoming: [:]),
    ] {
        try JSONEncoder().encode(node).write(to: directory.appending(metaPathFor: node.id))
    }
    let vm = GraphRepositoryNodeVM(nid: tagged, graphRepository: repository)
    let subscription = Task { await vm.subscribe() }
    defer { subscription.cancel() }
    try await eventually("the node") { vm.state.loaded != nil }
    let state = try #require(vm.state.loaded)
    #expect(state.tags.map(\.destinationNid) == [tag, tag, named])
    #expect(state.tags.map(\.tagNames) == [["t"], ["t"], ["u"]])
    #expect(state.tags.map(\.transition) == ["", "note", "note"])
    #expect(state.backlinks.map(\.transition) == ["note", "note"])
    #expect(Set(state.backlinks.map(\.destinationNid)) == [tag, named])
    // each has a view model of its own
    #expect(Set((state.tags + state.backlinks).map(\.id)).count == 5)
    #expect(state.tags.allSatisfy { $0.isTag && !$0.isEditable } && state.backlinks.allSatisfy { !$0.isTag })
}

/// The node screen shows a node whose child's file is missing, among children with the same label
/// (which are sorted by timestamp, and the missing child has none), instead of loading forever.
@MainActor @Test func aNodeWithAMissingChildFileIsShown() async throws {
    let (repository, parent, missing, directory) = try await nodeFileGraphWithAMissingChild()
    let present = NID.random()
    try JSONEncoder().encode(Node(id: present, outgoing: [:], incoming: ["child": [parent]]))
        .write(to: directory.appending(metaPathFor: present))
    try JSONEncoder().encode(Node(id: parent, outgoing: ["child": [missing, present]], incoming: [:]))
        .write(to: directory.appending(metaPathFor: parent))
    let vm = GraphRepositoryNodeVM(nid: parent, graphRepository: repository)
    let subscription = Task { await vm.subscribe() }
    defer { subscription.cancel() }
    try await eventually("the node") { vm.state.loaded != nil }
    let links = try #require(vm.state.loaded).links
    #expect(Set(links.map(\.destinationNid)) == [missing, present])
    let time = try #require(links.first { $0.destinationNid == missing }).timestamp
    #expect(time.isLoaded && time.loaded == .some(nil))
}
