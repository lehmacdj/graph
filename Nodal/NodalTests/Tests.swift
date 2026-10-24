//
//  Tests.swift
//  Nodal
//
//  Created by Devin Lehmacher on 1/21/25.
//

@testable import Nodal
import Foundation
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

/// The first value of `updates(computeValue:)`, or what it throws, within 10 seconds.
private func firstValue<T: Sendable>(
    _ repository: FilesystemGraphRepository,
    _ computeValue: @escaping ComputeValueClosure<T>
) async throws -> T? {
    let updates = await repository.updates(computeValue: computeValue)
    return try await withThrowingTaskGroup(of: T?.self) { group in
        group.addTask {
            for try await value in updates { return value }
            return nil
        }
        group.addTask {
            try await Task.sleep(for: .seconds(10))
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
    let deadline = ContinuousClock.now + .seconds(10)
    while vm.state.loaded == nil {
        guard ContinuousClock.now < deadline else { throw TimedOut(description: "the node never loaded") }
        try await Task.sleep(for: .milliseconds(20))
    }
    #expect(Set(try #require(vm.state.loaded).links.map(\.destinationNid)) == [missing, present])
}
