//
//  LogGraphRepositoryTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/23/26.
//

import Foundation
import GraphLog
import GraphLogStore
import GraphStore
@testable import Nodal
import Testing

/// GraphStore has a `NID` of its own (text helpers); these tests mean the app's.
private typealias NID = Nodal.NID

@Suite struct LogGraphRepositoryTests {
    let store: LogStore
    let repository: LogGraphRepository
    private let a = NID.random()
    private let b = NID.random()
    // the Keychain, which has the real identifier, needs a signed app
    let options = LogStore.Options(machineID: { Data(repeating: 7, count: 16) })

    init() async throws {
        let directory = FileManager.default.temporaryDirectory
            .appending(path: "LogGraphRepositoryTests-\(UUID().uuidString)")
        store = try await LogGraphRepository.createGraph(at: directory, options: options)
        repository = await LogGraphRepository(store: store)
    }

    private func node(_ nid: NID) -> NodeID { NodeID(nid.representation)! }

    private func recorder(_ nid: NID) async -> Recorder<Node<NoAugmentation>> {
        await Recorder(repository) { try $0.fetch(nid: nid, dataNeed: .dataNotNeeded).withoutAugmentation() }
    }

    private func outgoingTexts(_ node: Node<NoAugmentation>) -> [String: Set<NID>] {
        Dictionary(uniqueKeysWithValues: node.outgoing.map { ($0.key.text, $0.value) })
    }

    @Test func followsChangesOfThisStoreAndOthers() async throws {
        let recorder = await recorder(a)
        _ = try await recorder.value("no edges") { $0.outgoing.isEmpty }
        try await repository.insertEdge(from: a, to: b, via: "link")
        let node = try await recorder.value("the edge") { $0.outgoing.count == 1 }
        #expect(outgoingTexts(node) == ["link": [b]])
        #expect(node.facts?.modified != nil)

        let other = try LogStore(at: store.directory, options: options)
        let (from, to) = (self.node(a), self.node(b))
        try await other.edit { try $0.insertEdge(from: from, .text("other"), to: to) }
        _ = try await recorder.value("the other store's edge") { $0.outgoing.count == 2 }

        try await repository.deleteEdge(from: a, to: b, via: "link")
        let rest = try await recorder.value("one edge again") { $0.outgoing.count == 1 }
        #expect(outgoingTexts(rest) == ["other": [b]])
    }

    /// The text of a label is another node's data.
    @Test func followsTheTextsOfLabels() async throws {
        try await repository.insertEdge(from: a, to: b, via: "old")
        let recorder = await recorder(a)
        _ = try await recorder.value("the old text") { outgoingTexts($0) == ["old": [b]] }
        let label = try await store.view(of: node(a)).outgoing.first!.label.id
        try await store.edit { try $0.setData(.inline(Data("new".utf8)), of: label) }
        _ = try await recorder.value("the new text") { outgoingTexts($0) == ["new": [b]] }
        try await store.edit { try $0.setData(.deleted, of: label) }
        let node = try await recorder.value("the label's id") { outgoingTexts($0) == [label.text: [b]] }
        #expect(node.outgoing.keys.first?.isTextKnown == false)
    }

    @Test func dataInTheDatabaseAndInAFile() async throws {
        let recorder = await Recorder(repository) { [a] in
            try $0.fetch(nid: a, dataNeed: .needDataEvenIfRemote).data
        }
        for size in [3, 2_000] {
            let data = Data(repeating: 7, count: size)
            let (content, node) = (try store.content(data), node(a))
            try await store.edit { try $0.setData(content, of: node) }
            let loaded = try await recorder.value("\(size) bytes") { $0.loaded?.data == data }
            #expect(try Data(contentsOf: loaded.url!) == data)
        }
        let hash = try #require(try await store.dataVersions(of: node(a)).first?.content.hash)
        try FileManager.default.removeItem(at: store.blobs.url(for: hash))
        await repository.retryData(of: a)
        _ = try await recorder.value("unavailable data") {
            if case .unavailable = $0 { true } else { false }
        }
    }

    @Test func dataInConflict() async throws {
        let node = node(a)
        for text in ["one", "two"] {
            try await store.edit { try $0.setData(.inline(Data(text.utf8)), of: node, replacing: []) }
        }
        let recorder = await recorder(a)
        _ = try await recorder.value("a conflict") { $0.facts?.contentsInConflict == 2 }
        let data = await Recorder(repository) { [a] in
            try $0.fetch(nid: a, dataNeed: .needDataEvenIfRemote).data
        }
        _ = try await data.value("a message") {
            if case .unavailable(_, let problem) = $0 {
                problem.description.contains("(data-conflict)")
            } else {
                false
            }
        }
    }

    @MainActor @Test func tagsAndLists() async throws {
        try await repository.insertEdge(from: a, to: b, via: "child")
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: repository)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        try await eventually("the child") { vm.state.loaded?.links.map(\.destinationNid) == [b] }
        let link = try #require(vm.state.loaded?.links.first)
        try await link.addTag("t")
        try await link.toggleFavorite()
        try await eventually("the child in the favorites") {
            vm.state.loaded?.favoriteLinks?.map(\.destinationNid) == [b]
        }
        let favorite = try #require(vm.state.loaded?.favoriteLinks?.first)
        let favoriteSubscription = Task { await favorite.subscribe() }
        defer { favoriteSubscription.cancel() }
        // the list node, which has it too, isn't a tag
        try await eventually("the tag") { favorite.tags.loaded?.map(\.text) == ["t"] }
        // the time in the store, not an import date
        try await eventually("the time") { (favorite.timestamp.loaded ?? nil) != nil }

        // an edge that isn't a membership doesn't put a node in the list
        let list = try #require(vm.state.loaded?.links.first { $0.transition.text == "favorites" })
        try await repository.insertEdge(from: list.destinationNid, to: a, via: "note")
        try await repository.insertEdge(from: a, to: a, via: "self")
        try await eventually("the other links") {
            vm.state.loaded?.links.contains { $0.destinationNid == a } == true
        }

        try await favorite.toggleFavorite()
        try await eventually("the child out of the favorites") {
            vm.state.loaded?.favoriteLinks?.isEmpty != false
                && vm.state.loaded?.links.contains { $0.destinationNid == b } == true
        }
    }

    /// `GraphSessions` opens a graph of the other kind when it gets this error.
    @Test func tellsGraphsOfTheOtherKindApart() async throws {
        let opened = try await LogGraphRepository.open(store.directory, options: options)
        #expect(try await !opened.store.nodes().isEmpty)
        let old = FileManager.default.temporaryDirectory.appending(path: "old-\(UUID().uuidString)")
        _ = try await SQLiteGraphRepository.createGraph(
            at: old, options: GraphStore.Options(machineID: options.machineID))
        await #expect(throws: LogStoreError.prototypeDatabase) {
            _ = try await LogGraphRepository.open(old, options: options)
        }
    }

    @Test func labelsWithoutTextComeLast() {
        let plain = EdgeLabel(GraphLabel(id: node(a), kind: .plain([.known("z")])))
        let unknown = EdgeLabel(GraphLabel(id: node(NID(fake: 0)), kind: .plain([])))
        #expect([unknown, plain].sorted() == [plain, unknown])
        #expect(plain != "z")
    }
}
