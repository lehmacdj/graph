//
//  LogGraphRepositoryTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/23/26.
//

import Foundation
import GraphEncryption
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
        _ = try await recorder.value("a conflict") { $0.facts?.conflict?.versions.count == 2 }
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

    /// The versions as a screen shows them.
    private func conflict(_ recorder: Recorder<Node<NoAugmentation>>, _ count: Int) async throws -> DataConflict {
        let shown = try await recorder.value("\(count) versions") {
            $0.facts?.conflict?.versions.count == count
        }
        return try #require(shown.facts?.conflict)
    }

    private func write(_ text: String?, _ nid: NID) async throws {
        let (node, content) = (node(nid), text.map { DataContent.inline(Data($0.utf8)) } ?? .deleted)
        // as on a device that hasn't seen the other versions
        try await store.write { try $0.setData(content, of: node, replacing: []) }
    }

    @Test func keepingAVersionLeavesWhatArrivedSince() async throws {
        for text in ["one", "two"] { try await write(text, a) }
        let recorder = await recorder(a)
        let shown = try await conflict(recorder, 2)
        #expect(shown.versions.map(\.device) == ["this device", "this device"])
        #expect(try await repository.data(of: shown.versions[1]) == Data("two".utf8))
        try await write("three", a)
        try await repository.keep(shown.versions[1], in: shown)
        let left = try await store.dataVersions(of: node(a)).map(\.content)
        #expect(Set(left) == [.inline(Data("two".utf8)), .inline(Data("three".utf8))])
        let next = try await conflict(recorder, 2)
        try await repository.keep(next.versions[0], in: next)
        _ = try await recorder.value("no conflict") { $0.facts?.conflict == nil }
    }

    @Test func keepingAllVersions() async throws {
        try await repository.insertEdge(from: b, to: a, via: "child")
        for text in ["one", nil, "two"] { try await write(text, a) }
        let shown = try await conflict(await recorder(a), 3)
        try await repository.keepAll(in: shown)
        let children = try await store.view(of: node(b)).outgoing
        #expect(children.map(\.label.shownText) == ["child", "child"])
        var texts: [NodeID: String] = [:]
        for child in children {
            guard case .content(_, _, let inline?) = try await store.data(of: child.node) else { continue }
            texts[child.node] = String(decoding: inline, as: UTF8.self)
        }
        #expect(texts[node(a)] == "one")
        #expect(texts.values.sorted() == ["one", "two"])
    }

    /// A label is marked where it is on an edge, and its own screen shows the conflict.
    @Test func namesInConflict() async throws {
        let (label, name) = (node(b), node(a))
        let nameLabel = GraphLogStore.SystemNodes.all.first { $0.name == "name" }!.id
        try await store.edit { graph in
            try graph.insertEdge(from: label, .node(nameLabel), to: name)
            try graph.insertEdge(from: .origin, .node(label), to: name)
        }
        for text in ["one", "two"] { try await write(text, a) }
        let origin = try await recorder(.origin).value("the label") {
            $0.outgoing.keys.contains { $0.isInConflict }
        }
        #expect(origin.outgoing.keys.filter(\.isInConflict).map(\.text) == ["one"])
        let shown = try await recorder(b).value("the names") { $0.facts?.nameConflicts.count == 1 }
        let conflict = try #require(shown.facts?.nameConflicts.first)
        #expect(conflict.node == a)
        #expect(shown.facts?.conflict == nil)
        try await repository.keep(conflict.versions[1], in: conflict)
        #expect(try await store.label(label).shownText == "two")
    }

    @MainActor @Test func notices() async throws {
        let notices = WriteNotices()
        func settle(until condition: () -> Bool) async {
            for _ in 0..<1_000 where !condition() { await Task.yield() }
        }
        notices.receive(.waitsForLargeChange)
        await settle { notices.isWaiting }
        #expect(notices.isWaiting)
        var wasInterrupted = false
        notices.run {
            try? await Task.sleep(for: .seconds(60))
            wasInterrupted = Task.isCancelled
        }
        notices.stopWaiting()
        await settle { wasInterrupted }
        #expect(wasInterrupted)
        notices.receive(.waitEnded)
        notices.receive(.changeIsLarge)
        await settle { notices.hasLargeChange && !notices.isWaiting }
        #expect(notices.hasLargeChange && !notices.isWaiting)
        notices.dismissLargeChange()
        #expect(!notices.hasLargeChange)
    }

    @Test func timesOfVersions() {
        var calendar = Calendar(identifier: .gregorian)
        calendar.timeZone = .gmt
        func version(_ time: TimeInterval) -> DataConflict.Version {
            DataConflict.Version(content: .deleted, device: "d", written: Date(timeIntervalSince1970: time))
        }
        let (a, b, c) = (version(1_000_000_000), version(1_000_000_010), version(1_000_100_000))
        let conflict = DataConflict(node: self.a, versions: [a, b, c], seen: [], canKeepAll: false)
        func time(_ version: DataConflict.Version, now: TimeInterval) -> String {
            conflict.time(of: version, now: Date(timeIntervalSince1970: now), calendar: calendar)
        }
        #expect(time(a, now: 1_000_200_000) != time(b, now: 1_000_200_000))
        #expect(!time(a, now: 1_000_200_000).contains("2001"))
        #expect(time(c, now: 1_700_000_000).contains("2001"))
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
