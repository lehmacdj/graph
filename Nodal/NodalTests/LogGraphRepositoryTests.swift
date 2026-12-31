//
//  LogGraphRepositoryTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/23/26.
//

import CSQLite
import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore
import MachO
@testable import Nodal
import Testing
import UIKit

/// GraphStore has a `NID` of its own (text helpers); these tests mean the app's.
private typealias NID = Nodal.NID
private typealias SystemNodes = GraphLogStore.SystemNodes

/// The app and these tests are one process, which may have only our copy of SQLite, and only once
/// (shared/sqlite/README.md). Only the code in the bundle of the app counts: Core Data and the like
/// load the system's for databases of their own.
@Test func processHasOnlyOurSQLite() throws {
    #expect(String(cString: sqlite3_sourceid()) == SQLITE_SOURCE_ID)
    let bundle = try #require(realpath(Bundle.main.bundlePath, nil).map { path in
        defer { free(path) }
        return String(cString: path) + "/"
    })
    var copies: [String] = []
    for index in 0..<_dyld_image_count() {
        guard let name = _dyld_get_image_name(index), let header = _dyld_get_image_header(index),
            let path = realpath(name, nil)
        else { continue }
        defer { free(path) }
        let image = String(cString: path)
        guard image.hasPrefix(bundle) else { continue }
        // RTLD_FIRST: without the libraries that it loads
        let handle = try #require(dlopen(name, RTLD_LAZY | RTLD_NOLOAD | RTLD_FIRST))
        defer { dlclose(handle) }
        if dlsym(handle, "sqlite3_open_v2") != nil { copies.append(image) }
        #expect(!libraries(of: header).contains { $0.contains("libsqlite3") }, "\(image)")
    }
    #expect(copies.count == 1, "\(copies)")
}

/// The libraries that a loaded program or library is linked with.
private func libraries(of header: UnsafePointer<mach_header>) -> [String] {
    var place = UnsafeRawPointer(header) + MemoryLayout<mach_header_64>.size
    return (0..<header.pointee.ncmds).compactMap { _ in
        let command = place
        let kind = command.load(as: load_command.self)
        place += Int(kind.cmdsize)
        let kinds = [UInt32(LC_LOAD_DYLIB), LC_LOAD_WEAK_DYLIB, LC_REEXPORT_DYLIB]
        guard kinds.contains(kind.cmd) else { return nil }
        let name = command.load(as: dylib_command.self).dylib.name.offset
        return String(cString: (command + Int(name)).assumingMemoryBound(to: CChar.self))
    }
}

@Suite struct LogGraphRepositoryTests {
    let store: LogStore
    let repository: LogGraphRepository
    private let a = NID.random()
    private let b = NID.random()
    // the Keychain, which has the real identifier, needs a signed app
    let options: LogStore.Options

    init() async throws {
        let directory = FileManager.default.temporaryDirectory
            .appending(path: "LogGraphRepositoryTests-\(UUID().uuidString)")
        options = await .app
        store = try await LogGraphRepository.createGraph(at: directory, options: options)
        repository = await LogGraphRepository(store: store)
    }

    private func node(_ nid: NID) -> NodeID { NodeID(nid.representation)! }

    /// In the repository's own store. The text finds or creates the label as a typed one does.
    private func insertEdge(from: NID, to: NID, via transition: String) async throws {
        try await store.edit { [from = node(from), to = node(to)] in
            try $0.insertEdge(from: from, .text(transition), to: to)
        }
    }

    private func recorder(_ nid: NID) async -> Recorder<Node<NoAugmentation>> {
        await Recorder(repository) { try $0.fetch(nid: nid, dataNeed: .dataNotNeeded).withoutAugmentation() }
    }

    @MainActor private func row(to nid: NID) -> GraphRepositoryTransitionVM {
        GraphRepositoryTransitionVM(
            graphRepository: repository, sourceNid: .random(),
            transition: NodeTransition(transition: "row", nid: nid), timestamp: .loaded(nil),
            configuredForSection: .other)
    }

    private func outgoingTexts(_ node: Node<NoAugmentation>) -> [String: Set<NID>] {
        Dictionary(uniqueKeysWithValues: node.outgoing.map { ($0.key.text, $0.value) })
    }

    @Test func followsChangesOfThisStoreAndOthers() async throws {
        let recorder = await recorder(a)
        _ = try await recorder.value("no edges") { $0.outgoing.isEmpty }
        try await insertEdge(from: a, to: b, via: "link")
        let node = try await recorder.value("the edge") { $0.outgoing.count == 1 }
        #expect(outgoingTexts(node) == ["link": [b]])
        #expect(node.facts?.neighborsModified[b] != nil)

        let other = try LogStore(at: store.directory, options: options)
        let (from, to) = (self.node(a), self.node(b))
        try await other.edit { try $0.insertEdge(from: from, .text("other"), to: to) }
        _ = try await recorder.value("the other store's edge") { $0.outgoing.count == 2 }

        try await repository.deleteEdge(from: a, to: b, via: "link", evenIfLost: false)
        let rest = try await recorder.value("one edge again") { $0.outgoing.count == 1 }
        #expect(outgoingTexts(rest) == ["other": [b]])
    }

    private func execute(_ sql: String, in store: LogStore? = nil) throws {
        var db: OpaquePointer?
        defer { sqlite3_close(db) }
        let path = (store ?? self.store).directory.appending(path: LogStore.databaseFileName).path
        try #require(sqlite3_open(path, &db) == SQLITE_OK)
        try #require(sqlite3_exec(db, sql, nil, nil, nil) == SQLITE_OK)
    }

    /// A node that is watched already isn't read for a new watcher, unless reading it failed.
    @Test func laterWatchersOfANode() async throws {
        try execute("PRAGMA user_version = 99")
        let failed = await recorder(a)
        await #expect(throws: DependencyUnavailable.self) {
            try await failed.value("the failure") { _ in true }
        }
        try execute("PRAGMA user_version = 4")
        let (first, second) = (await recorder(a), await recorder(a))
        for recorder in [first, second] { _ = try await recorder.value("no edges") { $0.outgoing.isEmpty } }

        try await insertEdge(from: a, to: b, via: "link")
        _ = try await first.value("the edge") { $0.outgoing.count == 1 }
        let third = await recorder(a)
        _ = try await third.value("the edge, first") { $0.outgoing.count == 1 }
        try await repository.deleteEdge(from: a, to: b, via: "link", evenIfLost: false)
        for recorder in [first, second, third] {
            _ = try await recorder.value("no edge") { $0.outgoing.isEmpty }
        }
    }

    @Test func aWatchedNodeIsNotReadForEachWatcher() async throws {
        try await insertEdge(from: a, to: b, via: "link")
        let first = await recorder(a)
        _ = try await first.value("the edge") { $0.outgoing.count == 1 }
        try await Task.sleep(for: .milliseconds(200))
        let readings = await repository.readings
        for _ in 0..<5 {
            let later = await recorder(a)
            _ = try await later.value("the edge") { $0.outgoing.count == 1 }
        }
        try await Task.sleep(for: .milliseconds(200))
        #expect(await repository.readings == readings)
    }

    /// Many nodes can lead to a node with a hundred thousand edges, and each change is news for every row.
    @MainActor @Test func aRowDoesNotReadTheEdgesOfItsNode() async throws {
        try await insertEdge(from: b, to: .random(), via: "link")
        try await store.edit { [node = node(b)] in try $0.write("data", to: node) }
        let row = row(to: b)
        let subscription = Task { await row.subscribe() }
        defer { subscription.cancel() }
        try await eventually("the node") { row.tags.loaded == [] && row.hasData }
        try await repository.addTag("t", to: b)
        try await eventually("the tag") { row.tags.loaded?.map(\.text) == ["t"] }
        for text in ["one", "two"] { try await write(text, b) }
        try await eventually("the conflict") { row.linkedNode?.isInConflict == true }
        #expect(await repository.readings == 0)
    }

    /// While only rows lead to the node, its edges aren't read.
    @MainActor @Test func whoComesBackSeesNothingOld() async throws {
        // keeps the repository watching the node
        let row = row(to: a)
        let subscription = Task { await row.subscribe() }
        defer { subscription.cancel() }
        try await eventually("no tags") { row.tags.loaded == [] }
        do {
            let edges = await recorder(a)
            _ = try await edges.value("no edges") { $0.incoming.isEmpty }
        }
        try await eventually("nobody to follow the edges") { await !repository.followsEdges(of: a) }
        try await repository.addTag("t", to: a)
        try await eventually("the tag") { row.tags.loaded?.count == 1 }
        let first = try await recorder(a).value("anything") { _ in true }
        #expect(first.incoming.count == 1)
    }

    /// The app has the commit if it was built in the repository, and its version otherwise.
    @Test func changesNameTheBuild() async throws {
        try await insertEdge(from: a, to: b, via: "link")
        let newest = try await store.unsentChanges().newest
        let bytes = try #require(try await store.change(store.changeID(newest)))
        let program = try #require(LogOperation.decode(bytes).valid).program
        #expect(program == Bundle.main.program(named: "nodal"))
        #expect(program.wholeMatch(of: /nodal ([0-9a-f]{8}\+?|1\.0 \(\d+\))/) != nil)
    }

    /// The text of a label is another node's data.
    @Test func followsTheTextsOfLabels() async throws {
        try await insertEdge(from: a, to: b, via: "old")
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
            _ = try await recorder.value("\(size) bytes") { $0.loaded?.data.bytes == data }
            #expect(try Data(contentsOf: await repository.dataFile(of: a)) == data)
        }
        let hash = try #require(try await store.dataVersions(of: node(a)).first?.content.hash)
        let copy = try await repository.dataFile(of: a)
        #expect(!copy.path.hasPrefix(store.directory.path) && copy.pathExtension != "")
        // another program that saves over it is told that it can't
        #expect(throws: CocoaError.self) { try FileHandle(forWritingTo: copy) }
        try FileManager.default.removeItem(at: store.blobs.url(for: hash))
        await repository.retryData(of: a, at: store.blobs.url(for: hash))
        _ = try await recorder.value("unavailable data") {
            if case .unavailable = $0 { true } else { false }
        }
        await #expect { try await repository.dataFile(of: a) } throws: {
            Nodal.describe($0).contains("(blob-missing)") || Nodal.describe($0).contains("isn't on this device")
        }
    }

    /// It is never shown as the data.
    @Test(.timeLimit(.minutes(1))) func dataThatIsDamagedInTheDatabase() async throws {
        let data = await Recorder(repository) { [a] in
            try $0.fetch(nid: a, dataNeed: .needDataEvenIfRemote).data
        }
        try await store.edit { [a] in try $0.setData(.inline(Data("right".utf8)), of: node(a)) }
        _ = try await data.value("the data") { $0.loaded?.data.bytes == Data("right".utf8) }
        // other bytes, with the hash of the right ones
        try execute("UPDATE data SET inline = CAST('wrong' AS BLOB) WHERE inline = CAST('right' AS BLOB)")
        await repository.retryData(of: a, at: store.blobs.url(for: ContentHash(of: Data("right".utf8))))
        _ = try await data.value("a message") {
            if case .unavailable(_, let problem) = $0 { Self.isDamage(problem) } else { false }
        }
        await #expect { try await repository.dataFile(of: a) } throws: { Self.isDamage($0) }
        // a row says so too, and offers no download
        let row = await Recorder(repository) { [a] in
            try $0.fetch(nid: a, untypedDataNeed: .wantDataIfLocal).data
        }
        _ = try await row.value("a message in a row") {
            if case .dataIfLocal(.unavailable(_, let problem)) = $0 { Self.isDamage(problem) } else { false }
        }

        // the versions of a conflict too
        try await write("other", a)
        let shown = try await conflict(await recorder(a), 2)
        var states: [String] = []
        for version in shown.versions {
            for await state in await repository.dataUpdates(of: version, downloading: false) {
                switch state {
                case .loaded(let data): states.append(data.bytes?.text ?? "none")
                case .failed(let error): states.append(Self.isDamage(error) ? "damaged" : "\(error)")
                default: break
                }
            }
        }
        #expect(states.sorted() == ["damaged", "other"])
    }

    /// In the words of the app.
    private static func isDamage(_ error: any Error) -> Bool {
        let text = Nodal.describe(error)
        return text.contains("“Rebuild this graph” in the sync settings gets it")
            && text.hasSuffix("(inline-data-damaged)")
    }

    @Test func dataThatIsNotShownIsDescribed() async throws {
        #expect(try await repository.dataDescription(of: a) == nil)
        let node = node(a)
        try await store.edit { try $0.write(String(repeating: "a", count: 2_000), to: node) }
        var description = try #require(try await repository.dataDescription(of: a))
        #expect(description == DataDescription(type: MediaType("text", "plain"), size: 2_000))
        // also while the file is elsewhere
        let hash = try #require(try await store.dataVersions(of: node).first?.content.hash)
        try FileManager.default.removeItem(at: store.blobs.url(for: hash))
        #expect(try await repository.dataDescription(of: a) == description)

        description = DataDescription(type: MediaType("application", "x-of-nobody"), size: 3)
        #expect(description.text.hasPrefix("application/x-of-nobody, 3"))
        #expect(DataDescription(type: nil, size: 3).text.hasPrefix("Unknown kind, 3"))
    }

    @Test func whatCountsAsText() {
        #expect(Data("a\nb".utf8).text == "a\nb")
        #expect(Data("a\0b".utf8).text == nil)
        #expect(Data([0xFF, 0xFE]).text == nil)
    }

    @Test func dataInConflict() async throws {
        for text in ["one", "two"] { try await write(text, a) }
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

    private let seenNothing = SeenVersions(tags: [])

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
        try await store.write { [seenNothing] in
            try $0.setData(content, of: node, replacing: seenNothing)
        }
    }

    @Test(.timeLimit(.minutes(1))) func keepingAVersionLeavesWhatArrivedSince() async throws {
        for text in ["one", "two"] { try await write(text, a) }
        let recorder = await recorder(a)
        let shown = try await conflict(recorder, 2)
        #expect(shown.versions.map(\.device) == ["this device", "this device"])
        var updates = await repository.dataUpdates(of: shown.versions[1], downloading: false).makeAsyncIterator()
        #expect(await updates.next()?.loaded == LocalData(Data("two".utf8)))
        try await write("three", a)
        try await repository.keep(shown.versions[1], in: shown)
        let left = try await store.dataVersions(of: node(a)).map(\.content)
        #expect(Set(left) == [.inline(Data("two".utf8)), .inline(Data("three".utf8))])
        let next = try await conflict(recorder, 2)
        try await repository.keep(next.versions[0], in: next)
        _ = try await recorder.value("no conflict") { $0.facts?.conflict == nil }
    }

    @Test func keepingAllVersions() async throws {
        try await insertEdge(from: b, to: a, via: "child")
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
        let nameLabel = SystemNodes.all.first { $0.name == "name" }!.id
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
        let suite = "notices-\(UUID().uuidString)"
        let defaults = try #require(UserDefaults(suiteName: suite))
        defer { defaults.removePersistentDomain(forName: suite) }
        let notices = WriteNotices(defaults: defaults)
        func settle(until condition: () -> Bool) async {
            for _ in 0..<1_000 where !condition() { await Task.yield() }
        }
        notices.receive(.waits(for: .otherChanges))
        await settle { notices.wait != nil }
        #expect(notices.wait == .otherChanges)
        notices.receive(.waits(for: .largeChange))
        await settle { notices.wait == .largeChange }
        #expect(notices.wait == .largeChange)
        notices.receive(.waitEnded(for: .largeChange))
        await settle { notices.wait == .otherChanges }
        #expect(notices.wait == .otherChanges)
        // as long as one of several waits
        notices.receive(.waits(for: .otherChanges))
        notices.receive(.waitEnded(for: .otherChanges))
        for _ in 0..<100 { await Task.yield() }
        #expect(notices.wait == .otherChanges)
        notices.receive(.waitEnded(for: .otherChanges))
        notices.receive(.changeIsLarge)
        await settle { notices.hasLargeChange && notices.wait == nil }
        #expect(notices.hasLargeChange && notices.wait == nil)
        notices.dismissLargeChange()
        #expect(!notices.hasLargeChange)
    }

    /// Whoever made an edit may be on another screen when it fails, or iOS may have ended the app.
    @MainActor @Test func failuresOfEdits() async throws {
        let suite = "failuresOfEdits-\(UUID().uuidString)"
        let defaults = try #require(UserDefaults(suiteName: suite))
        defer { defaults.removePersistentDomain(forName: suite) }
        /// As after the app was started again.
        func kept() -> [WriteProblem] { WriteNotices(defaults: defaults).failures }

        let notices = WriteNotices(defaults: defaults)
        for title in ["one", "another"] {
            notices.run(as: title) { throw CocoaError(.fileNoSuchFile) }
        }
        try await eventually("the failures") { notices.failures.count == 2 }
        #expect(notices.failures.map(\.title) == ["one", "another"])
        #expect(kept() == notices.failures)
        notices.dismissFailures()
        #expect(notices.failures.isEmpty && kept().isEmpty)

        let (release, continuation) = AsyncStream<Void>.makeStream()
        var isWritten = false
        notices.run(as: "slow") {
            for await _ in release {}
            isWritten = true
        }
        #expect(kept().map(\.title) == ["slow"] && kept()[0].message.contains("(app-ended)"))
        continuation.finish()
        try await eventually("the write") { isWritten && kept().isEmpty }
        #expect(notices.failures.isEmpty)
    }

    /// Without that time, iOS could end the app before the edit is written.
    @MainActor @Test(arguments: [false, true], [false, true])
    func timeInTheBackground(fails: Bool, runsOut: Bool) async throws {
        let suite = "timeInTheBackground-\(UUID().uuidString)"
        let defaults = try #require(UserDefaults(suiteName: suite))
        defer { defaults.removePersistentDomain(forName: suite) }
        var events: [String] = []
        var expire: (@MainActor @Sendable () -> Void)?
        let notices = WriteNotices(
            defaults: defaults,
            beginTask: {
                events.append("begin")
                expire = $1
                return UIBackgroundTaskIdentifier(rawValue: 7)
            },
            endTask: { events.append("end \($0.rawValue)") })
        let (release, continuation) = AsyncStream<Void>.makeStream()
        notices.run(as: "slow") {
            events.append("write")
            for await _ in release {}
            events.append("written")
            if fails { throw CocoaError(.fileNoSuchFile) }
        }
        try await eventually("the write") { events.count == 2 }
        #expect(events == ["begin", "write"])
        if runsOut { expire?() }
        continuation.finish()
        // Nothing waits between the end of what is kept of a running write and that of the time.
        try await eventually("the end") { WriteNotices(defaults: defaults).failures == notices.failures }
        #expect(events == ["begin", "write"] + (runsOut ? ["end 7", "written"] : ["written", "end 7"]))
        #expect(notices.failures.count == (fails ? 1 : 0))
    }

    /// The write can have waited until the row is gone, which would have asked.
    @MainActor @Test(arguments: [true, false])
    func aRemovalThatTheScreenCannotAskAbout(isShown: Bool) async throws {
        let suite = "aRemovalThatTheScreenCannotAskAbout-\(UUID().uuidString)"
        let defaults = try #require(UserDefaults(suiteName: suite))
        defer { defaults.removePersistentDomain(forName: suite) }
        let (notices, question) = (WriteNotices(defaults: defaults), RemovalQuestion())
        question.canAsk = isShown
        let lost = GraphEditError.wouldBeLost(node(a))
        Removal(what: "link") { _ in throw lost }.begin(asking: question, notices: notices)
        try await eventually("the answer") { question.removal != nil || !notices.failures.isEmpty }
        #expect((question.removal != nil) == isShown)
        #expect(
            notices.failures
                == (isShown ? [] : [WriteProblem(title: "Can't remove the link", message: lost.description)]))
    }

    @Test func timesOfVersions() {
        var calendar = Calendar(identifier: .gregorian)
        calendar.timeZone = .gmt
        func version(_ time: TimeInterval) -> DataConflict.Version {
            DataConflict.Version(content: .deleted, device: "d", written: Date(timeIntervalSince1970: time))
        }
        let (a, b, c) = (version(1_000_000_000), version(1_000_000_010), version(1_000_100_000))
        let conflict = DataConflict(
            node: self.a, versions: [a, b, c], seen: SeenVersions(tags: []), canKeepAll: false)
        func time(_ version: DataConflict.Version, now: TimeInterval) -> String {
            conflict.time(of: version, now: Date(timeIntervalSince1970: now), calendar: calendar)
        }
        #expect(time(a, now: 1_000_200_000) != time(b, now: 1_000_200_000))
        #expect(!time(a, now: 1_000_200_000).contains("2001"))
        #expect(time(c, now: 1_700_000_000).contains("2001"))
    }

    @MainActor @Test func aReappearedStubIsMarkedOnItsOwnScreen() async throws {
        let mergedInto = SystemNodes.all.first { $0.name == "merged-into" }!.id
        try await store.edit { [from = node(a), to = node(b)] in
            try $0.insertEdge(from: from, .node(mergedInto), to: to)
        }
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: repository)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        try await eventually("the stub") { vm.state.loaded?.links.count == 1 }
        #expect(vm.state.loaded?.isReappearedStub == false)
        try await insertEdge(from: a, to: b, via: "new")
        try await eventually("the mark") { vm.state.loaded?.isReappearedStub == true }
        vm.sortOrder = vm.sortOrder.next
        #expect(vm.state.loaded?.isReappearedStub == true)
    }

    @MainActor @Test func tagsAndLists() async throws {
        try await insertEdge(from: a, to: b, via: "child")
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
        try await insertEdge(from: list.destinationNid, to: a, via: "note")
        try await insertEdge(from: a, to: a, via: "self")
        try await eventually("the other links") {
            vm.state.loaded?.links.contains { $0.destinationNid == a } == true
        }

        try await favorite.toggleFavorite()
        try await eventually("the child out of the favorites") {
            vm.state.loaded?.favoriteLinks?.isEmpty != false
                && vm.state.loaded?.links.contains { $0.destinationNid == b } == true
        }
    }

    /// Each link shows the time of its node, also while its row stays.
    @MainActor @Test func timesFollowTheNodes() async throws {
        try await insertEdge(from: a, to: b, via: "child")
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: repository)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        func time() -> Date? { (vm.state.loaded?.links.first?.timestamp.loaded ?? nil) }
        try await eventually("the child") { time() != nil }
        let before = try #require(time())
        try await Task.sleep(for: .milliseconds(10))
        try await write("new", b)
        try await eventually("the time of the edit") { time().map { $0 > before } == true }
    }

    /// The order that the user has chosen stays when the node changes.
    @MainActor @Test func theChosenOrderStays() async throws {
        for label in ["z", "a"] {
            try await insertEdge(from: a, to: .random(), via: label)
            try await Task.sleep(for: .milliseconds(10))
        }
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: repository)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        func labels() -> [String]? { vm.state.loaded?.links.map(\.transition.text) }
        try await eventually("the links") { labels() == ["a", "z"] }
        vm.sortOrder = .timestampThenTransition(timestampOrder: .olderFirst)
        #expect(labels() == ["z", "a"])
        try await insertEdge(from: a, to: .random(), via: "b")
        try await eventually("the new link") { labels()?.count == 3 }
        #expect(labels() == ["z", "a", "b"])
    }

    /// Otherwise the data would look as if it only couldn't be read.
    @MainActor @Test func anotherOrderHidesNoConflict() async throws {
        let nameLabel = SystemNodes.all.first { $0.name == "name" }!.id
        try await store.edit { [label = node(b), name = node(a)] in
            try $0.insertEdge(from: label, .node(nameLabel), to: name)
        }
        for text in ["one", "two"] { try await write(text, a) }
        for nid in [a, b] {
            let vm = GraphRepositoryNodeVM(nid: nid, graphRepository: repository)
            let subscription = Task { await vm.subscribe() }
            defer { subscription.cancel() }
            func conflicts() -> [DataConflict] {
                guard let state = vm.state.loaded else { return [] }
                return [state.conflict].compactMap(\.self) + state.nameConflicts
            }
            try await eventually("the conflict") { conflicts().count == 1 }
            vm.sortOrder = vm.sortOrder.next
            #expect(conflicts().map(\.node) == [a])
        }
    }

    /// As when the user goes on to another node and comes back.
    @MainActor @Test func aScreenThatComesBackFollowsItsNodeAgain() async throws {
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: repository)
        let first = Task { await vm.subscribe() }
        try await eventually("the node") { vm.state.loaded != nil }
        first.cancel()
        await first.value
        try await insertEdge(from: a, to: b, via: "child")
        let second = Task { await vm.subscribe() }
        defer { second.cancel() }
        try await eventually("the child") { vm.state.loaded?.links.count == 1 }
        try await insertEdge(from: a, to: b, via: "other")
        try await eventually("the other link") { vm.state.loaded?.links.count == 2 }
    }

    /// Whatever ends the app, and on every other device, an action is there whole or not at all.
    @MainActor @Test func anActionIsOneChange() async throws {
        try await insertEdge(from: .origin, to: a, via: "folder")
        try await insertEdge(from: a, to: b, via: "child")
        for text in ["one", "two"] { try await write(text, a) }
        let shown = try await conflict(await recorder(a), 2)
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: repository)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        try await eventually("the child") { vm.state.loaded?.links.map(\.destinationNid) == [b] }
        let link = try #require(vm.state.loaded?.links.first)
        func expectOneChange(_ name: Comment, _ action: () async throws -> Void) async throws {
            let before = try await store.syncStatus().changes
            try await action()
            #expect(try await store.syncStatus().changes == before + 1, name)
        }
        try await expectOneChange("a new tag") { try await link.addTag("t") }
        try await expectOneChange("a new list") { try await link.toggleFavorite() }
        try await expectOneChange("removing the tag") { try await link.removeTag("t", evenIfLost: false) }
        try await expectOneChange("Keep both") { try await repository.keepAll(in: shown) }
        try await expectOneChange("deleting a node") { try await vm.forceRemove() }
    }

    /// The app asks only about the last way to a node, and then nothing has changed yet.
    @MainActor @Test func removingLinksAndTags() async throws {
        try await insertEdge(from: .origin, to: a, via: "folder")
        try await insertEdge(from: a, to: b, via: "child")
        try await repository.addTag("t", to: b)
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: repository)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        try await eventually("the child") { vm.state.loaded?.links.map(\.destinationNid) == [b] }
        let child = try #require(vm.state.loaded?.links.first)
        #expect(child.isEditable)
        try await child.removeLink(evenIfLost: false)
        try await eventually("no child") { vm.state.loaded?.links.isEmpty == true }
        await #expect(throws: GraphEditError.wouldBeLost(node(b))) {
            try await child.removeTag("t", evenIfLost: false)
        }
        #expect(try await store.view(of: node(b)).incoming.count == 1)
        try await child.removeTag("t", evenIfLost: true)
        #expect(try await store.view(of: node(b)).incoming.isEmpty)

        // the row of a backlink is the link that leads here
        let backlink = try #require(vm.state.loaded?.backlinks.first)
        await #expect(throws: GraphEditError.wouldBeLost(node(a))) {
            try await backlink.removeLink(evenIfLost: false)
        }
        try await backlink.removeLink(evenIfLost: true)
        try await eventually("no backlink") { vm.state.loaded?.backlinks.isEmpty == true }
    }

    /// Makes `nid` a tag node with this name, and puts the node into it.
    private func addTag(_ name: String, consistingOf nid: NID, to tagged: NID) async throws {
        try await insertEdge(from: .tags, to: nid, via: name)
        try await store.edit { [from = node(nid), to = node(tagged)] in
            try $0.insertEdge(from: from, .node(SystemNodes.member), to: to)
        }
    }

    /// The backlinks leave out exactly the edges that have a row among the tags.
    @MainActor @Test func eachTagNodeHasARow() async throws {
        let (t, sameName, other) = (NID(fake: 1), NID(fake: 2), NID(fake: 3))
        try await addTag("t", consistingOf: t, to: a)
        try await addTag("t", consistingOf: sameName, to: a)
        try await addTag("z", consistingOf: other, to: a)
        try await insertEdge(from: .tags, to: other, via: "t")
        try await insertEdge(from: other, to: a, via: "note")
        // a member of something that isn't a tag
        try await store.edit { [from = node(b), to = node(a)] in
            try $0.insertEdge(from: from, .node(SystemNodes.member), to: to)
        }
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: repository)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        try await eventually("the tags") { vm.state.loaded?.tags.count == 3 }
        let state = try #require(vm.state.loaded)
        #expect(state.tags.map { $0.tagNames.map(\.text) } == [["t"], ["t"], ["t", "z"]])
        #expect(state.tags.map(\.destinationNid) == [t, sameName, other])
        #expect(state.tags.allSatisfy { $0.isTag && $0.transition.isMembership })
        #expect(Set(state.backlinks.map(\.destinationNid)) == [b, other])
        #expect(state.backlinks.first { $0.destinationNid == other }?.transition.text == "note")
        #expect(state.backlinks.allSatisfy { !$0.isTag })
        vm.sortOrder = .timestampThenTransition(timestampOrder: .newerFirst)
        #expect(vm.state.loaded?.tags.map(\.destinationNid) == [t, sameName, other])
    }

    /// A row can be swiped open while another device removes its tag.
    @MainActor @Test func theRowOfATagRemovesOnlyThatTag() async throws {
        let (first, second) = (NID(fake: 1), NID(fake: 2))
        try await insertEdge(from: .origin, to: b, via: "elsewhere")
        try await addTag("t", consistingOf: first, to: a)
        try await addTag("t", consistingOf: second, to: a)
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: repository)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        func tags() -> [NID]? { vm.state.loaded?.tags.map(\.destinationNid) }
        try await eventually("the tags") { tags() == [first, second] }
        let row = try #require(vm.state.loaded?.tags.first)
        try await store.edit { [from = node(first), to = node(a)] in
            try $0.removeEdge(from: from, .node(SystemNodes.member), to: to)
        }
        try await eventually("the other tag") { tags() == [second] }
        await #expect(throws: GraphEditError.edgeMissing(node(first), node(a))) {
            try await row.removeLink(evenIfLost: true)
        }
        #expect(try await store.view(of: node(a)).incoming.map(\.node) == [node(second)])

        let rest = try #require(vm.state.loaded?.tags.first)
        await #expect(throws: GraphEditError.wouldBeLost(node(a))) { try await rest.removeLink(evenIfLost: false) }
        try await rest.removeLink(evenIfLost: true)
        try await eventually("no tag") { tags() == [] }
    }

    @Test func systemLabelsHaveTheirOwnLook() throws {
        for label in SystemNodes.all.filter(\.isLabel) {
            let shown = EdgeLabel(GraphLabel(id: label.id, kind: .other(names: [], keys: [])))
            let symbol = try #require(shown.systemSymbol)
            #expect(UIImage(systemName: symbol) != nil && symbol != "gearshape", "\(label.name)")
            #expect(shown.shownName == (label.name == "." ? "member" : label.name))
            // what "Copy transition" copies
            #expect(shown.text == label.name)
            // one that the user typed
            let typed = EdgeLabel(GraphLabel(id: node(a), kind: .plain([.known(label.name)])))
            #expect(typed.systemSymbol == nil && typed.shownName == label.name)
        }
        func renamed(_ label: NodeID, _ key: String) -> EdgeLabel {
            EdgeLabel(GraphLabel(id: label, kind: .other(names: [], keys: [.known(key)])))
        }
        let contains = renamed(SystemNodes.member, "contains")
        #expect(contains.systemSymbol != nil && contains.shownName == "contains")
        let dot = renamed(SystemNodes.favorites, ".")
        #expect(dot.systemSymbol == "star" && dot.shownName == ".")
        #expect(EdgeLabel(".").systemSymbol == nil)
    }

    private func toggle(_ link: AnyTransitionVM, in list: ChildList) async throws {
        switch list {
        case .favorites: try await link.toggleFavorite()
        case .worse: try await link.toggleWorse()
        }
    }

    /// Taking a child out keeps the list node, which is used the next time.
    @MainActor @Test(arguments: ChildList.allCases)
    func aListNodeIsUsedAgain(_ list: ChildList) async throws {
        try await insertEdge(from: a, to: b, via: "child")
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: repository)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        func link(inList: Bool) -> AnyTransitionVM? {
            guard let state = vm.state.loaded else { return nil }
            let section = switch list {
            case .favorites: state.favoriteLinks ?? []
            case .worse: state.worseLinks ?? []
            }
            return (inList ? section : state.links).first { $0.destinationNid == b }
        }
        for _ in 1...2 {
            try await eventually("the child outside the list") { link(inList: false) != nil }
            try await toggle(#require(link(inList: false)), in: list)
            try await eventually("the child in the list") { link(inList: true) != nil }
            try await toggle(#require(link(inList: true)), in: list)
        }
        try await eventually("the child outside the list") { link(inList: false) != nil }
        // the child, and one list node
        #expect(try await store.view(of: node(a)).outgoing.count == 2)
    }

    /// Two devices may each create a list node of the same list.
    @MainActor @Test func aListIsTheUnionOfItsListNodes() async throws {
        let (first, second) = (NID.random(), NID.random())
        let (a, b) = (node(a), node(b))
        try await store.edit { [first = node(first), second = node(second)] graph in
            for (listNode, child) in [(first, a), (second, a), (second, b)] {
                try graph.insertEdge(from: .origin, .text("child"), to: child)
                try graph.insertEdge(from: .origin, .node(GraphLogStore.SystemNodes.favorites), to: listNode)
                try graph.insertEdge(from: listNode, .node(GraphLogStore.SystemNodes.member), to: child)
            }
        }
        let vm = GraphRepositoryNodeVM(nid: .origin, graphRepository: repository)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        func favorites() -> Set<NID> { Set((vm.state.loaded?.favoriteLinks ?? []).map(\.destinationNid)) }
        try await eventually("both children") { favorites() == [self.a, self.b] }
        try await repository.set(self.a, of: .origin, in: .favorites, included: false)
        try await eventually("one child") { favorites() == [self.b] }
    }

    // MARK: Data that isn't here

    private func setBlob(_ data: Data) async throws -> URL {
        let (content, node) = (try store.content(data), node(a))
        try await store.edit { try $0.setData(content, of: node) }
        return store.blobs.url(for: try #require(content.hash))
    }

    private func wait(
        for expected: DataAvailability, in updates: NodeUpdates<DataAvailability>
    ) async throws {
        for try await availability in updates.values where availability == expected { return }
        Issue.record("the updates ended without \(expected)")
    }

    @Test(.timeLimit(.minutes(1))) func damagedDataIsNotAvailableLocally() async throws {
        let url = try await setBlob(Data(repeating: 1, count: 2_000))
        try Data("damaged".utf8).write(to: url)
        try await wait(
            for: .availableRemotely(url), in: repository.dataAvailabilityUpdates(for: a))
    }

    /// The file is hashed only once, so reading it can still fail.
    @Test(.timeLimit(.minutes(1))) func unreadableDataCountsAsRemote() async throws {
        let url = try await setBlob(Data(repeating: 1, count: 2_000))
        // Kept to the end, since the check counts only as long as somebody follows the node.
        let updates = try await repository.dataAvailabilityUpdates(for: a)
        defer { withExtendedLifetime(updates) {} }
        try await wait(for: .availableLocally(url), in: updates)
        try FileManager.default.setAttributes([.posixPermissions: 0], ofItemAtPath: url.path)
        defer { try? FileManager.default.setAttributes([.posixPermissions: 0o644], ofItemAtPath: url.path) }
        let local = await Recorder(repository) { [a] in
            try $0.fetch(nid: a, untypedDataNeed: .wantDataIfLocal).data
        }
        _ = try await local.value("the data remotely") {
            if case .dataIfLocal(.remoteDataExists(url)) = $0 { true } else { false }
        }
    }

    @Test func newDataIsNotShownWithTheOldContent() async throws {
        let old = Data(repeating: 1, count: 2_000)
        _ = try await setBlob(old)
        let recorder = await Recorder(repository) { [a] in
            try $0.fetch(nid: a, dataNeed: .needDataEvenIfRemote).data
        }
        _ = try await recorder.value("the old data") { $0.loaded?.data.bytes == old }
        let new = try store.content(Data(repeating: 2, count: 2_000))
        // A file that isn't here can only be chosen if another node has it.
        try await store.edit { [node = node(b)] in try $0.setData(new, of: node) }
        try FileManager.default.removeItem(at: store.blobs.url(for: #require(new.hash)))
        try await store.edit { [node = node(a)] in try $0.setData(new, of: node) }
        let url = store.blobs.url(for: try #require(new.hash))
        let shown = try await recorder.value("the new data") { $0.url == url }
        #expect(shown.loaded == nil)
    }

    /// Where the data is and what it is come separately, in any order.
    private actor Updates: NodeUpdatesSource {
        let places = AsyncThrowingStream.makeStream(of: DataAvailability.self)
        let contents = AsyncThrowingStream.makeStream(of: DataUpdate.self)

        func metadataUpdates(for nid: NID) -> sending NodeUpdates<Node<NoAugmentation>> {
            let (values, continuation) = AsyncThrowingStream.makeStream(
                of: Node<NoAugmentation>.self)
            continuation.yield(Node(id: nid, outgoing: [:], incoming: [:]))
            return NodeUpdates(keepAlive: nil, values: values)
        }

        func dataAvailabilityUpdates(for nid: NID) -> sending NodeUpdates<DataAvailability> {
            NodeUpdates(keepAlive: nil, values: places.stream)
        }

        func dataUpdates(for nid: NID) -> sending NodeUpdates<DataUpdate> {
            NodeUpdates(keepAlive: nil, values: contents.stream)
        }
    }

    @Test func aNewPlaceIsNotShownWithTheOldContent() async throws {
        let source = Updates()
        let data = ["old", "new"].map {
            DataWithURL(data: LocalData(Data($0.utf8)), url: URL(filePath: "/\($0)"))
        }
        let shown = DependencyTrackingUpdates(source: source) { [a] in
            try $0.fetch(nid: a, dataNeed: .needDataEvenIfRemote).data
        }.makeAsyncIterator()
        source.places.continuation.yield(.availableLocally(data[0].url))
        source.contents.continuation.yield(.content(data[0].data, url: data[0].url))
        #expect(try await shown.next()?.loaded == data[0])
        async let next = shown.next()
        source.places.continuation.yield(.availableLocally(data[1].url))
        try await Task.sleep(for: .milliseconds(200))
        source.contents.continuation.yield(.content(data[1].data, url: data[1].url))
        #expect(try await next?.loaded == data[1])
    }

    /// The node's edges show, and the data once its file is back and the user retries.
    @MainActor @Test func theNodeShowsWithoutItsData() async throws {
        let data = Data(repeating: 1, count: 2_000)
        let url = try await setBlob(data)
        try FileManager.default.removeItem(at: url)
        try await insertEdge(from: a, to: b, via: "child")
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: repository)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        try await eventually("the node without its data") {
            guard let state = vm.state.loaded, case .unavailable = state.data else { return false }
            return state.links.count == 1
        }
        _ = try store.content(data)
        await repository.retryData(of: a, at: url)
        try await eventually("the data") { vm.state.loaded?.data.loaded != nil }
    }

    /// Whether data that isn't here may be downloaded can depend on what can't be read.
    @MainActor @Test func theNodeShowsAlthoughAskingForItsDataFails() async throws {
        let data = Data(repeating: 1, count: 2_000)
        try FileManager.default.removeItem(at: try await setBlob(data))
        try execute("UPDATE meta SET value = 'none' WHERE key = 'mode'")
        let small = await LogGraphRepository(store: store, automaticDownloadLimit: 1)
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: small)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        try await eventually("the node without its data") {
            if case .unavailable? = vm.state.loaded?.data { true } else { false }
        }
    }

    /// As `SyncSetup` does, without a bucket.
    private func beginToSync() async throws {
        let key = GraphKeys(graph: try await store.graphID(), key: try .random())
        _ = try await store.switchToSynced(
            with: SyncRemote(endpoint: "https://e.example", bucket: "b", prefix: "p"), key: key.id)
    }

    /// The node gets other data that isn't here either, from another device.
    @Test func dataThatReplacesAMissingFileIsAskedFor() async throws {
        try await beginToSync()
        let data = await Recorder(repository) { [a] in
            try $0.fetch(nid: a, dataNeed: .needDataEvenIfRemote).data
        }
        for text in ["old", "new"] {
            let hash = ContentHash(of: Data(text.utf8)), url = store.blobs.url(for: hash)
            try await store.write { [node = node(a)] in
                _ = try $0.setData(.content(hash: hash, size: 2_000, inline: nil), of: node)
            }
            _ = try await data.value("the \(text) data") { $0.url == url }
            try await eventually("the \(text) file is asked for") {
                try await store.want(for: hash)?.reasons == .client
            }
        }
    }

    /// Nothing can be asked for while the graph is rebuilt, and a tap that did nothing would leave
    /// the user waiting.
    @Test func aDownloadThatCannotBeAskedForSaysWhy() async throws {
        let url = try await setBlob(Data(repeating: 1, count: 2_000))
        try FileManager.default.removeItem(at: url)
        try await beginToSync()
        let repository = await LogGraphRepository(store: store, automaticDownloadLimit: 1)
        let data = await Recorder(repository) { [a] in
            try $0.fetch(nid: a, dataNeed: .needDataEvenIfRemote).data
        }
        _ = try await data.value("the offer") { if case .offered = $0 { true } else { false } }
        try execute("INSERT INTO meta VALUES ('maintenance', 'rebuilding')")
        await repository.retryData(of: a, at: url)
        _ = try await data.value("the reason") {
            if case .unavailable(_, let problem) = $0 {
                problem.description.contains("(graph-in-maintenance: rebuilding)")
            } else {
                false
            }
        }
    }

    /// Those of edges in both directions, and those of the tags in a row, which reads no edges.
    /// What couldn't be asked for is asked for later.
    @MainActor @Test func theTextsOfAllLabelsThatShowAreAskedFor() async throws {
        let texts = ["from", "to", "tag"].map { String(repeating: $0, count: 1_000) }
        try await insertEdge(from: a, to: .random(), via: texts[0])
        try await insertEdge(from: .random(), to: a, via: texts[1])
        try await repository.addTag(texts[2], to: b)
        let hashes = texts.map { ContentHash(of: Data($0.utf8)) }
        for hash in hashes { try FileManager.default.removeItem(at: store.blobs.url(for: hash)) }
        try await beginToSync()
        func areAskedFor(_ hashes: [ContentHash]) async throws -> Bool {
            for hash in hashes {
                guard try await store.want(for: hash)?.reasons == .client else { return false }
            }
            return true
        }
        let again = await LogGraphRepository(
            store: try LogStore(at: store.directory, options: options))
        try execute("INSERT INTO meta VALUES ('maintenance', 'rebuilding')")
        let edges = await Recorder(again) { [a] in
            try $0.fetch(nid: a, dataNeed: .dataNotNeeded).withoutAugmentation()
        }
        _ = try await edges.value("the edges") { $0.outgoing.count == 1 && $0.incoming.count == 1 }
        // until it was refused
        try await Task.sleep(for: .milliseconds(200))
        try execute("DELETE FROM meta WHERE key = 'maintenance'")
        #expect(try await store.want(for: hashes[0]) == nil)
        try await insertEdge(from: b, to: b, via: "any change")
        try await eventually("the texts of the edges") {
            try await areAskedFor([hashes[0], hashes[1]])
        }

        #expect(try await store.want(for: hashes[2]) == nil)
        let row = GraphRepositoryTransitionVM(
            graphRepository: again, sourceNid: a,
            transition: NodeTransition(transition: "row", nid: b), timestamp: .loaded(nil),
            configuredForSection: .other)
        let subscription = Task { await row.subscribe() }
        defer { subscription.cancel() }
        try await eventually("the text of the tag") { try await areAskedFor([hashes[2]]) }
    }

    // MARK: Damage

    @MainActor @Test(.timeLimit(.minutes(1))) func aNodeThatCannotBeReadFails() async throws {
        try await insertEdge(from: a, to: b, via: "child")
        try execute("UPDATE edge SET o = 'bad' WHERE s = '\(a.representation)'")
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: repository)
        await vm.subscribe()
        guard case .failed(let error) = vm.state else {
            Issue.record("\(vm.state)")
            return
        }
        #expect("\(error)".contains("(invalid-row)"))
    }

    @MainActor @Test func aRowWhoseNodeCannotBeReadFails() async throws {
        try execute("PRAGMA user_version = 99")
        let row = row(to: a)
        let subscription = Task { await row.subscribe() }
        defer { subscription.cancel() }
        try await eventually("the failures") {
            if case (.failed, .failed) = (row.tags, row.thumbnail) { true } else { false }
        }
    }

    /// Reading the node can start to fail after it was read for where its data is.
    @Test(.timeLimit(.minutes(1))) func dataThatCannotBeReadIsUnavailable() async throws {
        let url = try await setBlob(Data(repeating: 1, count: 2_000))
        let availability = try await repository.dataAvailabilityUpdates(for: a)
        defer { withExtendedLifetime(availability) {} }
        try await wait(for: .availableLocally(url), in: availability)
        try execute("PRAGMA user_version = 99")
        for try await update in try await repository.dataUpdates(for: a).values {
            guard case .unavailable(url, _) = update else {
                Issue.record("\(update)")
                return
            }
            break
        }
        try execute("PRAGMA user_version = 4")
        for try await update in try await repository.dataUpdates(for: a).values {
            if case .content(_, url) = update { return }
        }
        Issue.record("the updates ended without the data")
    }

    /// It stays, and what comes later shows.
    @Test func aShownNodeOutlivesAFailedReading() async throws {
        try await insertEdge(from: a, to: b, via: "child")
        let recorder = await recorder(a)
        _ = try await recorder.value("the edge") { $0.outgoing.count == 1 }
        let readings = await repository.readings
        try execute("UPDATE edge SET o = 'bad' WHERE s = '\(a.representation)'")
        try await insertEdge(from: b, to: b, via: "other")
        try await eventually("another reading") { await repository.readings > readings }
        try execute("UPDATE edge SET o = '\(b.representation)' WHERE o = 'bad'")
        try await insertEdge(from: a, to: a, via: "child")
        _ = try await recorder.value("the new edge") { $0.outgoing.values.contains([a, b]) }
    }

    // MARK: Refusals

    /// The app shows its id, and not as if that were its name (``EdgeLabelText``).
    @MainActor @Test func aTagWhoseTextIsNotHere() async throws {
        let text = String(repeating: "long ", count: 500)
        try await repository.addTag(text, to: a)
        let label = try #require(try await store.view(of: node(.tags)).outgoing.first?.label)
        let hash = try #require(try await store.dataVersions(of: label.id).first?.content.hash)
        try FileManager.default.removeItem(at: store.blobs.url(for: hash))
        let again = await LogGraphRepository(store: try LogStore(at: store.directory, options: .app))
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: again)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        try await eventually("the tag") { vm.state.loaded?.tags.count == 1 }
        let tag = try #require(vm.state.loaded?.tags.first?.tagNames.first)
        #expect(!tag.isTextKnown && tag.missingText == hash)
        #expect(tag.text == label.id.text)
    }

    /// A row that is scrolled away and back doesn't make its image again. The image shows although
    /// the graph states another type.
    @MainActor @Test func aRowKeepsItsImage() async throws {
        let picture = UIGraphicsImageRenderer(size: CGSize(width: 50, height: 50)).pngData {
            $0.fill(CGRect(x: 0, y: 0, width: 50, height: 50))
        }
        _ = try await setBlob(picture)
        try await store.edit { [a = node(a), top = node(.random()), type = node(.random())] graph in
            try graph.insertEdge(from: SystemNodes.mimeTypes, .text("text"), to: top)
            try graph.insertEdge(from: top, .text("plain"), to: type)
            try graph.insertEdge(from: type, .node(SystemNodes.member), to: a)
        }
        #expect(try await repository.dataDescription(of: a)?.type == MediaType("text", "plain"))
        let row = row(to: a)
        var image: UIImage? {
            if case .loaded(.thumbnail(.loaded(let image))) = row.thumbnail { image } else { nil }
        }
        var images: [UIImage?] = []
        for _ in 1...2 {
            // so that the image that comes is seen
            row.thumbnail = .idle
            let subscription = Task { await row.subscribe() }
            defer { subscription.cancel() }
            try await eventually("the image") { image != nil }
            images.append(image)
            subscription.cancel()
            await subscription.value
        }
        #expect(images[0] === images[1])
    }

    /// What another device changes shows in the row, and what is copied there is its node's data.
    @MainActor @Test func aRowFollowsTheDataOfItsNode() async throws {
        let pictures = [40, 50].map { side in
            UIGraphicsImageRenderer(size: CGSize(width: side, height: side)).pngData {
                $0.fill(CGRect(x: 0, y: 0, width: side, height: side))
            }
        }
        let row = row(to: a)
        let subscription = Task { await row.subscribe() }
        defer { subscription.cancel() }
        var image: UIImage? {
            if case .loaded(.thumbnail(.loaded(let image))) = row.thumbnail { image } else { nil }
        }
        var last: UIImage?
        for picture in pictures {
            _ = try await setBlob(picture)
            try await eventually("the image") { image != nil && image !== last }
            last = image
            #expect(row.hasData)
            #expect(try Data(contentsOf: await row.dataFile()) == picture)
        }
        try await store.edit { [node = node(a)] in try $0.setData(.deleted, of: node) }
        try await eventually("no image") { row.thumbnail.loaded == .noThumbnail }
        #expect(!row.hasData)
    }

    /// Thousands of them would take the memory of the device.
    @MainActor @Test func rowsFarAwayDropTheirImages() async throws {
        let picture = UIGraphicsImageRenderer(size: CGSize(width: 50, height: 50)).pngData {
            $0.fill(CGRect(x: 0, y: 0, width: 50, height: 50))
        }
        _ = try await setBlob(picture)
        func image(_ row: GraphRepositoryTransitionVM) -> UIImage? {
            if case .loaded(.thumbnail(.loaded(let image))) = row.thumbnail { image } else { nil }
        }
        func show(_ row: GraphRepositoryTransitionVM) async throws {
            let subscription = Task { await row.subscribe() }
            defer { subscription.cancel() }
            try await eventually("the image") { image(row) != nil }
            subscription.cancel()
            await subscription.value
        }
        // it went out of sight once, and is back
        let seen = row(to: a)
        try await show(seen)
        let subscription = Task { await seen.subscribe() }
        defer { subscription.cancel() }
        let rows = (0...UnseenThumbnails.limit).map { _ in row(to: a) }
        for row in rows { try await show(row) }
        #expect(image(seen) != nil)
        // other tests can show rows meanwhile, so more of these can be without
        #expect(image(rows[0]) == nil)
        #expect(rows[0].thumbnail.loaded == .thumbnail(.loading), "as high as with the image")
        #expect(image(rows.last!) != nil)
        try await show(rows[0])
        #expect(image(rows[0]) != nil)
    }

    /// The store was open already when the removal began. Other maintenance only keeps from writing.
    @Test(arguments: [false, true]) func opensNoGraphThatIsBeingRemoved(isComplete: Bool) async throws {
        let new = store.directory.appendingPathExtension("new")
        let store = isComplete ? store : try LogStore.create(at: new, options: options)
        try execute("INSERT INTO meta VALUES ('maintenance', 'rebuilding')", in: store)
        _ = try await LogGraphRepository.open(store)
        try execute("UPDATE meta SET value = 'removing' WHERE key = 'maintenance'", in: store)
        await #expect(throws: GraphStoreError.inMaintenance(.removing)) {
            _ = try await LogGraphRepository.open(store)
        }
    }

    /// The screen of a label shows only the links from and to it.
    @MainActor @Test func theQuestionBeforeDeletingALabel() async throws {
        for _ in 1...3 { try await insertEdge(from: NID.random(), to: b, via: "label") }
        let label = try #require(try await store.view(of: node(b)).incoming.first?.label.id)
        let vm = GraphRepositoryNodeVM(nid: NID(representation: label.text)!, graphRepository: repository)
        let warning = try await vm.edgesDeleted().warning
        for part in ["on every device", "the 1 link from and to it", "the label of 3 links between other nodes"] {
            #expect(warning.contains(part), "\(warning)")
        }
        #expect(!DeletedEdges(ofNode: 2, labelled: 0).warning.contains("label"))
    }

    /// It looks like an empty node otherwise.
    @MainActor @Test func theScreenOfADeletedNodeSaysSo() async throws {
        try await insertEdge(from: a, to: b, via: "link")
        let vm = GraphRepositoryNodeVM(nid: a, graphRepository: repository)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        try await eventually("the link") { vm.state.loaded?.links.count == 1 }
        #expect(vm.state.loaded?.isDeleted == false)
        try await vm.forceRemove()
        try await eventually("the deletion") { vm.state.loaded?.isDeleted == true }
        vm.sortOrder = vm.sortOrder.next
        #expect(vm.state.loaded?.isDeleted == true)
        // another device had added something, say
        try await insertEdge(from: a, to: b, via: "link")
        try await eventually("the node") { vm.state.loaded?.isDeleted == false }
    }

    @MainActor @Test func aRefusedDeletionIsReported() async throws {
        let node = try await store.edit { try $0.createNode() }
        let created = try #require(NID(representation: node.text))
        try execute("INSERT INTO meta VALUES ('maintenance', 'rebuilding')")
        let vm = GraphRepositoryNodeVM(nid: created, graphRepository: repository)
        await #expect(throws: GraphStoreError.inMaintenance(.rebuilding)) { try await vm.forceRemove() }
        #expect(try await store.nodes().contains(node))
    }

    /// `String`'s `<` finds these equal.
    @Test func textSortsByCodePoints() {
        let (precomposed, combining): (EdgeLabel, EdgeLabel) = ("\u{e9}", "e\u{301}")
        let links: [(EdgeLabel, TimeInterval)] = [(precomposed, 2), (combining, 1)]
        let sorted = NodeSortOrder.transitionThenTimestamp(timestampOrder: .newerFirst)
            .sorted(links) { ($0.0, .loaded(Date(timeIntervalSince1970: $0.1))) }
        #expect(sorted.map(\.0) == [combining, precomposed])
    }

    @Test func sortOrders() {
        let links: [(EdgeLabel, TimeInterval?)] = [("b", 1), ("a", 3), ("b", nil), ("a", 1), ("b", 2)]
        func sorted(_ order: NodeSortOrder) -> [String] {
            order.sorted(links) { ($0.0, .loaded($0.1.map(Date.init(timeIntervalSince1970:)))) }
                .map { "\($0.0)\($0.1.map { String(Int($0)) } ?? "")" }
        }
        #expect(sorted(.transitionThenTimestamp(timestampOrder: .newerFirst)) == ["a3", "a1", "b2", "b1", "b"])
        #expect(sorted(.transitionThenTimestamp(timestampOrder: .olderFirst)) == ["a1", "a3", "b", "b1", "b2"])
        #expect(sorted(.timestampThenTransition(timestampOrder: .newerFirst)) == ["a3", "b2", "a1", "b1", "b"])
        #expect(sorted(.timestampThenTransition(timestampOrder: .olderFirst)) == ["b", "a1", "b1", "b2", "a3"])
    }

    @Test func labelsWithoutTextComeLast() {
        let plain = EdgeLabel(GraphLabel(id: node(a), kind: .plain([.known("z")])))
        let unknown = EdgeLabel(GraphLabel(id: node(NID(fake: 0)), kind: .plain([])))
        #expect([unknown, plain].sorted() == [plain, unknown])
        #expect(plain != "z")
    }
}
