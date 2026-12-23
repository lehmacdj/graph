import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore

@Suite struct LogStoreTests {
    let scratch: Scratch

    init() throws { scratch = try Scratch() }

    // MARK: Opening

    /// The schema is the one in the specification.
    @Test func schema() throws {
        var root = URL(filePath: #filePath)
        for _ in 0..<5 { root.deleteLastPathComponent() }
        let chapter = try String(
            contentsOf: root.appending(path: "docs/storage-sync-next/local-database.md"),
            encoding: .utf8)
        let specified = try #require(
            chapter.components(separatedBy: "```sql\n").dropFirst().first?
                .components(separatedBy: "```").first)
        func words(_ sql: String) -> [Substring] {
            sql.split(separator: "\n").flatMap { line in
                line.prefix(upTo: line.range(of: "--")?.lowerBound ?? line.endIndex)
                    .split(whereSeparator: \.isWhitespace)
            }
        }
        #expect(words(specified) == words(LogSchema.v1))
    }

    @Test func createsAndOpens() async throws {
        let store = try scratch.store("g")
        let device = try await store.deviceID()
        #expect(try await store.nodes() == [.origin])
        #expect(try await store.versionVector() == [:])
        #expect(throws: GraphStoreError.alreadyExists(store.directory)) {
            try scratch.store("g")
        }
        let again = try LogStore(at: store.directory, options: scratch.options)
        #expect(try await again.deviceID() == device)
        #expect(try await again.graphID() == testGraph)
    }

    /// Neither program takes the other's databases for its own.
    @Test func failedCreation() throws {
        let directory = scratch.root.appending(path: "g")
        var options = scratch.options
        options.machineID = { throw LogStoreError.readOnly }
        #expect(throws: LogStoreError.readOnly) {
            try LogStore.create(at: directory, options: options)
        }
        _ = try LogStore.create(at: directory, options: scratch.options)
    }

    /// Its databases have the same name.
    @Test func prototypeDatabases() async throws {
        let store = try scratch.store("g")
        try await store.run("PRAGMA user_version = 1")
        #expect(throws: LogStoreError.prototypeDatabase) { try LogStore(at: store.directory) }
    }

    @Test func copyMarkerHoldsMachineAndInode() async throws {
        let store = try scratch.store("g")
        let path = store.directory.appending(path: LogStore.databaseFileName).path
        let inode = try #require(
            try FileManager.default.attributesOfItem(atPath: path)[.systemFileNumber] as? UInt64)
        let marker = try await store.column("SELECT value FROM meta WHERE key = 'copy_marker'")
        let bytes = withUnsafeBytes(of: inode.bigEndian) { Data($0) }
        #expect(marker == [.blob(Data(repeating: 7, count: 16) + bytes)])
    }

    @Test func refusesNewerSchemaAndMaintenance() async throws {
        let store = try scratch.store("g")
        let other = try LogStore(at: store.directory, options: scratch.options)
        // Another program changes the database while this one has it open.
        try await other.run("UPDATE meta SET value = 'rebuilding' WHERE key = 'maintenance'")
        await #expect(throws: GraphStoreError.inMaintenance(.rebuilding)) {
            try await store.write { try $0.addNode(node(1)) }
        }
        try await other.run("PRAGMA user_version = 3")
        await #expect(throws: GraphStoreError.newerSchema(found: 3, supported: 2)) {
            try await store.write { try $0.addNode(node(1)) }
        }
        #expect(throws: GraphStoreError.newerSchema(found: 3, supported: 2)) {
            try LogStore(at: store.directory)
        }
    }

    @Test func readOnly() async throws {
        let store = try scratch.store("g")
        let reader = try LogStore(at: store.directory, readOnly: true)
        await #expect(throws: LogStoreError.readOnly) {
            try await reader.write { try $0.addNode(node(1)) }
        }
    }

    // MARK: Writing

    @Test func oneChangeIsOneOperation() async throws {
        let store = try scratch.store("g")
        let device = try await store.deviceID()
        try await store.write { change in
            try change.insertEdge(edge(1, 2, 3))
            try change.setData(.inline(Data("hi".utf8)), of: node(1))
        }
        let id = OperationID(device: device, seq: 1)
        let bytes = try #require(try await store.operation(id))
        #expect(LogOperation.decode(bytes).valid == LogOperation(
            id: id, timestamp: HLC(wall: 1_760_000_000_000, counter: 0),
            actions: [
                .addNode(node(1), created: nil), .addNode(node(3), created: nil),
                .addEdge(edge(1, 2, 3)),
                .setData(node(1), .inline(Data("hi".utf8)), replaces: []),
            ]))
        #expect(try await store.versionVector() == [device: 1])
        // The label exists as long as the edge does.
        #expect(try await store.nodes() == [.origin, node(1), node(2), node(3)])
        try await store.write { _ = try $0.removeEdge(edge(1, 2, 3)) }
        #expect(try await store.nodes() == [.origin, node(1), node(3)])
        #expect(try await store.clock() == HLC(wall: 1_760_000_000_000, counter: 1))
    }

    /// Own changes are on stable storage when `write` returns.
    @Test func ownChangesAreFlushed() async throws {
        let store = try scratch.store("g")
        func settings() async throws -> [SQLValue] {
            try await store.column("PRAGMA synchronous") + store.column("PRAGMA fullfsync")
        }
        try await store.write { try $0.addNode(node(1)) }
        #expect(try await settings() == [.integer(2), .integer(1)])
        try await store.setHead(1, of: .random())
        #expect(try await settings() == [.integer(1), .integer(0)])
        try await store.write { try $0.addNode(node(2)) }
        #expect(try await settings() == [.integer(2), .integer(1)])
    }

    @Test func nothingChangedOrFailedWritesNothing() async throws {
        let store = try scratch.store("g")
        try await store.write { try $0.insertEdge(edge(1, 2, 3)) }
        let state = try await store.state()
        try await store.write { change throws in
            #expect(try !change.ensureEdge(edge(1, 2, 3)))
            #expect(try !change.ensureNode(node(2)))
            #expect(try !change.removeEdge(edge(3, 2, 1)))
            #expect(try !change.setData(.deleted, of: node(1)))
            #expect(try !change.deleteNode(node(9)))
        }
        struct Failure: Error {}
        await #expect(throws: Failure.self) {
            try await store.write { change in
                try change.deleteNode(node(1))
                throw Failure()
            }
        }
        #expect(try await store.state() == state)
        #expect(try await store.count("op") == 1)
    }

    /// Only an add that the user asks for is written again.
    @Test func explicitAddsSurviveRemovals() async throws {
        let (a, b) = (try scratch.store("a"), try scratch.store("b"))
        try await a.write { try $0.insertEdge(edge(1, 2, 3)) }
        try await b.receiveAll(from: a)
        try await a.write { try $0.insertEdge(edge(1, 2, 3)) }
        try await b.write { _ = try $0.removeEdge(edge(1, 2, 3)) }
        #expect(try await b.edges().isEmpty)
        try await b.receiveAll(from: a)
        #expect(try await b.edges() == [edge(1, 2, 3)])
    }

    @Test func deletingANode() async throws {
        let store = try scratch.store("g")
        try await store.write { change in
            for e in [edge(1, 2, 3), edge(3, 1, 4), edge(4, 2, 1), edge(3, 2, 4)] {
                try change.insertEdge(e)
            }
        }
        try await store.write { _ = try $0.deleteNode(node(1)) }
        #expect(try await store.edges() == [edge(3, 2, 4)])
        #expect(try await !store.nodeExists(node(1)))
        #expect(try await store.dataVersions(of: node(1)).isEmpty)
        // Data is deleted with a version of its own, which is enough for the
        // next deletion too.
        try await store.write { try $0.setData(.inline(Data("1".utf8)), of: node(1)) }
        try await store.write { _ = try $0.deleteNode(node(1)) }
        let deletion = try await store.dataVersions(of: node(1))
        #expect(deletion.map(\.content) == [.deleted])
        #expect(try await store.data(of: node(1)) == .none)
        try await store.write { try $0.addNode(node(1)) }
        try await store.write { _ = try $0.deleteNode(node(1)) }
        #expect(try await store.dataVersions(of: node(1)).map(\.tag) == deletion.map(\.tag))
    }

    // MARK: Data

    @Test func concurrentDataIsAConflict() async throws {
        let (a, b) = (try scratch.store("a"), try scratch.store("b"))
        try await a.write { try $0.setData(.inline(Data("old".utf8)), of: node(1)) }
        try await b.receiveAll(from: a)
        try await a.write { try $0.setData(.inline(Data("a".utf8)), of: node(1)) }
        try await b.write { _ = try $0.deleteNode(node(1)) }
        try await a.receiveAll(from: b)
        guard case .conflict(let versions) = try await a.data(of: node(1)) else {
            Issue.record("no conflict")
            return
        }
        #expect(Set(versions.map(\.content)) == [.inline(Data("a".utf8)), .deleted])
        #expect(try await a.nodeExists(node(1)))
        // Choosing a version that is there writes one that replaces both.
        try await a.write { change throws in
            #expect(try change.setData(.inline(Data("a".utf8)), of: node(1)))
        }
        #expect(try await a.dataVersions(of: node(1)).count == 1)
        try await b.receiveAll(from: a)
        #expect(try await b.state() == a.state())
    }

    /// The same content written twice is no conflict, whichever version
    /// carries it.
    @Test func equalContentsAreOneValue() async throws {
        let (a, b) = (try scratch.store("a"), try scratch.store("b"))
        let content = Data("same".utf8)
        try await a.write { try $0.setData(.inline(content), of: node(1)) }
        try await b.write {
            try $0.setData(
                .content(hash: ContentHash(of: content), size: 4, inline: nil), of: node(1))
        }
        try await a.receiveAll(from: b)
        #expect(try await a.dataVersions(of: node(1)).count == 2)
        #expect(try await a.data(of: node(1))
            == .content(hash: ContentHash(of: content), size: 4, inline: content))
    }

    /// An edit replaces the versions that the user saw, not one that arrived
    /// while they edited.
    @Test func editsReplaceWhatWasSeen() async throws {
        let store = try scratch.store("g")
        try await store.write { try $0.setData(.inline(Data("1".utf8)), of: node(1)) }
        let seen = SeenVersions(
            tags: try await store.dataVersions(of: node(1)).map(\.tag), generation: 0)
        try await store.write { try $0.setData(.inline(Data("2".utf8)), of: node(1)) }
        try await store.write {
            try $0.setData(.inline(Data("3".utf8)), of: node(1), replacing: seen)
        }
        #expect(try await store.dataVersions(of: node(1)).count == 2)

        // After a rebuild, a tag may name another write.
        try await store.rebuildFromLog()
        await #expect(throws: LogStoreError.versionsRenamed) {
            try await store.write {
                try $0.setData(.inline(Data("4".utf8)), of: node(1), replacing: seen)
            }
        }
        #expect(try await store.dataVersions(of: node(1)).count == 2)
    }

    @Test func blobs() async throws {
        let store = try scratch.store("g")
        let small = Data(repeating: 1, count: 1_024), large = Data(repeating: 2, count: 3_000_000)
        #expect(try store.content(small) == .inline(small))
        let hash = ContentHash(of: large)
        #expect(try store.content(large) == .content(hash: hash, size: 3_000_000, inline: nil))
        #expect(try store.blobs.read(hash) == large)

        // A damaged file counts as absent, and is replaced.
        try Data("x".utf8).write(to: store.blobs.url(for: hash))
        #expect(try !store.blobs.isIntact(hash))
        #expect(throws: LogStoreError.blobDamaged(hash)) { try store.blobs.read(hash) }
        let file = scratch.root.appending(path: "file")
        try large.write(to: file)
        _ = try store.blobs.store(contentsOf: file)
        #expect(try store.blobs.isIntact(hash))
        #expect(throws: LogStoreError.blobMissing(ContentHash(of: small))) {
            try store.blobs.read(ContentHash(of: small))
        }
        let left = try FileManager.default.contentsOfDirectory(atPath: store.blobs.root.path)
        #expect(left == [String(hash.hex.prefix(2))])
    }

    // MARK: Times

    @Test func times() async throws {
        let (a, b) = (try scratch.store("a"), try scratch.store("b"))
        let start = HLC(wall: 1_760_000_000_000, counter: 0)
        try await a.write(isImport: true) { change in
            try change.addNode(node(1), created: HLC(wall: -1_000, counter: 0))
            try change.addNode(node(2))
            // Later than the import, so it counts as the import's time.
            try change.addNode(node(3), created: HLC(wall: .max, counter: 0))
        }
        #expect(try await a.times(of: node(1))
            == NodeTimes(created: HLC(wall: -1_000, counter: 0), modified: HLC(wall: -1_000, counter: 0)))
        #expect(try await a.times(of: node(2)) == NodeTimes())
        #expect(try await a.times(of: node(3)) == NodeTimes(created: start, modified: start))
        scratch.advance(5)
        // The label isn't touched, and the times outlive the node.
        try await a.write { try $0.insertEdge(edge(1, 2, 4)) }
        try await a.write { _ = try $0.deleteNode(node(4)) }
        let changed = HLC(wall: start.wall + 5, counter: 1)
        #expect(try await a.times(of: node(1)).modified == changed)
        #expect(try await a.times(of: node(2)) == NodeTimes())
        #expect(try await a.times(of: node(4))
            == NodeTimes(created: HLC(wall: start.wall + 5, counter: 0), modified: changed))
        try await b.receiveAll(from: a)
        #expect(try await b.state() == a.state())
    }

    // MARK: Receiving

    @Test func gapsAndHeads() async throws {
        let store = try scratch.store("g", mode: .synced)
        let operations = try (1...4).map { try operation($0, [.addNode(node(Int($0)), created: nil)]) }
        try await store.receive([operations[2]], from: otherDevice, at: 3, head: 3)
        #expect(try await store.column("SELECT reason FROM deferred") == [.text("gap")])
        try await store.receive([operations[3]], from: otherDevice, at: 4, head: 3)
        try await store.receive(Array(operations[0...1]), from: otherDevice, at: 1, head: 3)
        try await store.applyWaitingChanges()
        // The last one isn't announced yet.
        #expect(try await store.versionVector() == [otherDevice: 3])
        try await store.setHead(4, of: otherDevice)
        try await store.applyWaitingChanges()
        #expect(try await store.versionVector() == [otherDevice: 4])
        let state = try await store.state()
        try await store.receive(operations, from: otherDevice, at: 1)
        #expect(try await store.state() == state)
        #expect(try await store.count("deferred") == 0)
    }

    /// So that a long backlog holds up other writers only for a moment at a time.
    @Test func aBacklogIsAppliedInSeveralTransactions() async throws {
        let store = try scratch.store("g", mode: .synced)
        let content = Data(count: 100_000)
        let operations = try (1...30).map {
            try operation($0, [.setData(node(Int($0)), .inline(content), replaces: [])])
        }
        try await store.receive(operations, from: otherDevice, at: 1, head: 0)
        #expect(try await store.count("deferred") == 30)
        try await store.setHead(30, of: otherDevice)
        // What was applied in the transactions before one that fails stays.
        try await store.run(
            """
            CREATE TRIGGER fail BEFORE INSERT ON version_vector WHEN NEW.seq = 25
            BEGIN SELECT RAISE(ABORT, 'interrupted'); END
            """)
        await #expect(throws: (any Error).self) { try await store.applyWaitingChanges() }
        let applied = try #require(try await store.versionVector()[otherDevice])
        #expect((10..<25).contains(applied))
        try await store.run("DROP TRIGGER fail")
        try await store.applyWaitingChanges()
        #expect(try await store.versionVector() == [otherDevice: 30])
        #expect(try await store.count("deferred") == 0)
    }

    @Test func clockDrift() async throws {
        let store = try scratch.store("g")
        let now: Int64 = 1_760_000_000_000
        let ahead = try operation(1, wall: now + 60_001, [.addNode(node(1), created: nil)])
        let next = try operation(2, wall: now + 60_001, counter: 1, [.addNode(node(2), created: nil)])
        try await store.receive([ahead, next], from: otherDevice, at: 1)
        #expect(try await store.column("SELECT reason FROM deferred ORDER BY seq")
            == [.text("clock drift"), .text("gap")])
        #expect(try await store.applyWaitingChanges() == now + 1)
        #expect(try await store.clock() == .zero)
        scratch.advance(1)
        #expect(try await store.applyWaitingChanges() == nil)
        #expect(try await store.versionVector() == [otherDevice: 2])
        #expect(try await store.clock() == HLC(wall: now + 60_001, counter: 2))
    }

    @Test func changesThatWaitForAnUpgrade() async throws {
        let store = try scratch.store("g")
        try await store.receive(
            [
                rawOperation(1, [0: .unsigned(2)]), rawOperation(2, [9: .null]),
                try operation(3, [.addNode(node(3), created: nil)]),
            ], from: otherDevice, at: 1)
        try await store.applyWaitingChanges()
        #expect(try await store.versionVector() == [:])
        #expect(try await store.column("SELECT reason FROM deferred ORDER BY seq") == [
            .text("unknown format version 2"), .text("unknown kind or key"), .text("gap"),
        ])
        #expect(try await store.column("SELECT hlc_wall FROM deferred ORDER BY seq")
            == [.null, .null, .integer(1_760_000_000_000)])
        #expect(try await store.notices().count == 1)
    }

    @Test func invalidChangesApplyAsNothing() async throws {
        let store = try scratch.store("g")
        // Its time is far ahead, and isn't trusted.
        let invalid = rawOperation(1, [3: .unsigned(1 << 62), 4: .unsigned(1 << 40)])
        try await store.receive([invalid], from: otherDevice, at: 1)
        #expect(try await store.versionVector() == [otherDevice: 1])
        #expect(try await store.clock() == .zero)
        #expect(try await store.operation(OperationID(device: otherDevice, seq: 1)) == invalid)
        #expect(try await store.column("SELECT hlc_wall FROM op") == [.null])
        #expect(try await store.column("SELECT value FROM sync_state WHERE key = 'invalid_ops'")
            == [.integer(1)])
        #expect(try await store.notices().count == 1)
    }

    @Test func invalidSegmentsAndOwnOperations() async throws {
        let store = try scratch.store("g")
        let good = try operation(1, [.addNode(node(1), created: nil)])
        guard case .invalid = try await store.receive([good, good], from: otherDevice, at: 1) else {
            Issue.record("not refused")
            return
        }
        #expect(try await store.count("deferred") == 0)
        #expect(try await store.versionVector() == [:])
        try await store.write { try $0.addNode(node(1)) }
        let own = try await store.ownOperations()
        await #expect(throws: LogStoreError.ownOperationReceived(seq: 1)) {
            try await store.receive(own, from: try await store.deviceID(), at: 1)
        }
    }

    @Test func withoutTheFullLog() async throws {
        let store = try scratch.store("g", mode: .synced, fullLog: false)
        try await store.receive(
            [try operation(1, [.addNode(node(1), created: nil)])], from: otherDevice, at: 1)
        #expect(try await store.count("op") == 0)
        try await store.write { try $0.addNode(node(2)) }
        #expect(try await store.count("op") == 1)
    }

    // MARK: Large changes

    /// A change over the item cap is written in rows, and the same bytes come
    /// out of them on both sides.
    @Test func largeChanges() async throws {
        let (a, b) = (try scratch.store("a"), try scratch.store("b", mode: .synced))
        let half = Data((0..<3_000_000).map { UInt8(truncatingIfNeeded: $0) })
        try await a.write(isImport: true) { change in
            for n in 1...3 {
                try change.addNode(node(n), created: HLC(wall: 1, counter: 0))
                try change.setData(.inline(half), of: node(n))
            }
        }
        let id = OperationID(device: try await a.deviceID(), seq: 1)
        #expect(try await a.column("SELECT bytes FROM op") == [.null])
        #expect(try await a.column("SELECT n FROM op_chunk") == (0...4).map(SQLValue.integer))
        #expect(try await a.count("op_chunk WHERE length(bytes) > \(ItemReader.itemCap)") == 0)
        let bytes = try #require(try await a.operation(id))
        #expect(LogOperation.decode(bytes).valid?.actions.count == 6)

        // It waits in rows too, until it is announced.
        try await b.receive([bytes], from: id.device, at: 1, head: 0)
        #expect(try await b.count("deferred_chunk") == 3)
        try await b.setHead(1, of: id.device)
        try await b.applyWaitingChanges()
        #expect(try await b.state() == a.state())
        #expect(try await b.operation(id) == bytes)
        #expect(try await b.count("deferred_chunk") == 0)
        try await a.expectRebuilds()
    }

    @Test func tooLargeActions() async throws {
        let store = try scratch.store("g")
        await #expect(throws: OperationLimitError.self) {
            try await store.write {
                try $0.setData(.inline(Data(count: ItemReader.itemCap)), of: node(1))
            }
        }
        #expect(try await store.nodes() == [.origin])
    }

    /// A writer that finds the database locked waits if the holder announced
    /// a long write, and fails otherwise.
    @Test func waitingForALongWrite() async throws {
        let store = try scratch.store("g")
        let holder = try SQLiteConnection(
            path: store.directory.appending(path: LogStore.databaseFileName).path, create: false)
        try holder.execute("BEGIN IMMEDIATE")
        await #expect {
            try await store.write { try $0.addNode(node(1)) }
        } throws: { "\($0)".contains("database is locked") }

        let (waits, continuation) = AsyncStream.makeStream(of: LogStore.Notice.self)
        var options = scratch.options
        options.onNotice = { continuation.yield($0) }
        let writer = try LogStore(at: store.directory, options: options)
        var lock: LongWriteLock? = try LongWriteLock(directory: store.directory)
        async let written: Void = writer.write { try $0.addNode(node(1)) }
        var notices = waits.makeAsyncIterator()
        #expect(await notices.next() == .waitsForLargeChange)
        // The user can interrupt the wait.
        let interrupted = Task { try await writer.write { try $0.addNode(node(2)) } }
        #expect(await notices.next() == .waitsForLargeChange)
        interrupted.cancel()
        await #expect(throws: CancellationError.self) { try await interrupted.value }
        #expect(await notices.next() == .waitEnded)
        try holder.execute("ROLLBACK")
        #expect(lock != nil)
        lock = nil
        try await written
        #expect(await notices.next() == .waitEnded)
        #expect(try await store.nodeExists(node(1)))
        #expect(try await !store.nodeExists(node(2)))
    }

    @Test func warnsOnceOfALargeChange() async throws {
        let notices = Mutex<[LogStore.Notice]>([])
        var options = scratch.options
        options.warningSize = 1_000
        options.onNotice = { notice in notices.withLock { $0.append(notice) } }
        let store = try LogStore.create(
            at: scratch.root.appending(path: "g"), options: options)
        try await store.write { try $0.addNode(node(1)) }
        #expect(notices.withLock { $0 } == [])
        try await store.write { change in for n in 2...200 { try change.addNode(node(n)) } }
        #expect(notices.withLock { $0 } == [.changeIsLarge])
        #expect(try await store.nodeExists(node(200)))
    }

    // MARK: Copies

    @Test func copiesTakeANewDeviceID() async throws {
        let store = try scratch.store("g")
        try await store.write { try $0.addNode(node(1)) }
        try await store.run("PRAGMA wal_checkpoint(TRUNCATE)")
        let old = try await store.deviceID()
        let directory = scratch.root.appending(path: "copy")
        try FileManager.default.copyItem(at: store.directory, to: directory)
        let copy = try LogStore(at: directory, options: scratch.options)
        #expect(try await copy.deviceID() == old)
        try await copy.write { try $0.addNode(node(2)) }
        let new = try await copy.deviceID()
        #expect(new != old)
        #expect(try await copy.graphID() == testGraph)
        #expect(try await copy.versionVector() == [old: 1, new: 1])

        // The two are branches of one history.
        try await store.write { try $0.addNode(node(3)) }
        try await store.receiveAll(from: copy)
        try await copy.receiveAll(from: store)
        #expect(try await copy.state() == store.state())
    }

    @Test func syncedCopies() async throws {
        let store = try scratch.store("g", mode: .synced)
        for n in 1...2 { try await store.write { try $0.addNode(node(n)) } }
        try await store.run("INSERT INTO sync_state VALUES ('uploaded_seq', 1), ('uploaded_key', 'x')")
        try await store.run("UPDATE meta SET value = zeroblob(24) WHERE key = 'copy_marker'")
        let old = try await store.deviceID()
        let opened = try LogStore(at: store.directory, options: scratch.options)
        try await opened.write { try $0.addNode(node(3)) }
        let second = try await opened.deviceID()
        #expect(second != old)
        #expect(try await opened.versionVector() == [old: 2, second: 1])
        #expect(try await opened.syncState() == [
            "uploaded_seq": .integer(0),
            "waiting_ids": .text("{\"\(old.hex)\":2}"),
            "former_ids": .text("{\"\(old.hex)\":1}"),
        ])
        // What waits keeps its name.
        #expect(try await opened.operation(OperationID(device: old, seq: 2)) != nil)

        // A copy of the copy keeps the ids that are recorded. This one had
        // announced nothing.
        try await store.run("UPDATE meta SET value = zeroblob(24) WHERE key = 'copy_marker'")
        let again = try LogStore(at: store.directory, options: scratch.options)
        try await again.write { try $0.addNode(node(4)) }
        let ids = [(old, 2), (second, 1)].map { "\"\($0.0.hex)\":\($0.1)" }.sorted()
        #expect(try await again.syncState() == [
            "uploaded_seq": .integer(0),
            "waiting_ids": .text("{\(ids.joined(separator: ","))}"),
            "former_ids": .text("{\"\(old.hex)\":1}"),
        ])
    }

    /// The transaction that finds damage changes nothing.
    @Test func newIdentityRefusesDamagedState() async throws {
        let store = try scratch.store("g", mode: .synced)
        try await store.write { try $0.addNode(node(1)) }
        try await store.run(
            """
            INSERT INTO sync_state VALUES ('waiting_ids', '{"x":1}');
            UPDATE meta SET value = zeroblob(24) WHERE key = 'copy_marker'
            """)
        let old = try await store.deviceID()
        let opened = try LogStore(at: store.directory, options: scratch.options)
        await #expect(throws: LogStoreError.damagedSyncState(key: "waiting_ids")) {
            try await opened.write { try $0.addNode(node(2)) }
        }
        #expect(try await opened.deviceID() == old)
    }

    // MARK: Rebuilding

    @Test func rebuildingRefusesAnIncompleteLog() async throws {
        let store = try scratch.store("g")
        for n in 1...3 { try await store.write { try $0.addNode(node(n)) } }
        let device = try await store.deviceID()
        let before = try await store.state()
        func refuses(_ error: LogStoreError, _ damage: String) async throws {
            try await store.run("CREATE TEMP TABLE saved AS SELECT * FROM op; \(damage)")
            await #expect(throws: error) { try await store.rebuildFromLog() }
            #expect(try await store.state() == before)
            #expect(try await store.maintenance() == nil)
            try await store.run(
                "DELETE FROM op; INSERT INTO op SELECT * FROM saved; DROP TABLE saved")
        }
        try await refuses(
            .incompleteLog(device: device, seq: 2), "DELETE FROM op WHERE seq = 2")
        try await refuses(
            .damagedOperation(device: device, seq: 2),
            "UPDATE op SET bytes = substr(bytes, 2) WHERE seq = 2")
        try await refuses(
            .damagedOperation(device: device, seq: 3),
            "UPDATE op SET bytes = (SELECT bytes FROM op WHERE seq = 2) WHERE seq = 3")
        // format version 9
        try await refuses(
            .rebuildNeedsUpgrade(device: device, seq: 2),
            "UPDATE op SET bytes = CAST(substr(bytes, 1, 2) || x'09' || substr(bytes, 4) AS BLOB) "
                + "WHERE seq = 2")
        try await store.expectRebuilds()

        try await store.run("UPDATE meta SET value = 'synced' WHERE key = 'mode'")
        await #expect(throws: LogStoreError.rebuildNeedsLocalGraph) {
            try await store.rebuildFromLog()
        }
    }

    /// An interrupted rebuild goes on, and nothing else is written before.
    @Test func interruptedRebuild() async throws {
        let store = try scratch.store("g")
        for n in 1...3 { try await store.write { try $0.insertEdge(edge(n, 1, 2)) } }
        let before = try await store.state()
        // As it is after the first change of three.
        try await store.run(
            """
            DELETE FROM edge WHERE seq > 1; DELETE FROM node WHERE seq > 1;
            DELETE FROM node_time WHERE n = '\(node(3))'; UPDATE version_vector SET seq = 1;
            UPDATE meta SET value = 'rebuilding' WHERE key = 'maintenance';
            INSERT INTO sync_state VALUES ('rebuild_source', 'log'), ('rebuild_ready', 1)
            """)
        await #expect(throws: GraphStoreError.inMaintenance(.rebuilding)) {
            try await store.write { try $0.addNode(node(9)) }
        }
        try await store.rebuildFromLog()
        #expect(try await store.state() == before)
        try await store.write { try $0.addNode(node(9)) }

        // Not the rebuild of an engine.
        try await store.run(
            """
            UPDATE meta SET value = 'rebuilding' WHERE key = 'maintenance';
            INSERT INTO sync_state VALUES ('rebuild_source', 'remote'), ('rebuild_ready', 1)
            """)
        await #expect(throws: GraphStoreError.inMaintenance(.rebuilding)) {
            try await store.rebuildFromLog()
        }
    }

    /// Changes of other devices that applied, invalid ones included, and one
    /// that waits.
    @Test func rebuildingReceivedChanges() async throws {
        let store = try scratch.store("g")
        try await store.receive(
            [
                try operation(1, [.addNode(node(1), created: nil)]),
                rawOperation(2, [4: .unsigned(1 << 40)]),
                try operation(3, [.addNode(node(3), created: nil)]),
                rawOperation(4, [99: .unsigned(1)]),
            ], from: otherDevice, at: 1)
        #expect(try await store.versionVector() == [otherDevice: 3])
        let invalid = try await store.column("SELECT value FROM sync_state WHERE key = 'invalid_ops'")
        #expect(invalid == [.integer(1)])
        // A rebuild counts anew.
        try await store.run("UPDATE sync_state SET value = 5 WHERE key = 'invalid_ops'")
        try await store.expectRebuilds()
        #expect(
            try await store.column("SELECT value FROM sync_state WHERE key = 'invalid_ops'")
                == invalid)
        #expect(try await store.count("deferred") == 1)
    }

    /// A change that this device's clock is already past doesn't wait.
    @Test func clockDriftBelowTheOwnClock() async throws {
        let store = try scratch.store("g")
        try await store.run(
            "UPDATE meta SET value = 1760001000000 WHERE key = 'hlc_wall'")
        try await store.receive(
            [try operation(1, wall: 1_760_000_900_000, [.addNode(node(1), created: nil)])],
            from: otherDevice, at: 1)
        #expect(try await store.nodeExists(node(1)))
    }
}
