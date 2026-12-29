import Foundation
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore

/// A rebuild corrects what an older program wrongly took for invalid
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Rebuilding).
@Suite struct JudgingAnewTests {
    let scratch: Scratch
    /// It adds the nodes 1 and 2 and an edge.
    let change: Data
    /// It removes node 1.
    let removal: Data

    init() throws {
        scratch = try Scratch()
        change = try operation([
            .addNode(node(1), created: nil), .addNode(node(2), created: nil),
            .addEdge(edge(4, 5, 6)),
        ])
        removal = try operation(
            counter: 1, previous: id(change),
            [.removeNode(node(1), removed: [.other(id(change), 0)])])
    }

    /// The tables of a device whose program never judged wrongly.
    func expected(_ changes: [Data]) async throws -> [String] {
        let store = try scratch.store("expected-\(UUID().uuidString)")
        for (n, change) in changes.enumerated() {
            try await store.receive([change], at: UInt64(n + 1))
        }
        return try await store.state()
    }

    /// The removal left no tombstone, so it has to be applied after the change is judged,
    /// whichever of the two has the smaller number.
    @Test(arguments: [false, true]) func removedStaysRemoved(removalFirst: Bool) async throws {
        let store = try scratch.store("g")
        if removalFirst { try await store.receive([removal], at: 2) }
        try await store.receiveAsInvalid(change)
        if !removalFirst { try await store.receive([removal], at: 2) }
        #expect(try await store.states() == (removalFirst ? [3, 4] : [4, 3]))
        #expect(try await store.count("tombstone") == 0)
        #expect(try await !store.nodeExists(node(2)))

        try await store.rebuildFromLog()
        #expect(try await store.states() == [3, 3])
        #expect(try await !store.nodeExists(node(1)))
        #expect(try await store.nodeExists(node(2)))
        #expect(try await store.nodeExists(node(4)))
        #expect(try await store.state() == expected([change, removal]))
        #expect(try await store.maintenance() == nil)
    }

    /// Whoever goes on doesn't judge, so all of it is saved with the emptied tables.
    @Test func interruptedAfterJudging() async throws {
        let store = try scratch.store("g")
        try await store.receive([removal], at: 2)
        try await store.receiveAsInvalid(change)
        struct Stopped: Error {}
        var options = scratch.options
        options.didCommit = { throw Stopped() }
        let stopped = try LogStore(at: store.directory, options: options)
        await #expect(throws: Stopped.self) { try await stopped.rebuildFromLog() }
        #expect(try await store.states() == [1, 1])
        #expect(try await store.count("change WHERE hlc_wall IS NULL") == 0)
        #expect(try await store.maintenance() == .rebuilding)
        #expect(try await store.count("node") == 0)

        let next = try LogStore(at: store.directory, options: scratch.options)
        try await next.rebuildFromLog()
        #expect(try await next.state() == expected([change, removal]))
        #expect(try await next.maintenance() == nil)
    }

    /// A program that knows better goes on with the rebuild of one that didn't. The removal is
    /// applied already, so what it removed would come back if the change were judged now.
    @Test func goingOnJudgesNothing() async throws {
        let store = try scratch.store("g")
        let last = try operation(counter: 2, [.addNode(node(3), created: nil)])
        try await store.receiveAsInvalid(change)
        try await store.receive([removal, last], at: 2)
        try await store.run(
            """
            DELETE FROM node WHERE change = 3; DELETE FROM node_time WHERE n = '\(node(3))';
            UPDATE change SET state = 1 WHERE n = 3;
            INSERT INTO meta VALUES ('maintenance', 'rebuilding')
            """)
        try await store.rebuildFromLog()
        #expect(try await store.states() == [4, 3, 3])
        #expect(try await store.maintenance() == nil)
        #expect(try await !store.nodeExists(node(1)))
        #expect(try await store.nodeExists(node(3)))

        try await store.rebuildFromLog()
        #expect(try await store.state() == expected([change, removal, last]))
    }

    /// What makes the bytes of change 2, which has several parts, useless.
    static let damages = [
        "DELETE FROM change_part WHERE change = 2",
        "DELETE FROM change_part WHERE change = 2 AND part = 1",
        "UPDATE change SET length = length + 1 WHERE n = 2",
        "UPDATE change SET length = 9223372036854775807 WHERE n = 2",
        // They give no id, or another one.
        "UPDATE change_part SET bytes = zeroblob(length(bytes)) WHERE change = 2",
        """
        DELETE FROM change_part WHERE change = 2;
        UPDATE change SET (length, bytes) = (SELECT length, bytes FROM change WHERE n = 1)
        WHERE n = 2
        """,
    ]

    /// A store with three changes that it wrongly takes for invalid, of which the second is
    /// large. It runs `sql` at once, or right after the check before the tables are emptied.
    func store(with sql: String, meanwhile: Bool) async throws -> (LogStore, [Data]) {
        let directory = scratch.root.appending(path: "g"), waiting = Mutex<String?>(nil)
        var options = scratch.options
        options.itemCap = 200
        // The check asks for this at its end.
        options.availableSpace = { _ in
            do {
                if let sql = waiting.withLock({ $0.take() }) {
                    try LogStore.openDatabase(in: directory, create: false).execute(sql)
                }
            } catch { Issue.record(error) }
            return .max
        }
        let store = try LogStore.create(at: directory, graph: testGraph, options: options)
        let changes = [
            try operation([.addNode(node(1), created: nil)]),
            try operation((100..<120).map { .addNode(node($0), created: nil) }),
            try operation([.addNode(node(3), created: nil)]),
        ]
        for (n, change) in changes.enumerated() {
            try await store.receiveAsInvalid(change, at: UInt64(n + 1))
        }
        if meanwhile { waiting.withLock { $0 = sql } } else { try await store.run(sql) }
        return (store, changes)
    }

    /// Nothing says whether it was invalid when it came, since its state may be damaged too. So
    /// the rebuild refuses.
    @Test(arguments: damages, [false, true])
    func damagedOneStaysInvalid(damage: String, meanwhile: Bool) async throws {
        let (store, changes) = try await store(with: damage, meanwhile: meanwhile)
        let nodes = try await store.count("node")
        await store.expectRefusal(.damagedChange(id(changes[1]).hex))
        #expect(try await store.states() == [4, 4, 4])
        #expect(try await store.count("node") == nodes)
        #expect(try await store.maintenance() == nil)
        #expect(try await store.notices().count == 3)
    }

    /// Whatever came as invalid is no damage: a change that is stored as it came, or one that
    /// nothing can name, of which only a notice is kept.
    @Test func invalidAsItCame() async throws {
        let store = try scratch.store("g")
        try await store.receive([
            change, rawOperation([4: .unsigned(1 << 40)]), rawOperation([7: .bytes(Data(count: 3))]),
            Data([0xff]), removal,
        ])
        #expect(try await store.states() == [3, 4, 3])
        let (state, notices) = (try await store.state(), try await store.notices())
        #expect(notices.count == 2)
        #expect(notices.contains { $0.contains("2 changes in") && $0.contains("nothing can name") })
        try await store.rebuildFromLog()
        #expect(try await store.state() == state)
        #expect(try await store.notices() == notices)
    }

    /// Any other error can concern every change, so nothing is emptied.
    @Test(arguments: [false, true]) func otherErrorsStopIt(meanwhile: Bool) async throws {
        let (store, _) = try await store(with: "DROP TABLE change_part", meanwhile: meanwhile)
        try await store.receive([try operation([.addNode(node(4), created: nil)])], at: 4)
        await store.expectRefusal(
            .damagedDatabase("the table \"change_part\" is missing", code: "schema-damaged"))
        #expect(try await store.maintenance() == nil)
        #expect(try await store.states() == [4, 4, 4, 3])
        #expect(try await store.count("node") == 1)
    }

    /// SQLite can't read the bytes of the change, in its row or in its parts.
    @Test(arguments: [100_000, 20_000]) func corruptPage(itemCap: Int) async throws {
        let large = try operation((0..<2_000).map { .addNode(node($0), created: nil) })
        // Closed before its file is read and written here, which only SQLite may do until then
        let (directory, pageSize) = try await {
            let first = try scratch.store("g", itemCap: itemCap)
            try await first.receiveAsInvalid(large)
            try await first.receiveAsInvalid(change, at: 2)
            #expect(try await first.count("change_part") == (itemCap < large.count ? 2 : 0))
            _ = try await first.rows("PRAGMA wal_checkpoint(TRUNCATE)")
            return (first.directory, Int(try await first.column("PRAGMA page_size")[0].int64!))
        }()

        // A page of the middle begins with the number of the next one.
        let path = directory.appending(path: "graph.sqlite3")
        let place = try #require(
            try Data(contentsOf: path).firstRange(of: large[10_000..<10_050])).lowerBound
        let file = try FileHandle(forUpdating: path)
        try file.seek(toOffset: UInt64(place / pageSize * pageSize))
        try file.write(contentsOf: Data(repeating: 0xff, count: 4))
        try file.close()

        var options = scratch.options
        options.itemCap = itemCap
        let store = try LogStore(at: directory, options: options)
        await #expect {
            _ = try await store.rows(
                "SELECT hex(bytes) FROM change UNION ALL SELECT hex(bytes) FROM change_part")
        } throws: {
            guard case GraphStoreError.sqlite(let code, _, _) = $0 else { return false }
            return code & 0xff == 11 /* SQLITE_CORRUPT */
        }
        await store.expectRefusal(.damagedChange(id(large).hex))
        #expect(try await store.states() == [4, 4])
        #expect(try await store.maintenance() == nil)
    }

    /// The notice of a change goes once it isn't invalid any more, and one that waits gets the
    /// notice that it would have got when it came.
    @Test func notices() async throws {
        let store = try scratch.store("g")
        let newer = rawOperation([10: .null]), invalid = rawOperation([4: .unsigned(1 << 40)])
        try await store.receiveAsInvalid(change)
        try await store.receiveAsInvalid(newer, at: 2)
        try await store.receive([invalid], at: 3)
        let before = try await store.notices()
        #expect(before.count == 3)
        #expect(before.allSatisfy { $0.hasPrefix("invalid change: ") })

        try await store.rebuildFromLog()
        #expect(try await store.states() == [3, 2, 4])
        #expect(try await store.state() == expected([change, newer, invalid]))
        let after = try await store.notices()
        #expect(after.filter { $0.hasPrefix("invalid change: ") } == [before[2]])
        #expect(after.filter { $0.hasPrefix("upgrade needed: ") }.count == 1)
        #expect(after.count == 2)
    }

    /// The rebuild refuses before it empties anything, and not when the change's turn comes.
    @Test func spaceForAnInvalidChange() async throws {
        let space = Mutex<Int64>(.max)
        var options = scratch.options
        options.itemCap = 200
        options.availableSpace = { _ in space.withLock { $0 } }
        let store = try LogStore.create(
            at: scratch.root.appending(path: "g"), graph: testGraph, options: options)
        let small = try operation([.addNode(node(1), created: nil)])
        let large = try operation((10..<30).map { .addNode(node($0), created: nil) })
        try await store.receive([small])
        try await store.receiveAsInvalid(large, at: 2)
        let before = try await store.state()

        space.withLock { $0 = 1_000 }
        await #expect(throws: LogStoreError.notEnoughSpace(
            change: Int64(large.count), needed: 12 * Int64(large.count), available: 1_000)
        ) { try await store.rebuildFromLog() }
        #expect(try await store.maintenance() == nil)
        #expect(try await store.state() == before)

        space.withLock { $0 = .max }
        try await store.rebuildFromLog()
        #expect(try await store.state() == expected([small, large]))
    }

    /// One that isn't valid is never applied, however large it is.
    @Test func invalidOnesNeedNoSpace() async throws {
        var options = scratch.options
        options.itemCap = 200
        options.availableSpace = { _ in 1_000 }
        let store = try LogStore.create(
            at: scratch.root.appending(path: "g"), graph: testGraph, options: options)
        let long = String(repeating: "x", count: 1_000)
        try await store.receive([
            try operation([.addNode(node(1), created: nil)]),
            rawOperation([4: .unsigned(1 << 40), 8: .text(long)]),
        ])
        try await store.rebuildFromLog()
        #expect(try await store.states() == [3, 4])
        #expect(try await store.nodeExists(node(1)))
        #expect(try await store.maintenance() == nil)
    }

    /// Whoever goes on applies neither what is applied nor what isn't judged any more.
    @Test func goingOnNeedsSpaceOnlyForTheRest() async throws {
        let space = Mutex<Int64>(.max)
        var options = scratch.options
        options.itemCap = 200
        options.availableSpace = { _ in space.withLock { $0 } }
        let store = try LogStore.create(
            at: scratch.root.appending(path: "g"), graph: testGraph, options: options)
        let large = try (1...2).map { n in
            try operation((0..<20).map { .addNode(node(100 * n + $0), created: nil) })
        }
        try await store.receive([large[0]])
        try await store.receiveAsInvalid(large[1], at: 2)
        try await store.receive([try operation([.addNode(node(1), created: nil)])], at: 3)
        try await store.run(
            """
            DELETE FROM node WHERE change = 3; DELETE FROM node_time WHERE n = '\(node(1))';
            UPDATE change SET state = 1 WHERE n = 3;
            INSERT INTO meta VALUES ('maintenance', 'rebuilding')
            """)
        space.withLock { $0 = 1_000 }
        try await store.rebuildFromLog()
        #expect(try await store.states() == [3, 4, 3])
        #expect(try await store.nodeExists(node(1)))
        #expect(try await store.maintenance() == nil)
    }

    @Test func dismissedNoticeStaysAway() async throws {
        let store = try scratch.store("g")
        try await store.receive([rawOperation([4: .unsigned(1 << 40)])])
        #expect(try await store.dismissNotices() == 1)
        try await store.rebuildFromLog()
        #expect(try await store.states() == [4])
        #expect(try await store.notices() == [])
    }

    /// An invalid change doesn't move the clock. Once it is applied, the next edit has to come
    /// after it.
    @Test func clockFollows() async throws {
        let store = try scratch.store("g")
        let ahead = HLC(wall: scratch.time.withLock { $0 } + 30_000, counter: 5)
        let change = try operation(
            wall: ahead.wall, counter: ahead.counter, [.addNode(node(1), created: nil)])
        try await store.receiveAsInvalid(change)
        #expect(try await store.clock() < ahead)
        try await store.rebuildFromLog()
        #expect(try await store.states() == [3])
        #expect(try await store.clock() == HLC(wall: ahead.wall, counter: 6))
    }
}

extension LogStore {
    /// Receives a change as a program would that takes it for invalid.
    fileprivate func receiveAsInvalid(_ change: Data, at position: UInt64 = 1) async throws {
        let clock = try clock()
        try await receive([change], at: position)
        let n = try tables.change(id(change)).n
        for table in ["edge", "node", "data"] {
            try db.run("DELETE FROM \(table) WHERE change = ?", [n])
        }
        try tables.setState(.invalid, of: n, device: otherDevice)
        try tables.setClock(clock)
        try tables.dropNotices(.upgradeNeeded)
        try tables.addNotice(
            .invalidChange,
            "the change \(id(change).hex) of device \(otherDevice.hex) is invalid and was "
                + "skipped: Its kind is wrong (invalid-change)")
    }
}
