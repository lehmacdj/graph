import Foundation
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore

/// What a rebuild makes of a log that has lost changes
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Rebuilding).
@Suite struct LostChangesTests {
    let scratch: Scratch
    let add: Data, remove: Data

    init() throws {
        scratch = try Scratch()
        add = try operation([.addNode(node(8), created: nil)])
        remove = try operation(counter: 1, [.removeNode(node(8), removed: [.other(id(add), 0)])])
    }

    static let interrupted = "INSERT INTO meta VALUES ('maintenance', 'rebuilding')"
    /// As a program made graphs before their definitions said AUTOINCREMENT.
    static let older = """
        PRAGMA writable_schema = ON;
        UPDATE sqlite_schema SET sql = replace(sql, ' AUTOINCREMENT', '');
        DELETE FROM sqlite_schema WHERE name = 'sqlite_sequence';
        PRAGMA writable_schema = RESET; VACUUM
        """

    /// The rebuild was stopped after it had applied everything.
    func lose(_ change: Int, of store: LogStore) async throws {
        try await store.run("DELETE FROM change WHERE n = \(change); \(Self.interrupted)")
        #expect(try await store.rebuildFromLog())
        #expect(try await !store.rebuildFromLog())
    }

    @Test func showsUntilARebuildGivesItUp() async throws {
        let store = try scratch.store("g")
        for n in 1...3 { try await store.write { try $0.addNode(node(n)) } }
        #expect(try await !store.showsLostChanges())
        try await store.run("DELETE FROM change WHERE n = 3")
        #expect(try await store.showsLostChanges())
        try await store.run(Self.interrupted)
        #expect(try await store.rebuildFromLog())
        #expect(try await !store.showsLostChanges())
        try await store.run("DELETE FROM change WHERE n = 2; \(Self.older)")
        #expect(try await !store.showsLostChanges())
    }

    /// Applying the removal once has used up its tombstone.
    @Test func ofARemovedNode() async throws {
        let store = try scratch.store("g")
        try await store.receive([remove], at: 2)
        try await store.receive([add], at: 1)
        // The removal has given the node its number.
        #expect(try await store.changeID(2) == id(add))
        let whole = try await store.state()
        try await lose(2, of: store)
        try await store.receive([add], at: 1)
        #expect(try await store.count("node") == 0)
        #expect(try await store.state() == whole)
    }

    @Test(arguments: [nil, 10]) func ofARemoval(itemCap: Int?) async throws {
        let store = try scratch.store("g", itemCap: itemCap)
        try await store.receive([add], at: 1)
        let before = try await store.state()
        try await store.receive([remove], at: 2)
        let whole = try await store.state()
        #expect(try await store.count("change_part WHERE change = 2") > 1 || itemCap == nil)
        try await lose(2, of: store)
        #expect(try await store.state() == before)
        #expect(try await store.count("change_part WHERE change = 2") == 0)
        try await store.receive([remove], at: 2)
        #expect(try await store.state() == whole)
    }

    /// The change after it names it again.
    @Test func ofThePrevious() async throws {
        let store = try scratch.store("g", mode: .synced)
        let next = try operation(counter: 1, previous: id(add), [.addNode(node(9), created: nil)])
        try await store.receive([add, next])
        let whole = try await store.state()
        try await lose(1, of: store)
        try await store.receive([add], at: 1)
        #expect(try await store.state() == whole)
    }

    @Test func ofItsOwn() async throws {
        let store = try scratch.store("g", mode: .synced)
        for n in 1...3 { try await store.write { try $0.addNode(node(n)) } }
        let second = try await store.changeID(2)
        // It is about a list that goes with the lost change.
        try await store.setNotices(.changesMissing, ["1 change"])
        try await store.run(
            """
            INSERT INTO segment VALUES (1, zeroblob(16), 1, 3, zeroblob(16));
            INSERT INTO segment_change VALUES (1, 1), (1, 2), (1, 3);
            DELETE FROM change WHERE n = 3
            """)
        #expect(try await store.rebuildFromLog())
        #expect(try await store.nodes() == [.origin, node(1), node(2)])
        #expect(try await store.count("segment") == 0)
        #expect(try await store.count("segment_change") == 0)
        #expect(try await store.notices() == [NoticeKind.changesLost.line(LogStore.lostChanges)])
        try await store.write { try $0.addNode(node(4)) }
        let row = try await store.rows("SELECT n, previous FROM change WHERE n > 2")
        #expect(row == [[.integer(4), .integer(2)]])
        #expect(try await store.changeID(2) == second)
        #expect(try await !store.rebuildFromLog())
    }

    /// After it has given up a change, the database loses the numbers too. The graph is as damaged as
    /// before, and that is said once.
    @Test func givenUpBeforeTheNumbers() async throws {
        let store = try scratch.store("g")
        for n in 1...3 { try await store.write { try $0.addNode(node(n)) } }
        try await lose(3, of: store)
        #expect(try await store.count("meta WHERE key = 'given_up'") == 1)
        try await store.run("DELETE FROM sqlite_sequence")
        #expect(try await store.rebuildFromLog())
        #expect(try await !store.rebuildFromLog())
    }

    /// Whichever row is lost after whichever transaction, the graph becomes what the others give.
    @Test(arguments: 1...11) func afterAnyTransaction(lost: Int) async throws {
        struct Stopped: Error {}
        let refusals = try RebuildRefusalTests()
        let made = try await refusals.store()
        // It gets a transaction of its own, which the changes before and after it don't share.
        let large = (0..<1_100).map { _ in
            LogAction.setData(node(4), .inline(Data(count: 1_000)), replaces: [])
        }
        try await made.receive([try operation(large)], at: 9)
        try await made.write { _ = try $0.deleteNode(node(1)) }
        #expect(try await made.count("change") == 11)
        func copy(_ name: String) throws -> URL {
            let copy = refusals.scratch.root.appending(path: name)
            try FileManager.default.copyItem(at: made.directory, to: copy)
            return copy
        }
        let lose = """
            DELETE FROM change WHERE n = \(lost); DELETE FROM meta WHERE key = 'maintenance';
            \(Self.interrupted)
            """
        let whole = try LogStore(at: copy("whole"), options: refusals.scratch.options)
        try await whole.run(lose)
        #expect(try await whole.rebuildFromLog())
        for commits in 1...5 {
            let left = Mutex(commits)
            var options = refusals.scratch.options
            options.didCommit = {
                if left.withLock({ $0 -= 1; return $0 }) == 0 { throw Stopped() }
            }
            let directory = try copy("after \(commits)")
            let stopped = try LogStore(at: directory, options: options)
            await #expect(throws: Stopped.self) { try await stopped.rebuildFromLog() }
            let store = try LogStore(at: directory, options: refusals.scratch.options)
            #expect(try await store.maintenance() == (commits < 5 ? .rebuilding : nil))
            try await store.run(lose)
            #expect(try await store.rebuildFromLog())
            #expect(try await store.state() == whole.state(), "after \(commits)")
        }
    }

    /// SQLite would take the highest number that is left.
    @Test func lastNumbers() async throws {
        let store = try scratch.store("g", mode: .synced)
        for n in 1...3 { try await store.write { try $0.addNode(node(n)) } }
        try await store.receive([add])
        for damage in ["DELETE FROM sqlite_sequence", "UPDATE sqlite_sequence SET seq = 'x'"] {
            try await store.run(damage)
            #expect(try await !store.rebuildFromLog())
            #expect(
                try await store.rows("SELECT name, seq FROM sqlite_sequence ORDER BY name")
                    == [[.text("change"), .integer(4)], [.text("segment"), .integer(1)]])
        }
    }

    /// It works as it did, though nobody sees that its newest change is gone if nothing names it.
    @Test func olderGraph() async throws {
        let store = try scratch.store("g", mode: .synced)
        for n in 1...3 { try await store.write { try $0.addNode(node(n)) } }
        try await store.receive([add, remove])
        try await store.run(Self.older)
        #expect(try await store.count("sqlite_schema WHERE sql LIKE '%AUTOINCREMENT%'") == 0)
        try await store.expectRebuilds()
        try await store.write { try $0.addNode(node(4)) }
        try await store.run("DELETE FROM change WHERE n = 4")
        #expect(try await store.rebuildFromLog())
        #expect(try await store.count("meta WHERE key = 'given_up'") == 0)
        try await store.receive([add], at: 1)
        #expect(try await store.nodes() == Set([.origin] + (1...4).map(node)))
    }

    /// The bucket can be reached, but no segment that was read names the change: it wasn't sent yet.
    /// The next change names each, and the settings name the last. The tables show nothing of any.
    @Test(arguments: 1...4) func notInTheBucket(lost: Int) async throws {
        let store = try scratch.store("g", mode: .synced)
        for n in 1...2 {
            try await store.write { try $0.addNode(node(n)) }
            try await store.write { try $0.deleteNode(node(n)) }
        }
        try await store.run("DELETE FROM change WHERE n = \(lost)")
        let before = try await store.state()
        await #expect { try await store.rebuildFromLog() } throws: {
            "\($0)".hasSuffix("(log-incomplete)")
        }
        #expect(try await store.state() == before)
        #expect(try await store.maintenance() == nil)
    }

    /// Without the bucket, a rebuild would only take away what the graph still shows.
    @Test(arguments: ["", "retired", "local"]) func unreachable(what: String) async throws {
        struct Stopped: Error {}
        let store = try scratch.store("g", mode: what == "local" ? .local : .synced)
        try await store.write { try $0.addNode(node(1)) }
        try await store.receive([add])
        try await store.run("DELETE FROM change WHERE n = 2")
        if what == "retired" {
            try await store.run(
                """
                INSERT INTO device (device, count, read_to, retired_ms, retired_by)
                SELECT value, 0, 0, 1, value FROM meta WHERE key = 'device_id'
                """)
        }
        let before = try await store.state()
        await #expect {
            try await store.rebuildFromLog(obstacle: what == "" ? Stopped() : nil)
        } throws: {
            "\($0)".hasSuffix("(log-incomplete)")
                && "\($0)".contains("Keep the directory") == (what != "")
        }
        #expect(try await store.state() == before)
        #expect(try await store.maintenance() == nil)
    }
}
