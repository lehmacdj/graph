import Foundation
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore

/// A rebuild finishes, or refuses before it empties the tables
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Rebuilding).
@Suite struct RebuildRefusalTests {
    let scratch: Scratch

    init() throws { scratch = try Scratch() }

    /// A graph with each kind of fact, a removal of each, and a change that waits, is invalid
    /// or is only named.
    func store(_ name: String = "g") async throws -> LogStore {
        let store = try scratch.store(name)
        for n in 1...3 { try await store.write { try $0.insertEdge(edge(n, 1, 2)) } }
        try await store.write { try $0.setData(.inline(Data("one".utf8)), of: node(1)) }
        try await store.write { try $0.removeEdge(edge(3, 1, 2)) }
        let missing = try operation([.addNode(node(8), created: nil)])
        try await store.receive([
            try operation(previous: id(missing), [
                .addNode(node(7), created: nil), .removeNode(node(8), removed: [.other(id(missing), 0)]),
            ]),
            rawOperation([10: .null]), rawOperation([4: .unsigned(1 << 40)]),
        ])
        #expect(Set(try await store.states()) == [0, 2, 3, 4])
        return store
    }

    /// As after a kill right after the tables were emptied.
    func interrupt(_ store: LogStore) async throws {
        struct Stopped: Error {}
        var options = scratch.options
        options.didCommit = { throw Stopped() }
        let stopped = try LogStore(at: store.directory, options: options)
        await #expect(throws: Stopped.self) { try await stopped.rebuildFromLog() }
        #expect(try await store.maintenance() == .rebuilding)
        #expect(try await store.count("edge") == 0)
    }

    struct Damage: Sendable, CustomTestStringConvertible {
        let testDescription: String
        let sql: String
        /// It takes the damage away again.
        let undo: String
        let code: String

        init(_ name: String, _ sql: String, undo: String, _ code: String) {
            (testDescription, self.sql, self.undo, self.code) = (name, sql, undo, code)
        }
    }

    static let damages = [
        Damage(
            "a unique index", "CREATE UNIQUE INDEX one ON edge (change) WHERE change > 1 AND idx > 99",
            undo: "DROP INDEX one", "schema-damaged"),
        Damage(
            "an index with a name like SQLite's own",
            """
            PRAGMA writable_schema = ON; CREATE INDEX sqlite_extra ON Node (n);
            PRAGMA writable_schema = OFF
            """,
            undo: """
                PRAGMA writable_schema = ON; UPDATE sqlite_schema
                SET (name, sql) = ('extra', 'CREATE INDEX extra ON node (n)')
                WHERE name = 'sqlite_extra';
                PRAGMA writable_schema = RESET; DROP INDEX extra
                """, "schema-damaged"),
        Damage(
            "a trigger",
            """
            CREATE TRIGGER t BEFORE INSERT ON node_time WHEN NEW.n = '\(node(2))'
            BEGIN SELECT RAISE(ABORT, 'no'); END
            """, undo: "DROP TRIGGER t", "schema-damaged"),
        Damage(
            "another column", "ALTER TABLE tombstone ADD COLUMN more INTEGER",
            undo: "ALTER TABLE tombstone DROP COLUMN more", "schema-damaged"),
        Damage(
            "no clock", "UPDATE meta SET key = 'x' WHERE key = 'hlc_wall'",
            undo: "UPDATE meta SET key = 'hlc_wall' WHERE key = 'x'", "invalid-row"),
        Damage(
            "a clock that is a text", "UPDATE meta SET value = 'x' || value WHERE key = 'hlc_counter'",
            undo: """
                UPDATE meta SET value = CAST(substr(value, 2) AS INTEGER) WHERE key = 'hlc_counter'
                """, "invalid-row"),
        Damage(
            "a state that there isn't", "UPDATE change SET state = state + 9 WHERE n = 2",
            undo: "UPDATE change SET state = state - 9 WHERE n = 2", "damaged-change"),
        // Its facts would vanish.
        Damage(
            "bytes of a change that is only named",
            "UPDATE change SET state = -state WHERE n = 2; UPDATE change SET state = 0 WHERE n = 2",
            undo: """
                UPDATE change SET state = CASE WHEN EXISTS
                  (SELECT 1 FROM meta WHERE key = 'maintenance') THEN 1 ELSE 3 END WHERE n = 2
                """, "damaged-change"),
    ]

    /// What the refused rebuild must leave as it is, the definitions included.
    func everything(_ store: LogStore) async throws -> [String] {
        try await store.state()
            + store.rows("SELECT * FROM meta ORDER BY key").map { "\($0)" }
            + store.rows("SELECT name, sql FROM sqlite_schema ORDER BY name").map { "\($0)" }
    }

    @Test(arguments: damages) func refusesBeforeItEmpties(damage: Damage) async throws {
        let store = try await store()
        try await store.run(damage.sql)
        let before = try await everything(store)
        await #expect {
            try await store.rebuildFromLog()
        } throws: {
            "\($0)".hasSuffix("(\(damage.code))") && !"\($0)".contains("partly rebuilt")
        }
        #expect(try await everything(store) == before)
        #expect(try await store.maintenance() == nil)

        try await store.run(damage.undo)
        try await store.write { try $0.addNode(node(9)) }
        try await store.expectRebuilds()
    }

    /// The trigger refuses only what the rebuild writes, and the index nothing, so the graph
    /// can still be written before they are gone.
    @Test(arguments: [0, 3]) func canBeEditedAfterARefusal(number: Int) async throws {
        let store = try await store()
        try await store.run(Self.damages[number].sql)
        await #expect(throws: LogStoreError.self) { try await store.rebuildFromLog() }
        try await store.write { try $0.addNode(node(9)) }
        #expect(try await store.nodeExists(node(9)))
    }

    @Test(arguments: damages) func refusesToGoOn(damage: Damage) async throws {
        let store = try await store()
        let whole = try await store.state()
        try await interrupt(store)
        try await store.run(damage.sql)
        let before = try await everything(store)
        for _ in 0..<2 {
            await #expect {
                try await store.rebuildFromLog()
            } throws: {
                "\($0)".hasPrefix("This graph is only partly rebuilt from its log. ")
                    && "\($0)".hasSuffix("(\(damage.code))")
            }
        }
        #expect(try await everything(store) == before)
        #expect(try await store.maintenance() == .rebuilding)

        try await store.run(damage.undo)
        try await store.rebuildFromLog()
        #expect(try await store.state() == whole)
        #expect(try await store.maintenance() == nil)
        try await store.write { try $0.addNode(node(9)) }
    }

    /// Tables of others don't stop it, nor does an index of ours that is gone.
    @Test func whatDoesNotMatter() async throws {
        let store = try await store()
        try await store.run(
            """
            CREATE TABLE other (a UNIQUE); CREATE INDEX of_other ON other (a); DROP INDEX edge_slo;
            ANALYZE
            """)
        try await store.expectRebuilds()
    }

    /// Every number applies, also below 1. The rebuild is stopped after each of its transactions.
    @Test(arguments: [0, -7, .min, .max]) func anyNumber(number: Int64) async throws {
        let store = try await store()
        let whole = try await store.state()
        try await store.run(
            (["change SET n", "change SET previous"]
                + ["edge", "node", "data", "tombstone"].map { "\($0) SET change" })
                .map { "UPDATE \($0) = \(number) WHERE \($0.split(separator: " ").last!) = 2;" }
                .joined())
        #expect(try await store.state() == whole)
        try await store.expectRebuilds()

        try await interrupt(store)
        try await interruptAgain(store)
        try await store.rebuildFromLog()
        #expect(try await store.state() == whole)
        #expect(try await store.maintenance() == nil)
    }

    /// Stops it after the second transaction, which goes on and applies the changes.
    private func interruptAgain(_ store: LogStore) async throws {
        struct Stopped: Error {}
        let commits = Counter()
        var options = scratch.options
        options.didCommit = { if commits.next() == 2 { throw Stopped() } }
        let stopped = try LogStore(at: store.directory, options: options)
        await #expect(throws: Stopped.self) { try await stopped.rebuildFromLog() }
        #expect(try await store.count("change WHERE state = 1") == 0)
        #expect(try await store.maintenance() == .rebuilding)
    }

    /// A change is never applied twice, so what is there of it already is damage, which emptying
    /// the tables again cures.
    @Test func beginsAgain() async throws {
        let store = try await store()
        let whole = try await store.state()
        try await store.run(
            """
            INSERT INTO meta VALUES ('maintenance', 'rebuilding');
            UPDATE change SET state = 1 WHERE n = 2; DELETE FROM tombstone
            """)
        try await store.rebuildFromLog()
        #expect(try await store.state() == whole)
        #expect(try await store.maintenance() == nil)
    }

    /// An index of the tables that lacks a row is cured by emptying them, also when a rebuild
    /// goes on whose next change removes that row.
    @Test(arguments: [false, true]) func wrongIndex(isGoingOn: Bool) async throws {
        let store = try scratch.store("g")
        try await store.write { try $0.insertEdge(edge(1, 2, 3)) }
        try await store.write { try $0.removeEdge(edge(1, 2, 3)) }
        let whole = try await store.state()
        let index = try await store.rows(
            "SELECT rootpage, sql FROM sqlite_schema WHERE name = 'edge_slo'")[0]
        try await store.run(
            """
            PRAGMA writable_schema = ON; DELETE FROM sqlite_schema WHERE name = 'edge_slo';
            PRAGMA writable_schema = RESET;
            INSERT INTO edge VALUES (1, 0, '\(node(1))', '\(node(2))', '\(node(3))');
            PRAGMA writable_schema = ON;
            INSERT INTO sqlite_schema
            VALUES ('index', 'edge_slo', 'edge', \(index[0].int64!), '\(index[1].text!)');
            PRAGMA writable_schema = RESET
            """)
        if isGoingOn {
            try await store.run(
                """
                UPDATE change SET state = 1 WHERE n = 2;
                INSERT INTO meta VALUES ('maintenance', 'rebuilding')
                """)
        }
        #expect(try await store.rows("PRAGMA integrity_check") != [[.text("ok")]])
        try await store.rebuildFromLog()
        #expect(try await store.state() == whole)
        #expect(try await store.maintenance() == nil)
        #expect(try await store.rows("PRAGMA integrity_check") == [[.text("ok")]])
    }

    /// Damaged pages that applying would meet only after the tables are empty: those that are
    /// free, and an index that no longer finds a change.
    @Test(arguments: ["free pages", "index"], [false, true])
    func damagedPages(what: String, isGoingOn: Bool) async throws {
        // Closed before its file is written here, which only SQLite may do until then
        let (directory, root, name) = try await {
            let store = try await store()
            if isGoingOn { try await interrupt(store) }
            try await store.run(
                """
                CREATE TABLE other (a); INSERT INTO other VALUES (zeroblob(100000)); DROP TABLE other
                """)
            _ = try await store.rows("PRAGMA wal_checkpoint(TRUNCATE)")
            return (
                store.directory,
                Int(try await store.column(
                    "SELECT rootpage FROM sqlite_schema WHERE name = 'sqlite_autoindex_change_1'"
                )[0].int64!),
                try await store.column("SELECT id FROM change WHERE n = 2")[0].blob!)
        }()
        let path = directory.appending(path: "graph.sqlite3")
        var bytes = try Data(contentsOf: path)
        let pageSize = Int(bytes[16]) << 8 | Int(bytes[17])
        if what == "index" {
            let page = (root - 1) * pageSize..<root * pageSize
            let place = try #require(bytes.firstRange(of: name, in: page)).lowerBound
            bytes[place] ^= 1
        } else {
            let trunk = bytes[32..<36].reduce(0) { $0 << 8 | Int($1) }
            #expect(trunk > 0)
            let count = (trunk - 1) * pageSize + 4
            bytes.replaceSubrange(count..<count + 4, with: [0x7f, 0xff, 0xff, 0xff])
        }
        try bytes.write(to: path)

        let store = try LogStore(at: directory, options: scratch.options)
        let before = try await everything(store)
        await #expect {
            try await store.rebuildFromLog()
        } throws: {
            "\($0)".hasSuffix("(database-damaged)")
                && "\($0)".contains("partly rebuilt") == isGoingOn
        }
        #expect(try await everything(store) == before)
        #expect(try await store.maintenance() == (isGoingOn ? .rebuilding : nil))
    }
}

/// Counts from 1.
private final class Counter: Sendable {
    private let count = Mutex(0)

    func next() -> Int {
        count.withLock {
            $0 += 1
            return $0
        }
    }
}
