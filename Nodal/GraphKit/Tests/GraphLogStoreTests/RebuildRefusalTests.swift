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
            "a missing table", "DROP TABLE sync_state",
            undo: "CREATE TABLE sync_state (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID",
            "schema-damaged"),
        Damage(
            "a missing index of the tables", "DROP INDEX edge_slo",
            undo: "CREATE INDEX edge_slo ON edge (s, l, o)", "schema-damaged"),
        Damage(
            "a missing index of the log", "DROP INDEX change_open",
            undo: "CREATE INDEX change_open ON change (state) WHERE state IN (1, 2)",
            "schema-damaged"),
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

    /// Tables of others don't stop it unless SQLite's check finds damage in them.
    @Test func whatDoesNotMatter() async throws {
        let store = try await store()
        try await store.run(
            """
            CREATE TABLE other (a UNIQUE); CREATE INDEX of_other ON other (a); ANALYZE
            """)
        try await store.expectRebuilds()
    }

    /// No program gives a change such a number.
    @Test(arguments: [0, -7, .min, .max]) func anyNumber(number: Int64) async throws {
        let store = try await store()
        let whole = try await store.state()
        try await store.run(
            (["change SET n", "change SET previous"]
                + ["edge", "node", "data", "tombstone"].map { "\($0) SET change" })
                .map { "UPDATE \($0) = \(number) WHERE \($0.split(separator: " ").last!) = 2;" }
                .joined())
        await #expect {
            try await store.rebuildFromLog()
        } throws: { "\($0)".hasSuffix("(invalid-row)") }
        #expect(try await store.state() == whole)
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

    /// An index of the tables that has as many rows as its table, but another one, is cured by
    /// emptying them, also when a rebuild goes on whose next change removes that row. SQLite
    /// refuses the removal then.
    @Test(arguments: [false, true]) func wrongIndex(isGoingOn: Bool) async throws {
        let store = try scratch.store("g")
        try await store.write { try $0.insertEdge(edge(1, 2, 3)) }
        let index = try await store.column("SELECT idx FROM edge")[0].int64!
        try await store.write { try $0.removeEdge(edge(1, 2, 3)) }
        let whole = try await store.state()
        try await store.run(
            """
            INSERT INTO edge VALUES (1, \(index), '\(node(9))', '\(node(2))', '\(node(3))');
            \(store.unchecked("edge", index: "edge_slo", "UPDATE edge SET s = '\(node(1))'"))
            """)
        if isGoingOn {
            try await store.run(
                """
                UPDATE change SET state = 1 WHERE n = 2;
                INSERT INTO meta VALUES ('maintenance', 'rebuilding')
                """)
        }
        #expect(try await store.rows("PRAGMA quick_check") == [[.text("ok")]])
        await #expect(throws: GraphStoreError.self) {
            try await store.savepoint("DELETE FROM edge WHERE change = 1")
        }
        try await store.expectWhole(whole)
    }

    /// SQLite takes these rows for damage, which emptying the tables cures.
    @Test(arguments: ["NULL", "x'00ff'"], [false, true])
    func impossibleValue(value: String, isGoingOn: Bool) async throws {
        let store = try await store()
        let whole = try await store.state()
        if isGoingOn { try await rewind(store) }
        try await store.run(store.unchecked("edge", "UPDATE edge SET s = \(value) WHERE change = 1"))
        #expect(try await store.rows("PRAGMA quick_check") != [[.text("ok")]])
        try await store.expectWhole(whole)
    }

    /// As after a kill before the last change of this device was applied.
    private func rewind(_ store: LogStore) async throws {
        try await store.run(
            """
            INSERT INTO meta VALUES ('maintenance', 'rebuilding');
            DELETE FROM data WHERE change = 4; UPDATE change SET state = 1 WHERE n = 4
            """)
    }

    /// Random damage in the pages of the tables that a rebuild empties, and of their indexes: at
    /// each run other bytes, or a way to any other page of the database, the log's included. The
    /// rebuild makes the right tables, or it refuses and leaves the file as it is.
    @Test func randomDamage() async throws {
        let (template, wholes) = try await {
            var files: [Data] = [], wholes: [[String]] = []
            for isGoingOn in [false, true] {
                let store = try await store("template-\(isGoingOn)")
                // Enough for ways in the trees.
                for part in 0..<4 {
                    try await store.write { change in
                        for n in 0..<150 {
                            try change.insertEdge(edge(100 + n, part, 200 + n))
                            try change.setData(
                                .inline(Data("\(part) \(n)".utf8)), of: node(100 + n))
                        }
                    }
                }
                wholes.append(try await store.state())
                if isGoingOn { try await rewind(store) }
                _ = try await store.rows("PRAGMA wal_checkpoint(TRUNCATE)")
                files.append(try Data(contentsOf: store.directory.appending(path: "graph.sqlite3")))
            }
            return (files, wholes)
        }()
        let roots = try await scratch.roots(in: "template-false", [
            "edge", "node", "node_time", "tombstone", "data", "edge_slo", "edge_los", "edge_ols",
            "node_n", "data_n", "data_hash", "change_open", "change_not_sent",
        ])
        let directory = scratch.root.appending(path: "damaged")
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        let path = directory.appending(path: "graph.sqlite3")
        var finished = 0
        let runs = 120
        for seed in 0..<runs {
            var random = SeededRandom(state: UInt64(seed))
            let isGoingOn = seed % 4 == 0
            var file = DatabasePages(bytes: template[isGoingOn ? 1 : 0])
            let pages = roots.flatMap { file.tree(from: $0) }
            let inner = pages.filter { file.isInner($0) }
            #expect(inner.count > 3)
            if seed % 3 == 0 {
                file.setLastWay(
                    of: inner.randomElement(using: &random)!,
                    to: Int.random(in: 1...file.count, using: &random))
            } else {
                let place = (pages.randomElement(using: &random)! - 1) * file.size
                    + Int.random(in: 0..<file.size - 40, using: &random)
                for offset in 0..<Int.random(in: 1...40, using: &random) {
                    file.bytes[place + offset] = .random(in: 0...255, using: &random)
                }
            }
            for name in ["graph.sqlite3-wal", "graph.sqlite3-shm"] {
                try? FileManager.default.removeItem(at: directory.appending(path: name))
            }
            try file.bytes.write(to: path)
            let isFinished = try await {
                let store = try LogStore(at: directory, options: scratch.options)
                do {
                    try await store.rebuildFromLog()
                } catch LogStoreError.rebuildRefused(let because, let refusal) {
                    #expect(because.hasSuffix("(database-damaged)"), "seed \(seed): \(because)")
                    #expect(refusal.isUnfinished == isGoingOn)
                    return false
                }
                #expect(try await store.state() == wholes[isGoingOn ? 1 : 0], "seed \(seed)")
                #expect(try await store.maintenance() == nil)
                #expect(try await store.rows("PRAGMA integrity_check") == [[.text("ok")]])
                return true
            }()
            finished += isFinished ? 1 : 0
            if !isFinished {
                // Closing it has written into the file whatever was saved.
                #expect(try Data(contentsOf: path) == file.bytes, "seed \(seed)")
            }
        }
        #expect(finished > runs / 2 && finished < runs)
    }

    /// Whatever stops it, the user learns in which state the graph is.
    @Test func saysThatItIsUnfinished() async throws {
        let store = try await store()
        try await interrupt(store)
        try await store.run("DELETE FROM meta WHERE key = 'mode'")
        await #expect {
            try await store.rebuildFromLog()
        } throws: {
            $0 is LogStoreError && "\($0)".hasPrefix("This graph is only partly rebuilt")
        }
    }

    /// The edits that only this device has are never given up without a word.
    @Test func saysHowTheEditsAreKept() {
        func text(
            _ mode: LogStore.Mode?, isUnfinished: Bool, unsent: Int?, hasLog: Bool = false
        ) -> String {
            let refusal = RebuildRefusal(
                directory: "/g", isUnfinished: isUnfinished, isDamage: true,
                holds: hasLog ? "the newest edits are most likely still in it" : nil, mode: mode,
                unsent: unsent)
            #expect("\(refusal)".contains(
                hasLog
                    ? "Keep the directory /g: the newest edits are most likely still in it. "
                    : "Keep the directory /g. "))
            return "\(refusal)"
        }
        for hasLog in [false, true] {
            let local = text(.local, isUnfinished: false, unsent: 3, hasLog: hasLog)
            #expect(local.contains("a backup lacks what was edited since it was made"))
        }
        let synced = text(.synced, isUnfinished: false, unsent: 3)
        #expect(synced.contains("`ge sync repair /g` sends what only this device has"))
        #expect(synced.contains("`ge sync add /g` comes first"))
        #expect(synced.contains("is retired, `ge sync rejoin /g`"))
        let stuck = text(.synced, isUnfinished: true, unsent: 3)
        #expect(stuck.contains("3 changes aren't uploaded, and no command can send them"))
        #expect(!stuck.contains("ge sync repair"))
        #expect(!text(.synced, isUnfinished: true, unsent: 0).contains("no command"))
        #expect(text(.synced, isUnfinished: true, unsent: nil).contains("may not be uploaded"))
    }

    /// An index of the log and its table disagree, and nothing says which of the two is right.
    @Test(arguments: ["change_not_sent", "change_open"], [false, true])
    func wrongIndexOfTheLog(index: String, isGoingOn: Bool) async throws {
        let store = try await store()
        if isGoingOn { try await rewind(store) }
        try await store.run("CREATE TABLE old AS SELECT n, state, not_sent FROM change")
        try await store.run(
            index == "change_open"
                ? "UPDATE change SET state = 3 WHERE state IN (1, 2)" : "UPDATE change SET not_sent = 0")
        try await store.run(store.unchecked("change", index: index, """
            UPDATE change SET (state, not_sent) =
              (SELECT state, not_sent FROM old WHERE old.n = change.n)
            """))
        try await store.expectDamaged("most likely still in it")
    }

    /// Damage gives an applied change the state of one that waits for an update.
    @Test(arguments: ["index", "no index", "neither"])
    func appliedChangeThatSeemsToWait(what: String) async throws {
        let store = try await store()
        let whole = try await store.state()
        let flip = "UPDATE change SET state = 2 WHERE n = 2"
        switch what {
        case "index":
            try await store.run(store.unchecked("change", index: "change_open", flip))
            try await store.expectDamaged("most likely still in it")
        case "no index":
            try await store.run("DROP INDEX change_open; \(flip)")
            await #expect {
                try await store.rebuildFromLog()
            } throws: { "\($0)".hasSuffix("(schema-damaged)") }
        default:
            // It is one that this program knows, so it is applied like any other.
            try await store.run(flip)
            try await store.expectWhole(whole)
        }
    }

    /// One whose bytes don't give its id may have been applied.
    @Test func damagedChangeThatWaits() async throws {
        let store = try await store()
        try await store.run("UPDATE change SET bytes = zeroblob(length) WHERE state = 2")
        await #expect {
            try await store.rebuildFromLog()
        } throws: {
            "\($0)".hasSuffix("(damaged-change)") && !"\($0)".contains("most likely")
        }
    }

    /// What the refusal of an interrupted rebuild says of the changes that aren't uploaded, for
    /// damage besides a change that can't be read. All six are not sent at first.
    static let unsent = [
        ("", "5 changes aren't uploaded"),
        ("UPDATE change SET not_sent = 0", "Every change is uploaded"),
        // Only the index still names it, which SQLite's check doesn't report.
        ("UPDATE change SET not_sent = 0 WHERE n > 1;"
            + "UNCHECKED UPDATE change SET not_sent = 0", "1 change isn't uploaded"),
        ("UNCHECKED UPDATE change SET not_sent = NULL WHERE n = 1", "Changes may not be uploaded"),
        ("DROP INDEX change_not_sent", "Changes may not be uploaded"),
        // The bucket may have lost what was sent.
        ("UPDATE change SET not_sent = 0; INSERT INTO sync_state VALUES ('repair', 1)",
            "Changes may not be uploaded"),
        ("UPDATE change SET not_sent = 0; INSERT INTO sync_state VALUES ('missing_changes', '[[2,3]]')",
            "Changes may not be uploaded"),
        ("UPDATE change SET not_sent = 0; INSERT INTO sync_state VALUES ('missing_changes', '[[7,7]]')",
            "Every change is uploaded"),
    ]

    @Test(arguments: unsent) func countsWhatIsNotSent(damage: String, text: String) async throws {
        let store = try await store()
        try await store.run("UPDATE meta SET value = 'synced' WHERE key = 'mode'")
        try await interrupt(store)
        let parts = damage.components(separatedBy: "UNCHECKED ")
        if !parts[0].isEmpty { try await store.run(parts[0]) }
        if parts.count > 1 {
            try await store.run(store.unchecked("change", index: "change_not_sent", parts[1]))
        }
        try await store.run("UPDATE change SET bytes = zeroblob(length) WHERE n = 2")
        await #expect { try await store.rebuildFromLog() } throws: { "\($0)".contains(text) }
    }

    /// The newest change is gone from the table, and only the index of the ids has it.
    @Test func lostRow() async throws {
        let store = try await store()
        try await store.run("UPDATE meta SET value = 'synced' WHERE key = 'mode'")
        try await interrupt(store)
        try await store.run(
            """
            UPDATE change SET state = 0, not_sent = 0, length = NULL, bytes = NULL WHERE n > 5
            """)
        // The table without its UNIQUE knows no such index.
        try await store.run(
            """
            PRAGMA writable_schema = ON;
            CREATE TEMP TABLE kept AS SELECT * FROM sqlite_schema WHERE tbl_name = 'change';
            DELETE FROM sqlite_schema WHERE type = 'index' AND tbl_name = 'change';
            UPDATE sqlite_schema SET sql = replace(sql, 'id BLOB UNIQUE', 'id BLOB') WHERE name = 'change';
            PRAGMA writable_schema = RESET;
            DELETE FROM change WHERE n = 5;
            PRAGMA writable_schema = ON;
            DELETE FROM sqlite_schema WHERE name = 'change';
            INSERT INTO sqlite_schema SELECT * FROM kept ORDER BY type = 'index';
            PRAGMA writable_schema = RESET; DROP TABLE kept
            """)
        await #expect {
            try await store.rebuildFromLog()
        } throws: {
            "\($0)".contains("Changes may not be uploaded") && !"\($0)".contains("most likely")
        }
    }

    /// The log has lost a change: its last own one, one in the middle, or one of another device
    /// that only the tables still name. Its row can be there without what it did.
    @Test(arguments: [5, 3, 10], [false, true]) func lostChange(n: Int, isNamed: Bool) async throws {
        let store = try await store()
        try await store.receive([try operation([.addNode(node(20), created: nil)])], at: 9)
        #expect(try await store.count("change") == 10)
        try await store.run(isNamed
            ? "UPDATE change SET state = 0, not_sent = 0, length = NULL, bytes = NULL WHERE n = \(n)"
            : "DELETE FROM change WHERE n = \(n)")
        let before = try await everything(store)
        await #expect {
            try await store.rebuildFromLog()
        } throws: {
            "\($0)".hasSuffix("(log-incomplete)")
                && "\($0)".contains("Keep the directory \(store.directory.path): it may still show")
                && "\($0)".contains("a backup lacks")
        }
        #expect(try await everything(store) == before)
    }

    /// The tables are damaged themselves, so nobody goes by what they still say.
    @Test(arguments: [false, true]) func lostChangeOfDamagedTables(isNamed: Bool) async throws {
        let store = try await store()
        try await store.run("UPDATE meta SET value = 'synced' WHERE key = 'mode'")
        let last = try operation([.addNode(node(20), created: nil)])
        try await store.receive([last], at: 9)
        try await store.run(isNamed
            ? "UPDATE change SET state = 0, length = NULL, bytes = NULL WHERE n = 10"
            : "DELETE FROM change WHERE n = 10")
        try await store.run(store.unchecked("edge", index: "edge_slo", "DELETE FROM edge WHERE change = 1"))
        #expect(try await store.rebuildFromLog())
        #expect(try await !store.rebuildFromLog())
    }

    /// In a local graph, no listing of the bucket drops the notice.
    @Test func noticeOfChangesThatWaited() async throws {
        let store = try scratch.store("g")
        let known = try operation([.addNode(node(1), created: nil)]), newer = rawOperation([10: .null])
        try await store.receive([known, newer])
        try await store.run("UPDATE change SET state = 2, device = NULL WHERE n = 1")
        try await store.rebuildFromLog()
        #expect(try await store.states() == [3, 2])
        #expect(try await store.notices().count == 1)

        let other = try scratch.store("other")
        try await other.receive([newer])
        let notice = try await other.notices()
        try await other.run(
            "DELETE FROM change; DELETE FROM segment_change; DELETE FROM sqlite_sequence")
        try await other.receive([known], at: 2)
        try await other.run("UPDATE change SET state = 2, device = NULL")
        #expect(try await other.notices() == notice && notice.count == 1)
        try await other.rebuildFromLog()
        #expect(try await other.states() == [3])
        #expect(try await other.notices() == [])
    }

    /// Before the first thing that can take long under the lock, so that edits don't give up.
    @Test func announcesItFirst() async throws {
        let made = try await store()
        let announced = Mutex<[Bool]>([])
        var options = scratch.options
        options.itemCap = 10
        options.availableSpace = { directory in
            announced.withLock { $0.append(Announcement.isMade(.longWrite, in: directory)) }
            return .max
        }
        try await LogStore(at: made.directory, options: options).rebuildFromLog()
        // It looks for space at the end of each reading of the log.
        #expect(announced.withLock { Array($0.prefix(2)) } == [false, true])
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

extension LogStore {
    /// SQL that runs this one while SQLite knows neither what the columns of the table must hold
    /// nor this index.
    fileprivate nonisolated func unchecked(
        _ table: String, index: String? = nil, _ sql: String
    ) -> String {
        """
        CREATE TEMP TABLE kept AS SELECT * FROM sqlite_schema WHERE name IN ('\(table)', '\(index ?? "")');
        PRAGMA writable_schema = ON;
        UPDATE sqlite_schema SET sql = replace(replace(sql, 'STRICT, ', ''), ' NOT NULL', '')
        WHERE name = '\(table)';
        DELETE FROM sqlite_schema WHERE name = '\(index ?? "")';
        PRAGMA writable_schema = RESET;
        \(sql);
        PRAGMA writable_schema = ON;
        UPDATE sqlite_schema SET sql = (SELECT sql FROM kept WHERE name = '\(table)')
        WHERE name = '\(table)';
        INSERT INTO sqlite_schema SELECT * FROM kept WHERE name <> '\(table)';
        PRAGMA writable_schema = RESET; DROP TABLE kept
        """
    }

    fileprivate func savepoint(_ sql: String) throws { try db.savepoint { try db.run(sql) } }

    /// SQLite's check finds it, and the graph stays as it is.
    fileprivate func expectDamaged(
        _ text: String, _ location: SourceLocation = #_sourceLocation
    ) async throws {
        let before = try state(), changes = try rows("SELECT * FROM change NOT INDEXED")
        await #expect(sourceLocation: location) {
            try await rebuildFromLog()
        } throws: { "\($0)".hasSuffix("(database-damaged)") && "\($0)".contains(text) }
        #expect(try state() == before, sourceLocation: location)
        #expect(
            try rows("SELECT * FROM change NOT INDEXED") == changes, sourceLocation: location)
    }

    fileprivate func expectWhole(
        _ whole: [String], _ location: SourceLocation = #_sourceLocation
    ) async throws {
        try await rebuildFromLog()
        #expect(try state() == whole, sourceLocation: location)
        #expect(try maintenance() == nil, sourceLocation: location)
        #expect(try rows("PRAGMA integrity_check") == [[.text("ok")]], sourceLocation: location)
    }
}

extension Scratch {
    fileprivate func roots(in graph: String, _ names: [String]) async throws -> [Int] {
        let store = try LogStore(at: root.appending(path: graph), options: options)
        let rows = try await store.rows("SELECT name, rootpage FROM sqlite_schema")
        return names.map { name in
            Int(rows.first { $0[0].text == name }![1].int64!)
        }
    }
}

/// The file of a database, whose pages count from 1.
struct DatabasePages {
    var bytes: Data

    var size: Int { Int(bytes[16]) << 8 | Int(bytes[17]) }
    var count: Int { bytes.count / size }

    func number(at place: Int, length: Int = 4) -> Int {
        bytes[place..<place + length].reduce(0) { $0 << 8 | Int($1) }
    }

    mutating func set(_ new: [UInt8], at place: Int) {
        bytes.replaceSubrange(place..<place + new.count, with: new)
    }

    /// Whether it is a page of a B-tree with ways to others.
    func isInner(_ page: Int) -> Bool { [2, 5].contains(bytes[(page - 1) * size]) }

    /// The page with this number and all below it.
    func tree(from page: Int) -> [Int] {
        let start = (page - 1) * size
        guard isInner(page) else { return [page] }
        let cells = (0..<number(at: start + 3, length: 2)).map {
            number(at: start + number(at: start + 12 + 2 * $0, length: 2))
        }
        return [page] + (cells + [number(at: start + 8)]).flatMap(tree)
    }

    mutating func zero(_ page: Int) {
        set([UInt8](repeating: 0, count: size), at: (page - 1) * size)
    }

    mutating func setLastWay(of page: Int, to other: Int) {
        set(withUnsafeBytes(of: UInt32(other).bigEndian) { Array($0) }, at: (page - 1) * size + 8)
    }
}

/// SplitMix64: the same numbers in each run
struct SeededRandom: RandomNumberGenerator {
    var state: UInt64

    mutating func next() -> UInt64 {
        state &+= 0x9e37_79b9_7f4a_7c15
        var z = state
        z = (z ^ (z >> 30)) &* 0xbf58_476d_1ce4_e5b9
        z = (z ^ (z >> 27)) &* 0x94d0_49bb_1331_11eb
        return z ^ (z >> 31)
    }
}
