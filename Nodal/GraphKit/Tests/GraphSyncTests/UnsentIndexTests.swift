import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

extension LogStore {
    /// Runs this while SQLite doesn't know the index of the changes that aren't sent.
    func withoutUnsentIndex(_ sql: String) throws {
        try db.execute(
            """
            CREATE TEMP TABLE kept AS SELECT * FROM sqlite_schema WHERE name = 'change_not_sent';
            PRAGMA writable_schema = ON;
            DELETE FROM sqlite_schema WHERE name = 'change_not_sent';
            PRAGMA writable_schema = RESET;
            \(sql);
            PRAGMA writable_schema = ON;
            INSERT INTO sqlite_schema SELECT * FROM kept;
            PRAGMA writable_schema = RESET; DROP TABLE kept
            """)
    }

    /// The index lacks these changes that aren't sent, while the table is right.
    func hideUnsent(_ which: String = "1") throws {
        try db.execute(
            """
            CREATE TEMP TABLE hidden AS
              SELECT n FROM change NOT INDEXED WHERE not_sent = 1 AND \(which);
            UPDATE change SET not_sent = 0 WHERE n IN (SELECT n FROM hidden)
            """)
        try withoutUnsentIndex(
            "UPDATE change SET not_sent = 1 WHERE n IN (SELECT n FROM hidden); DROP TABLE hidden")
    }

    /// The index has these changes too, which are sent.
    func addToUnsentIndex(_ which: String) throws {
        try db.execute(
            """
            CREATE TEMP TABLE added AS
              SELECT n FROM change NOT INDEXED WHERE not_sent = 0 AND \(which);
            UPDATE change SET not_sent = 1 WHERE n IN (SELECT n FROM added)
            """)
        try withoutUnsentIndex(
            "UPDATE change SET not_sent = 0 WHERE n IN (SELECT n FROM added); DROP TABLE added")
    }

    /// The table says that these changes are sent, while the index still has them, as after one
    /// bit of it has turned.
    func turnUnsent(_ which: String) throws {
        try withoutUnsentIndex("UPDATE change SET not_sent = 0 WHERE not_sent = 1 AND \(which)")
    }

    func setMark(_ mark: Int, _ which: String) throws {
        try db.execute("UPDATE change SET not_sent = \(mark) WHERE \(which)")
    }

    /// The number of a change that this device doesn't hold.
    func name(_ change: Int64, mark: Int) throws {
        try db.execute(
            """
            INSERT INTO change (n, id, state, not_sent)
            VALUES (\(change), CAST('named' AS BLOB), 0, \(mark))
            """)
    }

    func replaceUnsentIndex(_ sql: String) throws {
        try db.execute("DROP INDEX change_not_sent; \(sql)")
    }

    func unsentIndexSQL() throws -> String? {
        try db.row("SELECT sql FROM sqlite_schema WHERE name = 'change_not_sent'")?[0].text
    }

    func avoidUnsentIndex() throws {
        try db.execute(
            """
            ANALYZE; DELETE FROM sqlite_stat1;
            INSERT INTO sqlite_stat1 VALUES ('change', 'change_not_sent', '4000000000 4000000000');
            ANALYZE sqlite_schema
            """)
        let plan = try db.rows("EXPLAIN QUERY PLAN SELECT n FROM change WHERE not_sent = 1")
        #expect(!plan.contains { "\($0[3])".contains("change_not_sent") })
    }

    func unsentInTable() throws -> [Int64] {
        try db.rows("SELECT n FROM change NOT INDEXED WHERE not_sent = 1 ORDER BY n")
            .map { $0.int(0) }
    }

    func unsentInIndex() throws -> [Int64] {
        try db.rows("SELECT n FROM change INDEXED BY change_not_sent WHERE not_sent = 1 ORDER BY n")
            .map { $0.int(0) }
    }
}

/// SQLite reports nothing if the marks of the changes that aren't sent differ between the table
/// and its index (`LogStore.mendUnsentMarks`).
@Suite struct UnsentIndexTests {
    enum Damage: String, CaseIterable {
        case indexLacksAll, indexLacksOne
        /// The index is right.
        case tableLacksAll, tableLacksOne
        /// The mark of a change is neither 0 nor 1, so the index doesn't have it.
        case hasAnotherMark
        /// In the index, a change that is sent.
        case indexHasOneTooMany
        /// Both have equally many.
        case indexHasAnother

        /// How many changes count as not sent, with three edits.
        var count: Int { self == .indexHasOneTooMany || self == .indexHasAnother ? 4 : 3 }
    }

    /// Two devices, of which the first has three edits that aren't sent.
    /// - Returns: also the ids of these edits.
    private func edited(
        _ world: World, _ damage: Damage
    ) async throws -> (a: Machine, b: Machine, edits: Set<Data>) {
        let (a, b, edits) = try await edited(world)
        let first = "n = (SELECT min(n) FROM change WHERE not_sent = 1)"
        switch damage {
        case .indexLacksAll: try await a.store.hideUnsent()
        case .indexLacksOne: try await a.store.hideUnsent(first)
        case .tableLacksAll: try await a.store.turnUnsent("n > 0")
        case .tableLacksOne: try await a.store.turnUnsent(first)
        case .hasAnotherMark: try await a.store.setMark(2, first)
        case .indexHasOneTooMany: try await a.store.addToUnsentIndex("n = 1")
        case .indexHasAnother:
            try await a.store.hideUnsent(first)
            try await a.store.addToUnsentIndex("n = 1")
        }
        if damage != .hasAnotherMark {
            #expect(try await a.store.unsentInIndex() != a.store.unsentInTable())
        }
        return (a, b, edits)
    }

    private func edited(_ world: World) async throws -> (a: Machine, b: Machine, edits: Set<Data>) {
        let a = try await world.synced(testGraph, oldOptions)
        let b = try await world.joined(testGraph, oldOptions)
        try await a.cycle()
        for _ in 0..<3 { try await a.addNode() }
        return (a, b, try await a.store.unsentIDs())
    }

    private func expectSent(
        _ edits: Set<Data>, from a: Machine, to b: Machine,
        _ location: SourceLocation = #_sourceLocation
    ) async throws {
        try await b.cycle()
        #expect(try await b.store.changeIDs().isSuperset(of: edits), sourceLocation: location)
        #expect(try await a.store.unsentInTable() == [], sourceLocation: location)
        #expect(try await a.store.unsentInIndex() == [], sourceLocation: location)
    }

    private func segments(_ world: World) async -> Int {
        await world.old.bucket.objects().keys.count { $0.contains("/ops/v1/") }
    }

    /// The engine finds out with its next complete listing, and only then reads the whole table.
    @Test(arguments: Damage.allCases) func mendedOnceADay(damage: Damage) async throws {
        let world = World()
        let (a, b, edits) = try await edited(world, damage)
        world.clock.advance(by: .seconds(86_400))
        #expect(try await a.cycle()?.error == nil)
        try await expectSent(edits, from: a, to: b)

        let store = try #require(try await a.device()).store
        let (checks, segments) = (await store.unsentMarkChecks, await segments(world))
        for _ in 0..<20 {
            world.clock.advance(by: .seconds(600))
            #expect(try await a.cycle(.due)?.error == nil)
        }
        #expect(await store.unsentMarkChecks == checks)
        #expect(await self.segments(world) == segments)
        world.clock.advance(by: .seconds(86_400))
        try await a.cycle()
        #expect(await store.unsentMarkChecks == checks + 1)
    }

    @Test(arguments: Damage.allCases) func repair(damage: Damage) async throws {
        let world = World()
        let (a, b, edits) = try await edited(world, damage)
        try await a.store.requestRepair()
        for _ in 0..<5 where try await a.store.syncState().repair != nil {
            try await a.cycle()
            world.clock.advance(by: .seconds(40))
        }
        let report = try #require(try await a.store.repairReport())
        #expect("\(report)".contains("The bucket lacked 3 changes"), "\(report)")
        try await expectSent(edits, from: a, to: b)
    }

    /// The user gives up the old place then.
    @Test(arguments: Damage.allCases, [nil, targetGraph])
    func leaves(damage: Damage, into graph: GraphID?) async throws {
        let world = World()
        let (a, _, edits) = try await edited(world, damage)
        if graph != nil { _ = try await world.synced(targetGraph, newOptions, 50) }
        try await a.leave(into: graph)
        for _ in 0..<3 {
            try await a.cycle()
            world.clock.advance(by: .seconds(40))
        }
        try await expectSent(
            edits, from: a, to: try await world.joined(graph ?? testGraph, newOptions))
    }

    /// The user may erase the device then.
    @Test(arguments: Damage.allCases) func retires(damage: Damage) async throws {
        let world = World()
        let (a, b, edits) = try await edited(world, damage)
        #expect(try await a.perform(.retireThis(isForced: false)) == .retiredThis(unsent: 0))
        try await expectSent(edits, from: a, to: b)
    }

    @Test(arguments: Damage.allCases) func retiresByForce(damage: Damage) async throws {
        let (a, _, _) = try await edited(World(), damage)
        let outcome = try await a.perform(.retireThis(isForced: true))
        #expect(outcome == .retiredThis(unsent: damage.count, isForced: true))
    }

    @Test(arguments: Damage.allCases) func retiredByAnother(damage: Damage) async throws {
        let world = World()
        let (a, b, _) = try await edited(world, damage)
        try await b.perform(.retire(try await a.id()))
        try await a.cycle()
        let notices = try await a.store.notices()
        let said = "its \(damage.count) changes that weren't sent"
        #expect(notices.contains { $0.contains(said) }, "\(notices)")
    }

    /// The app reads its state after each change of the database, so that doesn't read the table.
    @Test(arguments: Damage.allCases) func onlyTheStatusCountsExactly(damage: Damage) async throws {
        let (a, _, _) = try await edited(World(), damage)
        await a.stopEngine()
        #expect(try await a.store.syncStatus().unsent == damage.count)
        #expect(
            try await GraphSyncState(of: a.store, a.entry).unsent == a.store.unsentInIndex().count)
        #expect(await a.store.unsentMarkChecks == 0)
    }

    /// Nothing is written then, so that nobody waits for it.
    @Test func leavesARightIndexAlone() async throws {
        let (a, _, _) = try await edited(World())
        let transactions = await a.store.transactions
        try await a.store.mendUnsentMarks()
        #expect(await a.store.transactions == transactions)
    }

    /// It writes the whole index again, and an edit that waits for that is to know.
    @Test func isALongWrite() async throws {
        let device = try await TestDevice(InMemoryObjectStore(), TimeBox())
        try await device.addNode()
        try await device.store.hideUnsent()
        let directory = device.store.directory, isAnnounced = Shared(false)
        device.didCommit.change {
            $0 = {
                isAnnounced.change { $0 = Announcement.isMade(.longWrite, in: directory) }
            }
        }
        try await device.store.mendUnsentMarks()
        #expect(isAnnounced.value)
    }

    /// This device doesn't hold such a change, and a mark would block the upload.
    @Test(arguments: [1, 2]) func markOfAChangeThatIsOnlyNamed(mark: Int) async throws {
        let (a, _, edits) = try await edited(World())
        try await a.store.name(1_000_000, mark: mark)
        #expect(try await a.store.exactUnsentCount() == edits.count)
        try await a.store.mendUnsentMarks()
        #expect(try await a.store.unsentIDs() == edits)
        #expect(try await a.store.unsentInIndex() == a.store.unsentInTable())
        let transactions = await a.store.transactions
        try await a.store.mendUnsentMarks()
        #expect(await a.store.transactions == transactions)
    }

    /// Then the index can't be made again.
    @Test(arguments: ["TABLE change_not_sent (n)", "VIEW change_not_sent AS SELECT 1"])
    func somethingElseHasItsName(other: String) async throws {
        func isSaid(_ error: String?) -> Bool {
            error?.hasPrefix("The index change_not_sent in the graph's database") == true
                && error?.contains("(sqlite-error 1: ") == true
        }
        let world = World()
        let (a, b, edits) = try await edited(world)
        try await a.store.replaceUnsentIndex("CREATE \(other)")

        world.clock.advance(by: .seconds(86_400))
        for _ in 0..<2 {
            let error = try await a.cycle()?.error
            #expect(isSaid(error), "\(error ?? "")")
        }
        #expect(try await !a.store.syncState().isListingDue)
        try await b.cycle()
        #expect(try await b.store.changeIDs().isSuperset(of: edits))

        await #expect {
            try await a.perform(.retireThis(isForced: false))
        } throws: { isSaid("\($0)") }
        #expect(try await !a.store.syncState().isRetired)

        try await a.store.requestRepair()
        #expect(isSaid(try await a.cycle()?.error))
        #expect(try await a.store.syncState().repair == .reading)
        try await a.store.run("DROP \(other.prefix { $0 != " " }) change_not_sent")
        for _ in 0..<5 where try await a.store.syncState().repair != nil {
            #expect(try await a.cycle()?.error == nil)
            world.clock.advance(by: .seconds(40))
        }
        #expect(try await a.store.syncState().repair == nil)
        #expect(try await a.store.unsentIndexSQL() == LogSchema.unsentIndex)
    }

    /// Nothing can be checked then.
    @Test func forcedWhileSomethingElseHasItsName() async throws {
        let (a, _, _) = try await edited(World())
        try await a.store.replaceUnsentIndex("CREATE VIEW change_not_sent AS SELECT 1")
        let outcome = try await a.perform(.retireThis(isForced: true))
        #expect(try await a.store.syncState().isRetired)
        let text = outcome.text(of: a.store.directory)
        #expect(text.contains("3 changes are not sent") && text.contains("(sqlite-error 1: "), "\(text)")
        #expect(text.contains("some changes may stay unsent") && text.contains("everything else was"))
    }

    /// By them, SQLite takes the index for larger than the table, and doesn't choose it.
    @Test(arguments: Damage.allCases) func anyStatistics(damage: Damage) async throws {
        let world = World()
        let (a, b, edits) = try await edited(world, damage)
        try await a.store.avoidUnsentIndex()
        #expect(try await a.store.syncStatus().unsent == damage.count)
        #expect(try await a.store.exactUnsentCount() == damage.count)
        #expect(try await a.perform(.retireThis(isForced: false)) == .retiredThis(unsent: 0))
        try await expectSent(edits, from: a, to: b)
    }

    /// A rebuild refuses such a graph, and names the repair.
    @Test(arguments: ["", "CREATE INDEX change_not_sent ON change (n) WHERE not_sent = 2"])
    func missingIndex(other: String) async throws {
        let world = World()
        let (a, b, edits) = try await edited(world)
        try await a.store.replaceUnsentIndex(other)
        #expect(try await a.store.syncStatus().unsent == 3)
        #expect(try await a.store.exactUnsentCount() == 3)
        try await a.store.requestRepair()
        for _ in 0..<5 where try await a.store.syncState().repair != nil {
            #expect(try await a.cycle()?.error == nil)
            world.clock.advance(by: .seconds(40))
        }
        #expect(try await a.store.syncState().repair == nil)
        try await expectSent(edits, from: a, to: b)
        #expect(try await a.store.unsentIndexSQL() == LogSchema.unsentIndex)
    }
}
