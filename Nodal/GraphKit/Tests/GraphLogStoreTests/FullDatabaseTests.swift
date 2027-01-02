import Foundation
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore

/// On a full disk SQLite ends the whole transaction by itself, in any statement. What ran after that
/// as if it were still open would be written at once, such as edges without their change, which no
/// other device would ever get.
@Suite struct FullDatabaseTests {
    private static let full =
        "the disk with the graph's database is full, so this wasn't saved; free some space and try "
        + "again (disk-full, sqlite-error 13: database or disk is full)"

    /// Runs `step` with room for 0 more pages, then for 1 and so on, until it succeeds. Nothing of it
    /// may stay before.
    private func withEachRoom(
        _ store: LogStore, _ location: SourceLocation = #_sourceLocation,
        step: () async throws -> Void
    ) async throws {
        let before = try await store.state(), edges = try await store.count("edge")
        let pages = try await store.column("PRAGMA page_count")[0].int64!
        var failures: Int64 = 0
        while true {
            _ = try await store.column("PRAGMA max_page_count = \(pages + failures)")
            do {
                try await step()
                break
            } catch {
                #expect("\(error)" == Self.full, sourceLocation: location)
                failures += 1
            }
            try #require(failures < 1_000, sourceLocation: location)
            #expect(try await store.state() == before, sourceLocation: location)
            // `state` leaves out those without a change.
            #expect(try await store.count("edge") == edges, sourceLocation: location)
            #expect(try await store.count("change_part") == 0, sourceLocation: location)
        }
        _ = try await store.column("PRAGMA max_page_count = 1000000")
        // It was full in many of its statements.
        #expect(failures > 5, sourceLocation: location)
        #expect(try await store.state() != before, sourceLocation: location)
        try await store.write { try $0.setData(.inline(Data("later".utf8)), of: node(1)) }
        #expect(try await store.column("PRAGMA integrity_check") == [.text("ok")])
    }

    private static let edges = (10..<150).map { edge($0, 2, 3) }

    /// `itemCap` decides whether the change has rows of its own for its parts.
    @Test(arguments: [300, ItemReader.itemCap], [false, true])
    func anEdit(itemCap: Int, goesOn: Bool) async throws {
        let scratch = try Scratch(), store = try scratch.store("g", itemCap: itemCap)
        try await store.write { try $0.insertEdge(edge(1, 2, 3)) }
        let failed = Mutex(0)
        try await withEachRoom(store) {
            try await store.write { change in
                var errors: [String] = []
                for edge in Self.edges {
                    do {
                        try change.insertEdge(edge)
                    } catch {
                        errors.append("\(error)")
                        if !goesOn { throw error }
                    }
                }
                #expect(Set(errors).isSubset(of: [Self.full]))
                failed.withLock { $0 += errors.count }
            }
        }
        // Each later step is refused too.
        #expect(failed.withLock { $0 } > (goesOn ? Self.edges.count : -1))
        #expect(try await store.count("edge") == Self.edges.count + 1)
        try await store.expectRebuilds()
    }

    /// Every way to run a statement, for whoever catches the error in its own way.
    @Test func otherStatementsAfterIt() async throws {
        let store = try Scratch().store("g")
        try await store.expectRefusesAfterIt(Self.full)
    }

    /// The store finds where the edit began also if the first row since then wasn't written.
    @Test func aRowThatFails() async throws {
        let store = try Scratch().store("g", itemCap: 300)
        _ = try await store.column(
            """
            CREATE TEMP TRIGGER refuse BEFORE INSERT ON change_part
            BEGIN SELECT RAISE(ABORT, 'refused'); END
            """)
        try await store.write { change in
            try change.insertEdge(edge(1, 2, 3))
            #expect(throws: GraphStoreError.self) {
                try change.whole { for edge in Self.edges { try change.insertEdge(edge) } }
            }
        }
        #expect(try await store.count("edge") == 1)
        try await store.expectRebuilds()
    }

    /// Otherwise the change would be committed with what the part wrote, which its log doesn't have.
    @Test func aPartThatIsNotUndone() async throws {
        let store = try Scratch().store("g"), before = try await store.count("sync_state")
        await #expect(throws: GraphStoreError.self) { try await store.writeWithAPartThatStays() }
        #expect(try await store.count("sync_state") == before)
        try await store.write { try $0.insertEdge(edge(1, 2, 3)) }
    }

    @Test(arguments: [300, ItemReader.itemCap]) func receivedChanges(itemCap: Int) async throws {
        let scratch = try Scratch()
        let other = try scratch.store("other"), store = try scratch.store("g", itemCap: itemCap)
        for part in [Self.edges[..<20], Self.edges[20...]] {
            try await other.write { change in for edge in part { try change.insertEdge(edge) } }
        }
        try await store.write { try $0.insertEdge(edge(1, 2, 3)) }
        try await withEachRoom(store) { try await store.receiveAll(from: other) }
        #expect(try await store.count("edge") == Self.edges.count + 1)
        try await store.expectRebuilds()
    }
}

extension LogStore {
    fileprivate func writeWithAPartThatStays() async throws {
        try await transaction {
            try? db.savepoint {
                try db.run("INSERT INTO sync_state (key, value) VALUES ('part', 1)")
                try db.execute("RELEASE part")
                throw CancellationError()
            }
        }
    }

    fileprivate func expectRefusesAfterIt(_ full: String) async throws {
        let pages = try column("PRAGMA page_count")[0].int64!
        _ = try column("PRAGMA max_page_count = \(pages)")
        let insert = "INSERT INTO sync_state (key, value) VALUES"
        let before = try rows("SELECT * FROM sync_state")
        let errors = Mutex<[String]>([])
        func attempt(_ step: () throws -> Void) {
            do { try step() } catch { errors.withLock { $0.append("\(error)") } }
        }
        do {
            try await transaction {
                let cursor = try db.cursor("SELECT name FROM sqlite_schema")
                _ = try cursor.next()
                attempt { try db.run("\(insert) ('large', zeroblob(100000))") }
                attempt { try db.run("\(insert) ('run', 1)") }
                attempt { try db.run("no statement") }
                attempt { _ = try db.cursor("no statement") }
                attempt { try db.execute("\(insert) ('execute', 1)") }
                attempt { try db.savepoint { try db.run("\(insert) ('savepoint', 1)") } }
                attempt { _ = try db.row("SELECT 1") }
                attempt { _ = try cursor.next() }
                attempt { try db.immediateTransaction { try db.run("\(insert) ('another', 1)") } }
                attempt { try db.readTransaction {} }
            }
            Issue.record("it was written")
        } catch {
            #expect("\(error)" == full)
        }
        #expect(errors.withLock { $0 } == Array(repeating: full, count: 10))
        #expect(try rows("SELECT * FROM sync_state") == before)
        // The next transaction is as good as any.
        try await transaction { try db.run("\(insert) ('small', 1)") }
        #expect(try rows("SELECT * FROM sync_state").count == before.count + 1)
    }
}
