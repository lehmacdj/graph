import Foundation
import GraphLog
import GraphStore

/// Changes that damage has taken out of the log, which no program does
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Rebuilding).
extension LogTables {
    /// Older graphs don't say `AUTOINCREMENT`, so SQLite gives the number of a lost newest change
    /// again there, and nothing can be compared. Once no such graph is left, this can go, and with
    /// it what `checkTables` leaves out of the definitions.
    func keepsNumbers() throws -> Bool {
        try db.row(
            """
            SELECT 1 FROM sqlite_schema
            WHERE type = 'table' AND name = 'change' AND sql LIKE '%AUTOINCREMENT%'
            """) != nil
    }

    /// The highest number that a row of the table ever had.
    private func highestNumber(of table: String) throws -> Int64 {
        try db.row(
            """
            SELECT max(
              coalesce((SELECT max(CAST(seq AS INTEGER)) FROM sqlite_sequence WHERE name = ?), 0),
              coalesce((SELECT max(n) FROM \(table)), 0))
            """, [table])!.int(0)
    }

    /// How many of the numbers that changes were given have no row.
    private func countNumbersWithoutChange(in changes: String = "change NOT INDEXED") throws -> Int64 {
        try highestNumber(of: "change") - db.row("SELECT count(*) FROM \(changes)")!.int(0)
    }

    private static let givenUp = "given_up"

    /// Whether the log has lost changes since a rebuild last gave some up.
    func lacksNumbers() throws -> Bool {
        guard try keepsNumbers() else { return false }
        return try givenUp() != countNumbersWithoutChange()
    }

    /// The same without reading the whole log if nothing is lost. SQLite counts by the index of the
    /// changes' names then, which can still have a change that its table has lost.
    func showsLostNumbers() throws -> Bool {
        guard try keepsNumbers(), try givenUp() != countNumbersWithoutChange(in: "change") else {
            return false
        }
        return try lacksNumbers()
    }

    private func givenUp() throws -> Int64 {
        try db.row("SELECT value FROM meta WHERE key = ?", [Self.givenUp])?[0].int64 ?? 0
    }

    /// Whether a rebuild has given up changes, and the bucket hasn't been read since.
    func isReadingAgain() throws -> Bool {
        try mode() == .synced && maintenance() == nil && !isRetired(deviceID())
            && syncState(SyncStateKey.joiningTotal) != nil
    }
}

extension LogStore {
    /// What a rebuild says if it has given up changes.
    public static let lostChanges =
        "damage took changes out of this graph's log, so what they did is missing from the graph "
        + "now. If the graph syncs, what the bucket holds of them comes back by itself. What the "
        + "bucket lacks too can come back once another device that has it repairs the bucket "
        + "(log-incomplete)"

    private static let isLost = "NOT EXISTS (SELECT 1 FROM change WHERE n = named AND state <> 0)"

    /// Whether the log has lost changes. Refuses if emptying the tables would take with it what
    /// they still show of one, or if a change that this device may have to send is gone, unless a
    /// segment names it, which then is read again.
    /// - Parameter tablesTell: whether the tables are sound and complete. Otherwise nothing is
    ///   saved by keeping them.
    /// - Parameter isUnfinished: whether they are empty already, so that nothing is refused.
    /// - Parameter obstacle: why no engine can read the bucket now, if the configuration says so.
    func checkForLostChanges(
        tablesTell: Bool, isUnfinished: Bool, obstacle: (any Error)?
    ) throws -> Bool {
        let named = try namedByTheLog()
        let shown = try? namedByTheTables()
        let inBucket = Set(
            try db.rows(
                "SELECT DISTINCT change AS named FROM segment_change WHERE \(Self.isLost)"
            ).map { $0[0] })
        // Bytes without their row are of no use, but would be in the way of others.
        let hasParts = try db.row(
            "SELECT change AS named FROM change_part WHERE \(Self.isLost) LIMIT 1") != nil
        let hasLost = try !named.isEmpty || shown?.isEmpty == false || !inBucket.isEmpty
            || hasParts || tables.lacksNumbers()
        if isUnfinished { return hasLost }
        let state = try syncState()
        let needed = tablesTell ? named.union(shown ?? []) : named
        guard state.maySync, needed.isSubset(of: inBucket) else {
            if needed.isEmpty, inBucket.isEmpty { return hasLost }
            throw LogStoreError.damagedDatabase(
                "the graph still names changes that aren't in its log", code: "log-incomplete")
        }
        if let obstacle, !inBucket.isEmpty {
            throw LogStoreError.lostChangesUnreachable(because: "\(obstacle)")
        }
        return hasLost
    }

    /// The changes that aren't in the log, and that other changes or the settings name as the one
    /// before. One that has come again has another number.
    private func namedByTheLog() throws -> Set<SQLValue> {
        var named = Set(
            try db.rows(
                """
                SELECT value AS named FROM meta WHERE key = 'previous' AND \(Self.isLost)
                """
            ).map { $0[0] })
        for change in try changesWithoutPrevious() {
            guard let previous = try header(of: change.n)?.previous,
                try db.row("SELECT 1 FROM change WHERE id = ? AND state <> 0", [previous]) == nil
            else { continue }
            named.insert(change.previous)
        }
        return named
    }

    private func changesWithoutPrevious() throws -> [(n: Int64, previous: SQLValue)] {
        try db.rows(
            """
            SELECT n, previous FROM change c WHERE previous IS NOT NULL
              AND NOT EXISTS (SELECT 1 FROM change WHERE n = c.previous)
            """
        ).map { ($0.int(0), $0[1]) }
    }

    private func header(of change: Int64) throws -> OperationHeader? {
        if case .valid(_, let header) = try readChange(change).1 { header } else { nil }
    }

    /// Those that the tables show something of. A tombstone shows nothing: it is there while its
    /// change isn't applied, and the removal makes it again.
    private func namedByTheTables() throws -> Set<SQLValue> {
        Set(
            try ["edge", "node", "data"].flatMap {
                try db.rows("SELECT DISTINCT change AS named FROM \($0) WHERE \(Self.isLost)")
            }.map { $0[0] })
    }

    /// Makes sure that nothing names a change any more that the log has lost, and that the engine
    /// reads again what the bucket has of them. This belongs to the transaction that empties the
    /// tables, and nothing else may fetch a change again: one whose removal the tables have
    /// applied already would undo that.
    func giveUpLostChanges() throws {
        for change in try changesWithoutPrevious() {
            let previous = try header(of: change.n)?.previous.map { try tables.change($0).n }
            try db.run(
                "UPDATE change SET previous = ? WHERE n = ?",
                [previous.map(SQLValue.integer) ?? .null, change.n])
        }
        // An edit names the one before it, and would fail without it.
        try db.run(
            """
            UPDATE meta SET value = (
              SELECT n FROM change WHERE device = ? AND state IN (1, 3)
              ORDER BY hlc_wall DESC, hlc_counter DESC LIMIT 1)
            WHERE key = 'previous'
              AND NOT EXISTS (SELECT 1 FROM change WHERE n = value AND state <> 0)
            """, [try tables.deviceID()])
        try db.run("DELETE FROM meta WHERE key = 'previous' AND value IS NULL")
        try db.run(
            "DELETE FROM change_part WHERE change NOT IN (SELECT n FROM change WHERE state <> 0)")
        if try tables.mode() == .synced {
            // Until the engine has listed them
            try tables.setSyncState(
                SyncStateKey.joiningTotal, try db.row("SELECT count(*) FROM segment")!.int(0))
        }
        // Those with fewer changes than positions, since damage can take the row that says where a
        // change was with the change. One with an entry that has no id is read again for nothing.
        try db.run(
            """
            DELETE FROM segment WHERE last - first + 1 > (
              SELECT count(*) FROM segment_change s JOIN change c ON c.n = s.change
              WHERE s.segment = segment.n AND c.state <> 0)
            """)
        // A complete listing finds all of this anew, and one is due without the first.
        for key in [
            SyncStateKey.lastListing, SyncStateKey.missingChanges, SyncStateKey.missingDismissed,
        ] { try tables.dropSyncState(key) }
        try tables.dropNotices(.changesMissing)
        try tables.addNotice(.changesLost, Self.lostChanges)
    }
}

extension LogTables {
    /// Records which numbers no change has, so that only what is lost later counts as lost. To be
    /// called once nothing names one of them, in the same transaction.
    func recordGivenUp() throws {
        guard try keepsNumbers() else { return }
        for table in ["change", "segment"] {
            let highest = try highestNumber(of: table)
            try db.run("DELETE FROM sqlite_sequence WHERE name = ?", [table])
            try db.run("INSERT INTO sqlite_sequence (name, seq) VALUES (?, ?)", [table, highest])
        }
        let count = try countNumbersWithoutChange()
        if count == 0 {
            try db.run("DELETE FROM meta WHERE key = ?", [Self.givenUp])
        } else {
            try setMeta(Self.givenUp, count)
        }
    }
}
