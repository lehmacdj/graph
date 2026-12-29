import Foundation
import GraphLog
import GraphStore

/// Making the tables again from the log
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Rebuilding).
extension LogStore {
    /// Empties the tables and applies the log again, after a bug has damaged
    /// them. If this was interrupted, calling it again finishes it, and until
    /// then the graph can't be written. It refuses before it changes anything
    /// if the log can't give every change back, or if something in the database would stop
    /// it halfway, also when it goes on with one that another program began. For a synced
    /// graph, the caller holds the engine lock.
    /// - Returns: the changes that the tables named and the log had lost already, if damage in
    ///   the tables made it empty them all the same. Nothing names them any more.
    @discardableResult
    public func rebuildFromLog() async throws -> [String] {
        let wasUnfinished = (try? maintenance()) == .rebuilding
        do {
            return try await makeTablesAgain()
        } catch where error is LogStoreError || error is GraphStoreError {
            var error = error
            if case GraphStoreError.sqlite(let code, let message, _) = error,
                code & 0xff == 11 /* SQLITE_CORRUPT */
            {
                error = LogStoreError.damagedDatabase(
                    "SQLite can't read it: \(message)", code: "database-damaged")
            }
            let isUnfinished = ((try? maintenance()) ?? (wasUnfinished ? .rebuilding : nil))
                == .rebuilding
            let isDamage =
                switch error {
                case LogStoreError.damagedDatabase, LogStoreError.damagedChange: true
                default: false
                }
            let isForeign = if case LogStoreError.foreignDefinition = error { true } else { false }
            guard isUnfinished || isDamage || isForeign else { throw error }
            let holds: String? =
                switch error {
                case LogStoreError.damagedChange: nil
                case LogStoreError.damagedDatabase(_, code: "log-incomplete"):
                    "it may still show what its log has lost"
                default:
                    (try? read { try hasRowsOfLog() }) == true
                        ? "the newest edits are most likely still in it" : nil
                }
            throw LogStoreError.rebuildRefused(
                because: "\(error)",
                RebuildRefusal(
                    directory: directory.path, isUnfinished: isUnfinished, isDamage: isDamage,
                    holds: holds, mode: try? mode(), unsent: try? read { try countUnsent() }))
        }
    }

    /// How many changes aren't uploaded, for whoever could give them up by it. SQLite's check
    /// doesn't report a row that only the index names, so either of the two counts.
    /// - Returns: nil if the check finds anything in the log, or if the bucket may lack changes
    ///   that were sent: a repair hasn't ended, or a listing showed it.
    private func countUnsent() throws -> Int? {
        guard try isSound("integrity_check(change)"), try tables.repairStage() == nil,
            try recordedMissingChanges().held == 0
        else { return nil }
        return Int(
            try db.row(
                """
                SELECT count(*) FROM (
                  SELECT n FROM change NOT INDEXED WHERE not_sent <> 0
                  UNION SELECT n FROM change INDEXED BY change_not_sent WHERE not_sent = 1)
                """)!.int(0))
    }

    /// Whether the rows of the log seem to be there, whatever its indexes say besides.
    private func hasRowsOfLog() throws -> Bool {
        guard try isSound("quick_check(change)"), try isSound("quick_check(change_part)") else {
            return false
        }
        return try db.row(
            """
            SELECT (SELECT count(*) FROM change NOT INDEXED)
              >= (SELECT count(*) FROM change INDEXED BY sqlite_autoindex_change_1)
            """)!.int(0) == 1
    }

    private func isSound(_ check: String) throws -> Bool {
        try db.rows("PRAGMA \(check)").map { $0.text(0) } == ["ok"]
    }

    /// The tables that a rebuild empties.
    private static let emptied = ["edge", "node", "node_time", "tombstone", "data"]

    private func makeTablesAgain() async throws -> [String] {
        // Reading a long log takes a while, so it doesn't hold up writers.
        let (checked, lost) = try read {
            let checked = try checkLog(after: CheckedLog(isDamaged: damage() != nil))
            return (checked, try lostChanges(checked))
        }
        try await transaction(by: .rebuild) {
            // First, since reading the log again can take long too, on a busy disk.
            announceLongWrite()
            let checked = try checkLog(after: checked)
            if try canGoOn(checked) { return }
            for table in Self.emptied { try db.run("DELETE FROM \(table)") }
            // Before anything else is written. If a damaged page led to one of the log, that
            // one is free now too, which this finds, and nothing of it is saved.
            if checked.isDamaged, let found = try damage() {
                throw LogStoreError.damagedDatabase(
                    "SQLite's check found: \(found.prefix(300))", code: "database-damaged")
            }
            try tables.setMaintenance(.rebuilding)
            try db.run(
                "UPDATE change SET state = ? WHERE state = ?",
                [ChangeState.pending.rawValue, ChangeState.applied.rawValue])
            try judgeUnappliedChanges()
        }
        if let error = await settleChanges(in: .pending, by: .rebuild).errors.first { throw error }
        try await transaction(by: .rebuild) {
            try tables.setMaintenance(nil)
            // In a local graph, nothing else drops it.
            if try !tables.hasChangesThatWaitForAnUpdate() {
                try tables.dropNotices(.upgradeNeeded, about: Self.changesWait)
            }
        }
        announceChange()
        return lost
    }

    /// Refuses if the log has lost changes: what the tables still say of them would go. No
    /// program deletes a change, so this needs no second look under the lock.
    /// - Returns: those that the tables name, if the tables are emptied anyway because they are
    ///   damaged themselves.
    private func lostChanges(_ checked: CheckedLog) throws -> [String] {
        func refuse(_ what: String) -> LogStoreError {
            .damagedDatabase("\(what), so the log has lost changes", code: "log-incomplete")
        }
        for (what, condition) in [
            (
                "the numbers of the log's changes aren't those from 1 on",
                """
                (SELECT min(n) AS first, max(n) AS last, count(*) AS count FROM change NOT INDEXED)
                WHERE first <> 1 OR last <> count
                """
            ),
            (
                "the newest change of this device isn't in the log",
                """
                meta WHERE key = 'previous' AND (typeof(value) <> 'integer'
                  OR NOT EXISTS (SELECT 1 FROM change WHERE n = value AND state <> 0))
                """
            ),
            (
                "a change names a previous one that isn't in the log",
                """
                change c WHERE previous IS NOT NULL
                  AND NOT EXISTS (SELECT 1 FROM change WHERE n = c.previous)
                """
            ),
        ] where try db.row("SELECT 1 FROM \(condition) LIMIT 1") != nil {
            throw refuse(what)
        }
        let isEmptied = try checked.isDamaged
            || tables.maintenance() == .rebuilding && !canGoOn(checked)
        var lost: Set<Int64> = []
        for table in ["edge", "node", "data", "tombstone"] {
            // A removal can come before what it removes.
            let state = table == "tombstone" ? "" : "AND state <> 0"
            let named = """
                SELECT DISTINCT change FROM \(table) t
                WHERE NOT EXISTS (SELECT 1 FROM change WHERE n = t.change \(state))
                """
            if isEmptied {
                lost.formUnion(((try? db.rows(named)) ?? []).compactMap { $0[0].int64 })
            } else if try db.row("\(named) LIMIT 1") != nil {
                throw refuse("the table \(table) names a change that isn't in the log")
            }
        }
        return lost.sorted().map { (try? tables.id(of: $0).hex) ?? "number \($0)" }
    }

    /// Judges the changes in state 4 anew, since an older program's check may have
    /// been wrong, and those in state 2, since this program may know them, and nothing else
    /// looks at them in a local graph. One that is still invalid, or unknown, stays as it is.
    ///
    /// This belongs to the transaction that empties the tables. A removal that is
    /// applied while a change is in state 4 leaves no tombstone for its tags, so if
    /// the change were judged later, what was removed would come back.
    private func judgeUnappliedChanges() throws {
        let unapplied = try db.rows(
            "SELECT n, state FROM change WHERE state IN (?, ?) ORDER BY n",
            [ChangeState.waiting.rawValue, ChangeState.invalid.rawValue])
        for row in unapplied {
            let change = row.int(0)
            switch try readChange(change).1 {
            case .valid(let id, let header):
                try tables.setState(.pending, of: change, header)
                try tables.dropNotices(.invalidChange, about: id.hex)
            case .waits(let id, _) where row.int(1) == ChangeState.invalid.rawValue:
                try tables.setState(.waiting, of: change)
                try tables.dropNotices(.invalidChange, about: id.hex)
                try tables.addNotice(.upgradeNeeded, Self.changesWait)
            case .waits, .invalid, .noID: continue
            }
        }
    }

    /// Whether an interrupted rebuild can go on where it stopped. A change is applied whole or
    /// not at all, so if the tables have something of one that is still to be applied, they are
    /// damaged, and it begins again. So it does if SQLite's check found something, which
    /// emptying the tables can cure.
    private func canGoOn(_ checked: CheckedLog) throws -> Bool {
        guard !checked.isDamaged, try tables.maintenance() == .rebuilding else { return false }
        return try db.row(
            """
            SELECT 1 FROM change c WHERE state = 1 AND state IN (1, 2) AND (
              EXISTS (SELECT 1 FROM edge WHERE change = c.n)
              OR EXISTS (SELECT 1 FROM node WHERE change = c.n)
              OR EXISTS (SELECT 1 FROM data WHERE change = c.n)) LIMIT 1
            """) == nil
    }

    /// Checks what applying relies on besides the changes: that the tables are there and have
    /// no index, trigger or other definition that isn't ours, which could refuse a row, and
    /// that the clock and the notices can be read.
    private func checkTables() throws {
        let expected = try SQLiteConnection(path: ":memory:", create: true)
        try expected.execute(LogSchema.sql)
        func definitions(_ db: SQLiteConnection) throws -> [(what: String, sql: [Substring])] {
            // Tables of others don't matter, nor do their indexes.
            try db.rows(
                """
                SELECT type, name, sql FROM sqlite_schema WHERE sql IS NOT NULL
                  AND tbl_name COLLATE NOCASE IN (\(Self.ownTables))
                """
            ).map { row in
                (
                    "\(row.text(0)) \(String(reflecting: row.text(1)))",
                    row.text(2).split(whereSeparator: \.isWhitespace)
                )
            }
        }
        let own = Dictionary(
            uniqueKeysWithValues: try definitions(expected).map { ($0.what, $0.sql) })
        let actual = try definitions(db)
        for (what, sql) in actual where own[what] != sql {
            throw own[what] == nil
                ? LogStoreError.foreignDefinition(what)
                : .damagedDatabase(
                    "the \(what) isn't as every graph has it", code: "schema-damaged")
        }
        // A table rather than its indexes
        if let missing = Set(own.keys).subtracting(actual.map(\.what)).max() {
            throw LogStoreError.damagedDatabase(
                "the \(missing) is missing", code: "schema-damaged")
        }
        do {
            _ = try tables.clock()
        } catch GraphStoreError.missingMetadata(let key) {
            throw LogStoreError.damagedDatabase(
                "its setting \(key) is missing or isn't valid", code: "invalid-row")
        }
        _ = try tables.notices()
    }

    /// The tables that a rebuild reads or writes.
    private static let ownTables = [
        "meta", "change", "change_part", "edge", "node", "node_time", "tombstone", "data",
        "sync_state",
    ].map { "'\($0)'" }.joined(separator: ", ")

    /// The first that SQLite's check finds in the database: its pages, the rows, and the
    /// indexes. It reads all of the file, tables of others included, so a sound database is
    /// checked only outside of a write transaction. No write of a program can damage these.
    private func damage() throws -> Substring? {
        do {
            return try db.rows("PRAGMA integrity_check(1)")
                .flatMap { $0.text(0).split(separator: "\n") }
                .first { $0 != "ok" && !$0.hasPrefix("*** ") }
        } catch GraphStoreError.sqlite(let code, let message, _)
            where code & 0xff == 11 /* SQLITE_CORRUPT */
        {
            // The check itself can't go on.
            return message[...]
        }
    }

    private struct CheckedLog {
        /// Whether SQLite's check found something, which stops the rebuild unless emptying the
        /// tables cures it.
        let isDamaged: Bool
        /// The size that each change counts for when the space is checked.
        var sizes: [Int64: Int64] = [:]
    }

    /// Checks that this program can apply every change that made the tables or
    /// is to be applied, that nothing in the tables would stop it, and that there is space
    /// for the largest. One that waits or is invalid stops it only if it is damaged, since its
    /// state may be too, and counts for the space only if it is valid. Whoever goes on with a
    /// rebuild applies only the changes in state 1, so the others don't matter then. A row that no program writes
    /// always stops it: one with an unknown state would be left out, as would one that has
    /// bytes and is only named.
    /// - Parameter earlier: what was checked before.
    /// - Returns: the same, with what is checked now.
    private func checkLog(after earlier: CheckedLog) throws -> CheckedLog {
        var checked = earlier
        var largest: Int64 = 0
        try checkTables()
        let states: [ChangeState] =
            try canGoOn(checked) ? [.pending] : [.applied, .pending, .waiting, .invalid]
        let changes = try db.rows(
            """
            SELECT n, state FROM change
            WHERE state IN (\(states.map { "\($0.rawValue)" }.joined(separator: ", ")))
              OR state NOT BETWEEN 0 AND 4 OR state = 0 AND (length IS NOT NULL OR bytes IS NOT NULL)
            ORDER BY n
            """)
        for row in changes {
            let change = row.int(0)
            guard let state = states.first(where: { $0.rawValue == row.int(1) }) else {
                throw LogStoreError.damagedChange((try? tables.id(of: change).hex) ?? "\(change)")
            }
            if checked.sizes[change] == nil {
                checked.sizes[change] = try sizeToApply(change, in: state)
            }
            largest = max(largest, checked.sizes[change]!)
        }
        try checkSpace(forChangeOf: largest)
        return checked
    }

    private func sizeToApply(_ change: Int64, in state: ChangeState) throws -> Int64 {
        let (bytes, verdict) = try readChange(change)
        switch verdict {
        case .valid: break
        case _ where [.waiting, .invalid].contains(state): return 0
        case .waits(let id, _): throw LogStoreError.rebuildNeedsUpgrade(id)
        case .invalid, .noID: break
        }
        return Int64(bytes.count)
    }
}
