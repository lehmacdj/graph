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
    public func rebuildFromLog() async throws {
        do {
            try await makeTablesAgain()
        } catch let error as LogStoreError where (try? maintenance()) == .rebuilding {
            throw LogStoreError.rebuildUnfinished(because: "\(error)")
        }
    }

    private func makeTablesAgain() async throws {
        // Reading a long log takes a while, so it doesn't hold up writers.
        let checked = try read {
            let pages = try checkPages()
            let checked = try checkLog(after: CheckedLog(hasWrongIndex: pages.hasWrongIndex))
            // What is wrong with a change says more.
            if let error = pages.error { throw error }
            return checked
        }
        try await transaction(by: .rebuild) {
            let checked = try checkLog(after: checked)
            if try canGoOn(checked) { return }
            announceLongWrite()
            try tables.setMaintenance(.rebuilding)
            for table in ["edge", "node", "node_time", "tombstone", "data"] {
                try db.run("DELETE FROM \(table)")
            }
            try db.run(
                "UPDATE change SET state = ? WHERE state = ?",
                [ChangeState.pending.rawValue, ChangeState.applied.rawValue])
            try judgeInvalidChanges(except: checked.damaged)
        }
        if let error = await settleChanges(in: .pending, by: .rebuild).errors.first { throw error }
        try await transaction(by: .rebuild) { try tables.setMaintenance(nil) }
        announceChange()
    }

    /// Judges the changes in state 4 anew, since an older program's check may have
    /// been wrong. One that is still invalid, or damaged, stays as it is and doesn't
    /// stop the rebuild.
    ///
    /// This belongs to the transaction that empties the tables. A removal that is
    /// applied while a change is in state 4 leaves no tombstone for its tags, so if
    /// the change were judged later, what was removed would come back.
    /// - Parameter damaged: those that the check found damaged. They aren't read again,
    ///   since SQLite refuses all writes of a transaction that has met a corrupt page.
    private func judgeInvalidChanges(except damaged: Set<Int64>) throws {
        let invalid = try db.rows(
            "SELECT n FROM change WHERE state = ? ORDER BY n", [ChangeState.invalid.rawValue])
        for change in invalid.map({ $0.int(0) }) where !damaged.contains(change) {
            let verdict: OperationVerdict
            do {
                verdict = try readChange(change).1
            } catch LogStoreError.damagedChange { continue }
            switch verdict {
            case .valid(let id, let header):
                try tables.setState(.pending, of: change, header)
                try tables.dropNotices(.invalidChange, about: id.hex)
            case .waits(let id, _):
                try tables.setState(.waiting, of: change)
                try tables.dropNotices(.invalidChange, about: id.hex)
                try tables.addNotice(.upgradeNeeded, Self.changesWait)
            case .invalid, .noID: continue
            }
        }
    }

    /// Whether an interrupted rebuild can go on where it stopped. A change is applied whole or
    /// not at all, so if the tables have something of one that is still to be applied, they are
    /// damaged, and it begins again. So it does if one of their indexes is wrong, which could
    /// refuse a removal.
    private func canGoOn(_ checked: CheckedLog) throws -> Bool {
        guard !checked.hasWrongIndex, try tables.maintenance() == .rebuilding else { return false }
        return try db.row(
            """
            SELECT 1 FROM change c WHERE state = 1 AND state IN (1, 2) AND (
              EXISTS (SELECT 1 FROM edge WHERE change = c.n)
              OR EXISTS (SELECT 1 FROM node WHERE change = c.n)
              OR EXISTS (SELECT 1 FROM data WHERE change = c.n)) LIMIT 1
            """) == nil
    }

    /// Checks what applying relies on besides the changes: that the tables have no index,
    /// trigger or other definition that isn't ours, which could refuse a row, and that the
    /// clock and the notices can be read.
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
                    "\(row.text(0)) \(row.text(1))",
                    row.text(2).split(whereSeparator: \.isWhitespace)
                )
            }
        }
        let own = Dictionary(
            uniqueKeysWithValues: try definitions(expected).map { ($0.what, $0.sql) })
        for (what, sql) in try definitions(db) where own[what] != sql {
            throw LogStoreError.damagedDatabase(
                own[what] == nil
                    ? "it has something that no graph has, the \(what)"
                    : "the \(what) isn't as every graph has it",
                code: "schema-damaged")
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

    /// Has SQLite check the pages of the database, and the indexes by which changes are found.
    /// This reads all of the file, so it isn't for a write transaction, and no write of a
    /// program damages these.
    /// - Returns: why the tables can't be made again, and whether an index that emptying them
    ///   cures has other rows than its table.
    private func checkPages() throws -> (error: LogStoreError?, hasWrongIndex: Bool) {
        var hasWrongIndex = false
        for check in ["quick_check", "integrity_check(change)"] {
            // As in "wrong # of entries in index edge_slo".
            let problems = try db.rows("PRAGMA \(check)").map { $0.text(0) }.filter { $0 != "ok" }
            let others = problems.filter { problem in
                !["edge_slo", "edge_los", "edge_ols", "node_n", "data_n", "data_hash"]
                    .contains { problem.hasSuffix(" index \($0)") }
            }
            hasWrongIndex = hasWrongIndex || others.count < problems.count
            guard let found = others.first else { continue }
            // Bytes that aren't needed may be unreadable, and hide what else it would find.
            let spare = try db.rows(
                "SELECT n FROM change WHERE state IN (?, ?)",
                [ChangeState.waiting.rawValue, ChangeState.invalid.rawValue])
            for change in spare.map({ $0.int(0) }) {
                do { _ = try readChange(change) } catch LogStoreError.damagedChange {
                    return (nil, hasWrongIndex)
                }
            }
            let what = found.split(separator: "\n").joined(separator: ", ").prefix(300)
            return (
                .damagedDatabase("SQLite's check found: \(what)", code: "database-damaged"),
                hasWrongIndex
            )
        }
        return (nil, hasWrongIndex)
    }

    private struct CheckedLog {
        let hasWrongIndex: Bool
        /// The size that each change counts for when the space is checked.
        var sizes: [Int64: Int64] = [:]
        /// The changes in state 4 whose bytes can't be read or don't give their ids.
        var damaged: Set<Int64> = []
    }

    /// Checks that this program can apply every change that made the tables or
    /// is to be applied, that nothing in the tables would stop it, and that there is space
    /// for the largest. One in state 4 counts only if it is valid: nothing in another one, a
    /// damaged length included, stops the rebuild. Whoever goes on with a rebuild applies only
    /// the changes in state 1, so the others don't matter then. A row that no program writes
    /// always stops it: one with an unknown state would be left out, as would one that has
    /// bytes and is only named.
    /// - Parameter earlier: what was checked before.
    /// - Returns: the same, with what is checked now.
    private func checkLog(after earlier: CheckedLog) throws -> CheckedLog {
        var checked = earlier
        var largest: Int64 = 0
        try checkTables()
        let states: [ChangeState] =
            try canGoOn(checked) ? [.pending] : [.applied, .pending, .invalid]
        let changes = try db.rows(
            """
            SELECT n, state FROM change
            WHERE state IN (\(states.map { "\($0.rawValue)" }.joined(separator: ", ")))
              OR state NOT BETWEEN 0 AND 4 OR state = 0 AND (length IS NOT NULL OR bytes IS NOT NULL)
            ORDER BY n
            """)
        for row in changes {
            let change = row.int(0), isInvalid = row.int(1) == ChangeState.invalid.rawValue
            guard states.contains(where: { $0.rawValue == row.int(1) }) else {
                throw LogStoreError.damagedChange((try? tables.id(of: change).hex) ?? "\(change)")
            }
            if checked.sizes[change] == nil {
                do {
                    checked.sizes[change] = try sizeToApply(change, isInvalid: isInvalid)
                } catch LogStoreError.damagedChange where isInvalid {
                    checked.sizes[change] = 0
                    checked.damaged.insert(change)
                }
            }
            largest = max(largest, checked.sizes[change]!)
        }
        try checkSpace(forChangeOf: largest)
        return checked
    }

    private func sizeToApply(_ change: Int64, isInvalid: Bool) throws -> Int64 {
        let (bytes, verdict) = try readChange(change)
        switch verdict {
        case .valid: break
        case _ where isInvalid: return 0
        case .waits(let id, _): throw LogStoreError.rebuildNeedsUpgrade(id)
        case .invalid, .noID: break
        }
        return Int64(bytes.count)
    }
}
