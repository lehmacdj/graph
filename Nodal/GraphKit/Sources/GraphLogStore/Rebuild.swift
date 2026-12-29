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
        let wasUnfinished = (try? maintenance()) == .rebuilding
        do {
            try await makeTablesAgain()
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
            let isUnread = if case LogStoreError.damagedChange = error { true } else { false }
            throw LogStoreError.rebuildRefused(
                because: "\(error)",
                RebuildRefusal(
                    directory: directory.path, isUnfinished: isUnfinished, isDamage: isDamage,
                    hasLog: !isUnread && (try? read { try hasRowsOfLog() }) == true,
                    mode: try? mode(), unsent: try? read { try countUnsent() }))
        }
    }

    /// How many changes aren't uploaded, for whoever could give them up by it. SQLite's check
    /// doesn't report a row that only the index names, so either of the two counts.
    /// - Returns: nil if the check finds anything in the log.
    private func countUnsent() throws -> Int? {
        guard try isSound("integrity_check(change)") else { return nil }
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

    private func makeTablesAgain() async throws {
        // Reading a long log takes a while, so it doesn't hold up writers.
        let checked = try read {
            let found = try damage()
            var checked = try checkLog(after: CheckedLog(isDamaged: !found.isEmpty))
            checked.isDamaged = try !damage(in: found, besides: checked.damaged).isEmpty
            return checked
        }
        try await transaction(by: .rebuild) {
            // First, since reading the log again can take long too, on a busy disk.
            announceLongWrite()
            let checked = try checkLog(after: checked)
            if try canGoOn(checked) { return }
            for table in Self.emptied { try db.run("DELETE FROM \(table)") }
            // Before anything else is written. If a damaged page led to one of the log, that
            // one is free now too, which this finds, and nothing of it is saved.
            if checked.isDamaged,
                let found = try damage(in: damage(), besides: checked.damaged).first
            {
                throw LogStoreError.damagedDatabase(
                    "SQLite's check found: \(found.prefix(300))", code: "database-damaged")
            }
            try tables.setMaintenance(.rebuilding)
            try db.run(
                "UPDATE change SET state = ? WHERE state = ?",
                [ChangeState.pending.rawValue, ChangeState.applied.rawValue])
            try judgeUnappliedChanges(except: checked.damaged)
        }
        if let error = await settleChanges(in: .pending, by: .rebuild).errors.first { throw error }
        try await transaction(by: .rebuild) { try tables.setMaintenance(nil) }
        announceChange()
    }

    /// Judges the changes in state 4 anew, since an older program's check may have
    /// been wrong, and those in state 2, since this program may know them, and nothing else
    /// looks at them in a local graph. One that is still invalid, or damaged, stays as it is
    /// and doesn't stop the rebuild.
    ///
    /// This belongs to the transaction that empties the tables. A removal that is
    /// applied while a change is in state 4 leaves no tombstone for its tags, so if
    /// the change were judged later, what was removed would come back.
    /// - Parameter damaged: those that the check found damaged. They aren't read again,
    ///   since SQLite refuses all writes of a transaction that has met a corrupt page.
    private func judgeUnappliedChanges(except damaged: Set<Int64>) throws {
        let unapplied = try db.rows(
            "SELECT n, state FROM change WHERE state IN (?, ?) ORDER BY n",
            [ChangeState.waiting.rawValue, ChangeState.invalid.rawValue])
        for row in unapplied where !damaged.contains(row.int(0)) {
            let change = row.int(0)
            let verdict: OperationVerdict
            do {
                verdict = try readChange(change).1
            } catch LogStoreError.damagedChange { continue }
            switch verdict {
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

    /// What SQLite's check finds in the database: its pages, the rows, and the indexes. It
    /// reads all of the file, tables of others included, so a sound database is checked only
    /// outside of a write transaction. No write of a program can damage these.
    private func damage() throws -> [Substring] {
        do {
            return try db.rows("PRAGMA integrity_check(\(Self.mostDamage))").map { $0.text(0) }
                .flatMap { $0.split(separator: "\n") }
                .filter { $0 != "ok" && !$0.hasPrefix("*** ") }
        } catch GraphStoreError.sqlite(let code, let message, _)
            where code & 0xff == 11 /* SQLITE_CORRUPT */
        {
            // The check itself can't go on.
            return [message[...]]
        }
    }

    /// SQLite's check stops after so many problems.
    private static let mostDamage = 100_000

    /// What of the damage found counts.
    /// - Parameter invalid: the damaged changes in state 4. If there are any, what their bytes
    ///   cause by themselves doesn't count: an overflow list that breaks off in the table of the
    ///   changes, and the pages after that, which nothing uses. The same is said of a broken way
    ///   to other changes, but they are all read. A page that is used twice, and any text that
    ///   isn't known here, counts. So does a change whose bytes are in several parts and can't
    ///   be read, since SQLite's check breaks off there.
    private func damage(in lines: [Substring], besides invalid: Set<Int64>) throws -> [Substring] {
        guard !invalid.isEmpty, lines.count < Self.mostDamage else { return lines }
        let tree = try db.row("SELECT rootpage FROM sqlite_schema WHERE name = 'change'")
            .map { "\($0.int(0))" }
        return lines.filter { line in
            if line.wholeMatch(of: #/Page \d+: never used/#) != nil { return false }
            let list = line.wholeMatch(
                of: #/Tree (\d+) page \d+ cell \d+: (invalid page number|overflow list length is) .*/#)
            return list.map { String($0.1) != tree } ?? true
        }
    }

    private struct CheckedLog {
        /// Whether SQLite's check found something that could stop the rebuild, unless emptying
        /// the tables cures it.
        var isDamaged: Bool
        /// The size that each change counts for when the space is checked.
        var sizes: [Int64: Int64] = [:]
        /// The changes in state 4 whose bytes can't be read or don't give their ids.
        var damaged: Set<Int64> = []
    }

    /// Checks that this program can apply every change that made the tables or
    /// is to be applied, that nothing in the tables would stop it, and that there is space
    /// for the largest. One in state 4 counts only if it is valid: nothing in another one, a
    /// damaged length included, stops the rebuild. One in state 2 stops it only if it is
    /// damaged, since its state may be too. Whoever goes on with a rebuild applies only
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
                do {
                    checked.sizes[change] = try sizeToApply(change, in: state)
                } catch LogStoreError.damagedChange where state == .invalid {
                    checked.sizes[change] = 0
                    checked.damaged.insert(change)
                }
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
