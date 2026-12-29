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
            let isLogDamaged = if case LogStoreError.damagedChange = error { true } else { false }
            throw LogStoreError.rebuildRefused(
                because: "\(error)",
                RebuildRefusal(
                    directory: directory.path, isUnfinished: isUnfinished, isDamage: isDamage,
                    isLogDamaged: isLogDamaged, mode: try? mode(),
                    unsent: try? read { try countUnsentInTable() },
                    unreadable: isDamage && !isLogDamaged
                        ? (try? read { try unreadableSpareChanges() }) ?? [] : []))
        }
    }

    /// How many changes aren't uploaded, for whoever could give them up by it: not from the
    /// index of them, which may be what is damaged.
    /// - Returns: nil if SQLite's check finds damage in the table itself.
    private func countUnsentInTable() throws -> Int? {
        let indexes = ["change_open", "change_not_sent", "sqlite_autoindex_change_1"]
        let isCertain = try db.rows("PRAGMA integrity_check(change)").allSatisfy { row in
            row.text(0) == "ok" || indexes.contains { row.text(0).hasSuffix(" index \($0)") }
        }
        guard isCertain else { return nil }
        return Int(
            try db.row("SELECT count(*) FROM change NOT INDEXED WHERE not_sent <> 0")!.int(0))
    }

    /// The tables that a rebuild empties.
    private static let emptied = ["edge", "node", "node_time", "tombstone", "data"]

    private func makeTablesAgain() async throws {
        // Reading a long log takes a while, so it doesn't hold up writers.
        let checked = try read {
            let found = try damage()
            let hasUnreadable = try !found.isEmpty && !unreadableSpareChanges().isEmpty
            let isDamaged = try !damage(in: found, besidesUnreadable: hasUnreadable).isEmpty
            return try checkLog(
                after: CheckedLog(isDamaged: isDamaged, hasUnreadable: hasUnreadable))
        }
        try await transaction(by: .rebuild) {
            // First, since reading the log again can take long too, on a busy disk.
            announceLongWrite()
            let checked = try checkLog(after: checked)
            if try canGoOn(checked) { return }
            for table in Self.emptied { try db.run("DELETE FROM \(table)") }
            if checked.isDamaged { try makeIndexesOfLogAgain() }
            // Before anything else is written. If a damaged page led to one of the log, that
            // one is free now too, which this finds, and nothing of it is saved.
            if checked.isDamaged,
                let found = try damage(
                    in: damage(), besidesUnreadable: checked.hasUnreadable
                ).first
            {
                throw LogStoreError.damagedDatabase(
                    "SQLite's check found: \(found.prefix(300))", code: "database-damaged")
            }
            try tables.setMaintenance(.rebuilding)
            try db.run(
                "UPDATE change SET state = ? WHERE state = ?",
                [ChangeState.pending.rawValue, ChangeState.applied.rawValue])
            try judgeInvalidChanges(except: checked.damaged)
        }
        if let error = await settleChanges(in: .pending, by: .rebuild).errors.first { throw error }
        try await transaction(by: .rebuild) { try tables.setMaintenance(nil) }
        announceChange()
    }

    /// Those that say in which order changes are applied, and which aren't sent. Their damage
    /// is cured like that of the tables, since the log itself has all that they say.
    private func makeIndexesOfLogAgain() throws {
        let indexes = try db.rows(
            """
            SELECT name FROM sqlite_schema
            WHERE type = 'index' AND name IN ('change_open', 'change_not_sent')
            """)
        for index in indexes { try db.run("REINDEX \(index.text(0))") }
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
        // Without an index, applying only takes longer.
        if let missing = Set(own.keys).subtracting(actual.map(\.what)).sorted()
            .first(where: { $0.hasPrefix("table ") })
        {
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
    /// - Parameter besidesUnreadable: whether to leave out what bytes of a change that can't be
    ///   read cause by themselves: an overflow list that breaks off in the table of the changes,
    ///   and the pages after that, which nothing uses. The same is said of a broken way to other
    ///   changes, but they are all read. A page that is used twice, and any text that isn't
    ///   known here, counts. So does a change whose bytes are in several parts and can't be
    ///   read, since SQLite's check breaks off there.
    private func damage(in lines: [Substring], besidesUnreadable: Bool) throws -> [Substring] {
        guard besidesUnreadable, lines.count < Self.mostDamage else { return lines }
        let tree = try db.row("SELECT rootpage FROM sqlite_schema WHERE name = 'change'")
            .map { "\($0.int(0))" }
        return lines.filter { line in
            if line.wholeMatch(of: #/Page \d+: never used/#) != nil { return false }
            let list = line.wholeMatch(
                of: #/Tree (\d+) page \d+ cell \d+: (invalid page number|overflow list length is) .*/#)
            return list.map { String($0.1) != tree } ?? true
        }
    }

    /// The changes that wait or are invalid whose bytes SQLite can't read. They aren't needed.
    private func unreadableSpareChanges() throws -> [RebuildRefusal.Unreadable] {
        let spare = try db.rows(
            "SELECT n, id, not_sent FROM change NOT INDEXED WHERE state IN (?, ?)",
            [ChangeState.waiting.rawValue, ChangeState.invalid.rawValue])
        return try spare.compactMap { row in
            do {
                if let bytes = try tables.bytes(of: row.int(0)) { _ = try LogOperation.read(bytes) }
                return nil
            } catch GraphStoreError.sqlite(let code, _, _) where code & 0xff == 11 {
                let id = row[1].blob.flatMap(ChangeID.init(bytes:))
                return .init(change: id?.hex ?? "\(row.int(0))", isSent: row.int(2) == 0)
            } catch is LogStoreError {
                return nil
            }
        }
    }

    private struct CheckedLog {
        /// Whether SQLite's check found something that could stop the rebuild, unless emptying
        /// the tables cures it.
        let isDamaged: Bool
        /// Whether it can find something that doesn't (see `damage`).
        let hasUnreadable: Bool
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
