import Foundation
import GraphLog
import GraphStore

/// Making the tables again from the log
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Rebuilding).
extension LogStore {
    /// Empties the tables and applies the log again, after a bug has damaged
    /// them. If this was interrupted, calling it again finishes it, and until
    /// then the graph can't be written. It refuses before it changes anything
    /// if the log can't give every change back, also when it goes on with one
    /// that another program began. For a synced graph, the caller
    /// holds the engine lock.
    public func rebuildFromLog() async throws {
        // Reading a long log takes a while, so it doesn't hold up writers.
        let checked = try read { try checkLog(after: CheckedLog()) }
        try await transaction(by: .rebuild) {
            let checked = try checkLog(after: checked)
            if try tables.maintenance() == .rebuilding { return }
            try announceLongWrite()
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

    private struct CheckedLog {
        /// The size that each change counts for when the space is checked.
        var sizes: [Int64: Int64] = [:]
        /// The changes in state 4 whose bytes can't be read or don't give their ids.
        var damaged: Set<Int64> = []
    }

    /// Checks that this program can apply every change that made the tables or
    /// is to be applied, and that there is space for the largest. One in state 4
    /// counts only if it is valid: nothing in another one, a damaged length included,
    /// stops the rebuild. Whoever goes on with a rebuild applies only the changes in
    /// state 1, so the others don't matter then.
    /// - Parameter earlier: what was checked before.
    /// - Returns: the same, with what is checked now.
    private func checkLog(after earlier: CheckedLog) throws -> CheckedLog {
        var checked = earlier
        var largest: Int64 = 0
        let isGoingOn = try tables.maintenance() == .rebuilding
        let states: [ChangeState] = isGoingOn ? [.pending] : [.applied, .pending, .invalid]
        let changes = try db.rows(
            """
            SELECT n, state FROM change
            WHERE state IN (\(states.map { "\($0.rawValue)" }.joined(separator: ", "))) ORDER BY n
            """)
        for row in changes {
            let change = row.int(0), isInvalid = row.int(1) == ChangeState.invalid.rawValue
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
