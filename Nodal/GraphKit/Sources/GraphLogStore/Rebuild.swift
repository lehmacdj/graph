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
        let checked = try read { try checkLog(except: []) }
        try await transaction(by: .rebuild) {
            _ = try checkLog(except: checked)
            if try tables.maintenance() == .rebuilding { return }
            try announceLongWrite()
            try tables.setMaintenance(.rebuilding)
            for table in ["edge", "node", "node_time", "tombstone", "data"] {
                try db.run("DELETE FROM \(table)")
            }
            try db.run(
                "UPDATE change SET state = ? WHERE state = ?",
                [ChangeState.pending.rawValue, ChangeState.applied.rawValue])
        }
        if let error = await settleChanges(in: .pending, by: .rebuild).errors.first { throw error }
        try await transaction(by: .rebuild) { try tables.setMaintenance(nil) }
        announceChange()
    }

    /// Checks that this program can apply every change that made the tables or
    /// is to be applied. Those in `checked` were checked before.
    /// - Returns: the changes that are checked now.
    private func checkLog(except checked: Set<Int64>) throws -> Set<Int64> {
        var all = checked
        var largest: Int64 = 0
        let changes = try db.rows(
            "SELECT n, length FROM change WHERE state IN (?, ?) ORDER BY n",
            [ChangeState.applied.rawValue, ChangeState.pending.rawValue])
        for row in changes {
            largest = max(largest, row.int(1))
            guard all.insert(row.int(0)).inserted else { continue }
            if case .waits(let id, _) = try readChange(row.int(0)).1 {
                throw LogStoreError.rebuildNeedsUpgrade(id)
            }
        }
        try checkSpace(forChangeOf: largest)
        return all
    }
}
