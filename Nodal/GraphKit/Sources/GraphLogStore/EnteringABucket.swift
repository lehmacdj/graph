import Foundation
import GraphEncryption
import GraphStore

/// How a database begins to sync with a place in object storage
/// (docs/storage-sync-next/local-database.md, Modes).
extension LogStore {
    /// Makes a local graph synced. Then the engine makes the first-sync check, and
    /// its repair sends everything. `SyncSetup.add` does what comes before.
    /// - Parameter key: that of the graph, which must be stored already.
    /// - Returns: false if the graph is synced already. Then nothing changes.
    public func switchToSynced(with remote: SyncRemote, key: KeyID) async throws -> Bool {
        let isSwitched = try await transaction(isFlushed: true) {
            guard try tables.mode() == .local else { return false }
            try announceLongWrite()
            try tables.enterBucket(
                remote, graph: try tables.graphID(), key: key, isFirstSync: true)
            return true
        }
        if isSwitched { announceChange() }
        return isSwitched
    }

    /// Records that the graph's place in the bucket is this device's own. This is
    /// flushed: if the flag came back after the bucket has lost its directory, it
    /// would stop the graph.
    public func endFirstSync() async throws {
        try await transaction(by: .engine, isFlushed: true) {
            try tables.dropSyncState(SyncStateKey.firstSyncPending)
        }
        announceChange()
    }
}

extension LogTables {
    /// The local step of a switch to synced and of a merge: the database becomes a
    /// new device of this graph in this bucket, which a repair then fills. The
    /// transaction must be flushed.
    /// - Parameter isFirstSync: whether the place must turn out to be empty. For a
    ///   merge, a check has found the graph there.
    func enterBucket(
        _ remote: SyncRemote, graph: GraphID, key: KeyID, isFirstSync: Bool
    ) throws {
        try setMeta("graph_id", graph)
        try setMeta("mode", LogStore.Mode.synced.rawValue)
        // Another copy of the database may have the old id. This also makes the
        // new one the only one that can have written it into a directory.
        try setMeta("device_id", DeviceID.random())
        try setSyncState(SyncStateKey.key, key.hex)
        if isFirstSync {
            try setSyncState(SyncStateKey.firstSyncPending, 1)
        } else {
            try dropSyncState(SyncStateKey.firstSyncPending)
        }
        try forgetBucket(for: remote)
    }
}

/// How far a new device has read the graph's history.
public struct HistoryProgress: Sendable, Equatable, CustomStringConvertible {
    /// Segments that are done.
    public var read: Int
    /// Those and the ones that are known to be left. It grows while the bucket is
    /// listed. Nil if only the program that runs the engine knows it.
    public var total: Int?

    public var description: String {
        func text(_ number: Int) -> String {
            number.formatted(.number.locale(Locale(identifier: "en_US")))
        }
        return "Reading the history: \(text(read))\(total.map { " of \(text($0))" } ?? "") segments. "
            + "The graph is incomplete until this is done."
    }
}

extension LogStore {
    /// Nil if this isn't a new device that still reads the history. `changes()`
    /// yields whenever this has changed.
    public func historyProgress() throws -> HistoryProgress? {
        try read {
            guard try tables.maintenance() == .joining else { return nil }
            func count(_ rows: String) throws -> Int {
                Int(try db.row("SELECT count(*) FROM \(rows)")!.int(0))
            }
            let read = try count("main.segment")
            guard try count("temp.sqlite_schema WHERE name = 'listed'") > 0 else {
                return HistoryProgress(read: read)
            }
            // Those that can't be used are done too.
            let done = read + (try count("temp.listed WHERE state IN (2, 3)"))
            return HistoryProgress(
                read: done, total: done + (try count("temp.listed WHERE state = 0")))
        }
    }
}
