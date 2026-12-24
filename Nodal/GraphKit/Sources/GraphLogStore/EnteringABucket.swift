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

    /// The local step of a merge: the database becomes a new device of another
    /// graph, or of another copy of its own, and a repair sends what it holds there.
    /// The configuration must follow, and then `endMerge`. Until then no engine
    /// syncs the graph. `GraphRecovery` does what comes before and after.
    /// - Parameter source: as it was when the user was asked.
    /// - Parameter key: that of the target.
    public func merge(
        into graph: GraphID, at remote: RemoteOptions, key: KeyID, from source: SyncState
    ) async throws {
        try await transaction(isFlushed: true) {
            guard try syncState().isPlace(of: source) else { throw LogStoreError.lookAgain }
            try announceLongWrite()
            try tables.enterBucket(remote.remote, graph: graph, key: key, isFirstSync: false)
            try tables.setJSON(SyncStateKey.mergeRemote, remote)
        }
        announceChange()
    }

    /// What the configuration must name before `endMerge`. Nil if no merge waits
    /// for that.
    public func pendingMerge() throws -> RemoteOptions? {
        try read { try tables.json(SyncStateKey.mergeRemote) }
    }

    /// Records that the configuration names the target, and is on stable storage.
    /// This is flushed: if the flag came back later, no engine would start.
    public func endMerge() async throws {
        try await transaction(isFlushed: true) {
            try tables.dropSyncState(SyncStateKey.mergeRemote)
        }
        announceChange()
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
        // What was said of the old id, and of the old bucket.
        try dropNotices(.retired)
        try dropSyncState(SyncStateKey.lastError)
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
    /// How many segments it has read.
    public var read: Int
    /// How many the bucket has, also those that can't be used. Nil until the
    /// engine has listed them.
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
            let read = try tables.readSegments()
            // A merged segment counts as those that it lists once it is read.
            let total = try tables.syncState(SyncStateKey.joiningTotal)?.int64
                .map { max(Int($0), read) }
            return HistoryProgress(read: read, total: total)
        }
    }

    /// Records for `historyProgress` how many segments there are, if this is a new
    /// device that still reads the history. For the moment after a listing.
    public func recordJoiningTotal() async throws {
        let total: Int64? = try read {
            guard try tables.maintenance() == .joining else { return nil }
            let unread = try db.row("SELECT count(*) FROM temp.listed WHERE state <> 1")!.int(0)
            let total = Int64(try tables.readSegments()) + unread
            return try tables.syncState(SyncStateKey.joiningTotal)?.int64 == total ? nil : total
        }
        guard let total else { return }
        try await transaction(by: .engine) {
            try tables.setSyncState(SyncStateKey.joiningTotal, total)
        }
        announceChange()
    }
}

extension LogTables {
    fileprivate func readSegments() throws -> Int {
        Int(try db.row("SELECT count(*) FROM main.segment")!.int(0))
    }
}
