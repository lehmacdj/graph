import Foundation
import GraphEncryption
import GraphStore

/// How a database begins to sync with a place in object storage
/// (docs/storage-sync/local-database.md, Modes).
extension LogStore {
    /// Makes a local graph synced. Then the engine makes the first-sync check, and
    /// its repair sends everything. `SyncSetup.add` does what comes before.
    /// - Parameter key: that of the graph, which must be stored already.
    /// - Returns: false if the graph is synced already. Then nothing changes.
    public func switchToSynced(with remote: SyncRemote, key: KeyID) async throws -> Bool {
        let isSwitched = try await transaction(isFlushed: true) {
            guard try tables.mode() == .local else { return false }
            announceLongWrite()
            try tables.enterBucket(
                remote, graph: try tables.graphID(), key: key, isFirstSync: true)
            return true
        }
        if isSwitched { announceChange() }
        return isSwitched
    }

    /// The step of a move or a merge (docs/storage-sync/rebuilding-and-recovery.md, The place
    /// of a graph). It takes the database to its new place, which a repair then fills. Nothing
    /// happens if the database isn't at the origin any more, as after an earlier call that was
    /// interrupted, or if it is another device's. Nor if it is still joining, as a backup from
    /// before the request can be: at the new place, it would count as complete once it has read
    /// that, and what it lacks of the old one would be missing without a word.
    ///
    /// When this returns, whatever the database says of its place is on stable storage, so the
    /// request can go.
    /// - Parameter key: that of the target of a merge, for which the database becomes a new
    ///   device. Nil for a move.
    public func go(
        to remote: SyncRemote, of graph: GraphID, key: KeyID?, from origin: GraphPlace,
        as device: DeviceID
    ) async throws {
        // Also during a rebuild, which goes on afterwards.
        let hasGone = try await transaction(by: .request, isFlushed: true) {
            let state = try syncState()
            guard state.place == origin, state.device == device, state.maintenance != .joining else {
                // SQLite flushes only what it writes, and with it all that came before.
                try tables.setSyncState(SyncStateKey.flush, 1)
                try tables.dropSyncState(SyncStateKey.flush)
                return false
            }
            announceLongWrite()
            // The new place may lack them. Before the commit, so that a crash can't leave one out of
            // the backup there. An older version can have asked for this without doing so. The repair
            // marks those that it finds.
            try blobs.markNoneAsInBucket()
            if let key {
                try tables.enterBucket(remote, graph: graph, key: key, isFirstSync: false)
            } else {
                try tables.forgetBucket(for: remote)
                // It is about the old bucket.
                try tables.dropLastError()
            }
            return true
        }
        if hasGone {
            // The new place may have no engine, which would delete them once nobody wants them.
            for file in blobs.downloads() { unlink(file.path) }
            announceChange()
        }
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
    /// What a switch to synced and a merge do: the database becomes a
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
        try takeNewID()
        try setSyncState(SyncStateKey.key, key.hex)
        if isFirstSync {
            try setSyncState(SyncStateKey.firstSyncPending, 1)
        } else {
            try dropSyncState(SyncStateKey.firstSyncPending)
        }
        try forgetBucket(for: remote)
    }
}

/// How far a new device has read the graph's history, or one that reads it again for the changes
/// that its log has lost.
public struct HistoryProgress: Sendable, Equatable, CustomStringConvertible {
    /// How many segments it has read.
    public var read: Int
    /// How many the bucket has, also those that can't be used. Nil until the
    /// engine has listed them.
    public var total: Int?

    /// Nil until the engine has listed the segments.
    public var percent: Int? { total.flatMap { $0 == 0 ? nil : 100 * read / $0 } }

    public var description: String {
        func text(_ number: Int) -> String {
            number.formatted(.number.locale(Locale(identifier: "en_US")))
        }
        return "Reading the history: \(text(read))\(total.map { " of \(text($0))" } ?? "") segments"
    }
}

extension LogStore {
    /// Nil unless this device still reads the history. `changes()` yields whenever this has
    /// changed.
    public func historyProgress() throws -> HistoryProgress? {
        try read {
            guard try tables.isReadingHistory() else { return nil }
            let read = try tables.readSegments()
            // More can have come since that listing.
            let total = try tables.syncState(SyncStateKey.joiningTotal)?.int64
                .map { max(Int($0), read) }
            return HistoryProgress(read: read, total: total)
        }
    }

    /// Records for `historyProgress` how many segments there are. For the moment after a listing.
    public func recordJoiningTotal() async throws {
        let total: Int64? = try read {
            guard try tables.isReadingHistory() else { return nil }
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
    fileprivate func isReadingHistory() throws -> Bool {
        try maintenance() == .joining || isReadingAgain()
    }

    fileprivate func readSegments() throws -> Int {
        Int(try db.row("SELECT count(*) FROM main.segment")!.int(0))
    }
}
