import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// How far a repair of the bucket is, as `sync_state.repair` says it.
public enum RepairStage: Int64, Sendable {
    /// It isn't known yet what the bucket lacks. Until then nothing is sent.
    case reading = 1
    /// What the bucket lacks is marked as not sent, and is being sent.
    case sending = 2
}

/// Asking for a repair of the bucket, and what the engine records of it
/// (docs/storage-sync-next/rebuilding-and-recovery.md, The repair).
extension LogStore {
    /// Asks the engine to put back into the bucket what this device holds and
    /// the bucket lacks. This doesn't need the engine lock. If the graph synced
    /// with another bucket before, it moves to this one. The repair is done when
    /// `syncState().repair` is nil again.
    ///
    /// A paused graph is for the caller to refuse, since only the configuration
    /// knows of that.
    /// - Parameter remote: what the graph's configuration names now.
    public func requestRepair(of remote: SyncRemote) async throws {
        try await transaction {
            guard try tables.mode() == .synced else { throw LogStoreError.notSynced }
            guard try !tables.isRetired(try tables.deviceID()) else {
                throw LogStoreError.retiredDevice
            }
            try tables.setSyncState(SyncStateKey.repair, RepairStage.reading.rawValue)
            try tables.setRemote(SyncStateKey.repairRemote, remote)
        }
        announceChange()
    }

    /// Leaves the bucket that the graph synced with for this one, if the user
    /// asked for a repair of this one.
    public func moveToRequestedRemote(_ remote: SyncRemote) async throws {
        try await transaction(by: .engine, isFlushed: true) {
            guard try tables.repairStage() != nil,
                try tables.remote(SyncStateKey.repairRemote) == remote,
                try tables.remote(SyncStateKey.remote) != remote
            else { return }
            try announceLongWrite()
            try tables.forgetBucket(for: remote)
        }
        announceChange()
    }

    /// Marks every change that this device holds as not sent if no listed segment
    /// holds it, whoever wrote it, and the others as sent. Only for the moment
    /// after a listing of all logs whose segments have all been read.
    public func markWhatTheBucketLacks() async throws {
        try await transaction(by: .engine) {
            guard try tables.repairStage() == .reading else { return }
            // All in one transaction, which takes a while for a long log.
            try announceLongWrite()
            try db.run(
                """
                UPDATE change SET not_sent = 0
                WHERE not_sent = 1 AND n IN (SELECT change FROM segment_change)
                """)
            try db.run(
                """
                UPDATE change SET not_sent = 1 WHERE not_sent = 0 AND state <> 0
                  AND n NOT IN (SELECT change FROM segment_change)
                """)
            if try tables.hasChangesThatWaitForAnUpdate() {
                try tables.setSyncState(SyncStateKey.repairUnread, 1)
            } else {
                try tables.dropSyncState(SyncStateKey.repairUnread)
            }
            try tables.setSyncState(SyncStateKey.repair, RepairStage.sending.rawValue)
        }
        announceChange()
    }

    /// Marks changes as not sent whose files can't be uploaded, or which are too
    /// damaged to say which files they need. So the engine goes on trying, and a
    /// notice names each of them until it succeeds, also after the repair.
    /// - Returns: how many weren't marked before.
    public func markAsNotSent(_ changes: [Int64]) async throws -> Int {
        if changes.isEmpty { return 0 }
        let marked = try await transaction(by: .engine) {
            try changes.reduce(0) { marked, change in
                try db.run(
                    "UPDATE change SET not_sent = 1 WHERE n = ? AND not_sent = 0", [change])
                return marked + db.changes
            }
        }
        announceChange()
        return marked
    }

    /// How many changes up to this one aren't sent, without some.
    public func unsentCount(
        through newest: Int64, except changes: Set<Int64> = []
    ) throws -> Int {
        try read {
            let numbers = "[\(changes.map(String.init).joined(separator: ","))]"
            return Int(try db.row(
                """
                SELECT count(*) FROM change WHERE not_sent = 1 AND n <= ?
                  AND n NOT IN (SELECT value FROM json_each(?))
                """, [newest, numbers])!.int(0))
        }
    }

    /// Ends a repair, unless the user has asked for another one meanwhile.
    /// - Parameter found: files that the bucket has.
    /// - Parameter missing: files that changes name and that neither this device
    ///   nor the bucket has.
    /// - Parameter readAll: whether it could tell which files each change needs.
    /// - Returns: how many files of current versions are missing in both places,
    ///   or nil if the repair begins again.
    public func finishRepair(
        found: Set<ContentHash>, missing: Set<ContentHash>, readAll: Bool
    ) async throws -> Int? {
        let count: Int? = try await transaction(by: .engine) {
            guard try tables.repairStage() == .sending else { return nil }
            let files = try tables.missingFiles().subtracting(found).union(missing)
            try tables.setMissingFiles(files)
            if readAll {
                try tables.dropSyncState(SyncStateKey.repairUnread)
                try tables.dropNotices(.repairAgain)
            }
            // The marks may have settled what an upload before them had held back.
            if try db.row("SELECT 1 FROM change WHERE not_sent = 1 LIMIT 1") == nil {
                try tables.dropNotices(.uploadBlocked)
            }
            try tables.dropSyncState(SyncStateKey.repair)
            try tables.dropSyncState(SyncStateKey.repairRemote)
            return try files.filter {
                try db.row(
                    "SELECT 1 FROM data WHERE hash = ? AND inline IS NULL LIMIT 1", [$0]) != nil
            }.count
        }
        announceChange()
        return count
    }

    /// Asks the user for another repair once the program knows the changes whose
    /// files the last one couldn't tell.
    public func noticeUnreadRepair() async throws {
        func isKnown() throws -> Bool {
            try tables.syncState(SyncStateKey.repairUnread) != nil
                && !tables.hasChangesThatWaitForAnUpdate()
        }
        guard try read(isKnown) else { return }
        try await transaction(by: .engine) {
            guard try isKnown() else { return }
            try tables.addNotice(
                .repairAgain,
                "the last repair of the bucket couldn't tell which files some changes need, since "
                    + "they waited for an update of this program. Now it can: run ge sync repair "
                    + "'\(directory.path)' again (repair-again)")
            try tables.dropSyncState(SyncStateKey.repairUnread)
        }
        announceChange()
    }

    // MARK: The files that changes name

    /// What some changes of the log say about files.
    public struct FilesInLog: Sendable {
        /// Each with a change that names it.
        public var files: [ContentHash: Int64] = [:]
        /// Changes that are damaged, so that they don't say it.
        public var damaged: [Int64] = []
        /// How many wait for an update of the program, which may know more.
        public var waiting = 0
        /// Where to go on, or nil at the end.
        public var next: Int64?
    }

    /// Reads the next changes of the log, about as many as fit into one
    /// transaction. Call it with 0 first, and then with `next`.
    public func filesInLog(after last: Int64, through newest: Int64) throws -> FilesInLog {
        try read {
            var found = FilesInLog()
            var size: Int64 = 0
            for row in try db.rows(
                """
                SELECT n, length, state FROM change WHERE n > ? AND n <= ? AND state <> 0
                ORDER BY n LIMIT 1000
                """, [last, newest])
            {
                let change = row.int(0)
                found.next = change
                var files: Set<ContentHash> = []
                do {
                    files = try readForUpload(change).1
                } catch is HeldBackChange {
                    found.damaged.append(change)
                    // The tables still know those of current versions.
                    for row in try db.rows(
                        """
                        SELECT hash FROM data
                        WHERE change = ? AND hash IS NOT NULL AND inline IS NULL
                        """, [change])
                    {
                        if let hash = ContentHash(bytes: row.blob(0)) { files.insert(hash) }
                    }
                }
                for file in files where found.files[file] == nil { found.files[file] = change }
                if row.int(2) == ChangeState.waiting.rawValue { found.waiting += 1 }
                size += max(0, min(row.int(1), Int64(LogSegment.maximumSize)))
                if size > Int64(4 * Self.batchSize) { break }
            }
            return found
        }
    }

    // MARK: The files that the bucket has

    /// Keeps the names of the blobs in the bucket while a repair needs them. There
    /// can be very many, so they are in a temporary table.
    public func beginBlobListing() throws {
        try endBlobListing()
        try db.execute(
            "CREATE TEMP TABLE listed_blob (tag BLOB PRIMARY KEY) STRICT, WITHOUT ROWID")
    }

    public func addListedBlobs(_ tags: [BlobTag]) throws {
        try db.savepoint {
            for tag in tags {
                try db.run("INSERT OR IGNORE INTO temp.listed_blob (tag) VALUES (?)", [tag.bytes])
            }
        }
    }

    /// From now on, `hasListedBlob` goes by it.
    public func finishBlobListing() { hasBlobListing = true }

    /// Records that a blob is in the bucket now, if there is a listing.
    public func addUploadedBlob(_ tag: BlobTag) throws {
        if hasBlobListing { try addListedBlobs([tag]) }
    }

    /// Nil if there is no finished listing.
    public func hasListedBlob(_ tag: BlobTag) throws -> Bool? {
        guard hasBlobListing else { return nil }
        return try db.row("SELECT 1 FROM temp.listed_blob WHERE tag = ?", [tag.bytes]) != nil
    }

    public func endBlobListing() throws {
        hasBlobListing = false
        try db.execute("DROP TABLE IF EXISTS temp.listed_blob")
    }
}

extension LogTables {
    /// A value that this program doesn't know says that there is something to
    /// repair, so it counts as the first stage.
    func repairStage() throws -> RepairStage? {
        try syncState(SyncStateKey.repair).map {
            $0.int64.flatMap(RepairStage.init) ?? .reading
        }
    }

    func hasChangesThatWaitForAnUpdate() throws -> Bool {
        // The second condition lets it use an index.
        try db.row("SELECT 1 FROM change WHERE state = 2 AND state IN (1, 2) LIMIT 1") != nil
    }

    /// Forgets the bucket that the database synced with, if any, and records the
    /// one that it syncs with from now on, which a repair then fills
    /// (docs/storage-sync-next/rebuilding-and-recovery.md, Moving a graph). For a
    /// merge and a switch to synced it is part of their own transaction, after
    /// the one that gives the database a new id. The transaction must be
    /// flushed.
    ///
    /// `missing_files` stays, since those files are missing here too. What
    /// uploads and complete listings say anew by themselves stays until then.
    func forgetBucket(for remote: SyncRemote) throws {
        try db.run("UPDATE change SET not_sent = 1 WHERE not_sent = 0 AND state <> 0")
        try db.run("DELETE FROM segment_change")
        try db.run("DELETE FROM segment")
        let own = try deviceID()
        try db.run("DELETE FROM device WHERE device <> ? OR retired_ms IS NULL", [own])
        try db.run(
            """
            UPDATE device SET name = NULL, program = NULL, count = 0, last_ids = NULL,
              read_to = 0, seen_ms = NULL, retire_requested_ms = NULL, retire_error = NULL
            """)
        for key in [
            SyncStateKey.lastListing, SyncStateKey.repairUnread, SyncStateKey.missingChanges,
            SyncStateKey.missingDismissed,
        ] { try dropSyncState(key) }
        for kind in [
            NoticeKind.changesMissing, .invalidSegment, .invalidDeviceStatus, .retirementLost,
            .repairAgain,
        ] { try dropNotices(kind) }
        try setRemote(SyncStateKey.remote, remote)
        try setRemote(SyncStateKey.repairRemote, remote)
        try setSyncState(SyncStateKey.repair, RepairStage.reading.rawValue)
    }
}
