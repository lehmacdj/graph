import Foundation

/// The outcome of applying a batch of received operations.
public struct ApplyReport: Sendable, Equatable {
    /// Operations applied, including deferred ones that became applicable.
    public var applied = 0
    /// Operations at or below the version vector (already applied).
    public var duplicates = 0
    /// Operations stored in `deferred`.
    public var deferred = 0

    public init() {}
}

/// An operation as stored: its id and original bytes.
public struct StoredOperation: Sendable, Equatable {
    public var id: OperationID
    public var bytes: Data
}

/// What is waiting in `deferred`, for status reporting and for scheduling
/// the retry of operations deferred for clock drift.
public struct DeferredSummary: Sendable, Equatable {
    public var count = 0
    /// Count by reason (`gap`, `clock drift`, `unknown format version N`).
    public var reasons: [String: Int] = [:]
    /// How far (ms) the furthest-ahead drift-deferred operation is ahead of
    /// the local clock: the skew detected.
    public var maxSkew: UInt64?
    /// The physical time (ms) at which the earliest drift-deferred operation
    /// becomes applicable (`wall − maxDrift`).
    public var nextRetryAt: UInt64?
}

/// A row of `blob_want`.
public struct BlobWant: Sendable, Equatable {
    public var hash: BlobHash
    public var wantedAt: UInt64
    public var pinned: Bool
    public var error: String?
    public var attempts: Int
}

private enum Outcome { case applied(GraphOperation), duplicate, deferred }

extension GraphStore {
    // MARK: Applying received operations

    /// Applies operations received from other devices (or this device's own,
    /// coming back), in one transaction, then retries deferred operations.
    /// Malformed bytes throw and roll back the whole batch.
    @discardableResult
    public func applyRemote(_ operations: [Data]) throws -> ApplyReport {
        let (report, affected) = try db.immediateTransaction {
            guard try tables.mode() == .synced else { throw GraphStoreError.notSynced }
            var report = ApplyReport()
            var affected: Set<String> = []
            for bytes in operations {
                switch try applyOne(bytes) {
                case .applied(let op):
                    report.applied += 1
                    affected.formUnion(op.actions.flatMap(\.affectedNodes))
                case .duplicate: report.duplicates += 1
                case .deferred: report.deferred += 1
                }
            }
            let (retried, retriedAffected) = try retryDeferredInTransaction()
            report.applied += retried
            return (report, affected.union(retriedAffected))
        }
        if report.applied > 0 || report.deferred > 0 { DarwinNotification.post() }
        if !affected.isEmpty { emit(.nodes(affected)) }
        return report
    }

    /// Retries deferred operations (for example when the time at which a
    /// drift-deferred operation becomes applicable has come). Returns how
    /// many were applied.
    @discardableResult
    public func retryDeferred() throws -> Int {
        let (count, affected) = try db.immediateTransaction { try retryDeferredInTransaction() }
        if count > 0 {
            DarwinNotification.post()
            emit(.nodes(affected))
        }
        return count
    }

    func retryDeferredInTransaction() throws -> (Int, Set<String>) {
        var applied = 0
        var affected: Set<String> = []
        var progress = true
        while progress {
            progress = false
            for row in try db.rows("SELECT bytes FROM deferred ORDER BY device, seq") {
                if case .applied(let op) = try applyOne(row.blob(0)) {
                    applied += 1
                    affected.formUnion(op.actions.flatMap(\.affectedNodes))
                    progress = true
                }
            }
        }
        return (applied, affected)
    }

    private func applyOne(_ bytes: Data) throws -> Outcome {
        let decoded = try decode(bytes)
        let id = decoded.id
        let applied = try tables.versionVector(id.device)
        func deferIt(_ reason: String) throws -> Outcome {
            try db.run(
                "INSERT OR REPLACE INTO deferred (device, seq, bytes, reason) VALUES (?, ?, ?, ?)",
                [id.device, id.seq, bytes, reason])
            return .deferred
        }
        if id.seq <= applied {
            try db.run("DELETE FROM deferred WHERE device = ? AND seq = ?", [id.device, id.seq])
            return .duplicate
        }
        guard case .v1(let op, let fullyDecoded) = decoded else {
            guard case .unknownVersion(let version, _) = decoded else { fatalError() }
            return try deferIt(DeferReason.version(version))
        }
        guard op.seq == applied + 1 else { return try deferIt(DeferReason.gap) }
        guard let clock = try tables.clock().receiving(
            op.hlc, now: options.now(), maxDrift: options.maxDrift)
        else { return try deferIt(DeferReason.drift) }

        // Received operations are applied and discarded, except those this
        // version cannot fully decode, which are kept to apply again after an
        // upgrade. (Own operations are already kept until uploaded.)
        if !fullyDecoded { try keepOp(op, bytes: bytes, fullyDecoded: false) }
        try tables.apply(op)
        try tables.setVersionVector(op.device, op.seq)
        try tables.setClock(clock)
        if op.device == deviceID, try tables.nextSeq() <= op.seq {
            try tables.setMeta("next_seq", op.seq + 1)
        }
        try db.run("DELETE FROM deferred WHERE device = ? AND seq = ?", [op.device, op.seq])
        if try syncInteger("pin_all") == 1 {
            for case .setData(_, let blob?) in op.actions {
                try insertWant(blob.hash, pinned: true)
            }
        }
        return .applied(op)
    }

    /// The first step of a rebuild (which the sync engine runs): empties the
    /// materialized tables, the version vector and the listing cursors,
    /// keeping the `op` rows. The engine then downloads every segment and
    /// calls `applyKeptOperations()`.
    public func beginRebuild() throws {
        try db.immediateTransaction {
            guard try tables.mode() == .synced else { throw GraphStoreError.notSynced }
            try tables.clearMaterialized()
            try db.execute(
                """
                DELETE FROM version_vector;
                DELETE FROM sync_state WHERE key LIKE 'cursor:%';
                """)
        }
        DarwinNotification.post()
        emit(.external)
    }

    /// The last step of a rebuild: applies the kept operations, this
    /// device's not yet uploaded ones in seq order and the partially decoded
    /// received ones (again; applying is idempotent).
    public func applyKeptOperations() throws {
        let own = try db.rows(
            "SELECT bytes FROM op WHERE device = ? ORDER BY seq", [deviceID]
        ).map { $0.blob(0) }
        try applyRemote(own)
        try reapplyKeptOperations()
        emit(.external)
    }

    public func deferredSummary() throws -> DeferredSummary {
        var summary = DeferredSummary()
        let now = options.now()
        for row in try db.rows("SELECT bytes, reason FROM deferred") {
            let reason = row.text(1)
            summary.count += 1
            summary.reasons[reason, default: 0] += 1
            guard reason == DeferReason.drift,
                case .v1(let op, _)? = try? decode(row.blob(0))
            else { continue }
            let ahead = op.hlc.wall > now ? op.hlc.wall - now : 0
            summary.maxSkew = max(summary.maxSkew ?? 0, ahead)
            let (at, overflow) = op.hlc.wall.subtractingReportingOverflow(options.maxDrift)
            let retryAt = overflow ? 0 : at
            summary.nextRetryAt = min(summary.nextRetryAt ?? .max, retryAt)
        }
        return summary
    }

    // MARK: Operations for upload

    /// Stored operations of `device` with `after < seq <= through`, in seq
    /// order.
    public func operations(
        device: DeviceID, after: UInt64, through: UInt64 = .max
    ) throws -> [StoredOperation] {
        try db.rows(
            "SELECT seq, bytes FROM op WHERE device = ? AND seq > ? AND seq <= ? ORDER BY seq",
            [device, Int64(clamping: after), Int64(clamping: through)]
        ).map { StoredOperation(id: OperationID(device: device, seq: $0.uint(0)), bytes: $0.blob(1)) }
    }

    /// Sequence numbers and encoded sizes of this device's operations above
    /// `after`.
    public func ownOperationSizes(after: UInt64) throws -> [(seq: UInt64, size: Int)] {
        try db.rows(
            "SELECT seq, length(bytes) FROM op WHERE device = ? AND seq > ? ORDER BY seq",
            [deviceID, Int64(clamping: after)]
        ).map { ($0.uint(0), Int($0.int(1))) }
    }

    /// Records that this device's operations through `seq` are uploaded
    /// and discards them locally (they are in object storage now).
    public func markUploaded(through seq: UInt64) throws {
        try db.immediateTransaction {
            try setSyncInteger("uploaded_seq", Int64(clamping: seq))
            try db.run(
                "DELETE FROM op WHERE device = ? AND seq <= ? AND fully_decoded = 1",
                [deviceID, Int64(clamping: seq)])
        }
        DarwinNotification.post()
    }

    public func uploadedSeq() throws -> UInt64 {
        UInt64(clamping: try syncInteger("uploaded_seq") ?? 0)
    }

    /// The highest seq this device has written (0 if none).
    public func lastOwnSeq() throws -> UInt64 {
        try tables.nextSeq() - 1
    }

    // MARK: Sync state

    public func syncInteger(_ key: String) throws -> Int64? {
        try db.row("SELECT value FROM sync_state WHERE key = ?", [key])?[0].int64
    }

    public func syncText(_ key: String) throws -> String? {
        try db.row("SELECT value FROM sync_state WHERE key = ?", [key])?[0].text
    }

    public func setSyncInteger(_ key: String, _ value: Int64?) throws {
        try setSyncValue(key, value.map(SQLValue.integer))
    }

    public func setSyncText(_ key: String, _ value: String?) throws {
        try setSyncValue(key, value.map(SQLValue.text))
    }

    func setSyncValue(_ key: String, _ value: SQLValue?) throws {
        if let value {
            try db.run("INSERT OR REPLACE INTO sync_state (key, value) VALUES (?, ?)", [key, value])
        } else {
            try db.run("DELETE FROM sync_state WHERE key = ?", [key])
        }
    }

    // MARK: Blob wants: clients

    /// Wants a blob: the engine downloads wanted blobs that are missing.
    /// Wanting clears an earlier recorded error so the engine tries again.
    public func want(_ hash: BlobHash, pinned: Bool = false) throws {
        try db.immediateTransaction { try insertWant(hash, pinned: pinned, clearError: true) }
        DarwinNotification.post()
    }

    func insertWant(_ hash: BlobHash, pinned: Bool, clearError: Bool = false) throws {
        try db.run(
            """
            INSERT INTO blob_want (hash, wanted_at, pinned, error, attempts)
            VALUES (?1, ?2, ?3, NULL, 0)
            ON CONFLICT (hash) DO UPDATE SET
              pinned = max(pinned, excluded.pinned),
              error = CASE WHEN ?4 THEN NULL ELSE error END,
              wanted_at = CASE WHEN ?4 THEN excluded.wanted_at ELSE wanted_at END
            """,
            [hash, options.now(), pinned ? 1 : 0, clearError ? 1 : 0])
    }

    /// Unpins a blob (it stays downloaded; garbage collection is a later
    /// version's).
    public func unpin(_ hash: BlobHash) throws {
        try db.immediateTransaction {
            try db.run("DELETE FROM blob_want WHERE hash = ? AND pinned = 1", [hash])
        }
    }

    /// Keeps every blob downloaded for offline use: pins the data of every
    /// node now, and (through `applyRemote`) data that arrives later.
    public func setPinAll(_ enabled: Bool) throws {
        try db.immediateTransaction {
            try setSyncInteger("pin_all", enabled ? 1 : nil)
            if enabled {
                for row in try db.rows("SELECT DISTINCT hash FROM data WHERE hash IS NOT NULL") {
                    try insertWant(BlobHash(uncheckedBytes: row.blob(0)), pinned: true)
                }
            } else {
                try db.run("DELETE FROM blob_want WHERE pinned = 1")
            }
        }
        DarwinNotification.post()
    }

    public func blobWant(_ hash: BlobHash) throws -> BlobWant? {
        try db.row(
            "SELECT hash, wanted_at, pinned, error, attempts FROM blob_want WHERE hash = ?", [hash]
        ).map(blobWant)
    }

    private func blobWant(_ row: SQLRow) -> BlobWant {
        BlobWant(
            hash: BlobHash(uncheckedBytes: row.blob(0)), wantedAt: row.uint(1),
            pinned: row.int(2) != 0, error: row[3].text, attempts: Int(row.int(4)))
    }

    /// The blob's file, fetching it through the sync engine if it is not
    /// downloaded: wants it, then waits (up to `timeout`) until the file
    /// exists or the engine records an error, checking after each change
    /// notification. Fails at once if no engine is running.
    public nonisolated func fetchBlob(
        _ hash: BlobHash, timeout: Duration = .seconds(30)
    ) async throws -> URL {
        if blobs.contains(hash) { return blobs.url(for: hash) }
        guard try EngineLock.isHeld(graph: directory) else {
            throw GraphStoreError.syncEngineNotRunning
        }
        // Observe before wanting, so the engine's answer cannot be missed.
        let notifications = DarwinNotification.observe()
        try await want(hash)
        if let url = try await wantOutcome(hash) { return url }
        return try await withThrowingTaskGroup(of: URL?.self) { group in
            group.addTask {
                for await _ in notifications {
                    if let url = try await self.wantOutcome(hash) { return url }
                }
                return nil
            }
            group.addTask {
                try await Task.sleep(for: timeout)
                throw GraphStoreError.blobFetchFailed(
                    hash, reason: "the sync service did not download it within "
                        + "\(timeout.components.seconds) seconds")
            }
            defer { group.cancelAll() }
            while let result = try await group.next() {
                if let url = result { return url }
            }
            throw CancellationError()
        }
    }

    private func wantOutcome(_ hash: BlobHash) throws -> URL? {
        if blobs.contains(hash) { return blobs.url(for: hash) }
        if let error = try blobWant(hash)?.error {
            throw GraphStoreError.blobFetchFailed(hash, reason: error)
        }
        return nil
    }

    // MARK: Blob wants: the engine

    /// Wanted blobs that are not downloaded. Also drops unpinned wants whose
    /// blob is present.
    public func missingWantedBlobs() throws -> [BlobWant] {
        var missing: [BlobWant] = []
        var satisfied: [BlobHash] = []
        for row in try db.rows(
            "SELECT hash, wanted_at, pinned, error, attempts FROM blob_want ORDER BY wanted_at")
        {
            let want = blobWant(row)
            if !blobs.contains(want.hash) {
                missing.append(want)
            } else if !want.pinned {
                satisfied.append(want.hash)
            }
        }
        if !satisfied.isEmpty {
            try db.immediateTransaction {
                for hash in satisfied {
                    try db.run("DELETE FROM blob_want WHERE hash = ? AND pinned = 0", [hash])
                }
            }
        }
        return missing
    }

    /// Stores a downloaded blob (verifying its hash), drops its unpinned
    /// want, and tells observers that the nodes with this data now have it
    /// locally.
    public func storeDownloadedBlob(_ content: Data, hash: BlobHash) throws {
        try blobs.write(content, expecting: hash)
        let nodes = try db.immediateTransaction {
            try db.run("DELETE FROM blob_want WHERE hash = ? AND pinned = 0", [hash])
            try db.run("UPDATE blob_want SET error = NULL WHERE hash = ?", [hash])
            return try tables.nodes(withData: hash)
        }
        DarwinNotification.post()
        if !nodes.isEmpty { emit(.nodes(Set(nodes))) }
    }

    /// Records a failed download on the want, for the waiting client.
    public func recordBlobFailure(_ hash: BlobHash, error: String) throws {
        try db.immediateTransaction {
            try db.run(
                "UPDATE blob_want SET error = ?, attempts = attempts + 1 WHERE hash = ?",
                [error, hash])
        }
        DarwinNotification.post()
    }
}

/// Every row of the materialized tables, in a canonical order: two devices
/// that applied the same operations have equal snapshots.
public struct MaterializedSnapshot: Sendable, Equatable, CustomStringConvertible {
    public var edgeTags: [String]
    public var nodeTags: [String]
    public var tombstones: [String]
    public var data: [String]

    public var description: String {
        """
        edges: \(edgeTags.joined(separator: "; "))
        nodes: \(nodeTags.joined(separator: "; "))
        tombstones: \(tombstones.count)
        data: \(data.joined(separator: "; "))
        """
    }
}

extension GraphStore {
    public func materializedSnapshot() throws -> MaterializedSnapshot {
        func rows(_ sql: String) throws -> [String] {
            try db.rows(sql).map { row in
                row.values.map { value -> String in
                    switch value {
                    case .integer(let v): String(v)
                    case .text(let v): v
                    case .blob(let v): v.hexString
                    case .null: "null"
                    }
                }.joined(separator: ",")
            }
        }
        return try db.readTransaction {
            MaterializedSnapshot(
                edgeTags: try rows("SELECT * FROM edge ORDER BY device, seq, idx"),
                nodeTags: try rows("SELECT * FROM node ORDER BY device, seq, idx"),
                tombstones: try rows("SELECT * FROM tombstone ORDER BY device, seq, idx"),
                data: try rows("SELECT * FROM data ORDER BY n"))
        }
    }
}
