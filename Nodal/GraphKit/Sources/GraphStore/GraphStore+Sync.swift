import Foundation

/// The outcome of applying a batch of received operations.
public struct ApplyReport: Sendable, Equatable {
    /// Operations applied, including deferred ones that became applicable
    /// and invalid ones applied as empty operations.
    public var applied = 0
    /// Operations at or below the version vector (already applied).
    public var duplicates = 0
    /// Operations stored in `deferred`.
    public var deferred = 0
    /// Invalid operations, applied as empty operations (also in `applied`).
    public var invalid = 0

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
    /// ms since the Unix epoch.
    public var wantedAt: UInt64
    /// Whether it is pinned (kept downloaded for offline use).
    public var pinned: Bool
    /// Whether a client asked for it and may be waiting for it (bit 4, or a
    /// row without reasons, as older writers recorded a client's want).
    public var wanted: Bool
    /// When a pinned blob was stored (ms since the Unix epoch).
    public var presentAt: UInt64?
    public var error: String?
    public var attempts: Int
}

private enum Outcome { case applied(GraphOperation?), duplicate, deferred }

extension GraphStore {
    // MARK: Applying received operations

    /// The most operation bytes that one transaction applying received or
    /// deferred operations takes on (at least one operation): a small
    /// fraction of a second of work, so that no transaction holds the write
    /// lock for long (docs/storage-sync.md, Local database).
    static let applyBatchBytes = 512 << 10

    /// Applies operations received from other devices (or, during a rebuild,
    /// this device's own uploaded ones coming back), then retries deferred
    /// operations, in transactions of at most `applyBatchBytes` each: the
    /// version vector makes each one's progress safe on its own.
    /// Invalid operations whose device and seq can be read apply as empty
    /// operations; bytes without a readable device and seq throw and roll
    /// back their transaction (the engine checks segments for those first).
    @discardableResult
    public func applyRemote(_ operations: [Data]) throws -> ApplyReport {
        var report = ApplyReport()
        var affected: Set<String> = []
        var next = operations.startIndex
        var finished = false
        while !finished {
            let before = report
            try transaction(.engine) {
                guard try tables.mode() == .synced else { throw GraphStoreError.notSynced }
                var budget = Self.applyBatchBytes
                while next < operations.endIndex, budget > 0 {
                    switch try applyOne(operations[next], report: &report) {
                    case .applied(let op):
                        report.applied += 1
                        affected.formUnion(op?.actions.flatMap(\.affectedNodes) ?? [])
                    case .duplicate: report.duplicates += 1
                    case .deferred: report.deferred += 1
                    }
                    budget -= operations[next].count
                    next += 1
                }
                if next == operations.endIndex, budget > 0 {
                    finished = try retryDeferredInTransaction(
                        &report, &affected, budget: &budget)
                }
            }
            if report.applied > before.applied || report.deferred > before.deferred {
                DarwinNotification.post()
            }
        }
        if !affected.isEmpty { emit(.nodes(affected)) }
        return report
    }

    /// Retries deferred operations (for example when the time at which a
    /// drift-deferred operation becomes applicable has come), in
    /// transactions of at most `applyBatchBytes` each. Returns how many were
    /// applied.
    @discardableResult
    public func retryDeferred() throws -> Int {
        var report = ApplyReport()
        var affected: Set<String> = []
        var finished = false
        while !finished {
            let before = report.applied
            try transaction(.engine) {
                var budget = Self.applyBatchBytes
                finished = try retryDeferredInTransaction(&report, &affected, budget: &budget)
            }
            if report.applied > before { DarwinNotification.post() }
        }
        if !affected.isEmpty { emit(.nodes(affected)) }
        return report.applied
    }

    /// Retries every deferred operation that can apply, in the current
    /// transaction however long it takes (for rebuilding, which is one
    /// transaction).
    func retryDeferredInTransaction() throws {
        var report = ApplyReport()
        var affected: Set<String> = []
        var budget = Int.max
        try retryDeferredInTransaction(&report, &affected, budget: &budget)
    }

    /// Only each device's next operation (seq = its version vector entry +
    /// 1) can apply, the others wait behind it; so each device's next one
    /// is tried, and while it applies the one after it. The rest of the
    /// backlog is neither decoded nor rewritten. Stops when the operations
    /// applied use up `budget` (bytes): it bounds applied work, not tried
    /// work, so that heads that cannot apply never count. Returns whether
    /// it got through them; it returns false only after applying something,
    /// so a caller that repeats it until it returns true always ends.
    @discardableResult
    func retryDeferredInTransaction(
        _ report: inout ApplyReport, _ affected: inout Set<String>, budget: inout Int
    ) throws -> Bool {
        for head in try deferredHeads() {
            var seq = head.seq
            while let row = try db.row(
                "SELECT bytes FROM deferred WHERE device = ? AND seq = ?", [head.device, seq])
            {
                guard budget > 0 else { return false }
                let bytes = row.blob(0)
                guard case .applied(let op) = try applyOne(bytes, report: &report) else {
                    break
                }
                budget -= bytes.count
                report.applied += 1
                affected.formUnion(op?.actions.flatMap(\.affectedNodes) ?? [])
                seq += 1
            }
        }
        return true
    }

    /// Each device's next operation in `deferred` (seq = its version vector
    /// entry + 1), if it has one there.
    private func deferredHeads() throws -> [(device: DeviceID, seq: UInt64, reason: String)] {
        try db.rows(
            """
            SELECT device, seq, reason FROM deferred AS d
            WHERE seq = coalesce(
              (SELECT seq FROM version_vector AS v WHERE v.device = d.device), 0) + 1
            """
        ).map { (DeviceID(uncheckedBytes: $0.blob(0)), $0.uint(1), $0.text(2)) }
    }

    /// docs/storage-sync.md, Applying an operation.
    private func applyOne(_ bytes: Data, report: inout ApplyReport) throws -> Outcome {
        let decoded: DecodedOperation?
        let id: OperationID
        var invalid: OperationDecodingError?
        receivedOperationsDecoded += 1
        do {
            let d = try GraphOperation.decode(bytes, knownKinds: options.knownActionKinds)
            decoded = d
            id = d.id
        } catch {
            guard let errorID = error.id else {
                throw GraphStoreError.malformedOperation(error.message)
            }
            decoded = nil
            id = errorID
            invalid = error
        }
        let applied = try tables.versionVector(id.device)
        func deferIt(_ reason: String) throws -> Outcome {
            // A row that is already there as it would be is not rewritten.
            try db.run(
                """
                INSERT INTO deferred (device, seq, bytes, reason) VALUES (?, ?, ?, ?)
                ON CONFLICT (device, seq) DO UPDATE SET
                  bytes = excluded.bytes, reason = excluded.reason
                WHERE bytes <> excluded.bytes OR reason <> excluded.reason
                """,
                [id.device, id.seq, bytes, reason])
            return .deferred
        }
        if id.seq <= applied {
            try db.run("DELETE FROM deferred WHERE device = ? AND seq = ?", [id.device, id.seq])
            return .duplicate
        }
        if case .unknownVersion(let version, _)? = decoded {
            return try deferIt(DeferReason.version(version))
        }
        guard id.seq == applied + 1 else { return try deferIt(DeferReason.gap) }

        var op: GraphOperation?
        if let invalid {
            // Applied as if it had no actions, so that one bad writer cannot
            // stop every device; uploaded bytes can never be corrected.
            report.invalid += 1
            let count = try tables.syncInteger(SyncStateKey.invalidOperations) ?? 0
            try tables.setSyncValue(SyncStateKey.invalidOperations, .integer(count + 1))
            try tables.addNotice(
                .invalidOperation, "\(invalid.description); it was applied as an empty operation")
        } else {
            guard case .v1(let valid, let fullyDecoded)? = decoded else { fatalError() }
            guard let clock = try tables.clock().receiving(
                valid.hlc, now: options.now(), maxDrift: options.maxDrift)
            else { return try deferIt(DeferReason.drift) }
            // Received operations are applied and discarded, except those
            // this version cannot fully decode, which are kept to apply again
            // after an upgrade. (Own operations are kept until uploaded.)
            if !fullyDecoded { try keepOp(valid, bytes: bytes, fullyDecoded: false) }
            try tables.apply(valid)
            try tables.setClock(clock)
            try pinByRule(valid.actions)
            op = valid
        }
        try tables.setVersionVector(id.device, id.seq)
        try db.run("DELETE FROM deferred WHERE device = ? AND seq = ?", [id.device, id.seq])
        return .applied(op)
    }

    /// Whether every operation of `device` from `seqStart` to `seqEnd` is
    /// applied or waiting in `deferred`, so that fetching a segment holding
    /// them again would change nothing.
    public func hasAppliedOrDeferred(
        device: DeviceID, seqStart: UInt64, seqEnd: UInt64
    ) throws -> Bool {
        let from = max(try tables.versionVector(device), seqStart > 0 ? seqStart - 1 : 0)
        guard from < seqEnd else { return true }
        let deferred = try db.row(
            "SELECT count(*) FROM deferred WHERE device = ? AND seq > ? AND seq <= ?",
            [device, from, seqEnd])?.uint(0) ?? 0
        return deferred == seqEnd - from
    }

    // MARK: Rebuilding

    /// The first step of a rebuild (which the sync engine runs): sets
    /// `maintenance = 'rebuilding'` and empties the materialized tables, the
    /// version vector and `deferred`, keeping the `op` rows. The engine then
    /// downloads every segment and calls `finishRebuild()`.
    /// Refused while other maintenance is in progress: a rebuild started
    /// during a join would drop the state the join keeps aside.
    public func beginRebuild() throws {
        try transaction(.client) {
            guard try tables.mode() == .synced else { throw GraphStoreError.notSynced }
            try tables.setMaintenance(.rebuilding)
            try tables.clearMaterialized()
            try db.execute("DELETE FROM version_vector; DELETE FROM deferred;")
        }
        DarwinNotification.post()
        emit(.external)
    }

    /// The last step of a rebuild, in one transaction: applies the kept
    /// operations (this device's not yet uploaded ones in seq order, and the
    /// partially decoded received ones again) and clears `maintenance`.
    public func finishRebuild() throws {
        try transaction(.engine) {
            var report = ApplyReport()
            for row in try db.rows(
                "SELECT bytes FROM op WHERE device = ? ORDER BY seq", [deviceID])
            {
                _ = try applyOne(row.blob(0), report: &report)
            }
            try reapplyKeptOperationsInTransaction()
            try retryDeferredInTransaction()
            try tables.setMaintenance(nil)
        }
        DarwinNotification.post()
        emit(.external)
    }

    /// Decodes at most two operations of each device whose next operation
    /// waits for clock drift: that one, which applies first, and its last
    /// deferred one, which is its furthest ahead (a device's timestamps grow
    /// with its seq).
    public func deferredSummary() throws -> DeferredSummary {
        var summary = DeferredSummary()
        let now = options.now()
        for row in try db.rows("SELECT reason, count(*) FROM deferred GROUP BY reason") {
            summary.reasons[row.text(0)] = Int(row.int(1))
            summary.count += Int(row.int(1))
        }
        func wall(_ bytes: Data?) -> UInt64? {
            guard let bytes, case .v1(let op, _)? = try? decode(bytes) else { return nil }
            return op.hlc.wall
        }
        for head in try deferredHeads() where head.reason == DeferReason.drift {
            if let next = wall(try db.row(
                "SELECT bytes FROM deferred WHERE device = ? AND seq = ?",
                [head.device, head.seq])?.blob(0))
            {
                let (at, overflow) = next.subtractingReportingOverflow(options.maxDrift)
                summary.nextRetryAt = min(summary.nextRetryAt ?? .max, overflow ? 0 : at)
            }
            if let last = wall(try db.row(
                "SELECT bytes FROM deferred WHERE device = ? ORDER BY seq DESC LIMIT 1",
                [head.device])?.blob(0))
            {
                summary.maxSkew = max(summary.maxSkew ?? 0, last > now ? last - now : 0)
            }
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

    /// Records a cut (`cut_seq`) in a transaction committed with
    /// `synchronous = FULL` and `fullfsync = 1`, which makes it and every
    /// earlier commit (so every operation up to the cut) durable before any
    /// of them is uploaded. `device` is the id whose operations were cut:
    /// if another program has given the database a new identity since, the
    /// cut counts the old id's operations, so nothing is recorded and this
    /// throws `identityChanged`.
    public func recordCut(_ seq: UInt64, device: DeviceID) throws {
        try transaction(.engine, durable: true) {
            try checkIdentity(device)
            try tables.setSyncValue(SyncStateKey.cutSeq, .integer(Int64(clamping: seq)))
        }
    }

    public func cutSeq() throws -> UInt64 {
        UInt64(clamping: try tables.syncInteger(SyncStateKey.cutSeq) ?? 0)
    }

    /// Records that `device`'s operations through `seq` are uploaded and
    /// discards them locally (they are in object storage now), in one
    /// transaction, with the key of the segment that ends at `seq` if it is
    /// known (`uploaded_key`). `device` is the id the upload started with:
    /// if another program has given the database a new identity since, the
    /// operations of the new id are not the ones uploaded, so nothing is
    /// recorded and this throws `identityChanged`.
    public func markUploaded(device: DeviceID, through seq: UInt64, key: String?) throws {
        try transaction(.engine) {
            try checkIdentity(device)
            try tables.setSyncValue(SyncStateKey.uploadedSeq, .integer(Int64(clamping: seq)))
            try tables.setSyncValue(SyncStateKey.uploadedKey, key.map(SQLValue.text))
            try db.run(
                "DELETE FROM op WHERE device = ? AND seq <= ? AND fully_decoded = 1",
                [deviceID, Int64(clamping: seq)])
        }
        DarwinNotification.post()
    }

    public func uploadedSeq() throws -> UInt64 { try tables.uploadedSeq() }

    /// The device id in the database now (another program may have given it
    /// a new identity since this store last wrote).
    public func refreshedDeviceID() throws -> DeviceID {
        try refreshIdentity()
        return deviceID
    }

    /// Throws `identityChanged` unless the database still writes as
    /// `device`. Inside a transaction.
    func checkIdentity(_ device: DeviceID) throws {
        let current = try tables.deviceID()
        guard current == device else {
            throw GraphStoreError.identityChanged(from: device, to: current)
        }
    }

    /// The highest seq this device has written (0 if none).
    public func lastOwnSeq() throws -> UInt64 {
        max(try tables.nextSeq(), 1) - 1
    }

    // MARK: Sync state

    public func syncInteger(_ key: String) throws -> Int64? { try tables.syncInteger(key) }

    public func syncText(_ key: String) throws -> String? { try tables.syncValue(key)?.text }

    /// Sets an engine-owned `sync_state` value (the engine's role: allowed
    /// during the engine's own maintenance).
    public func setSyncInteger(_ key: String, _ value: Int64?) throws {
        try setSyncValue(key, value.map(SQLValue.integer))
    }

    public func setSyncText(_ key: String, _ value: String?) throws {
        try setSyncValue(key, value.map(SQLValue.text))
    }

    func setSyncValue(_ key: String, _ value: SQLValue?) throws {
        try transaction(key == SyncStateKey.lastError ? .engineError : .engine) {
            try tables.setSyncValue(key, value)
        }
    }

    // MARK: Notices

    /// The one-off diagnostics (`sync_state.notices`), oldest first, each
    /// `<kind>: <text>`. They stay until a user dismisses them.
    public func notices() throws -> [String] { try tables.notices() }

    /// Adds a notice unless it is there already (the engine's).
    public func addNotice(_ kind: NoticeKind, _ text: String) throws {
        if try transaction(.engine, { try tables.addNotice(kind, text) }) {
            DarwinNotification.post()
        }
    }

    /// Removes the notices of a kind that is no longer true (the engine's).
    public func removeNotices(_ kind: NoticeKind) throws {
        guard try tables.notices().contains(where: { $0.hasPrefix(kind.rawValue + ": ") })
        else { return }
        if try transaction(.engine, { try tables.removeNotices(kind) }) {
            DarwinNotification.post()
        }
    }

    /// Dismisses every notice: a user's, and the one write to `sync_state`
    /// besides taking a new identity that a client makes.
    public func dismissNotices() throws {
        try transaction(.client) { try tables.setSyncValue(SyncStateKey.notices, nil) }
        DarwinNotification.post()
    }

    /// Invalid operations received and applied as empty operations.
    public func invalidOperationCount() throws -> Int {
        Int(try tables.syncInteger(SyncStateKey.invalidOperations) ?? 0)
    }

    // MARK: Blob wants: clients

    /// Wants a blob: the engine downloads wanted blobs that are missing.
    /// Wanting again (an upsert that sets `wanted_at`, clears the error and
    /// resets `attempts`) is how a client retries after an error; the want
    /// is recorded as a client's (`PinReason.wanted`) until the blob is
    /// stored, so that unpinning does not delete it. With `pinned`, the
    /// blob is pinned singly instead (kept downloaded for offline use until
    /// `unpin`).
    public func want(_ hash: BlobHash, pinned: Bool = false) throws {
        try transaction(.client) {
            try db.run(
                """
                INSERT INTO blob_want (hash, wanted_at, pinned, present_at, error, attempts)
                VALUES (?1, ?2, ?3, NULL, NULL, 0)
                ON CONFLICT (hash) DO UPDATE SET
                  wanted_at = excluded.wanted_at, pinned = pinned | excluded.pinned,
                  error = NULL, attempts = 0
                """,
                [hash, options.now(), pinned ? PinReason.single : PinReason.wanted])
        }
        DarwinNotification.post()
    }

    /// Under the rule "all" (`meta.pin_all`), pins the blobs that these
    /// actions set: those of received operations, of kept ones applied
    /// again, and of a join's merge.
    func pinByRule(_ actions: [GraphAction]) throws {
        guard try tables.meta(MetaKey.pinAll)?.int64 == 1 else { return }
        for case .setData(_, let blob?) in actions {
            try pinByRule(blob.hash)
        }
    }

    /// Pins a blob under the rule "all" (`meta.pin_all`), keeping an
    /// existing want's error and attempts.
    func pinByRule(_ hash: BlobHash) throws {
        try db.run(
            """
            INSERT INTO blob_want (hash, wanted_at, pinned, present_at, error, attempts)
            VALUES (?1, ?2, ?3, NULL, NULL, 0)
            ON CONFLICT (hash) DO UPDATE SET pinned = pinned | excluded.pinned
            """,
            [hash, options.now(), PinReason.all])
    }

    /// Unpins a blob pinned singly; it stays pinned if the rule "all" pins
    /// it too, wanted if a client asked for it, and downloaded either way
    /// (garbage collection is a later version's).
    public func unpin(_ hash: BlobHash) throws {
        try transaction(.client) {
            try db.run(
                "DELETE FROM blob_want WHERE hash = ? AND pinned = ?", [hash, PinReason.single])
            try db.run(
                "UPDATE blob_want SET pinned = pinned & ~?2 WHERE hash = ?1",
                [hash, PinReason.single])
        }
    }

    /// Keeps every blob downloaded for offline use (`meta.pin_all`, a
    /// setting of this device): pins the data of every node now, and
    /// (through `applyRemote`) data that arrives later. Turning it off
    /// unpins only what the rule pinned.
    public func setPinAll(_ enabled: Bool) throws {
        try transaction(.client) {
            try tables.setMeta(MetaKey.pinAll, enabled ? Int64(1) : Int64(0))
            if enabled {
                for row in try db.rows("SELECT DISTINCT hash FROM data WHERE hash IS NOT NULL") {
                    try pinByRule(BlobHash(uncheckedBytes: row.blob(0)))
                }
            } else {
                try db.run("DELETE FROM blob_want WHERE pinned = ?", [PinReason.all])
                try db.run("UPDATE blob_want SET pinned = pinned & ~?", [PinReason.all])
            }
        }
        DarwinNotification.post()
    }

    public func blobWant(_ hash: BlobHash) throws -> BlobWant? {
        try db.row(
            """
            SELECT hash, wanted_at, pinned, present_at, error, attempts FROM blob_want
            WHERE hash = ?
            """, [hash]
        ).map(blobWant)
    }

    private func blobWant(_ row: SQLRow) -> BlobWant {
        let reasons = row.int(2)
        return BlobWant(
            hash: BlobHash(uncheckedBytes: row.blob(0)), wantedAt: row.uint(1),
            pinned: reasons & PinReason.pins != 0,
            wanted: reasons & PinReason.wanted != 0 || reasons & PinReason.pins == 0,
            presentAt: row[3].uint64, error: row[4].text, attempts: Int(row.int(5)))
    }

    /// For how long a client waiting for a blob waits, once the engine has
    /// stopped, for another one to take over before it takes it to have
    /// stopped: a second, as the CLI waits. A service that waits for the
    /// engine lock takes it as soon as the kernel lets it go, within
    /// milliseconds, but a client that waits to share it may be let have it
    /// first, an instant before.
    public static let engineHandOverTime: Duration = .seconds(1)

    /// The blob's file, fetching it through the sync engine if it is not
    /// downloaded: registers for the change notification, wants the blob,
    /// checks once, then waits (up to `timeout`) until the file exists or the
    /// engine records an error, checking after each notification. Fails at
    /// once if no engine is running, and once it stops
    /// (`EngineLock.waitUntilFree`) unless another one has taken over after
    /// `engineHandOverTime`.
    public nonisolated func fetchBlob(
        _ hash: BlobHash, timeout: Duration = .seconds(30)
    ) async throws -> URL {
        // A file whose content does not match its name counts as absent.
        if blobs.isIntact(hash) { return blobs.url(for: hash) }
        guard try EngineLock.isHeld(graph: directory) else {
            throw GraphStoreError.syncEngineNotRunning
        }
        // Registered before wanting, so the engine's answer cannot be missed.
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
            group.addTask { [directory] in
                while true {
                    try await EngineLock.waitUntilFree(graph: directory)
                    try await Task.sleep(for: Self.engineHandOverTime)
                    if let url = try await self.wantOutcome(hash) { return url }
                    guard try EngineLock.isHeld(graph: directory) else {
                        throw GraphStoreError.blobFetchFailed(
                            hash, reason: "the sync service stopped before it downloaded it "
                                + "(sync-service-stopped)")
                    }
                }
            }
            defer { group.cancelAll() }
            while let result = try await group.next() {
                if let url = result { return url }
            }
            throw CancellationError()
        }
    }

    private func wantOutcome(_ hash: BlobHash) throws -> URL? {
        if blobs.isIntact(hash) { return blobs.url(for: hash) }
        if let error = try blobWant(hash)?.error {
            throw GraphStoreError.blobFetchFailed(hash, reason: error)
        }
        return nil
    }

    // MARK: Blob wants: the engine

    /// Wanted blobs that are not downloaded, a file whose content does not
    /// match its name counting as absent (so it is downloaded again and
    /// replaced). Also drops unpinned wants whose blob is present, and records
    /// when a pinned one is. A pinned blob recorded present since it was last
    /// wanted is only checked for existence, so that pinning every blob does
    /// not mean hashing every blob at every pass; wanting it again verifies
    /// it.
    public func missingWantedBlobs() throws -> [BlobWant] {
        var missing: [BlobWant] = []
        var satisfied: [BlobHash] = []
        var present: [BlobHash] = []
        for row in try db.rows(
            """
            SELECT hash, wanted_at, pinned, present_at, error, attempts FROM blob_want
            ORDER BY wanted_at
            """)
        {
            let want = blobWant(row)
            let verified = want.pinned && want.presentAt.map { $0 >= want.wantedAt } == true
            if !(verified ? blobs.contains(want.hash) : blobs.isIntact(want.hash)) {
                missing.append(want)
            } else if !want.pinned {
                satisfied.append(want.hash)
            } else if !verified {
                present.append(want.hash)
            }
        }
        if !satisfied.isEmpty || !present.isEmpty {
            let now = options.now()
            try transaction(.engine) {
                for hash in satisfied + present {
                    try recordStored(hash, at: now)
                }
            }
            DarwinNotification.post()
        }
        return missing
    }

    /// How many wanted blobs are not downloaded, for status reports: reads
    /// only, and checks only that the files exist.
    public func missingWantedBlobCount() throws -> Int {
        try db.rows("SELECT hash FROM blob_want").filter {
            !blobs.contains(BlobHash(uncheckedBytes: $0.blob(0)))
        }.count
    }

    /// Stores a downloaded blob (verifying its hash), drops its unpinned
    /// want or records when a pinned one became present (a change, so that
    /// `data_version` moves for waiting clients), and tells observers that
    /// the nodes with this data now have it locally.
    public func storeDownloadedBlob(_ content: Data, hash: BlobHash) throws {
        try blobs.write(content, expecting: hash)
        let nodes = try transaction(.engine) {
            try recordStored(hash, at: options.now())
            return try tables.nodes(withData: hash)
        }
        DarwinNotification.post()
        if !nodes.isEmpty { emit(.nodes(Set(nodes))) }
    }

    /// The blob is stored: drops its want unless it is pinned, and
    /// otherwise records when it became present, and that no client waits.
    private func recordStored(_ hash: BlobHash, at now: UInt64) throws {
        try db.run(
            "DELETE FROM blob_want WHERE hash = ? AND pinned & ? = 0", [hash, PinReason.pins])
        try db.run(
            """
            UPDATE blob_want SET present_at = ?, error = NULL, pinned = pinned & ~?
            WHERE hash = ?
            """,
            [now, PinReason.wanted, hash])
    }

    /// Records a failed download on the want, for the waiting client.
    public func recordBlobFailure(_ hash: BlobHash, error: String) throws {
        try transaction(.engine) {
            try db.run(
                "UPDATE blob_want SET error = ?, attempts = attempts + 1 WHERE hash = ?",
                [error, hash])
        }
        DarwinNotification.post()
    }

    /// Every blob that the live data refers to.
    public func referencedBlobs() throws -> [BlobRef] {
        try db.rows("SELECT DISTINCT hash, size FROM data WHERE hash IS NOT NULL").compactMap {
            BlobHash(bytes: $0.blob(0)).map { [size = $0.uint(1)] in BlobRef(hash: $0, size: size) }
        }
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
                    // Non-ASCII escaped, so that comparing snapshots
                    // compares code points exactly.
                    case .text(let v): v.unicodeScalars.map {
                        $0.isASCII ? String($0) : "\\u{\(String($0.value, radix: 16))}"
                    }.joined()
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
