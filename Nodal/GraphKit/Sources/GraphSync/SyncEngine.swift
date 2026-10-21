import Foundation
import GraphStore

/// The engine's sense of time: a monotonic clock it can sleep on.
/// Injectable so that tests control timing.
public protocol SyncClock: Sendable {
    var now: ContinuousClock.Instant { get }
    func sleep(until deadline: ContinuousClock.Instant) async throws
}

public struct SystemSyncClock: SyncClock {
    public init() {}
    public var now: ContinuousClock.Instant { ContinuousClock.now }
    public func sleep(until deadline: ContinuousClock.Instant) async throws {
        try await ContinuousClock().sleep(until: deadline)
    }
}

/// Upload batching and discovery timing (docs/storage-sync.md, Upload and
/// Discovery).
public struct SyncPolicy: Sendable {
    /// Cut a segment when no new operation came for this long...
    public var idleBeforeCut: Duration = .seconds(3)
    /// ...or the oldest unuploaded operation is this old...
    public var maxPendingAge: Duration = .seconds(45)
    /// ...or the pending operations exceed this size (also the size limit
    /// of one segment).
    public var maxSegmentBytes = 4 << 20
    /// Discovery interval while the graph was recently changed anywhere.
    public var activeDiscoveryInterval: Duration = .seconds(30)
    /// The interval doubles after each discovery that finds nothing, up to
    /// this.
    public var idleDiscoveryInterval: Duration = .seconds(300)
    /// Retry delays after failures double from this...
    public var retryBase: Duration = .seconds(2)
    /// ...up to this.
    public var retryMax: Duration = .seconds(300)
    public var maxConcurrentBlobDownloads = 4

    public init() {}
}

/// What the engine reports.
public struct SyncStatus: Sendable, Equatable {
    /// Own operations not yet uploaded.
    public var pendingOperations: UInt64
    public var lastError: String?
    /// Deferred operations, including the clock skew detected.
    public var deferred: DeferredSummary
    /// Wanted blobs not yet downloaded.
    public var missingBlobs: Int
}

public enum SyncEngineError: Error, Equatable, CustomStringConvertible, LocalizedError {
    case missingOwnOperation(seq: UInt64)
    case blobUnavailable(BlobHash)
    case stopped

    public var description: String {
        switch self {
        case .missingOwnOperation(let seq):
            "This device's operation \(seq) is missing from the database, so it cannot be "
                + "uploaded"
        case .blobUnavailable(let hash):
            "The data \(hash.hex) is referenced by an operation to upload but is neither on "
                + "this device nor in object storage"
        case .stopped: "The sync engine has stopped"
        }
    }

    public var errorDescription: String? { description }
}

/// The one sync engine of a database (elected by `EngineLock`). It
/// reconciles state rather than answering requests: whenever it wakes (on
/// start, on the change notification, on its timers, or when asked) it
/// uploads own operations that are not uploaded, downloads new remote
/// operations, retries deferred ones that became applicable, and downloads
/// wanted blobs that are missing.
public actor SyncEngine {
    public nonisolated let store: GraphStore
    public nonisolated let remote: any ObjectStore
    public nonisolated let layout: RemoteLayout
    public nonisolated let policy: SyncPolicy
    private let clock: any SyncClock
    private var lock: EngineLock?

    // Upload
    private var knownLastOwnSeq: UInt64?
    private var lastNewOperationAt: ContinuousClock.Instant?
    private var oldestUncutAt: ContinuousClock.Instant?
    private var hasUncut = false
    private var hasUnuploaded = false
    private var flushRequested = false
    private var uploadFailures = 0
    private var uploadRetryAt: ContinuousClock.Instant?
    private var uploadError: (any Error)?
    private var remoteBlobs: Set<BlobHash> = []

    // Discovery
    private var discoveryRequested = true
    private var discoveryInterval: Duration
    private var nextDiscoveryAt: ContinuousClock.Instant
    private var downloadFailures = 0
    /// Whether the graph changed (here or remotely) since the last discovery.
    private var changedSinceDiscovery = false
    private var downloadError: (any Error)?

    // Deferred operations and blobs
    private var driftRetryAt: ContinuousClock.Instant?
    private var blobFailures = 0
    private var blobRetryAt: ContinuousClock.Instant?
    private var blobsWithErrors = false

    // Running
    private var loopTask: Task<Void, Never>?
    private var notificationTask: Task<Void, Never>?
    private var timerTask: Task<Void, Never>?
    private var wakeContinuation: CheckedContinuation<Void, Never>?
    private var pendingWake = false
    private var stopping = false
    private var workTail: Task<Void, Never>?
    private var passHadError = false

    /// An engine for `store`, syncing with `remote` under
    /// `<prefix>/<graph id hex>/`. `lock` must be the database's engine lock;
    /// see `startIfLockAvailable` and `waitForLockAndStart`.
    public init(
        store: GraphStore, remote: any ObjectStore, prefix: String, lock: EngineLock,
        clock: any SyncClock = SystemSyncClock(), policy: SyncPolicy = SyncPolicy()
    ) {
        self.store = store
        self.remote = remote
        self.layout = RemoteLayout(prefix: prefix, graph: store.graphID)
        self.lock = lock
        self.clock = clock
        self.policy = policy
        self.discoveryInterval = policy.activeDiscoveryInterval
        self.nextDiscoveryAt = clock.now
    }

    /// The embedded engine (the iOS app): takes the engine lock if it is
    /// free and starts; nil if another process runs the engine.
    public static func startIfLockAvailable(
        store: GraphStore, remote: any ObjectStore, prefix: String,
        clock: any SyncClock = SystemSyncClock(), policy: SyncPolicy = SyncPolicy()
    ) async throws -> SyncEngine? {
        guard let lock = try EngineLock.tryAcquire(graph: store.directory) else { return nil }
        let engine = SyncEngine(
            store: store, remote: remote, prefix: prefix, lock: lock, clock: clock,
            policy: policy)
        try await engine.start()
        return engine
    }

    /// The service: waits until the engine lock is free, then starts.
    public static func waitForLockAndStart(
        store: GraphStore, remote: any ObjectStore, prefix: String,
        clock: any SyncClock = SystemSyncClock(), policy: SyncPolicy = SyncPolicy()
    ) async throws -> SyncEngine {
        let lock = try await EngineLock.acquire(graph: store.directory)
        let engine = SyncEngine(
            store: store, remote: remote, prefix: prefix, lock: lock, clock: clock,
            policy: policy)
        try await engine.start()
        return engine
    }

    // MARK: Lifecycle

    /// Starts reconciling: now, on every change notification, and at the
    /// policy's deadlines.
    public func start() async throws {
        guard loopTask == nil else { return }
        guard lock != nil, !stopping else { throw SyncEngineError.stopped }
        guard try await store.mode() == .synced else { throw GraphStoreError.notSynced }
        discoveryRequested = true
        let notifications = DarwinNotification.observe()
        notificationTask = Task { [weak self] in
            for await _ in notifications { await self?.wake() }
        }
        loopTask = Task {
            while !self.stopping {
                await self.runDueWork()
                await self.waitForWake()
            }
        }
    }

    /// Uploads what is pending (best effort), stops, and releases the engine
    /// lock. The app calls this when it is about to be suspended, the service
    /// when it is asked to stop.
    public func stop() async {
        guard !stopping else { return }
        try? await flush()
        stopping = true
        notificationTask?.cancel()
        wake()
        await loopTask?.value
        loopTask = nil
        timerTask?.cancel()
        lock = nil
    }

    /// A discovery trigger (the app came to the foreground, or the user asked).
    public func trigger() {
        discoveryRequested = true
        wake()
    }

    /// Cuts a segment from everything pending and uploads it now (the app
    /// going to the background, the service stopping). Throws the upload's
    /// error if it failed.
    public func flush() async throws {
        flushRequested = true
        await runDueWork()
        if let uploadError, hasUnuploaded { throw uploadError }
    }

    /// Rebuilds the materialized tables from object storage plus the kept
    /// operations (docs/storage-sync.md, Rebuilding). Needs the network.
    public func rebuild() async throws {
        try await serialized {
            try await self.store.beginRebuild()
            await self.forgetRemoteBlobs()
            _ = try await self.download()
            try await self.store.applyKeptOperations()
        }
    }

    private func forgetRemoteBlobs() { remoteBlobs = [] }

    public func status() async throws -> SyncStatus {
        let pending = try await store.lastOwnSeq() - store.uploadedSeq()
        return SyncStatus(
            pendingOperations: pending,
            lastError: try await store.syncText("last_error"),
            deferred: try await store.deferredSummary(),
            missingBlobs: try await store.missingWantedBlobs().count)
    }

    // MARK: Reconciling

    /// One reconciliation pass at the clock's current time. The run loop
    /// calls it; tests call it directly with a manual clock.
    public func runDueWork() async {
        try? await serialized { await self.reconcile() }
    }

    /// Runs `body` after any earlier work, so passes never overlap.
    private func serialized(_ body: @escaping @Sendable () async throws -> Void) async throws {
        let previous = workTail
        let task = Task<Result<Void, any Error>, Never> {
            await previous?.value
            do {
                try await body()
                return .success(())
            } catch {
                return .failure(error)
            }
        }
        workTail = Task { _ = await task.value }
        try await task.value.get()
    }

    private func reconcile() async {
        passHadError = false
        let now = clock.now
        do {
            try await observeOwnOperations(now)
        } catch {
            await record(error)
        }
        await uploadIfDue(now)
        await discoverIfDue(now)
        await retryDeferredIfDue()
        await fetchWantedBlobs(now)
        await persistLastError()
    }

    private func observeOwnOperations(_ now: ContinuousClock.Instant) async throws {
        let lastOwn = try await store.lastOwnSeq()
        if let known = knownLastOwnSeq, lastOwn <= known { return }
        let uploaded = try await store.uploadedSeq()
        if knownLastOwnSeq != nil || lastOwn > uploaded {
            lastNewOperationAt = now
            // The graph changed here: look for remote changes often again.
            changedSinceDiscovery = true
            discoveryInterval = policy.activeDiscoveryInterval
            nextDiscoveryAt = min(nextDiscoveryAt, now + discoveryInterval)
        }
        knownLastOwnSeq = lastOwn
    }

    private func uploadIfDue(_ now: ContinuousClock.Instant) async {
        let forced = flushRequested
        flushRequested = false
        do {
            let lastOwn = try await store.lastOwnSeq()
            let uploaded = try await store.uploadedSeq()
            var cut = max(UInt64(clamping: try await store.syncInteger("cut_seq") ?? 0), uploaded)
            if lastOwn > cut {
                if oldestUncutAt == nil { oldestUncutAt = now }
                let pendingBytes = try await store.ownOperationSizes(after: cut)
                    .reduce(0) { $0 + $1.size }
                let idle = lastNewOperationAt.map { now >= $0 + policy.idleBeforeCut } ?? true
                let old = oldestUncutAt.map { now >= $0 + policy.maxPendingAge } ?? false
                if forced || idle || old || pendingBytes >= policy.maxSegmentBytes {
                    cut = lastOwn
                    try await store.setSyncInteger("cut_seq", Int64(clamping: cut))
                    oldestUncutAt = nil
                }
            }
            hasUncut = lastOwn > cut
            hasUnuploaded = cut > uploaded
            guard hasUnuploaded else { return }
            if let retryAt = uploadRetryAt, now < retryAt, !forced { return }
            try await upload(through: cut)
            hasUnuploaded = false
            uploadFailures = 0
            uploadRetryAt = nil
            uploadError = nil
            // Look for remote changes after uploading.
            discoveryRequested = true
        } catch {
            uploadFailures += 1
            uploadRetryAt = now + backoff(uploadFailures)
            uploadError = error
            await record(error)
        }
    }

    /// Uploads own operations above `uploaded_seq` through `cut`, as
    /// segments of at most `maxSegmentBytes` (at least one operation each),
    /// blobs first. Chunking is a function of `uploaded_seq` and `cut`, so a
    /// retry writes the same keys with the same content.
    private func upload(through cut: UInt64) async throws {
        var uploaded = try await store.uploadedSeq()
        while uploaded < cut {
            let ops = try await store.operations(
                device: store.deviceID, after: uploaded, through: cut)
            var chunk: [StoredOperation] = []
            var bytes = 0
            for op in ops {
                guard op.id.seq == uploaded + UInt64(chunk.count) + 1 else { break }
                if !chunk.isEmpty && bytes + op.bytes.count > policy.maxSegmentBytes { break }
                chunk.append(op)
                bytes += op.bytes.count
            }
            guard let first = chunk.first, let last = chunk.last else {
                throw SyncEngineError.missingOwnOperation(seq: uploaded + 1)
            }
            for op in chunk {
                guard case .v1(let decoded, _) = try GraphOperation.decode(op.bytes) else {
                    continue
                }
                for case .setData(_, let blob?) in decoded.actions {
                    try await ensureUploaded(blob.hash)
                }
            }
            let segment = Segment(
                graph: store.graphID, device: store.deviceID, seqStart: first.id.seq,
                seqEnd: last.id.seq, operations: chunk.map(\.bytes))
            let encoded = segment.encoded()
            try await remote.put(layout.segmentKey(segment, encoded: encoded), data: encoded)
            try await store.markUploaded(through: last.id.seq)
            uploaded = last.id.seq
        }
    }

    private func ensureUploaded(_ hash: BlobHash) async throws {
        if remoteBlobs.contains(hash) { return }
        let key = layout.blobKey(hash)
        if try await remote.head(key) == nil {
            guard store.blobs.contains(hash) else { throw SyncEngineError.blobUnavailable(hash) }
            try await remote.put(key, data: try store.blobs.read(hash, verify: true))
        }
        remoteBlobs.insert(hash)
    }

    private func discoverIfDue(_ now: ContinuousClock.Instant) async {
        guard discoveryRequested || now >= nextDiscoveryAt else { return }
        discoveryRequested = false
        do {
            let applied = try await download()
            if try await store.hasOperationsToReissue() {
                try await store.reissuePendingOperations()
            }
            downloadFailures = 0
            downloadError = nil
            // Every 30 s while the graph changes anywhere, backing off to
            // 5 min while it does not.
            discoveryInterval = applied > 0 || changedSinceDiscovery
                ? policy.activeDiscoveryInterval
                : min(discoveryInterval * 2, policy.idleDiscoveryInterval)
            changedSinceDiscovery = false
            nextDiscoveryAt = now + discoveryInterval
        } catch {
            downloadFailures += 1
            downloadError = error
            nextDiscoveryAt = now + min(backoff(downloadFailures), policy.idleDiscoveryInterval)
            await record(error)
        }
    }

    /// Lists devices, then each device's segments after its cursor, and
    /// applies those that reach above the version vector. Returns the number
    /// of operations applied.
    private func download() async throws -> Int {
        var applied = 0
        let devices = try await remote.listAll(prefix: layout.opsPrefix, delimiter: "/")
            .commonPrefixes.compactMap(layout.parseDevicePrefix)
        for device in devices {
            let cursorKey = "cursor:\(device.hex)"
            let startAfter = try await store.syncText(cursorKey)
            var token: String?
            repeat {
                let page = try await remote.list(
                    prefix: layout.devicePrefix(device), delimiter: nil, startAfter: startAfter,
                    continuationToken: token, maxKeys: nil)
                for object in page.objects {
                    if let name = layout.parseSegmentKey(object.key), name.device == device,
                        name.seqEnd > (try await store.versionVector()[device] ?? 0)
                    {
                        applied += try await applySegment(at: object.key, name: name)
                    }
                    try await store.setSyncText(cursorKey, object.key)
                }
                token = page.nextContinuationToken
            } while token != nil
        }
        return applied
    }

    private func applySegment(at key: String, name: RemoteLayout.SegmentName) async throws -> Int {
        let data = try await remote.get(key)
        guard RemoteLayout.contentHash(data) == name.contentHash else {
            throw SegmentError.contentHashMismatch(key: key)
        }
        let segment = try Segment.decode(data)
        guard segment.graph == store.graphID else {
            throw SegmentError.wrongGraph(key: key, found: segment.graph)
        }
        guard segment.device == name.device, segment.seqStart == name.seqStart,
            segment.seqEnd == name.seqEnd
        else { throw SegmentError.wrongDevice(key: key) }
        return try await store.applyRemote(segment.operations).applied
    }

    private func retryDeferredIfDue() async {
        do {
            var summary = try await store.deferredSummary()
            if let at = summary.nextRetryAt, at <= store.options.now() {
                try await store.retryDeferred()
                summary = try await store.deferredSummary()
            }
            driftRetryAt = summary.nextRetryAt.map { at in
                let delay = at > store.options.now() ? at - store.options.now() : 0
                return clock.now + .milliseconds(Int64(clamping: delay))
            }
        } catch {
            await record(error)
        }
    }

    private func fetchWantedBlobs(_ now: ContinuousClock.Instant) async {
        let missing: [BlobWant]
        do {
            missing = try await store.missingWantedBlobs()
        } catch {
            await record(error)
            return
        }
        let retryFailed = blobRetryAt.map { now >= $0 } ?? true
        let due = missing.filter { $0.error == nil || retryFailed }
        blobsWithErrors = missing.contains { $0.error != nil }
        guard !due.isEmpty else { return }
        let store = store
        let remote = remote
        let layout = layout
        let limit = policy.maxConcurrentBlobDownloads
        let failures = await withTaskGroup(of: Bool.self) { group in
            var failures = 0
            var running = 0
            for want in due {
                if running == limit, let ok = await group.next() {
                    running -= 1
                    if !ok { failures += 1 }
                }
                running += 1
                group.addTask {
                    do {
                        let data = try await remote.get(layout.blobKey(want.hash))
                        try await store.storeDownloadedBlob(data, hash: want.hash)
                        return true
                    } catch {
                        try? await store.recordBlobFailure(
                            want.hash, error: String(describing: error))
                        return false
                    }
                }
            }
            for await ok in group where !ok { failures += 1 }
            return failures
        }
        if failures > 0 {
            blobFailures += 1
            blobRetryAt = now + backoff(blobFailures)
            blobsWithErrors = true
        } else {
            blobFailures = 0
            blobRetryAt = nil
            blobsWithErrors = false
        }
    }

    // MARK: Timing

    private func backoff(_ failures: Int) -> Duration {
        let exponent = min(failures - 1, 20)
        return min(policy.retryBase * (1 << exponent), policy.retryMax)
    }

    /// When the engine next has something to do without being woken.
    public func nextDeadline() -> ContinuousClock.Instant? {
        var deadlines: [ContinuousClock.Instant] = [nextDiscoveryAt]
        if hasUncut {
            if let at = lastNewOperationAt { deadlines.append(at + policy.idleBeforeCut) }
            if let at = oldestUncutAt { deadlines.append(at + policy.maxPendingAge) }
        }
        if hasUnuploaded { deadlines.append(uploadRetryAt ?? clock.now) }
        if let driftRetryAt { deadlines.append(driftRetryAt) }
        if blobsWithErrors, let blobRetryAt { deadlines.append(blobRetryAt) }
        return deadlines.min()
    }

    private func wake() {
        if let continuation = wakeContinuation {
            wakeContinuation = nil
            continuation.resume()
        } else {
            pendingWake = true
        }
    }

    private func waitForWake() async {
        if pendingWake || stopping {
            pendingWake = false
            return
        }
        let deadline = nextDeadline()
        let clock = clock
        await withCheckedContinuation { continuation in
            wakeContinuation = continuation
            if let deadline {
                timerTask = Task { [weak self] in
                    if (try? await clock.sleep(until: deadline)) != nil {
                        await self?.wake()
                    }
                }
            }
        }
        timerTask?.cancel()
        timerTask = nil
    }

    // MARK: Errors

    private func record(_ error: any Error) async {
        passHadError = true
        try? await store.setSyncText("last_error", String(describing: error))
    }

    /// Clears the recorded error after a pass without errors.
    private func persistLastError() async {
        if !passHadError && uploadError == nil && downloadError == nil {
            if (try? await store.syncText("last_error")) != nil {
                try? await store.setSyncText("last_error", nil)
            }
        }
    }
}
