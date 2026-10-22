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
    /// How often discovery also lists `ops/` for newer format versions.
    public var formatCheckInterval: Duration = .seconds(3600)
    /// Retry delays after failures double from this...
    public var retryBase: Duration = .seconds(2)
    /// ...up to this.
    public var retryMax: Duration = .seconds(300)
    /// A want whose download failed is retried after this, doubling...
    public var blobRetryBase: Duration = .seconds(30)
    /// ...up to this (a client wanting it again retries at once).
    public var blobRetryMax: Duration = .seconds(3600)
    public var maxConcurrentBlobDownloads = 4
    /// A join waits for operations deferred for clock drift only until this
    /// long after it first waits for one (docs/storage-sync.md, Re-seeding
    /// a lost remote); it goes on without those that apply later.
    public var joinDriftWait: Duration = .seconds(600)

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
    /// Invalid operations received and applied as empty operations.
    public var invalidOperations: Int
    /// How far this machine's clock is ahead of object storage's (ms), from
    /// `sync_state.clock_offset_ms`.
    public var clockOffsetMilliseconds: Int64?
    /// Whether that offset exceeds half of `maxDrift`.
    public var clockSkewWarning: Bool
    /// A rebuild or a new identity in progress.
    public var maintenance: Maintenance?
    /// Set when other devices use a format this version does not know.
    public var upgradeNeeded: String?
    /// Set when the engine stopped syncing (the remote lost data or is the
    /// wrong one); re-seeding is the recovery.
    public var stopped: String?
    /// Nodes whose data differed when joining a re-seeded remote.
    public var joinDifferingData: [String]
    /// One-off diagnostics kept until dismissed (`sync_state.notices`).
    public var notices: [String]
}

public enum SyncEngineError: Error, Equatable, CustomStringConvertible, LocalizedError {
    case missingOwnOperation(seq: UInt64)
    /// A blob referenced by an operation to upload is neither on this device
    /// (intact) nor in object storage. The operations are uploaded anyway.
    case blobUnavailable(BlobHash)
    /// The same with the blob's file on this device damaged (its content
    /// does not match its name).
    case blobDamaged(BlobHash)
    /// An own operation is not valid; it is not uploaded, and uploads stop
    /// until it is fixed.
    case invalidOwnOperation(seq: UInt64, reason: String)
    /// Object storage has fewer of this device's operations than it
    /// recorded as uploaded.
    case remoteBehind(remoteLastSeq: UInt64, uploadedSeq: UInt64)
    /// Other devices use a format this version does not know.
    case upgradeNeeded(String)
    /// A segment kept disappearing between listing and fetching.
    case listingUnstable(device: DeviceID)
    case stopped
    /// Another program's maintenance (a migration) holds up syncing.
    case waitingForMaintenance

    public var description: String {
        switch self {
        case .missingOwnOperation(let seq):
            "This device's operation \(seq) is missing from the database, so it cannot be "
                + "uploaded"
        case .blobUnavailable(let hash):
            "The data \(hash.hex) is referenced by an operation to upload but is neither on "
                + "this device nor in object storage: it was lost before it was uploaded; "
                + "the operations are uploaded without it"
        case .blobDamaged(let hash):
            "The data \(hash.hex) is damaged on this device (its content does not match its "
                + "name) and object storage does not have it, so it can't be uploaded; the "
                + "operations that refer to it are uploaded without it"
        case .invalidOwnOperation(let seq, let reason):
            "This device's operation \(seq) is invalid, so it is not uploaded and uploads "
                + "stop until it is fixed: \(reason)"
        case .remoteBehind(let remote, let uploaded):
            "Object storage has this device's operations only up to \(remote), but "
                + "\(uploaded) were uploaded: the remote lost data or is the wrong one. "
                + "Syncing stopped; re-seed the remote to recover"
        case .upgradeNeeded(let what):
            "\(what); update this program to sync"
        case .listingUnstable(let device):
            "The segments of device \(device.hex) kept disappearing between listing and "
                + "fetching"
        case .stopped: "The sync engine has stopped"
        case .waitingForMaintenance:
            "Another program is changing the database (maintenance); syncing waits for it "
                + "to finish"
        }
    }

    public var errorDescription: String? { description }
}

/// The one sync engine of a database (elected by `EngineLock`). It
/// reconciles state rather than answering requests: whenever it wakes (on
/// start, on the change notification, on its timers, or when asked) it
/// finishes maintenance it started, uploads own operations that are not
/// uploaded, downloads new remote operations, retries deferred ones that
/// became applicable, and downloads wanted blobs that are missing.
public actor SyncEngine {
    public nonisolated let store: GraphStore
    public nonisolated let remote: any ObjectStore
    public nonisolated let layout: RemoteLayout
    public nonisolated let policy: SyncPolicy
    private let clock: any SyncClock
    private var lock: EngineLock?
    /// The device id the engine's per-device state (below) belongs to.
    /// Another program may give the database a new identity at any time;
    /// each pass starts by reading it, and work started under the old id
    /// records nothing under the new one.
    private var device: DeviceID
    /// Set when a step found the identity changed under it: the rest of the
    /// pass is skipped and a new pass runs at once.
    private var identityChangedDuringPass = false

    // Upload
    private var knownLastOwnSeq: UInt64?
    private var lastNewOperationAt: ContinuousClock.Instant?
    private var oldestUncutAt: ContinuousClock.Instant?
    private var hasUncut = false
    private var hasUnuploaded = false
    private var uploadFailures = 0
    private var uploadRetryAt: ContinuousClock.Instant?
    private var uploadError: (any Error)?
    private var remoteBlobs: Set<BlobHash> = []
    private var stoppedError: SyncEngineError?

    // The own-remote check, which discovery and upload wait for
    /// Whether this run compared the remote's own segments above
    /// `uploaded_seq` with the local operations.
    private var checkedOwnRemote = false
    private var ownCheckFailures = 0
    private var ownCheckRetryAt: ContinuousClock.Instant?
    private var ownCheckError: (any Error)?
    /// Objects that are not segments this version can apply (malformed
    /// keys, invalid segments, segments of an unknown format version):
    /// reported once and not fetched again by this run, since object keys
    /// are immutable.
    private var skippedKeys: Set<String> = []
    /// Whether this run skipped a segment of an unknown format version.
    private var skippedNewerFormat = false
    /// Segments whose content did not match their key's hash, by how many
    /// fetches in this run did not.
    private var hashMismatches: [String: Int] = [:]
    /// How many fetches of a segment must fail the content-hash check
    /// before it counts as invalid rather than damaged in transit.
    static let hashMismatchFetches = 2

    // Discovery
    private var discoveryRequested = true
    private var discoveryInterval: Duration
    private var nextDiscoveryAt: ContinuousClock.Instant
    private var nextFormatCheckAt: ContinuousClock.Instant
    private var downloadFailures = 0
    /// Whether the graph changed (here or remotely) since the last discovery.
    private var changedSinceDiscovery = false
    private var downloadError: (any Error)?
    private var upgradeNeeded: String?
    private var joinDifferingData: [String] = []

    // Maintenance
    private enum MaintenancePhase {
        case clear
        /// The engine's own rebuild or join, not finished yet (retried with
        /// backoff).
        case inProgress
        /// Another program's (a migration, or a value this version does not
        /// know): the engine waits for the change notification.
        case waitingForAnotherProgram
    }
    private var maintenancePhase = MaintenancePhase.clear
    private var maintenanceFailures = 0
    private var maintenanceRetryAt: ContinuousClock.Instant?
    private var maintenanceError: (any Error)?
    /// Whether this run applied kept and deferred operations again.
    private var appliedKept = false
    /// Until when a join waits for operations deferred for clock drift:
    /// `joinDriftWait` after it first waited for one in this run.
    private var joinDriftDeadline: ContinuousClock.Instant?

    // Deferred operations and blobs
    private var driftRetryAt: ContinuousClock.Instant?
    /// When each want whose download failed is retried.
    private var blobRetryAt: [BlobHash: ContinuousClock.Instant] = [:]
    /// Blob downloads run beside the passes, so that uploads, discovery and
    /// flushes never wait for them. Each pass refreshes the queue of due
    /// wants, in the order they are served.
    private var blobQueue: [BlobWant] = []
    private var blobsInFlight: Set<BlobHash> = []
    private var blobDownloads: Task<Void, Never>?
    /// The last step of joining a re-seeded remote (uploading the blobs it
    /// lacks) runs beside the passes too, with a backoff of its own.
    private var joinBlobUploads: Task<Void, Never>?
    private var joinBlobFailures = 0
    private var joinBlobRetryAt: ContinuousClock.Instant?
    private var joinBlobError: (any Error)?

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
        self.device = store.deviceID
        self.clock = clock
        self.policy = policy
        self.discoveryInterval = policy.activeDiscoveryInterval
        self.nextDiscoveryAt = clock.now
        self.nextFormatCheckAt = clock.now
    }

    /// The embedded engine (the iOS app): takes the engine lock if it is
    /// free and starts; nil if another process runs the engine.
    public static func startIfLockAvailable(
        store: GraphStore, remote: any ObjectStore, prefix: String,
        clock: any SyncClock = SystemSyncClock(), policy: SyncPolicy = SyncPolicy()
    ) async throws -> SyncEngine? {
        guard let lock = try await EngineLock.tryAcquire(graph: store.directory) else { return nil }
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
        blobDownloads?.cancel()
        joinBlobUploads?.cancel()
        await blobDownloads?.value
        await joinBlobUploads?.value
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
        guard isRunning else { throw SyncEngineError.stopped }
        await flushPass()
        // A pass that found a new identity under it starts again under it.
        for _ in 0..<3 where identityChangedDuringPass {
            await flushPass()
        }
        // Stopped while the pass waited for earlier work: it did nothing.
        guard isRunning else { throw SyncEngineError.stopped }
        if let stoppedError { throw stoppedError }
        // Nothing is uploaded during maintenance (a join that waits, say).
        if maintenancePhase != .clear {
            throw maintenanceError ?? SyncEngineError.waitingForMaintenance
        }
        if !checkedOwnRemote, let ownCheckError { throw ownCheckError }
        if let uploadError, hasUnuploaded { throw uploadError }
    }

    /// Rebuilds the materialized tables from object storage plus the kept
    /// operations (docs/storage-sync.md, Rebuilding). Needs the network. If
    /// it is interrupted, the engine resumes it when it next runs.
    public func rebuild() async throws {
        try await serialized {
            guard await self.isRunning else { throw SyncEngineError.stopped }
            // It would read the referenced blobs of a partial rebuild.
            await self.cancelJoinBlobUploads()
            try await self.store.beginRebuild()
            await self.forgetRemoteBlobs()
            _ = try await self.download(inMaintenance: true)
            try await self.store.finishRebuild()
        }
    }

    private func forgetRemoteBlobs() { remoteBlobs = [] }

    private func cancelJoinBlobUploads() async {
        joinBlobUploads?.cancel()
        await joinBlobUploads?.value
    }

    /// Whether the engine may work: it holds the lock and is not stopping.
    /// Once stopped, another engine (with other settings) may run, so a
    /// stopped engine refuses every pass.
    private var isRunning: Bool { lock != nil && !stopping }

    /// Ends this engine as if its process had exited: it releases the lock
    /// without uploading anything. For tests.
    func simulateExit() {
        stopping = true
        blobDownloads?.cancel()
        joinBlobUploads?.cancel()
        lock = nil
    }

    /// Waits until no blob download is running or queued, and no upload of
    /// the blobs a joined remote lacks is running. For tests.
    func blobTransfersFinished() async {
        while let downloads = blobDownloads { await downloads.value }
        await joinBlobUploads?.value
    }

    public func status() async throws -> SyncStatus {
        let lastOwn = try await store.lastOwnSeq()
        // Clamped: a damaged or hand-edited sync_state must not trap.
        let pending = lastOwn - min(try await store.uploadedSeq(), lastOwn)
        let offset = try await store.syncInteger(SyncStateKey.clockOffset)
        return SyncStatus(
            pendingOperations: pending,
            lastError: try await store.syncText(SyncStateKey.lastError),
            deferred: try await store.deferredSummary(),
            missingBlobs: try await store.missingWantedBlobCount(),
            invalidOperations: try await store.invalidOperationCount(),
            clockOffsetMilliseconds: offset,
            clockSkewWarning: offset.map { $0.magnitude > store.options.maxDrift / 2 } ?? false,
            // A value this version does not know is in the last error.
            maintenance: try? await store.maintenance(),
            upgradeNeeded: upgradeNeeded,
            stopped: stoppedError?.description,
            joinDifferingData: joinDifferingData,
            notices: try await store.notices())
    }

    // MARK: Reconciling

    /// One reconciliation pass at the clock's current time. The run loop
    /// calls it; tests call it directly with a manual clock.
    public func runDueWork() async {
        try? await serialized { await self.reconcile(flushing: false) }
    }

    /// A pass that cuts and uploads everything pending at once, and retries
    /// a failed own-remote check or maintenance without waiting for their
    /// backoff (which later passes keep).
    private func flushPass() async {
        try? await serialized { await self.reconcile(flushing: true) }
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

    /// A flush only adds uploading, and must be quick (the iOS app has
    /// seconds): it does not look at blob wants.
    private func reconcile(flushing: Bool) async {
        guard isRunning else { return }
        passHadError = false
        identityChangedDuringPass = false
        let now = clock.now
        if let stoppedError {
            await record(stoppedError)
            return
        }
        switch await maintenanceIfDue(now, forced: flushing) {
        case .clear:
            do {
                let current = try await store.refreshedDeviceID()
                if current != device { adoptIdentity(current) }
                try await observeOwnOperations(now)
                if !appliedKept {
                    try await store.applyKeptAndDeferredOperations()
                    appliedKept = true
                }
            } catch {
                await record(error)
            }
            if await checkOwnRemoteIfDue(now, forced: flushing), !identityChangedDuringPass {
                await uploadIfDue(now, forced: flushing)
                if !identityChangedDuringPass { await discoverIfDue(now) }
            }
            if identityChangedDuringPass {
                pendingWake = true
                return
            }
            await retryDeferredIfDue()
            if !flushing {
                await scheduleBlobDownloads(now)
                await scheduleJoinBlobUploads(now)
            }
        case .inProgress:
            if !flushing { await scheduleBlobDownloads(now) }
        case .waitingForAnotherProgram:
            break
        }
        await persistLastError()
    }

    /// Finishes maintenance unless it is backing off after a failure, and
    /// records the phase for `nextDeadline`.
    private func maintenanceIfDue(
        _ now: ContinuousClock.Instant, forced: Bool
    ) async -> MaintenancePhase {
        if let retryAt = maintenanceRetryAt, now < retryAt, !forced {
            return maintenancePhase
        }
        let phase: MaintenancePhase
        do {
            phase = try await finishMaintenance()
            maintenanceFailures = 0
            maintenanceRetryAt = nil
            maintenanceError = nil
        } catch GraphStoreError.unknownMaintenance(let value) {
            // Neither finished nor retried here: the program that set it
            // clears it, and the change notification wakes the engine.
            phase = .waitingForAnotherProgram
            await record(GraphStoreError.unknownMaintenance(value))
        } catch GraphStoreError.inMaintenance(.migrating) {
            phase = .waitingForAnotherProgram
        } catch let waiting as JoinWaitsForClockDrift {
            // Retried when the deferral ends, a known time.
            maintenanceRetryAt = instant(atWall: waiting.retryAt)
            maintenanceError = waiting
            phase = .inProgress
            await record(waiting)
        } catch {
            maintenanceFailures += 1
            maintenanceRetryAt = now + backoff(maintenanceFailures)
            maintenanceError = error
            phase = .inProgress
            await record(error)
        }
        maintenancePhase = phase
        return phase
    }

    /// Resumes maintenance that the engine started (a rebuild, or joining a
    /// re-seeded remote) and was interrupted. During maintenance the engine
    /// neither uploads nor discovers.
    private func finishMaintenance() async throws -> MaintenancePhase {
        switch try await store.maintenance() {
        case nil:
            return .clear
        case .migrating:
            return .waitingForAnotherProgram
        case .rebuilding:
            _ = try await download(inMaintenance: true)
            try await store.finishRebuild()
            return .clear
        case .newIdentity:
            // Joining a re-seeded remote (taking a new identity because of a
            // copy is one transaction, so it is never left in progress).
            var left: (count: Int, reasons: [String: Int]) = (0, [:])
            if try await store.isJoining() {
                _ = try await download(inMaintenance: true)
                // The re-issued edits must see every operation of the new
                // remote (a removal removes only the tags live then), so the
                // join waits for those deferred for clock drift, which apply
                // at a known time, but only up to a bound, since clients
                // can't write meanwhile. What waiting cannot bring (a newer
                // format, a gap no segment fills) or brings too late is left
                // out, with a notice.
                try await store.retryDeferred()
                let deferred = try await store.deferredSummary()
                left = (deferred.count, deferred.reasons)
                if let retryAt = deferred.nextRetryAt {
                    let deadline = joinDriftDeadline ?? clock.now + policy.joinDriftWait
                    joinDriftDeadline = deadline
                    if instant(atWall: retryAt) <= deadline {
                        throw JoinWaitsForClockDrift(retryAt: retryAt)
                    }
                }
                joinDriftDeadline = nil
            }
            // Clears the maintenance; the blobs the remote lacks are
            // uploaded afterwards, beside the passes.
            let report = try await store.finishJoining()
            joinDifferingData = report.differingData
            // Only skipped segments may have held operations: an object
            // whose key is not a segment key held none.
            let skipped = skippedKeys.count { layout.parseSegmentKey($0) != nil }
            if left.count > 0 || skipped > 0 {
                await notice(.joinIncomplete, JoinIncomplete(
                    deferred: left.reasons, skippedSegments: skipped))
            }
            if !report.differingData.isEmpty {
                await notice(.joinConflict, JoinConflict(nodes: report.differingData))
            }
            knownLastOwnSeq = nil
            return .clear
        }
    }

    /// Forgets the state that belonged to the old device id. The own-remote
    /// check runs again, for the new id.
    private func adoptIdentity(_ current: DeviceID) {
        device = current
        knownLastOwnSeq = nil
        oldestUncutAt = nil
        hasUncut = false
        hasUnuploaded = false
        uploadFailures = 0
        uploadRetryAt = nil
        uploadError = nil
        checkedOwnRemote = false
        ownCheckFailures = 0
        ownCheckRetryAt = nil
        ownCheckError = nil
    }

    /// Another program gave the database a new identity during a step:
    /// nothing was recorded under it, and a new pass starts at once.
    private func identityChanged(to current: DeviceID) {
        adoptIdentity(current)
        identityChangedDuringPass = true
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

    private func uploadIfDue(_ now: ContinuousClock.Instant, forced: Bool) async {
        do {
            let lastOwn = try await store.lastOwnSeq()
            let uploaded = try await store.uploadedSeq()
            // A cut above the last own seq was recorded under an identity
            // since replaced: it counts for nothing, and a fresh cut is
            // recorded before anything is uploaded.
            let recorded = try await store.cutSeq()
            var cut = recorded > lastOwn ? uploaded : max(recorded, uploaded)
            if lastOwn > cut {
                if oldestUncutAt == nil { oldestUncutAt = now }
                let pendingBytes = try await store.ownOperationSizes(after: cut)
                    .reduce(0) { $0 + $1.size }
                let idle = lastNewOperationAt.map { now >= $0 + policy.idleBeforeCut } ?? true
                let old = oldestUncutAt.map { now >= $0 + policy.maxPendingAge } ?? false
                if forced || idle || old || pendingBytes >= policy.maxSegmentBytes {
                    cut = lastOwn
                    // Durable before anything up to it is uploaded.
                    try await store.recordCut(cut, device: device)
                    oldestUncutAt = nil
                }
            }
            hasUncut = lastOwn > cut
            hasUnuploaded = cut > uploaded
            guard hasUnuploaded else { return }
            if let retryAt = uploadRetryAt, now < retryAt, !forced { return }
            try await upload(device, through: cut)
            hasUnuploaded = false
            uploadFailures = 0
            uploadRetryAt = nil
            uploadError = nil
            // Look for remote changes after uploading.
            discoveryRequested = true
        } catch GraphStoreError.identityChanged(let old, let current) {
            identityChanged(to: current)
            // Reported by `flush`; not a failure to back off from.
            uploadError = GraphStoreError.identityChanged(from: old, to: current)
            hasUnuploaded = true
        } catch {
            uploadFailures += 1
            uploadRetryAt = now + backoff(uploadFailures)
            uploadError = error
            await record(error)
        }
    }

    /// Runs the own-remote check until it has succeeded once (retrying with
    /// backoff, or at once when asked to flush); returns whether it has, which
    /// discovery and upload wait for.
    private func checkOwnRemoteIfDue(_ now: ContinuousClock.Instant, forced: Bool) async -> Bool {
        if checkedOwnRemote { return true }
        if let retryAt = ownCheckRetryAt, now < retryAt, !forced { return false }
        do {
            try await checkOwnRemote(device)
            checkedOwnRemote = true
            ownCheckFailures = 0
            ownCheckRetryAt = nil
            ownCheckError = nil
            return true
        } catch GraphStoreError.identityChanged(_, let current) {
            identityChanged(to: current)
            return false
        } catch {
            ownCheckFailures += 1
            ownCheckRetryAt = now + backoff(ownCheckFailures)
            ownCheckError = error
            await record(error)
            return false
        }
    }

    /// When it starts, before its first discovery and upload, the engine
    /// compares this device's segments above `uploaded_seq` with the local
    /// operations (docs/storage-sync.md, The engine double-checks against
    /// the remote): segments holding exactly local operations (a crash
    /// between uploading and recording) advance `uploaded_seq`; any other
    /// content means this database is a copy, which takes a new identity
    /// (after recording the matching ones as uploaded); a remote whose last
    /// own seq is below `uploaded_seq` stops syncing.
    private func checkOwnRemote(_ device: DeviceID) async throws {
        let uploaded = try await store.uploadedSeq()
        // One listing has the segments ending at `uploaded_seq` and above.
        let listed = try await remote.listAll(
            prefix: layout.devicePrefix(device),
            startAfter: layout.startAfter(device: device, seq: max(uploaded, 1) - 1)
        ).objects.compactMap { object in
            layout.parseSegmentKey(object.key).map { (object.key, $0) }
        }.filter { $0.1.device == device && !skippedKeys.contains($0.0) }
        var confirmed = uploaded
        var confirmedKey: String?
        var isCopy = false
        var validAbove = false
        segments: for (key, name) in listed where name.seqEnd > uploaded {
            let segment: Segment
            do {
                segment = try Segment.validated(
                    try await remote.get(key), key: key, name: name, graph: store.graphID)
            } catch SegmentError.unsupportedVersion(_) {
                // A newer program holding this device id wrote it: a copy,
                // or this database before a crash and a downgrade. A new
                // identity is right for the copy, and costs the other only
                // a new id and duplicates of facts (they add and remove the
                // same things); stopping until an upgrade would hold back
                // every edit of this device meanwhile.
                isCopy = true
                break segments
            } catch let error as SegmentError {
                try await skipInvalidOwnObject(key, after: error)
                continue
            }
            validAbove = true
            for (i, bytes) in segment.operations.enumerated() {
                let seq = segment.seqStart + UInt64(i)
                guard seq > confirmed else { continue }
                let local = try await store.operations(device: device, after: seq - 1, through: seq)
                guard seq == confirmed + 1, local.first?.bytes == bytes else {
                    isCopy = true
                    break segments
                }
                confirmed = seq
                confirmedKey = seq == segment.seqEnd ? key : nil
            }
        }
        if !validAbove, !isCopy, uploaded > 0 {
            // Judged on valid segments only: junk cannot hide a lost remote,
            // even under a key that ends at uploaded_seq. The segment this
            // engine uploaded and recorded is not fetched: keys are
            // content-hashed and objects immutable, so the object under its
            // key is that upload.
            let recorded = try await store.syncText(SyncStateKey.uploadedKey)
            var holdsUploaded = false
            for (key, name) in listed where name.seqEnd == uploaded {
                if key == recorded {
                    holdsUploaded = true
                    break
                }
                do {
                    _ = try Segment.validated(
                        try await remote.get(key), key: key, name: name, graph: store.graphID)
                    holdsUploaded = true
                    break
                } catch SegmentError.unsupportedVersion(_) {
                    holdsUploaded = true  // a segment all the same
                    break
                } catch let error as SegmentError {
                    try await skipInvalidOwnObject(key, after: error)
                }
            }
            if !holdsUploaded {
                // Listed in full only now, for the report.
                let remoteLast = try await remote.listAll(prefix: layout.devicePrefix(device))
                    .objects.filter { !skippedKeys.contains($0.key) }
                    .compactMap { layout.parseSegmentKey($0.key) }
                    .filter { $0.device == device && $0.seqEnd <= uploaded }
                    .map(\.seqEnd).max() ?? 0
                // Wherever the check runs (at start, or for discovery):
                // uploading would leave a gap no device can fill.
                let behind = SyncEngineError.remoteBehind(
                    remoteLastSeq: remoteLast, uploadedSeq: uploaded)
                stoppedError = behind
                throw behind
            }
        }
        if confirmed > uploaded {
            try await store.markUploaded(device: device, through: confirmed, key: confirmedKey)
        } else if !isCopy {
            // The check passes only for the id the database still has.
            try await verifyIdentity(device)
        }
        if isCopy {
            try await store.takeNewIdentity(replacing: device)
            adoptIdentity(store.deviceID)
            // The new id is fresh: object storage has nothing of it.
            checkedOwnRemote = true
            await notice(.copyDetected, CopyDetected(oldDevice: device, newDevice: store.deviceID))
        }
    }

    /// An object under this device's own prefix that failed the segment
    /// checks with `error`: perhaps damaged in transit, so the check is
    /// tried again (this throws `error`) until it has failed
    /// `hashMismatchFetches` fetches; otherwise, since keys are
    /// content-hashed, it is not one of this device's uploads and holds
    /// none of its operations: it is skipped, with a notice.
    private func skipInvalidOwnObject(_ key: String, after error: SegmentError) async throws {
        if fetchesAgain(key, after: error) { throw error }
        skippedKeys.insert(key)
        await notice(.invalidSegment, InvalidOwnSegment(error: error))
    }

    /// Whether a segment that failed its checks with `error` is fetched
    /// again: one whose content did not match its key's hash may have been
    /// damaged in transit, and is fetched again (with the download or check
    /// backoff) until `hashMismatchFetches` fetches failed so; then, and
    /// for every other failure, it is invalid.
    private func fetchesAgain(_ key: String, after error: SegmentError) -> Bool {
        guard case .contentHashMismatch = error else { return false }
        hashMismatches[key, default: 0] += 1
        return hashMismatches[key]! < Self.hashMismatchFetches
    }

    /// Throws `identityChanged` unless the database still writes as
    /// `device`.
    private func verifyIdentity(_ device: DeviceID) async throws {
        let current = try await store.refreshedDeviceID()
        guard current == device else {
            throw GraphStoreError.identityChanged(from: device, to: current)
        }
    }

    /// Outside a rebuild or join, a segment of this device's id holding
    /// operations above its last own seq is evidence of a copy: the check
    /// runs again and takes a new identity before anything is applied.
    private func lookForCopy() async throws {
        let above = try await remote.listAll(
            prefix: layout.devicePrefix(device),
            startAfter: layout.startAfter(device: device, seq: try await store.lastOwnSeq())
        ).objects
        guard above.contains(where: {
            layout.parseSegmentKey($0.key) != nil && !skippedKeys.contains($0.key)
        }) else { return }
        try await checkOwnRemote(device)
    }

    /// Uploads own operations above `uploaded_seq` through `cut`, as
    /// segments of at most `maxSegmentBytes` (at least one operation each),
    /// strictly in seq order, blobs first. Chunking is a function of
    /// `uploaded_seq` and `cut`, so a retry writes the same keys with the
    /// same content.
    private func upload(_ device: DeviceID, through cut: UInt64) async throws {
        try await verifyIdentity(device)
        var uploaded = try await store.uploadedSeq()
        while uploaded < cut {
            let ops = try await store.operations(device: device, after: uploaded, through: cut)
            // As many operations as the encoded segment has room for.
            var chunk: [StoredOperation] = []
            var embedded = 0
            for op in ops {
                guard op.id.seq == uploaded + UInt64(chunk.count) + 1 else { break }
                let size = Segment.embeddedSize(op.bytes.count)
                if !chunk.isEmpty,
                    Segment.encodedSize(
                        seqStart: uploaded + 1, seqEnd: op.id.seq, count: chunk.count + 1,
                        embeddedSize: embedded + size) > policy.maxSegmentBytes
                { break }
                chunk.append(op)
                embedded += size
            }
            guard let first = chunk.first, let last = chunk.last else {
                throw SyncEngineError.missingOwnOperation(seq: uploaded + 1)
            }
            for op in chunk {
                // Own operations, including the CLI's, are validated before
                // they leave the device.
                let decoded: DecodedOperation
                do {
                    decoded = try GraphOperation.decode(op.bytes)
                } catch {
                    throw SyncEngineError.invalidOwnOperation(seq: op.id.seq, reason: error.message)
                }
                guard case .v1(let valid, _) = decoded, valid.id == op.id else {
                    throw SyncEngineError.invalidOwnOperation(
                        seq: op.id.seq, reason: "not a format-1 operation of this device and seq")
                }
                for case .setData(_, let blob?) in valid.actions {
                    try await ensureUploaded(blob.hash)
                }
            }
            let segment = Segment(
                graph: store.graphID, device: device, seqStart: first.id.seq,
                seqEnd: last.id.seq, operations: chunk.map(\.bytes))
            let encoded = segment.encoded()
            let key = layout.segmentKey(segment, encoded: encoded)
            try await remote.put(key, data: encoded)
            try await store.markUploaded(device: device, through: last.id.seq, key: key)
            uploaded = last.id.seq
        }
    }

    /// Starts the last step of joining a re-seeded remote while
    /// `join_uploading_blobs` is set, unless it runs or backs off after a
    /// failure. It runs beside the passes, as blob downloads do, so that
    /// discovery, uploads, flushes and stopping never wait for it, and
    /// backs off on its own, so that its failures never hold up the
    /// device's own uploads.
    private func scheduleJoinBlobUploads(_ now: ContinuousClock.Instant) async {
        guard joinBlobUploads == nil, !stopping else { return }
        do {
            guard try await store.joinUploadsBlobs() else {
                joinBlobFailures = 0
                joinBlobRetryAt = nil
                joinBlobError = nil
                return
            }
        } catch {
            await record(error)
            return
        }
        if let retryAt = joinBlobRetryAt, now < retryAt { return }
        joinBlobRetryAt = nil
        joinBlobUploads = Task { await self.uploadBlobsTheJoinedRemoteLacks() }
    }

    /// The last step of joining a re-seeded remote (whose re-seeding device
    /// may have lacked blobs): uploads the referenced blobs this device has
    /// that object storage lacks, as one listing of the remote's blobs
    /// shows. Recorded in `sync_state`, so that a restarted engine resumes
    /// it.
    private func uploadBlobsTheJoinedRemoteLacks() async {
        do {
            let listed = Set(try await remote.listAll(prefix: layout.blobsPrefix).objects
                .map(\.key))
            for blob in try await store.referencedBlobs()
            where !listed.contains(layout.blobKey(blob.hash)) && store.blobs.contains(blob.hash)
            {
                try Task.checkCancellation()
                try await uploadBlob(blob.hash, holdsOperations: false)
            }
            try Task.checkCancellation()
            try await store.endJoinBlobUploads()
            joinBlobFailures = 0
            joinBlobError = nil
        } catch {
            // Stopping is not a failure: a restarted engine resumes it.
            if !Task.isCancelled {
                joinBlobFailures += 1
                joinBlobRetryAt = clock.now + backoff(joinBlobFailures)
                joinBlobError = error
                await record(error)
                // The loop sleeps until the next deadline, now this retry's.
                wake()
            }
        }
        joinBlobUploads = nil
    }

    /// Uploads a blob unless object storage has it.
    private func ensureUploaded(_ hash: BlobHash) async throws {
        if remoteBlobs.contains(hash) { return }
        if try await remote.head(layout.blobKey(hash)) == nil {
            try await uploadBlob(hash, holdsOperations: true)
        }
        remoteBlobs.insert(hash)
    }

    /// Uploads a blob, verifying its hash first. A blob missing here (or
    /// damaged) is recorded as an error, and the upload goes on without it.
    /// Any other failure to read it fails the upload, which is retried, with
    /// a notice (`holdsOperations`: the operations that refer to it wait):
    /// it may be passing (file protection while the device is locked) or
    /// fixable (permissions), and once the operations are uploaded nothing
    /// would upload it any more.
    private func uploadBlob(_ hash: BlobHash, holdsOperations: Bool) async throws {
        let content: Data
        do {
            content = try store.blobs.read(hash, verify: true)
        } catch .blobNotFound {
            await notice(.dataLost, SyncEngineError.blobUnavailable(hash))
            return
        } catch .blobHashMismatch {
            await notice(.dataLost, SyncEngineError.blobDamaged(hash))
            return
        } catch {
            await notice(.uploadBlocked, BlobUnreadable(
                hash: hash, error: error, holdsOperations: holdsOperations))
            throw error
        }
        try await remote.put(layout.blobKey(hash), data: content)
        remoteBlobs.insert(hash)
    }

    private func discoverIfDue(_ now: ContinuousClock.Instant) async {
        guard discoveryRequested || now >= nextDiscoveryAt else { return }
        discoveryRequested = false
        do {
            let applied = try await download()
            // After downloading, which reports segments of a newer format.
            if now >= nextFormatCheckAt {
                try await checkFormats()
                nextFormatCheckAt = now + policy.formatCheckInterval
            }
            await recordClockOffset()
            downloadFailures = 0
            downloadError = nil
            // Every 30 s while the graph changes anywhere, backing off to
            // 5 min while it does not.
            discoveryInterval = applied > 0 || changedSinceDiscovery
                ? policy.activeDiscoveryInterval
                : min(discoveryInterval * 2, policy.idleDiscoveryInterval)
            changedSinceDiscovery = false
            nextDiscoveryAt = now + discoveryInterval
        } catch GraphStoreError.identityChanged(_, let current) {
            identityChanged(to: current)
            discoveryRequested = true
        } catch {
            downloadFailures += 1
            downloadError = error
            nextDiscoveryAt = now + min(backoff(downloadFailures), policy.idleDiscoveryInterval)
            await record(error)
        }
    }

    /// A format directory newer than `v1` under `ops/` means other devices
    /// run a newer version.
    private func checkFormats() async throws {
        let versions = try await remote.listAll(prefix: layout.formatsPrefix, delimiter: "/")
            .commonPrefixes.compactMap(layout.parseFormatPrefix)
        if let newest = versions.max(), newest > Segment.formatVersion {
            upgradeNeeded = "Other devices write segments in format v\(newest)"
            await notice(.upgradeNeeded, SyncEngineError.upgradeNeeded(upgradeNeeded!))
        } else if !skippedNewerFormat {
            upgradeNeeded = nil
            try await store.removeNotices(.upgradeNeeded)
        }
    }

    /// Records the offset between this clock and object storage's, when it
    /// moved by more than a second (writing changes the database, which
    /// wakes every client).
    private func recordClockOffset() async {
        guard let offset = await remote.clockOffset() else { return }
        let stored = try? await store.syncInteger(SyncStateKey.clockOffset)
        if stored.flatMap({ $0 }).map({ ($0 - offset).magnitude > 1000 }) ?? true {
            try? await store.setSyncInteger(SyncStateKey.clockOffset, offset)
        }
    }

    /// Lists devices, then each device's segments whose last seq is above
    /// its version vector entry, and applies them. Returns the number of
    /// operations applied. Outside maintenance the device's own segments are
    /// never applied (its own operations come from its own database); during
    /// a rebuild or join only those through `uploaded_seq` are, since the
    /// ones above it are in `op` (or are a copy's, which the own-remote check
    /// handles once maintenance is clear).
    private func download(inMaintenance: Bool = false) async throws -> Int {
        var applied = 0
        let devices = try await remote.listAll(prefix: layout.opsPrefix, delimiter: "/")
            .commonPrefixes.compactMap(layout.parseDevicePrefix)
        let own = inMaintenance ? store.deviceID : self.device
        // Before anything is applied, so that a copy takes its new identity
        // first. Any failure here (a segment damaged in transit included)
        // fails the discovery before another device's segment applies.
        if !inMaintenance, devices.contains(own) { try await lookForCopy() }
        // A segment downloaded below that did not match its content hash
        // (perhaps damaged in transit) fails this download, so that it is
        // retried with the download backoff, after the other devices'
        // segments are applied.
        var damaged: SegmentError?
        for device in devices.filter({ $0 == own }) + devices.filter({ $0 != own }) {
            do {
                if device == own {
                    if inMaintenance {
                        applied += try await download(
                            device, through: try await store.uploadedSeq())
                        continue
                    }
                    // After a new identity, the old id is another device.
                    if device == self.device { continue }
                }
                applied += try await download(device)
            } catch let error as SegmentError {
                guard case .contentHashMismatch = error else { throw error }
                damaged = error
            }
        }
        if let damaged { throw damaged }
        return applied
    }

    private func download(_ device: DeviceID, through limit: UInt64 = .max) async throws -> Int {
        var applied = 0
        // A segment that disappears between listing and fetching (a 404,
        // after compaction) means listing the device again.
        for _ in 0..<3 {
            var token: String?
            let startAfter = layout.startAfter(
                device: device, seq: try await store.versionVector()[device] ?? 0)
            do {
                repeat {
                    let page = try await remote.list(
                        prefix: layout.devicePrefix(device), delimiter: nil,
                        startAfter: startAfter, continuationToken: token, maxKeys: nil)
                    for object in page.objects where !skippedKeys.contains(object.key) {
                        guard let name = layout.parseSegmentKey(object.key), name.device == device
                        else {
                            skippedKeys.insert(object.key)
                            await notice(.invalidSegment, SegmentError.notASegmentKey(object.key))
                            continue
                        }
                        guard name.seqStart <= limit,
                            name.seqEnd > (try await store.versionVector()[device] ?? 0),
                            // Operations already waiting in `deferred` are
                            // not fetched again.
                            try await !store.hasAppliedOrDeferred(
                                device: device, seqStart: name.seqStart,
                                seqEnd: min(name.seqEnd, limit))
                        else { continue }
                        applied += try await applySegment(
                            at: object.key, name: name, through: limit)
                    }
                    token = page.nextContinuationToken
                } while token != nil
                return applied
            } catch ObjectStoreError.notFound {
                continue
            }
        }
        throw SyncEngineError.listingUnstable(device: device)
    }

    /// Fetches, checks and applies one segment. A segment that fails the
    /// checks is not applied; the error is recorded and discovery goes on.
    private func applySegment(
        at key: String, name: RemoteLayout.SegmentName, through limit: UInt64
    ) async throws -> Int {
        let data = try await remote.get(key)
        let segment: Segment
        do {
            segment = try Segment.validated(data, key: key, name: name, graph: store.graphID)
        } catch let error as SegmentError {
            if fetchesAgain(key, after: error) { throw error }
            skippedKeys.insert(key)
            if case .unsupportedVersion(let version) = error {
                skippedNewerFormat = true
                upgradeNeeded = "A segment uses format version \(version)"
                await notice(.upgradeNeeded, SyncEngineError.upgradeNeeded(upgradeNeeded!))
            } else {
                await notice(.invalidSegment, error)
            }
            return 0
        }
        // The store adds a notice for each invalid operation.
        let count = min(name.seqEnd, limit) - name.seqStart + 1
        return try await store.applyRemote(Array(segment.operations.prefix(Int(count)))).applied
    }

    private func retryDeferredIfDue() async {
        do {
            var summary = try await store.deferredSummary()
            if let at = summary.nextRetryAt, at <= store.options.now() {
                try await store.retryDeferred()
                summary = try await store.deferredSummary()
            }
            driftRetryAt = summary.nextRetryAt.map(instant(atWall:))
        } catch {
            await record(error)
        }
    }

    /// Queues the wanted blobs that are missing for download, and starts the
    /// downloads unless they are running. A want with a recorded error is
    /// retried with backoff (30 s doubling to an hour), or at once when a
    /// client wants it again (which clears the error). Wants that clients
    /// may wait on (bit 4, pinned or not) come first, the newest first, then
    /// the other pinned ones, the oldest first.
    private func scheduleBlobDownloads(_ now: ContinuousClock.Instant) async {
        let missing: [BlobWant]
        do {
            missing = try await store.missingWantedBlobs()
        } catch {
            await record(error)
            return
        }
        let errored = Set(missing.filter { $0.error != nil }.map(\.hash))
        blobRetryAt = blobRetryAt.filter { errored.contains($0.key) }
        blobQueue = missing.filter { want in
            !blobsInFlight.contains(want.hash)
                && (want.error == nil || (blobRetryAt[want.hash].map { now >= $0 } ?? true))
        }.sorted { a, b in
            if a.wanted != b.wanted { return a.wanted }
            return a.wanted ? a.wantedAt > b.wantedAt : a.wantedAt < b.wantedAt
        }
        if blobDownloads == nil, !blobQueue.isEmpty, !stopping {
            blobDownloads = Task { await self.downloadQueuedBlobs() }
        }
    }

    /// Downloads queued blobs, `maxConcurrentBlobDownloads` at a time, taking
    /// the next from the head of the queue (which passes refresh) whenever
    /// one finishes.
    private func downloadQueuedBlobs() async {
        let (store, remote, layout) = (store, remote, layout)
        await withTaskGroup(of: (BlobWant, Bool).self) { group in
            var running = 0
            while true {
                while running < policy.maxConcurrentBlobDownloads, !stopping,
                    !blobQueue.isEmpty
                {
                    let want = blobQueue.removeFirst()
                    blobsInFlight.insert(want.hash)
                    running += 1
                    group.addTask {
                        (want, await Self.download(want, store, remote, layout))
                    }
                }
                guard running > 0, let (want, ok) = await group.next() else { break }
                running -= 1
                blobsInFlight.remove(want.hash)
                if ok {
                    blobRetryAt[want.hash] = nil
                } else if !Task.isCancelled {
                    let exponent = min(want.attempts, 20)  // attempts before this failure
                    blobRetryAt[want.hash] = clock.now
                        + min(policy.blobRetryBase * (1 << exponent), policy.blobRetryMax)
                    // The loop sleeps until the next deadline, now this retry's.
                    wake()
                }
            }
        }
        blobDownloads = nil
        // Wants queued by a pass while this was finishing.
        if !blobQueue.isEmpty, !stopping {
            blobDownloads = Task { await self.downloadQueuedBlobs() }
        }
    }

    /// Downloads and stores one wanted blob, recording a failure on the want
    /// (except when the engine is stopping). Returns whether it succeeded.
    private nonisolated static func download(
        _ want: BlobWant, _ store: GraphStore, _ remote: any ObjectStore, _ layout: RemoteLayout
    ) async -> Bool {
        do {
            let data = try await remote.get(layout.blobKey(want.hash))
            try await store.storeDownloadedBlob(data, hash: want.hash)
            return true
        } catch {
            if Task.isCancelled { return false }
            let reason = if case ObjectStoreError.notFound = error {
                "the data was lost before the device that set it uploaded it (\(error))"
            } else {
                String(describing: error)
            }
            try? await store.recordBlobFailure(want.hash, error: reason)
            return false
        }
    }

    // MARK: Timing

    /// The engine clock's instant at the store's physical time `wall` (ms).
    private func instant(atWall wall: UInt64) -> ContinuousClock.Instant {
        let now = store.options.now()
        return clock.now + .milliseconds(Int64(clamping: wall > now ? wall - now : 0))
    }

    private func backoff(_ failures: Int) -> Duration {
        let exponent = min(failures - 1, 20)
        return min(policy.retryBase * (1 << exponent), policy.retryMax)
    }

    /// When the engine next has something to do without being woken.
    public func nextDeadline() -> ContinuousClock.Instant? {
        guard stoppedError == nil else { return nil }
        var deadlines: [ContinuousClock.Instant] = []
        switch maintenancePhase {
        case .waitingForAnotherProgram:
            return nil
        case .inProgress:
            if let maintenanceRetryAt { deadlines.append(maintenanceRetryAt) }
            return (deadlines + blobRetryAt.values).min()
        case .clear:
            break
        }
        if !checkedOwnRemote {
            // Discovery and upload wait for the check.
            deadlines.append(ownCheckRetryAt ?? clock.now)
        } else {
            deadlines.append(nextDiscoveryAt)
            if hasUncut {
                if let at = lastNewOperationAt { deadlines.append(at + policy.idleBeforeCut) }
                if let at = oldestUncutAt { deadlines.append(at + policy.maxPendingAge) }
            }
            if hasUnuploaded { deadlines.append(uploadRetryAt ?? clock.now) }
        }
        if let driftRetryAt { deadlines.append(driftRetryAt) }
        if let joinBlobRetryAt { deadlines.append(joinBlobRetryAt) }
        deadlines += blobRetryAt.values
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

    /// Keeps a one-off diagnostic until a user dismisses it.
    private func notice(_ kind: NoticeKind, _ error: any Error) async {
        do {
            try await store.addNotice(kind, String(describing: error))
        } catch {
            await record(error)
        }
    }

    private func record(_ error: any Error) async {
        passHadError = true
        try? await store.setSyncText(SyncStateKey.lastError, String(describing: error))
    }

    /// Clears the recorded error after a pass without errors.
    private func persistLastError() async {
        if !passHadError && uploadError == nil && downloadError == nil
            && maintenanceError == nil && joinBlobError == nil
        {
            if (try? await store.syncText(SyncStateKey.lastError)) != nil {
                try? await store.setSyncText(SyncStateKey.lastError, nil)
            }
        }
    }
}

/// Reported when the engine found that this database is a copy that its
/// copy marker missed, and gave it a new identity.
struct CopyDetected: Error, CustomStringConvertible {
    let oldDevice: DeviceID
    let newDevice: DeviceID

    var description: String {
        "Object storage has operations of device \(oldDevice.hex) that this database does not "
            + "have: it is a copy of another database. It now writes as device "
            + "\(newDevice.hex)"
    }
}

/// Reported when an object under this device's own prefix is not a valid
/// segment. The error names the object.
struct InvalidOwnSegment: Error, CustomStringConvertible {
    let error: SegmentError

    var description: String {
        "An object under this device's own segments is not a valid segment, so this "
            + "device did not upload it, and it was skipped: \(error)"
    }
}

/// Reported when a blob to upload can't be read (other than missing or
/// damaged). The error names the file.
struct BlobUnreadable: Error, CustomStringConvertible {
    let hash: BlobHash
    let error: GraphStoreError
    /// Whether this device's operations that refer to it wait for it.
    let holdsOperations: Bool

    var description: String {
        let waiting = holdsOperations
            ? "this device's operations that refer to it, and the ones after them, wait to "
                + "be uploaded until it can be read (deleting the file lets them go without "
                + "it, as data lost before upload)"
            : "uploading the data that the joined remote lacks waits until it can be read"
        return "The data \(hash.hex) can't be read for uploading: \(error); it is tried "
            + "again, and \(waiting)"
    }
}

/// Joining a re-seeded remote waits while operations of the new remote are
/// deferred for clock drift.
struct JoinWaitsForClockDrift: Error, CustomStringConvertible {
    /// When the earliest operation deferred for clock drift applies (ms
    /// since the Unix epoch).
    let retryAt: UInt64

    var description: String {
        let at = Date(timeIntervalSince1970: Double(retryAt) / 1000)
        return "Joining the re-seeded remote waits until operations that another device "
            + "stamped ahead of this device's clock apply (at \(at.formatted(.iso8601))), "
            + "before it merges this device's state (join-waits: clock drift)"
    }
}

/// Reported when a join went ahead without operations of the new remote
/// that waiting could not make applicable.
struct JoinIncomplete: Error, CustomStringConvertible {
    /// Deferred operations, by reason.
    let deferred: [String: Int]
    /// Segments skipped as invalid or of an unknown format version.
    let skippedSegments: Int

    var description: String {
        var parts: [String] = []
        let count = deferred.values.reduce(0, +)
        if count > 0 {
            let why = deferred.sorted { $0.key.utf8.lexicographicallyPrecedes($1.key.utf8) }
                .map { "\($0.value) \($0.key)" }.joined(separator: ", ")
            parts.append(
                count == 1
                    ? "1 operation that can't apply yet (\(why))"
                    : "\(count) operations that can't apply yet (\(why))")
        }
        if skippedSegments > 0 {
            parts.append(
                (skippedSegments == 1
                    ? "1 segment that was skipped"
                    : "\(skippedSegments) segments that were skipped")
                    + " (see the invalid segment and upgrade needed notices)")
        }
        return "Joined the re-seeded remote without "
            + parts.joined(separator: " and ")
            + ": removals this device re-issued may not cover facts that arrive later with "
            + "them (after an upgrade, or once real time reaches operations stamped ahead "
            + "of this device's clock), and those facts then come back"
    }
}

/// Reported after joining a re-seeded remote.
struct JoinConflict: Error, CustomStringConvertible {
    let nodes: [String]

    var description: String {
        "After joining the re-seeded remote, these nodes have data that differs from what "
            + "this device had (its earlier data was not merged): "
            + nodes.joined(separator: ", ")
    }
}
