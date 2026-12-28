import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore

/// Merges a graph into another one, moves it to another bucket, or rebuilds it
/// (docs/storage-sync-next/rebuilding-and-recovery.md), and pauses and resumes it.
///
/// A merge and a move are little more than a look at the old bucket (`LastLook`), one
/// local step, and a repair of the new bucket, which the next engine does:
///
/// 1. `planMerge` or `planMove` checks everything, and changes nothing.
/// 2. If `Plan.needsLook`, the caller lets `LastLook` run, shows what it says,
///    and asks the user whether to go on.
/// 3. `carryOut` takes the graph from its engine, does the step, changes the
///    configuration, and lets the next engine begin.
///
/// If the program stops in the third step, or in `rebuild`, its mark stays in the
/// configuration, and no engine syncs the graph until `resume` ends what was begun.
public struct GraphRecovery: Sendable {
    private let store: LogStore
    private let entry: any GraphEntry
    /// How long to wait for the engine, or another recovery, to let go of the graph.
    public var patience = Duration.seconds(60)
    /// Called with what the user is to be told of a wait.
    public var onWait: @Sendable (String) -> Void = { _ in }

    public init(_ store: LogStore, entry: any GraphEntry) {
        self.store = store
        self.entry = entry
    }

    /// What has been checked.
    public struct Plan: Sendable {
        fileprivate let source: SyncState
        /// The bucket that the graph's entry named.
        fileprivate let configured: SyncRemote?
        fileprivate let remote: RemoteOptions
        /// The graph to merge into, and its key. Nil for a move.
        fileprivate let target: (graph: GraphID, key: KeyID)?

        /// Whether the graph has another bucket, which may hold what this device lacks.
        public var needsLook: Bool { source.needsLook }
    }

    // MARK: Checks

    /// Checks whether this graph can be merged into the target, which can't be undone.
    /// - Parameter bucket: the one that `remote` names.
    /// - Parameter code: as for `SyncSetup.find`.
    public func planMerge(
        into graph: GraphID, at remote: RemoteOptions, in bucket: any ObjectStore,
        keys: any GraphKeyStore, code: String? = nil, retries: RetryPolicy = .standard
    ) async throws -> Plan {
        let (source, configured) = try await checkSource(mayBeStopped: false)
        // One that the first-sync check has stopped names the target already.
        if source.needsLook, source.graph == graph, source.remote == remote.remote {
            if source.isRetired { throw LogStoreError.retiredDevice }
            if source.isFirstSyncPending { throw RecoveryError.firstSyncPending(store.directory) }
            throw RecoveryError.alreadySyncs(store.directory, graph, remote.remote)
        }
        try await checkListing(of: graph, at: remote, in: bucket)
        let key = try await SyncSetup(remote: remote.remote, keys: keys, retries: retries)
            .find(graph, in: bucket, code: code)
        return Plan(
            source: source, configured: configured, remote: remote, target: (graph, key))
    }

    /// Checks whether this graph can move to another bucket. It keeps its id, its key
    /// and its device.
    /// - Parameter bucket: the one that `remote` names.
    public func planMove(
        to remote: RemoteOptions, in bucket: any ObjectStore
    ) async throws -> Plan {
        let (source, configured) = try await checkSource(mayBeStopped: false)
        guard source.mode == .synced else { throw LogStoreError.notSynced }
        if source.isRetired { throw LogStoreError.retiredDevice }
        if source.remote == remote.remote {
            throw RecoveryError.alreadySyncs(store.directory, source.graph, remote.remote)
        }
        try await checkListing(of: source.graph, at: remote, in: bucket)
        return Plan(source: source, configured: configured, remote: remote, target: nil)
    }

    /// The engine has to list, which credentials can forbid.
    private func checkListing(
        of graph: GraphID, at remote: RemoteOptions, in bucket: any ObjectStore
    ) async throws {
        _ = try await RemoteGraph.isEmpty(
            RemoteGraph.root(of: graph, prefix: remote.prefix), in: bucket)
    }

    /// - Returns: the graph, and the bucket that its entry names.
    private func checkSource(
        mayBeStopped: Bool
    ) async throws -> (state: SyncState, configured: SyncRemote?) {
        let state = try await checkMaintenance(besides: nil)
        let entry = try await entry.read()
        if !mayBeStopped { try entry?.checkNotStopped(store.directory) }
        let configured = entry?.remote.remote
        if state.isMovePending(to: configured) { throw LogStoreError.movePending(store.directory) }
        return (state, configured)
    }

    /// Throws while a merge isn't finished, or during maintenance.
    private func checkMaintenance(besides allowed: Maintenance?) async throws -> SyncState {
        let state = try await store.syncState()
        if state.isMergePending { throw LogStoreError.mergePending(store.directory) }
        if let maintenance = state.maintenance, maintenance != allowed {
            throw GraphStoreError.inMaintenance(maintenance)
        }
        return state
    }

    // MARK: The steps

    /// Does what was planned. If it throws, the graph syncs as before, except after
    /// `RecoveryError.stillPaused` and after a stop: then `resume` ends it.
    /// - Parameter report: what the user has agreed to, if the plan needs a look.
    public func carryOut(_ plan: Plan, after report: LeavingReport? = nil) async throws {
        if plan.needsLook, report == nil { throw RecoveryError.notLooked }
        try await withGraph(for: plan.target == nil ? .move : .merge) {
            let (state, configured) = try await checkSource(mayBeStopped: true)
            let source = plan.source
            guard configured == plan.configured,
                (state.graph, state.mode, state.remote) == (source.graph, source.mode, source.remote)
            else { throw RecoveryError.placeChanged(store.directory) }
            guard state.isPlace(of: source), !state.needsLook || report != nil else {
                throw LogStoreError.lookAgain
            }
            if let report, try await store.hasChanged(since: report) {
                throw LogStoreError.lookAgain
            }
            try Task.checkCancellation()
            if let target = plan.target {
                try await store.merge(
                    into: target.graph, at: plan.remote, key: target.key, from: source)
                do {
                    try await finishMerge()
                } catch {
                    throw RecoveryError.stillPaused(
                        store.directory, .merge, failure: nil, reason: describe(error))
                }
            } else {
                // The request can be refused. If it stops between the two, the engine
                // repairs the old bucket.
                try await store.requestRepair(of: plan.remote.remote)
                try await configure(plan.remote)
            }
        }
    }

    /// Computes the tables again from the log, or goes on with that. A graph that is
    /// paused stays so.
    /// - Parameter onBegin: called once nothing else syncs or changes the graph.
    public func rebuild(onBegin: @Sendable () -> Void = {}) async throws {
        _ = try await checkMaintenance(besides: .rebuilding)
        try await withGraph(for: .rebuild) {
            _ = try await checkMaintenance(besides: .rebuilding)
            try Task.checkCancellation()
            onBegin()
            try await store.rebuildFromLog()
        }
    }

    /// Runs a local step while no engine and no other recovery has the graph. The step has
    /// to look again at what was checked before, and then whether it was cancelled: after
    /// that, it is too late.
    private func withGraph(
        for kind: RecoveryMark.Kind, _ step: () async throws -> Void
    ) async throws {
        let mark = RecoveryMark(kind)
        // Without an entry, no engine runs.
        let hasEntry = try await entry.read() != nil
        var lock: EngineLock?
        // An engine that got the lock before the mark is gone could only let go of it.
        defer { withExtendedLifetime(lock) {} }
        var failure: (any Error)?
        do {
            if hasEntry { try await entry.change { $0?.recoveries.append(mark) } }
            lock = try await takeLock()
            try await step()
        } catch {
            failure = error
        }
        if hasEntry {
            do {
                // In a task of its own, since this one may be cancelled.
                try await Task {
                    try await entry.change { $0?.recoveries.removeAll { $0.id == mark.id } }
                }.value
            } catch {
                if let failure = failure as? RecoveryError, case .stillPaused = failure {
                    throw failure
                }
                throw RecoveryError.stillPaused(
                    store.directory, kind, failure: failure.map { describe($0) }, reason: describe(error))
            }
        }
        if let failure { throw failure }
    }

    /// - Parameter isPausing: whether the user's pause stays if it takes too long.
    private func takeLock(isPausing: Bool = false) async throws -> EngineLock {
        if let lock = try await EngineLock.tryAcquire(graph: store.directory) { return lock }
        onWait("Waiting until no other program syncs or changes \(store.directory.path)…")
        guard
            let lock = try await EngineLock.acquire(graph: store.directory, timeout: patience)
        else {
            throw RecoveryError.serviceBusy(store.directory, patience, isPausing: isPausing)
        }
        return lock
    }

    private func configure(_ remote: RemoteOptions) async throws {
        let id = try await store.syncState().graph
        try await entry.change {
            var graph = $0 ?? ConfiguredGraph(id, remote: remote)
            (graph.graph, graph.remote) = (id, remote)
            $0 = graph
        }
    }

    // MARK: Pausing

    /// Stops syncing the graph on this device until `resume`, for the user.
    /// `waitForPause` says when it has stopped.
    /// - Returns: since when it was paused already.
    @discardableResult
    public func pause() async throws -> Date? {
        try await entry.change { [directory = store.directory] in
            guard var graph = $0 else { throw RecoveryError.notConfigured(directory) }
            let since = graph.pausedSince
            graph.pausedSince = since ?? .now
            $0 = graph
            return since
        }
    }

    /// Waits until nothing syncs or changes the paused graph. Throws if another program
    /// has ended the pause meanwhile.
    public func waitForPause() async throws {
        let lock = try await takeLock(isPausing: true)
        defer { withExtendedLifetime(lock) {} }
        guard try await entry.read()?.isPaused == true else {
            throw RecoveryError.pauseEnded(store.directory)
        }
    }

    /// Lets the graph sync again, whatever stopped it. If a merge was interrupted, the
    /// configuration first gets the target's bucket.
    /// - Parameter keepsPause: ends only what recoveries have left, not the user's pause.
    /// - Returns: whether a merge was.
    @discardableResult
    public func resume(keepsPause: Bool = false) async throws -> Bool {
        let before = try await entry.read()
        var lock: EngineLock?
        defer { withExtendedLifetime(lock) {} }
        var hasFinished = false
        repeat {
            if try await store.pendingMerge() != nil {
                // Another program can finish it first, and then move the graph.
                lock = try await takeLock()
                hasFinished = try await finishMerge()
            }
            try await entry.change {
                if !keepsPause { $0?.pausedSince = nil }
                $0?.recoveries = []
            }
            // A merge that was running can have done its step meanwhile and have stopped
            // then. Its mark, which said so, is gone.
        } while try await store.pendingMerge() != nil
        // Only now, so that a second try after a failure doesn't leave the time out twice. The
        // graph syncs again, whether this works or not.
        if let before, !keepsPause || !before.isPaused,
            let stop = ([before.pausedSince] + before.recoveries.map(\.since)).compactMap(\.self).min()
        {
            try? await store.leaveOutOfFailing(since: stop)
        }
        return hasFinished
    }

    /// For whoever has the graph's lock.
    /// - Returns: false if there is nothing to finish.
    @discardableResult
    private func finishMerge() async throws -> Bool {
        guard let remote = try await store.pendingMerge() else { return false }
        try await configure(remote)
        try await store.endMerge()
        return true
    }
}

extension SyncState {
    /// Whether the graph's bucket may hold what this device lacks. While the first-sync
    /// check hasn't ended, the place can be this device's own, and others can have
    /// joined. Once it has stopped the graph, nothing was sent from here.
    fileprivate var needsLook: Bool {
        mode == .synced
            && !(isFirstSyncPending && lastError?.contains(GraphAlreadyExists.code) == true)
    }
}

/// Why a graph can't be merged, moved, rebuilt or paused now. Nothing was changed, but for
/// `stillPaused`, `pauseEnded` and a pause that waits too long.
public enum RecoveryError: Error, Equatable, CustomStringConvertible, LocalizedError {
    case paused(URL)
    /// A recovery waits or runs, or was interrupted.
    case recoveryUnfinished(URL, RecoveryMark)
    case notConfigured(URL)
    case alreadySyncs(URL, GraphID, SyncRemote)
    /// The caller has no report of the old bucket.
    case notLooked
    /// The graph or its entry names another bucket than at the check.
    case placeChanged(URL)
    case serviceBusy(URL, Duration, isPausing: Bool)
    /// The graph names the target already, and may or may not be part of it.
    case firstSyncPending(URL)
    /// Another program has ended the pause that this one waited for.
    case pauseEnded(URL)
    /// The mark couldn't be removed, or a merge couldn't change the configuration. The
    /// step is done if there is no other failure.
    case stillPaused(URL, RecoveryMark.Kind, failure: String?, reason: String)

    public var description: String {
        switch self {
        case .paused(let directory):
            "Syncing \(directory.path) is paused. "
                + "\(shellCommand("ge sync resume", shellQuoted(directory.path))) starts it again (graph-paused)"
        case .recoveryUnfinished(let directory, let mark):
            "Syncing \(directory.path) waits for the end of a \(mark.kind.rawValue) that began on "
                + "\(mark.since.shown). If that was interrupted, "
                + "\(shellCommand("ge sync resume", shellQuoted(directory.path))) starts syncing again (recovery-unfinished)"
        case .notConfigured(let directory):
            "The sync service has no configuration for \(directory.path), so it doesn't sync it "
                + "(not-configured)"
        case .alreadySyncs(let directory, let graph, let remote):
            "\(directory.path) syncs graph \(graph.hex) with \(remote) already "
                + "(already-that-graph)"
        case .notLooked:
            "Nobody has looked whether the graph's old bucket has something that this device "
                + "lacks, so nothing was changed (old-bucket-unread)"
        case .placeChanged(let directory):
            "Another program has changed meanwhile which graph or bucket \(directory.path) syncs "
                + "with, so nothing was changed. \(shellCommand("ge sync status", shellQuoted(directory.path))) shows it "
                + "(configuration-changed)"
        case .serviceBusy(let directory, let patience, let isPausing):
            "Another program still syncs or changes \(directory.path) after "
                + patience.formatted(.units(allowed: [.seconds]))
                + (isPausing
                    ? ", so something may still be syncing it. The graph stays paused"
                    : ", so nothing was changed. Try again")
                + ". \(shellCommand("ge sync status", shellQuoted(directory.path))) says what it is doing (sync-service-busy)"
        case .firstSyncPending(let directory):
            "The first sync of \(directory.path) hasn't ended, so it isn't known yet whether the "
                + "bucket holds another copy of the graph. Let the sync service run first, and "
                + "then try again (first-sync-pending)"
        case .pauseEnded(let directory):
            "Another command has ended the pause of \(directory.path) meanwhile, so it isn't paused "
                + "(pause-ended)"
        case .stillPaused(let directory, let kind, let failure, let reason):
            (failure.map { "The graph wasn't \(kind.participle): \($0). It" }
                ?? "The graph was \(kind.participle), but it")
                + " still doesn't sync, since its configuration couldn't be changed: \(reason). "
                + "\(shellCommand("ge sync resume", shellQuoted(directory.path))) starts it again (still-paused)"
        }
    }

    public var errorDescription: String? { description }
}

extension RecoveryMark.Kind {
    fileprivate var participle: String {
        switch self {
        case .rebuild: "rebuilt"
        case .merge: "merged"
        default: "moved"
        }
    }
}
