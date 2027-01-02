import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore

/// Merges a graph into another one, moves it to another bucket, or rebuilds it
/// (docs/storage-sync/rebuilding-and-recovery.md), and pauses and resumes it.
///
/// A merge and a move are little more than a look at the old bucket (`LastLook`), one
/// write of the configuration entry, and what the next engine does: it takes the database
/// to the new place (`GraphEntry.finishRequest`) and repairs the bucket there.
///
/// 1. `planMerge` or `planMove` checks everything, and changes nothing in the graph.
/// 2. If `Plan.needsLook`, the caller lets `LastLook` run, shows what it says,
///    and asks the user whether to go on.
/// 3. `carryOut` takes the graph from its engine, looks again, writes the request into
///    the entry, and lets the next engine begin.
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
        /// The place that the graph's entry named. Nil without an entry.
        fileprivate let configured: GraphPlace?
        fileprivate let kind: GraphOrigin.Kind
        /// Where the graph goes.
        fileprivate let graph: GraphID
        fileprivate let remote: RemoteOptions

        /// The request that `carryOut` writes.
        package var origin: GraphOrigin {
            GraphOrigin(
                kind, from: source.place, to: GraphPlace(graph, remote.remote), device: source.device)
        }

        /// Whether the graph has another bucket, which may hold what this device lacks. For a
        /// move to where the entry leads already, nothing can look there, and the caller says so.
        public var needsLook: Bool {
            source.needsLook
                && !(kind == .move && configured == origin.to)
        }
    }

    // MARK: Checks

    /// Checks whether this graph can be merged into the target, which can't be undone.
    /// - Parameter bucket: the one that `remote` names.
    /// - Parameter code: as for `SyncSetup.find`.
    public func planMerge(
        into graph: GraphID, at remote: RemoteOptions, in bucket: any ObjectStore,
        keys: any GraphKeyStore, code: String? = nil, retries: RetryPolicy = .standard
    ) async throws -> Plan {
        let (source, configured) = try await checkSource()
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
            source: source, configured: configured, kind: .merge(key: key), graph: graph,
            remote: remote)
    }

    /// Checks whether this graph can move to another bucket. It keeps its id, its key
    /// and its device.
    /// - Parameter bucket: the one that `remote` names, which is made if it is a directory.
    /// - Parameter isBegun: whether something syncs with it already, so that it isn't made.
    public func planMove(
        to remote: RemoteOptions, in bucket: any ObjectStore, isBegun: Bool = false
    ) async throws -> Plan {
        let (source, configured) = try await checkSource()
        guard source.mode == .synced else { throw LogStoreError.notSynced }
        if source.isRetired { throw LogStoreError.retiredDevice }
        if source.remote == remote.remote {
            throw RecoveryError.alreadySyncs(store.directory, source.graph, remote.remote)
        }
        if !isBegun { try await bucket.create() }
        try await checkListing(of: source.graph, at: remote, in: bucket)
        return Plan(
            source: source, configured: configured, kind: .move, graph: source.graph,
            remote: remote)
    }

    /// The engine has to list, which credentials can forbid.
    private func checkListing(
        of graph: GraphID, at remote: RemoteOptions, in bucket: any ObjectStore
    ) async throws {
        _ = try await RemoteGraph.isEmpty(
            RemoteGraph.root(of: graph, prefix: remote.prefix), in: bucket)
    }

    /// - Returns: the graph, and the place that its entry names.
    private func checkSource() async throws -> (state: SyncState, configured: GraphPlace?) {
        let state = try await checkMaintenance(besides: nil)
        let entry = try await entry.read()
        try entry?.checkNothingWaits(store.directory)
        try entry?.checkNotStopped(store.directory)
        return (state, entry?.place)
    }

    /// Throws during maintenance.
    @discardableResult
    private func checkMaintenance(besides allowed: Maintenance?) async throws -> SyncState {
        let state = try await store.syncState()
        if let maintenance = state.maintenance, maintenance != allowed {
            throw GraphStoreError.inMaintenance(maintenance)
        }
        return state
    }

    // MARK: The steps

    /// Asks for what was planned, in one write of the entry. The next engine does it. If this
    /// throws, the graph syncs as before, except after `RecoveryError.stillPaused` and after a
    /// stop: then `resume` ends it.
    /// - Parameter report: what the user has agreed to, if the plan needs a look.
    public func carryOut(_ plan: Plan, after report: LeavingReport? = nil) async throws {
        if plan.needsLook, report == nil { throw RecoveryError.notLooked }
        let source = plan.source
        try await withGraph(for: plan.kind == .move ? .move : .merge) {
            // Nobody else changes the entry until it is written.
            try await entry.change { entry in
                let state = try await checkMaintenance(besides: nil)
                if state.isRetired, plan.kind == .move { throw LogStoreError.retiredDevice }
                try entry?.checkNothingWaits(store.directory)
                guard entry?.place == plan.configured, state.place == source.place,
                    state.mode == source.mode
                else { throw RecoveryError.placeChanged(store.directory) }
                guard state.isPlace(of: source), source.needsLook || !state.needsLook else {
                    throw LogStoreError.lookAgain
                }
                if let report, try await store.hasChanged(since: report) {
                    throw LogStoreError.lookAgain
                }
                // The iPhone can be restored from a backup that it makes before the step, which then
                // doesn't look again for what only the old bucket has.
                try store.blobs.markNoneAsInBucket()
                try Task.checkCancellation()
                var new = entry ?? ConfiguredGraph(plan.graph, remote: plan.remote)
                (new.graph, new.remote) = (plan.graph, plan.remote)
                new.origin = plan.origin
                entry = new
            }
        }
    }

    /// Computes the tables again from the log, or goes on with that. A graph that is
    /// paused stays so.
    /// - Parameter onBegin: called once nothing else syncs or changes the graph.
    /// - Returns: see `LogStore.rebuildFromLog`.
    @discardableResult
    public func rebuild(onBegin: @Sendable () -> Void = {}) async throws -> Bool {
        var hasLost = false
        let state = try await checkMaintenance(besides: .rebuilding)
        // Before the entry has the mark of this rebuild.
        let obstacle = Self.obstacle(store.directory, state, try await entry.read())
        try await withGraph(for: .rebuild) {
            try await checkMaintenance(besides: .rebuilding)
            try Task.checkCancellation()
            onBegin()
            hasLost = try await store.rebuildFromLog(obstacle: obstacle)
        }
        return hasLost
    }

    /// Why no engine would read the bucket for the graph, as far as the entry says it. `ge fsck`
    /// goes by the same (DAL/Log/Check.hs).
    private static func obstacle(
        _ directory: URL, _ state: SyncState, _ entry: ConfiguredGraph?
    ) -> (any Error)? {
        guard let entry else { return RecoveryError.notConfigured(directory) }
        if let stop = entry.stops(of: directory).first { return stop }
        if let origin = entry.origin {
            return RecoveryError.movePending(directory, origin, isStopped: false)
        }
        return RemoteHasChanged(directory, state, configured: entry.place)
    }

    /// Runs a local step while no engine and no other recovery has the graph. The step has
    /// to look again at what was checked before, and then whether it was cancelled: after
    /// that, it is too late. Between those two it may have to wait, so it looks there too.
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
        if hasEntry, kind != .removal || failure != nil {
            do {
                // In a task of its own, since this one may be cancelled.
                try await Task {
                    try await entry.change { $0?.recoveries.removeAll { $0.id == mark.id } }
                }.value
            } catch {
                throw RecoveryError.stillPaused(
                    store.directory, kind, failure: failure.map { describe($0) }, reason: describe(error))
            }
        }
        if let failure { throw failure }
    }

    /// Takes the graph from this device. `step` has to remove the entry too. Unless it throws, the
    /// mark isn't taken back.
    package func remove(_ step: () async throws -> Void) async throws {
        try await withGraph(for: .removal) {
            try await entry.read()?.checkNothingWaits(store.directory)
            try await step()
        }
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

    /// Waits until nothing syncs or changes a graph that has no entry. The service can still have
    /// an engine of an entry that was removed, and whoever hears that nothing syncs the graph
    /// may move its directory next. Where no program has ever synced the graph there is no lock
    /// to wait for, and this makes none.
    public func waitWithoutEntry() async throws {
        let lock = EngineLock.url(forGraph: store.directory)
        guard FileManager.default.fileExists(atPath: lock.path) else { return }
        _ = try await takeLock()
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

    /// Lets the graph sync again, whatever stopped it. A move or a merge that waits goes on
    /// with that.
    /// - Parameter keepsPause: ends only what recoveries have left, not the user's pause.
    /// - Returns: what the entry was. Nil without one.
    @discardableResult
    public func resume(keepsPause: Bool = false) async throws -> ConfiguredGraph? {
        let before = try await entry.change { entry in
            let before = entry
            if !keepsPause { entry?.pausedSince = nil }
            entry?.recoveries = []
            return before
        }
        // Only now, so that a second try after a failure doesn't leave the time out twice. The
        // graph syncs again, whether this works or not.
        if let before, !keepsPause || !before.isPaused,
            let stop = ([before.pausedSince] + before.recoveries.map(\.since)).compactMap(\.self).min()
        {
            try? await store.leaveOutOfFailing(since: stop)
        }
        return before
    }
}

extension SyncState {
    /// Whether the graph's bucket may hold what this device lacks. While the first-sync
    /// check hasn't ended, the place can be this device's own, and others can have
    /// joined. Once it has stopped the graph, nothing was sent from here.
    fileprivate var needsLook: Bool {
        mode == .synced && !isRefused
    }
}

/// Why a graph can't be merged, moved, rebuilt or paused now. Nothing was changed, but for
/// `stillPaused`, `pauseEnded` and a pause that waits too long.
public enum RecoveryError: Error, Equatable, CustomStringConvertible, LocalizedError {
    case paused(URL)
    /// A recovery waits or runs, or was interrupted.
    case recoveryUnfinished(URL, RecoveryMark)
    /// A move or a merge waits for the next engine.
    case movePending(URL, GraphOrigin, isStopped: Bool)
    /// The same, but the directory was at this other path then, whose entry still has the request.
    case movePendingElsewhere(URL, path: String, GraphOrigin)
    case notConfigured(URL)
    case alreadySyncs(URL, GraphID, SyncRemote)
    /// The caller has no report of the old bucket.
    case notLooked
    /// The graph or its entry names another place than at the check.
    case placeChanged(URL)
    case serviceBusy(URL, Duration, isPausing: Bool)
    /// The graph names the target already, and may or may not be part of it.
    case firstSyncPending(URL)
    /// Another program has ended the pause that this one waited for.
    case pauseEnded(URL)
    /// The mark couldn't be removed. The step is done if there is no other failure.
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
        case .movePending(let directory, let origin, let isStopped):
            "Something else is asked for already: \(origin.text(directory, isStopped: isStopped)). "
                + "Nothing was changed. Try again after that (move-pending)"
        case .movePendingElsewhere(let directory, let path, let origin):
            "The configuration of \(path) asks for \(origin.what), and the graph is at "
                + "\(directory.path) now, so nothing was changed. Otherwise it would go on syncing "
                + "with the place that it was to leave. Run \(origin.command(directory)), or move the "
                + "directory back if nothing is at \(path) now (move-pending)"
        case .notConfigured(let directory):
            "The sync service has no configuration for \(directory.path), so it doesn't sync it. "
                + "\(shellCommand("ge sync add", shellQuoted(directory.path))) sets that up "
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
            (failure.map { "The \(kind.rawValue) failed: \($0). The graph" }
                ?? (kind == .rebuild
                    ? "The graph was rebuilt, but it" : "The \(kind.rawValue) is asked for, but the graph"))
                + " still doesn't sync, since its configuration couldn't be changed: \(reason). "
                + "\(shellCommand("ge sync resume", shellQuoted(directory.path))) starts it again (still-paused)"
        }
    }

    public var errorDescription: String? { description }
}

