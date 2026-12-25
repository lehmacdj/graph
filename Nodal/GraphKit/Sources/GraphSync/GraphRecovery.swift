import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore

/// How the program that runs the engines is configured to sync a graph.
public struct ConfiguredGraph: Sendable, Equatable {
    public var remote: RemoteOptions
    /// Since when no engine syncs the graph. Nil if it isn't paused.
    public var pausedSince: Date?

    public var isPaused: Bool { pausedSince != nil }

    public init(remote: RemoteOptions, pausedSince: Date? = nil) {
        self.remote = remote
        self.pausedSince = pausedSince
    }
}

/// The configuration entry of one graph: in the file of the sync service, or in the
/// app's settings on iOS.
public protocol GraphEntry: Sendable {
    /// Nil if the graph isn't configured.
    func read() async throws -> ConfiguredGraph?
    /// Replaces the entry, or adds it. When this returns, it is on stable storage,
    /// and the program that runs the engines knows of it. That program stops the
    /// engine of an entry that is paused or names another bucket, and begins with
    /// one that isn't paused, which waits for the graph's lock.
    func write(_ entry: ConfiguredGraph) async throws
}

public actor InMemoryGraphEntry: GraphEntry {
    private var entry: ConfiguredGraph?
    private let onWrite: @Sendable (ConfiguredGraph) async throws -> Void

    /// - Parameter onWrite: stops and starts engines, after each write.
    public init(
        _ entry: ConfiguredGraph? = nil,
        onWrite: @escaping @Sendable (ConfiguredGraph) async throws -> Void = { _ in }
    ) {
        self.entry = entry
        self.onWrite = onWrite
    }

    public func read() -> ConfiguredGraph? { entry }

    public func write(_ entry: ConfiguredGraph) async throws {
        self.entry = entry
        try await onWrite(entry)
    }
}

/// Merges a graph into another one, or moves it to another bucket
/// (docs/storage-sync-next/rebuilding-and-recovery.md). Both are little more than
/// a look at the old bucket (`LastLook`), one local step, and a repair of the new
/// bucket, which the next engine does:
///
/// 1. `planMerge` or `planMove` checks everything, and changes nothing.
/// 2. If `Plan.needsLook`, the caller lets `LastLook` run, shows what it says,
///    and asks the user whether to go on.
/// 3. `carryOut` takes the graph from its engine, does the step, changes the
///    configuration, and lets the next engine begin.
///
/// If the program stops in the third step, the graph can stay paused, and
/// `resume` ends what was begun. The user can also `pause` a graph for a while.
public struct GraphRecovery: Sendable {
    private let store: LogStore
    private let entry: any GraphEntry
    /// How long the engine has to stop.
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
        let source = try await checkSource()
        // One that the first-sync check has stopped names the target already.
        if source.needsLook, source.graph == graph, source.remote == remote.remote {
            if source.isRetired { throw LogStoreError.retiredDevice }
            if source.isFirstSyncPending { throw RecoveryError.firstSyncPending(store.directory) }
            throw RecoveryError.alreadySyncs(store.directory, graph, remote.remote)
        }
        try await checkListing(of: graph, at: remote, in: bucket)
        let key = try await SyncSetup(remote: remote.remote, keys: keys, retries: retries)
            .find(graph, in: bucket, code: code)
        return Plan(source: source, remote: remote, target: (graph, key))
    }

    /// Checks whether this graph can move to another bucket. It keeps its id, its key
    /// and its device.
    /// - Parameter bucket: the one that `remote` names.
    public func planMove(
        to remote: RemoteOptions, in bucket: any ObjectStore
    ) async throws -> Plan {
        let source = try await checkSource()
        guard source.mode == .synced else { throw LogStoreError.notSynced }
        if source.isRetired { throw LogStoreError.retiredDevice }
        if source.remote == remote.remote {
            throw RecoveryError.alreadySyncs(store.directory, source.graph, remote.remote)
        }
        try await checkListing(of: source.graph, at: remote, in: bucket)
        return Plan(source: source, remote: remote, target: nil)
    }

    /// The engine has to list, which credentials can forbid.
    private func checkListing(
        of graph: GraphID, at remote: RemoteOptions, in bucket: any ObjectStore
    ) async throws {
        _ = try await RemoteGraph.isEmpty(
            RemoteGraph.root(of: graph, prefix: remote.prefix), in: bucket)
    }

    private func checkSource() async throws -> SyncState {
        let source = try await store.syncState()
        if source.isMergePending { throw LogStoreError.mergePending(store.directory) }
        if let maintenance = source.maintenance {
            throw GraphStoreError.inMaintenance(maintenance)
        }
        let entry = try await unpausedEntry()
        if source.isMovePending(to: entry?.remote.remote) {
            throw LogStoreError.movePending(store.directory)
        }
        return source
    }

    private func unpausedEntry() async throws -> ConfiguredGraph? {
        let entry = try await entry.read()
        if entry?.isPaused == true { throw RecoveryError.paused(store.directory) }
        return entry
    }

    // MARK: The step

    /// Does what was planned. If it throws, the graph syncs as before, except after
    /// `RecoveryError.stillPaused` and after a stop: then `resume` ends it.
    /// - Parameter report: what the user has agreed to, if the plan needs a look.
    public func carryOut(_ plan: Plan, after report: LeavingReport? = nil) async throws {
        if plan.needsLook, report == nil { throw RecoveryError.notLooked }
        _ = try await checkSource()
        let old = try await unpausedEntry()
        let lock = try await orResume {
            if let old {
                try await entry.write(ConfiguredGraph(remote: old.remote, pausedSince: .now))
            }
            return try await takeLock()
        }
        // An engine that began before the configuration has changed would stop at
        // once.
        defer { withExtendedLifetime(lock) {} }
        try await orResume {
            // Another recovery that had the lock before can have ended the pause.
            guard try await entry.read()?.remote == old?.remote else {
                throw LogStoreError.lookAgain
            }
            let state = try await store.syncState()
            guard state.isPlace(of: plan.source), !state.needsLook || report != nil else {
                throw LogStoreError.lookAgain
            }
            if let report, try await store.hasChanged(since: report) {
                throw LogStoreError.lookAgain
            }
            if let target = plan.target {
                try await store.merge(
                    into: target.graph, at: plan.remote, key: target.key, from: plan.source)
            } else {
                // The request can be refused. If it stops between the two, the engine
                // repairs the old bucket.
                try await store.requestRepair(of: plan.remote.remote)
                try await entry.write(ConfiguredGraph(remote: plan.remote, pausedSince: .now))
            }
        }
        do {
            try await resume()
        } catch {
            throw RecoveryError.stillPaused(store.directory, failure: nil, reason: "\(error)")
        }
    }

    /// Stops syncing the graph on this device until `resume`. A graph that is paused
    /// already stays so, with its date.
    /// - Returns: whether it wasn't paused.
    @discardableResult
    public func pause() async throws -> Bool {
        guard var entry = try await entry.read() else {
            throw RecoveryError.notConfigured(store.directory)
        }
        if entry.isPaused { return false }
        entry.pausedSince = .now
        try await self.entry.write(entry)
        return true
    }

    /// Lets the graph sync again. If a merge was interrupted, the configuration
    /// first gets the target's bucket.
    public func resume() async throws {
        if let remote = try await store.pendingMerge() {
            try await entry.write(ConfiguredGraph(remote: remote, pausedSince: .now))
            try await store.endMerge()
        }
        if var paused = try await entry.read(), paused.isPaused {
            paused.pausedSince = nil
            try await entry.write(paused)
        }
    }

    private func orResume<T: Sendable>(_ body: () async throws -> T) async throws -> T {
        do {
            return try await body()
        } catch let failure {
            do {
                try await resume()
            } catch {
                throw RecoveryError.stillPaused(
                    store.directory, failure: "\(failure)", reason: "\(error)")
            }
            throw failure
        }
    }

    private func takeLock() async throws -> EngineLock {
        if let lock = try await EngineLock.tryAcquire(graph: store.directory) { return lock }
        onWait("Waiting for the sync service to stop syncing \(store.directory.path)…")
        guard
            let lock = try await EngineLock.acquire(graph: store.directory, timeout: patience)
        else { throw RecoveryError.serviceBusy(store.directory, patience) }
        return lock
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

/// Why a graph can't be merged, moved or paused now. Nothing was changed, but for
/// `stillPaused`.
public enum RecoveryError: Error, Equatable, CustomStringConvertible, LocalizedError {
    case paused(URL)
    case notConfigured(URL)
    case alreadySyncs(URL, GraphID, SyncRemote)
    /// The caller has no report of the old bucket.
    case notLooked
    case serviceBusy(URL, Duration)
    /// The graph names the target already, and may or may not be part of it.
    case firstSyncPending(URL)
    /// `resume` has failed. The merge or move is done if there is no other failure.
    case stillPaused(URL, failure: String?, reason: String)

    public var description: String {
        switch self {
        case .paused(let directory):
            "Syncing \(directory.path) is paused. Resume it first with ge sync resume "
                + "'\(directory.path)' (graph-paused)"
        case .notConfigured(let directory):
            "The sync service has no configuration for \(directory.path), so it doesn't sync it "
                + "(not-configured)"
        case .alreadySyncs(let directory, let graph, let remote):
            "\(directory.path) syncs graph \(graph.hex) with \(remote) already "
                + "(already-that-graph)"
        case .notLooked:
            "Nobody has looked whether the graph's old bucket has something that this device "
                + "lacks, so nothing was changed (old-bucket-unread)"
        case .serviceBusy(let directory, let patience):
            "The sync service didn't stop syncing \(directory.path) within "
                + "\(patience.formatted(.units(allowed: [.seconds]))), so nothing was changed. Try "
                + "again. ge sync status says what it is doing (sync-service-busy)"
        case .firstSyncPending(let directory):
            "The first sync of \(directory.path) hasn't ended, so it isn't known yet whether the "
                + "bucket holds another copy of the graph. Let the sync service run first, and "
                + "then try again (first-sync-pending)"
        case .stillPaused(let directory, let failure, let reason):
            (failure.map { "The graph wasn't merged or moved: \($0). It" }
                ?? "The graph was merged or moved, but it")
                + " is still paused, since that couldn't be changed: \(reason). ge sync resume "
                + "'\(directory.path)' starts it again (still-paused)"
        }
    }

    public var errorDescription: String? { description }
}
