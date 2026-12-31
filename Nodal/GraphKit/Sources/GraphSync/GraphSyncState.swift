import Foundation
import GraphLogStore
import GraphStore

/// How far a graph is synced, in short, for whoever shows it all the time. It is cheap
/// enough to read again after every change; `LogStore.syncStatus` has the rest.
public struct GraphSyncState: Sendable, Equatable {
    /// Nil if only the configuration was read. A merge changes it.
    public var graph: GraphID?
    /// False for a graph that only this device has.
    public var isSynced = true
    /// Whether an engine syncs it, in whatever program. Not while the graph is paused or has a
    /// recovery's mark: the engine's lock is held then by the recovery, or by an engine that ends.
    public var isRunning = false
    /// When this device last wrote its status into the bucket, which it does only if something has
    /// changed. Nil if it never has.
    public var lastSynced: Date?
    /// When the last complete look into the bucket began.
    public var lastLook: Date?
    /// How far this device has read the history, if it is new or reads it again. Until that is
    /// done, the graph is incomplete.
    public var history: HistoryProgress?
    /// Whether the disk is full. Whoever read the state has found that out, since an engine can't
    /// record it then.
    public var isDiskFull = false
    /// What no other device has sent of the graph yet, if there is one.
    public var awaited: LogStore.AwaitedHistory?
    /// Whether the graph is being made again from its log, or that was interrupted. Until it is done,
    /// the graph is incomplete, also one that isn't synced.
    public var isRebuilding = false
    /// How many changes aren't sent, up to `LogStore.mostUnsentCounted`. Nil if nobody can tell.
    public var unsent: Int?
    /// How many changes the bucket lacks that this device has and that count as sent, by the last
    /// complete listing, also if the user dismissed the notice of them.
    public var missing = 0
    /// Empty while no engine runs.
    public var activity = EngineActivity()
    /// Whether every file is to be on this device.
    public var keepsAllFiles = false
    /// How far a repair of the bucket is.
    public var repair: RepairStage?
    /// Whether the bucket is being repaired, except while changes are sent for that: the upload of
    /// a first sync works in the same way, and nothing says which of the two it is.
    public var isRepairing: Bool {
        lastSynced != nil && (repair == .reading || repair == .sending && unsent == 0)
    }
    public var isConfigured = false
    /// Why the graph's configuration entry can't be read, such as "it has no bucket". Then
    /// the graph doesn't count as configured.
    public var unreadableEntry: String?
    /// Whether the database says which bucket the graph syncs with.
    public var isBucketKnown = false
    /// Since when the user has paused the graph.
    public var pausedSince: Date?
    /// Of recoveries that keep the graph from syncing.
    public var recoveries: [RecoveryMark] = []
    /// A move or a merge that waits for the next engine.
    public var origin: GraphOrigin?
    /// The configuration names another place than the database, and nothing is to change that.
    public var remoteHasChanged: RemoteHasChanged?
    /// Why no engine can start, if whoever read the state has found that out. The database can't
    /// say it, since only an engine records there what goes wrong.
    public var obstacle: String?
    /// Why the sync service may not reach the graph.
    public var placeWarning: String?
    public var isRetired = false
    /// Whether damage took changes out of the log, by `LogStore.showsLostChanges`.
    /// `SyncStatus.hasLost` is exact.
    public var hasLostChanges = false
    /// How far this device's clock is ahead of the object storage's, in milliseconds.
    public var clockOffset: Int64?
    /// Why the engine doesn't get on. Each stays until the same work succeeds.
    public var lastErrors: [String] = []
    public var lastError: String? { lastErrors.asOneText }
    /// Since when there has always been one.
    public var failingSince: Date?
    public var notices: [String] = []
    /// How many changes are invalid. Only counted if a notice is about one.
    public var invalidChanges = 0

    /// What the configuration alone says.
    /// - Parameter entry: how the graph is configured, or nil if it isn't.
    /// - Parameter unreadableEntry: why the entry can't be read, if that is why there is none.
    public init(_ entry: ConfiguredGraph?, unreadableEntry: String? = nil) {
        isConfigured = entry != nil
        self.unreadableEntry = unreadableEntry
        pausedSince = entry?.pausedSince
        recoveries = entry?.recoveries ?? []
        origin = entry?.origin
    }

    public init(
        of store: LogStore, _ entry: ConfiguredGraph?, unreadableEntry: String? = nil
    ) async throws {
        self.init(entry, unreadableEntry: unreadableEntry)
        let state = try await store.syncState()
        graph = state.graph
        isSynced = state.mode == .synced
        if let entry, entry.origin == nil {
            remoteHasChanged = RemoteHasChanged(store.directory, state, configured: entry.place)
        }
        isRebuilding = state.maintenance == .rebuilding
        isRetired = state.isRetired
        lastLook = state.lastLook.map { Date(timeIntervalSince1970: Double($0) / 1_000) }
        isBucketKnown = state.remote != nil
        lastErrors = state.lastErrors
        failingSince = state.failingSince.map { Date(timeIntervalSince1970: Double($0) / 1_000) }
        notices = try await store.notices()
        hasLostChanges = try await store.showsLostChanges()
        guard isSynced else { return }
        isDiskFull = store.isDiskFull()
        isRunning = try entry?.isStopped != true && EngineLock.isHeld(graph: store.directory)
        if isRunning { activity = try await store.activity() }
        let devices = try await store.devices()
        lastSynced = devices.first { $0.device == state.device }.map {
            Date(timeIntervalSince1970: Double($0.seen) / 1_000)
        }
        if devices.contains(where: { $0.device != state.device }) {
            awaited = try await store.awaitedHistory()
        }
        history = try await store.historyProgress()
        keepsAllFiles = try await store.keepsAllFiles()
        // By the index, since the app reads this after each change of the database, and an exact
        // count reads the whole table. `ge sync status` has that.
        unsent = try await store.unsentChanges().count
        missing = try await store.missingChangesHeld()
        repair = state.repair
        clockOffset = try await store.clockOffset()
        if notices.contains(where: { $0.hasPrefix("\(NoticeKind.invalidChange.rawValue): ") }) {
            invalidChanges = try await store.invalidChanges()
        }
    }
}
