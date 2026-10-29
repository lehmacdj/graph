//
//  GraphSessions.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/21/26.
//

import Foundation
import GraphStore
import GraphSync
import SwiftUI
import Synchronization
import SyncService

/// One open SQLite graph: its store, the repository the UI reads, and on iOS the embedded sync
/// engine (docs/storage-sync.md, Processes on one device).
@MainActor
@Observable
final class GraphSession {
    let directory: URL
    let store: GraphStore
    let repository: SQLiteGraphRepository

    /// Whether this process may run the sync engine: the app's own graphs on iOS. The Mac Catalyst
    /// build is only ever a client; `graph-syncd` syncs its graphs.
    let runsEngine: Bool

    private(set) var engine: SyncEngine?
    /// Why the engine isn't running, if it should be.
    private(set) var engineProblem: String?

    /// Where the settings are kept.
    private let defaults: UserDefaults

    /// The object store that settings name.
    typealias RemoteMaker = @MainActor (SyncSettings, _ directory: URL) throws -> any ObjectStore
    private let makeRemote: RemoteMaker

    /// The latest start or stop of the engine: each waits for the one before, so that a start that
    /// is suspended isn't joined by another start, or overtaken by a stop.
    private var engineWork: Task<Void, Never>?

    init(
        directory: URL,
        store: GraphStore,
        repository: SQLiteGraphRepository,
        runsEngine: Bool,
        defaults: UserDefaults = .standard,
        makeRemote: @escaping RemoteMaker = { settings, directory in
            try settings.objectStore(forGraph: directory, credentials: KeychainCredentialStore.shared)
        }
    ) {
        self.directory = directory
        self.store = store
        self.repository = repository
        self.runsEngine = runsEngine
        self.defaults = defaults
        self.makeRemote = makeRemote
    }

    var settings: SyncSettings? {
        SyncSettings.load(forGraph: directory, defaults: defaults)
    }

    /// Runs a start or stop after the ones before it.
    private func serially(_ body: @escaping @MainActor () async -> Void) async {
        let previous = engineWork
        let work = Task { @MainActor in
            await previous?.value
            await body()
        }
        engineWork = work
        await work.value
    }

    /// Starts the embedded engine if this graph is synced and configured and no other process runs
    /// one; asks a running engine to look for remote changes.
    func startEngine() async {
        await serially { await self.startEngineNow() }
    }

    private func startEngineNow() async {
        guard runsEngine else { return }
        if let engine {
            await engine.trigger()
            return
        }
        do {
            guard try await store.mode() == .synced else {
                engineProblem = nil
                return
            }
            guard let settings, settings.isComplete else {
                engineProblem = "sync isn't configured"
                return
            }
            let remote = try makeRemote(settings, directory)
            if let engine = try await SyncEngine.startIfLockAvailable(
                store: store, remote: remote, prefix: settings.trimmedPrefix
            ) {
                self.engine = engine
                engineProblem = nil
                logInfo("started the sync engine for \(directory.lastPathComponent)")
            } else {
                engineProblem = "another process is syncing this graph"
            }
        } catch {
            logError("can't start the sync engine: \(error)")
            engineProblem = describe(error)
        }
    }

    /// Stops the engine (uploading what is pending first), so that new settings take effect at the
    /// next start.
    func stopEngine() async {
        await serially {
            guard let engine = self.engine else { return }
            self.engine = nil
            await engine.stop()
        }
    }

    /// Uploads everything pending, for the app going to the background.
    func flush() async {
        guard let engine else { return }
        do {
            try await engine.flush()
        } catch {
            logWarn("uploading before going to the background failed: \(error)")
        }
    }

    /// One discovery and upload pass, for background refresh. Returns at once when the task is
    /// cancelled (the background time ran out); the engine finishes the pass it is in by itself.
    func syncOnce() async {
        guard let engine else { return }
        await untilCancelled {
            await engine.trigger()
            await engine.runDueWork()
            guard !Task.isCancelled else { return }
            await self.flush()
        }
    }

    func status() async -> GraphSyncStatus {
        await GraphSyncStatus.read(store: store, engine: engine)
    }

    func saveSettings(_ settings: SyncSettings) throws {
        try settings.save(forGraph: directory, defaults: defaults)
    }

    /// The object store that `settings` name.
    func remote(for settings: SyncSettings) throws -> any ObjectStore {
        try makeRemote(settings, directory)
    }

    /// After a recovery gave the graph a new identity (a new graph id, say): reads it again, so that
    /// the engine syncs under it, and starts the engine.
    func reopen() async {
        do {
            try await store.reloadIdentity()
        } catch {
            logError("can't read the graph's identity again: \(error)")
        }
        await startEngine()
    }

    /// Runs a recovery with this app as the host (iOS: docs/storage-sync.md, Running a recovery) and
    /// waits for the outcome; false if no engine ran to finish it.
    func recover(
        _ step: Recovery.Step,
        progress: @escaping @Sendable (String) -> Void
    ) async throws -> (outcome: Recovery.Outcome, finished: Bool) {
        let recovery = Recovery(
            directory: directory,
            host: AppRecoveryHost(session: self),
            options: store.options,
            progress: progress
        )
        let outcome = try await recovery.run(step)
        return (outcome, try await recovery.waitForOutcome(outcome))
    }
}

/// The iOS app as the host of a recovery: it lets go of the graph by stopping its embedded engine,
/// and afterwards reads the graph's identity again and starts the engine.
struct AppRecoveryHost: RecoveryHost {
    let session: GraphSession

    func configuredRemote(_ directory: URL) async throws -> GraphConfiguration? {
        await MainActor.run {
            guard let settings = session.settings, settings.isComplete else { return nil }
            return settings.configuration(forGraph: directory)
        }
    }

    func objectStore(_ remote: GraphConfiguration) async throws -> any ObjectStore {
        try await MainActor.run { try session.remote(for: SyncSettings(remote)) }
    }

    func letGo(_ directory: URL, remote: GraphConfiguration) async throws {
        await session.stopEngine()
    }

    func resume(_ directory: URL, remote: GraphConfiguration?) async throws {
        guard let remote else { return }
        try await MainActor.run { try session.saveSettings(SyncSettings(remote)) }
    }

    func resumed(_ directory: URL) async {
        await session.reopen()
    }
}

/// The open SQLite graphs, shared by every window, and the lifecycle of their engines.
@MainActor
final class GraphSessions {
    static let shared = GraphSessions()

    private var sessions: [URL: Task<GraphSession, any Error>] = [:]

    /// The session for the graph in `directory`, opening it the first time.
    func session(for directory: URL, runsEngine: Bool) async throws -> GraphSession {
        let key = directory.standardizedFileURL
        if let opening = sessions[key] {
            return try await opening.value
        }
        let opening = Task { @MainActor in
            let store = try await GraphStore.open(at: key)
            let repository = await SQLiteGraphRepository(
                store: store,
                noEngineProblem: runsEngine
                    ? "this device isn't syncing the graph (see its sync settings)"
                    : SQLiteGraphRepository.noSyncService
            )
            let session = GraphSession(directory: key, store: store, repository: repository, runsEngine: runsEngine)
            await session.startEngine()
            return session
        }
        sessions[key] = opening
        do {
            return try await opening.value
        } catch {
            sessions[key] = nil
            throw error
        }
    }

    private var openSessions: [GraphSession] {
        get async {
            var result = [GraphSession]()
            for opening in sessions.values {
                if let session = try? await opening.value {
                    result.append(session)
                }
            }
            return result
        }
    }

    /// The app came to the foreground: start engines (or ask them to look for remote changes).
    func didBecomeActive() async {
        for session in await openSessions {
            await session.startEngine()
        }
    }

    /// The app went to the background: upload what is pending while iOS lets it finish. Returns
    /// at once when the task is cancelled (the background time ran out).
    func didEnterBackground() async {
        await untilCancelled {
            for session in await self.openSessions where !Task.isCancelled {
                await session.flush()
            }
        }
    }

    /// Background refresh: sync the open graphs, or the last app graph if none is open (the system
    /// may have launched the app just for this).
    func backgroundRefresh(lastAppGraph: URL?) async {
        var open = await openSessions
        if open.isEmpty, let lastAppGraph, GraphStore.isGraph(lastAppGraph) {
            if let session = try? await session(for: lastAppGraph, runsEngine: true) {
                open.append(session)
            }
        }
        for session in open where !Task.isCancelled {
            await session.syncOnce()
        }
    }
}

/// What the sync settings show about a graph's sync state.
struct GraphSyncStatus: Sendable {
    var graphID: String
    var mode: GraphStore.Mode?
    /// Whether some process holds the engine lock (this app's engine on iOS, `graph-syncd` on a Mac).
    var engineRunning: Bool
    var pendingOperations: UInt64?
    var deferred: DeferredSummary?
    var invalidOperations: Int?
    var clockOffsetMilliseconds: Int64?
    var clockSkewWarning = false
    var maintenance: Maintenance?
    var lastError: String?
    /// One-off diagnostics kept until the user dismisses them.
    var notices: [String] = []
    /// From a running engine in this process only.
    var upgradeNeeded: String?
    var stopped: String?
    var readError: String?

    static func read(store: GraphStore, engine: SyncEngine?) async -> GraphSyncStatus {
        var status = GraphSyncStatus(
            graphID: store.graphID.hex,
            engineRunning: (try? EngineLock.isHeld(graph: store.directory)) ?? false
        )
        do {
            let mode = try await store.mode()
            status.mode = mode
            status.maintenance = try await store.maintenance()
            guard mode == .synced else { return status }
            status.notices = try await store.notices()
            if let engine {
                let engineStatus = try await engine.status()
                status.pendingOperations = engineStatus.pendingOperations
                status.deferred = engineStatus.deferred
                status.invalidOperations = engineStatus.invalidOperations
                status.clockOffsetMilliseconds = engineStatus.clockOffsetMilliseconds
                status.clockSkewWarning = engineStatus.clockSkewWarning
                status.lastError = engineStatus.lastError
                status.upgradeNeeded = engineStatus.upgradeNeeded
                status.stopped = engineStatus.stopped
            } else {
                // a client reads only what the engine recorded
                let lastOwn = try await store.lastOwnSeq()
                status.pendingOperations = lastOwn - min(try await store.uploadedSeq(), lastOwn)
                status.deferred = try await store.deferredSummary()
                status.invalidOperations = try await store.invalidOperationCount()
                let offset = try await store.syncInteger(SyncStateKey.clockOffset)
                status.clockOffsetMilliseconds = offset
                status.clockSkewWarning = offset.map { $0.magnitude > store.options.maxDrift / 2 } ?? false
                status.lastError = try await store.syncText(SyncStateKey.lastError)
            }
        } catch {
            status.readError = describe(error)
        }
        return status
    }
}

/// A readable description of an error that keeps its domain and code.
func describe(_ error: any Error) -> String {
    if let described = error as? any LocalizedError & CustomStringConvertible {
        return described.description
    }
    let nsError = error as NSError
    return "\(nsError.localizedDescription) (\(nsError.domain) \(nsError.code))"
}

/// Runs `work` until it finishes or the calling task is cancelled, whichever is first. Cancelled, it
/// returns at once and cancels `work`, which may still be waiting on something that doesn't stop
/// when cancelled (an engine's pass): for background work whose time ran out.
func untilCancelled(_ work: @escaping @Sendable () async -> Void) async {
    let finished = Finished()
    let task = Task {
        await work()
        finished.signal()
    }
    await withTaskCancellationHandler {
        await finished.wait()
    } onCancel: {
        task.cancel()
        finished.signal()
    }
}

/// A one-time signal that any number of tasks can wait for.
private final class Finished: Sendable {
    private let state = Mutex<(signalled: Bool, waiters: [CheckedContinuation<Void, Never>])>((false, []))

    func signal() {
        let waiters = state.withLock { state in
            state.signalled = true
            defer { state.waiters = [] }
            return state.waiters
        }
        for waiter in waiters {
            waiter.resume()
        }
    }

    func wait() async {
        await withCheckedContinuation { continuation in
            let signalled = state.withLock { state in
                if !state.signalled {
                    state.waiters.append(continuation)
                }
                return state.signalled
            }
            if signalled {
                continuation.resume()
            }
        }
    }
}
