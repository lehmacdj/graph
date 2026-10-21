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

    init(directory: URL, store: GraphStore, repository: SQLiteGraphRepository, runsEngine: Bool) {
        self.directory = directory
        self.store = store
        self.repository = repository
        self.runsEngine = runsEngine
    }

    var settings: SyncSettings? {
        SyncSettings.load(forGraph: directory)
    }

    /// Starts the embedded engine if this graph is synced and configured and no other process runs
    /// one; asks a running engine to look for remote changes.
    func startEngine() async {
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
            let remote = try settings.objectStore(forGraph: directory, credentials: KeychainCredentialStore.app)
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
        guard let engine else { return }
        self.engine = nil
        await engine.stop()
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

    /// One discovery and upload pass, for background refresh.
    func syncOnce() async {
        guard let engine else { return }
        await engine.trigger()
        await engine.runDueWork()
        await flush()
    }

    func status() async -> GraphSyncStatus {
        await GraphSyncStatus.read(store: store, engine: engine)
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
            let repository = await SQLiteGraphRepository(store: store)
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

    /// The app went to the background: upload what is pending while iOS lets it finish.
    func didEnterBackground() async {
        for session in await openSessions {
            await session.flush()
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
        for session in open {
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
