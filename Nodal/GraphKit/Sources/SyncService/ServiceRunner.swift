import Darwin
import Dispatch
import Foundation
import GraphStore
import GraphSync
import os
import Synchronization

/// `graph-syncd run`: one sync engine per configured graph, each started
/// once the graph's engine lock is free, until SIGTERM or SIGINT, which
/// flush and stop every engine.
///
/// The configuration and credentials are read once, at start; the commands
/// that change them restart the launch agent. A graph that cannot be synced
/// (missing directory, local mode, no credentials) is logged and skipped;
/// if no graph is left the service exits successfully, so launchd does not
/// restart it in a loop.
struct ServiceRunner {
    let context: ServiceContext
    private let logger = Logger(subsystem: LaunchAgent.label, category: "service")

    init(context: ServiceContext) {
        self.context = context
    }

    private func log(_ message: String, error: Bool = false) {
        if error {
            logger.error("\(message, privacy: .public)")
        } else {
            logger.notice("\(message, privacy: .public)")
        }
        context.errorOutput(message)
    }

    func run() async throws -> Int32 {
        let configuration = try ServiceConfiguration.load(from: context.configURL)
        guard !configuration.graphs.isEmpty else {
            log("No graphs are configured in \(context.configURL.path); nothing to sync")
            return 0
        }
        // Why to stop: a signal, or no graph left to sync.
        let (stops, stop) = AsyncStream.makeStream(of: String.self)
        let signals = SignalHandlers([SIGTERM, SIGINT]) { number in
            stop.yield("Received \(number == SIGTERM ? "SIGTERM" : "SIGINT")")
        }
        let engines = Engines(count: configuration.graphs.count) {
            stop.yield("No graph can be synced")
        }
        let credentials = CachedCredentials(store: context.credentials)
        for graph in configuration.graphs {
            Task {
                do {
                    let engine = try await start(graph, credentials: credentials)
                    await engines.started(engine)
                    log("Syncing \(graph.directory)")
                } catch {
                    log("Can't sync \(graph.directory): \(describe(error))", error: true)
                    await engines.failed()
                }
            }
        }
        let reason = await stops.first { _ in true } ?? "Stopping"
        log("\(reason); stopping")
        await engines.stopAll()
        log("Stopped")
        withExtendedLifetime(signals) {}
        return 0
    }

    private func start(
        _ graph: GraphConfiguration, credentials: CachedCredentials
    ) async throws -> SyncEngine {
        let store = try await GraphStore.open(at: graph.directoryURL)
        guard try await store.mode() == .synced else { throw GraphStoreError.notSynced }
        let remote = try graph.objectStore { try credentials.get() }
        if try EngineLock.isHeld(graph: graph.directoryURL) {
            log("Another process runs the sync engine of \(graph.directory); waiting for it to exit")
        }
        return try await SyncEngine.waitForLockAndStart(
            store: store, remote: remote, prefix: graph.prefix, policy: context.policy)
    }
}

/// The credentials, read from the store at most once.
private final class CachedCredentials: Sendable {
    private let store: any CredentialStore
    private let cached = Mutex<S3Credentials?>(nil)

    init(store: any CredentialStore) {
        self.store = store
    }

    func get() throws -> S3Credentials {
        try cached.withLock { cached in
            if let cached { return cached }
            guard let loaded = try store.load() else { throw ServiceError.noCredentials }
            cached = loaded
            return loaded
        }
    }
}

/// The engines that are running, and how many graphs are still starting.
private actor Engines {
    private var running: [SyncEngine] = []
    private var starting: Int
    private var stopping = false
    private let noneLeft: @Sendable () -> Void

    init(count: Int, noneLeft: @escaping @Sendable () -> Void) {
        starting = count
        self.noneLeft = noneLeft
    }

    func started(_ engine: SyncEngine) async {
        starting -= 1
        if stopping {
            await engine.stop()
        } else {
            running.append(engine)
        }
    }

    func failed() {
        starting -= 1
        if starting == 0 && running.isEmpty { noneLeft() }
    }

    /// Flushes and stops every running engine. Graphs still waiting for
    /// their engine lock are abandoned: the process exits after this.
    func stopAll() async {
        stopping = true
        let engines = running
        running = []
        await withTaskGroup(of: Void.self) { group in
            for engine in engines { group.addTask { await engine.stop() } }
        }
    }
}

/// Handles the given signals instead of their default action, while this
/// value exists.
private final class SignalHandlers: Sendable {
    private let sources: [any DispatchSourceSignal]

    init(_ signals: [Int32], handler: @escaping @Sendable (Int32) -> Void) {
        sources = signals.map { number in
            signal(number, SIG_IGN)
            let source = DispatchSource.makeSignalSource(signal: number, queue: .global())
            source.setEventHandler { handler(number) }
            source.resume()
            return source
        }
    }

    deinit {
        for source in sources { source.cancel() }
    }
}
