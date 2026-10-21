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
/// yet (a volume not mounted, a Keychain still locked, local mode) is logged
/// and tried again with the engine's backoff, so the service keeps running;
/// with no graph configured it exits successfully.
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

    /// Runs until SIGTERM or SIGINT, or until `stop` (for tests) yields
    /// the reason to stop.
    func run(until stop: AsyncStream<String>? = nil) async throws -> Int32 {
        let configuration = try ServiceConfiguration.load(from: context.configURL)
        guard !configuration.graphs.isEmpty else {
            log("No graphs are configured in \(context.configURL.path); nothing to sync")
            return 0
        }
        let (stops, stopWith) = AsyncStream.makeStream(of: String.self)
        let signals = SignalHandlers([SIGTERM, SIGINT]) { number in
            stopWith.yield("Received \(number == SIGTERM ? "SIGTERM" : "SIGINT")")
        }
        let forwarding = stop.map { stop in
            Task { if let reason = await stop.first(where: { _ in true }) { stopWith.yield(reason) } }
        }
        let engines = Engines()
        let credentials = CachedCredentials(store: context.credentials)
        for graph in configuration.graphs {
            await engines.starting(Task { await keepStarting(graph, credentials, engines) })
        }
        let reason = await stops.first { _ in true } ?? "Stopping"
        log("\(reason); stopping")
        forwarding?.cancel()
        await engines.stopAll()
        log("Stopped")
        withExtendedLifetime(signals) {}
        return 0
    }

    /// Starts the graph's engine, trying again with the engine's backoff
    /// while it fails, until it runs or the service stops.
    private func keepStarting(
        _ graph: GraphConfiguration, _ credentials: CachedCredentials, _ engines: Engines
    ) async {
        var failures = 0
        while !Task.isCancelled {
            do {
                let engine = try await start(graph, credentials: credentials)
                await engines.started(engine)
                log("Syncing \(graph.directory)")
                return
            } catch {
                if Task.isCancelled { return }
                failures += 1
                let delay = min(
                    context.policy.retryBase * (1 << min(failures - 1, 20)),
                    context.policy.retryMax)
                let seconds = Double(delay.components.seconds)
                    + Double(delay.components.attoseconds) / 1e18
                log(
                    "Can't sync \(graph.directory): \(describe(error)); trying again in "
                        + "\(seconds.formatted(.number.precision(.fractionLength(0...1)))) s",
                    error: true)
                try? await Task.sleep(for: delay)
            }
        }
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

/// The engines that are running, and the tasks still starting graphs.
private actor Engines {
    private var running: [SyncEngine] = []
    private var starters: [Task<Void, Never>] = []
    private var stopping = false

    func starting(_ task: Task<Void, Never>) { starters.append(task) }

    func started(_ engine: SyncEngine) async {
        if stopping {
            await engine.stop()
        } else {
            running.append(engine)
        }
    }

    /// Flushes and stops every running engine. Graphs still failing to
    /// start stop trying; those waiting for their engine lock are
    /// abandoned: the process exits after this.
    func stopAll() async {
        stopping = true
        for task in starters { task.cancel() }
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
