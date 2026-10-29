import Darwin
import Dispatch
import Foundation
import GraphStore
import GraphSync
import os
import Synchronization

/// `graph-syncd run`: one sync engine per configured graph that isn't
/// paused, each started once the graph's engine lock is free, until SIGTERM
/// or SIGINT, which flush and stop every engine.
///
/// The configuration and credentials are read when it starts and again on
/// the configuration-changed notification: engines of entries that are
/// gone, paused or changed are stopped (flushing them), new, changed or
/// unpaused entries get engines, and engines whose endpoint needs
/// credentials restart when the credentials changed. A graph that cannot be
/// synced yet (a volume not mounted, a Keychain still locked, local mode)
/// is logged and tried again with the engine's backoff. With nothing
/// configured it keeps running, waiting for the notification.
struct ServiceRunner {
    let context: ServiceContext
    private let logger = Logger(subsystem: LaunchAgent.label, category: "service")

    init(context: ServiceContext) {
        self.context = context
    }

    /// Runs until SIGTERM or SIGINT, or until `stop` (for tests) yields
    /// the reason to stop.
    func run(until stop: AsyncStream<String>? = nil) async throws -> Int32 {
        // Registered before the first read, so that a change made in between
        // isn't missed.
        let changes = DarwinNotification.observe(context.configurationChangedNotification)
        let (stops, stopWith) = AsyncStream.makeStream(of: String.self)
        let signals = SignalHandlers([SIGTERM, SIGINT]) { number in
            stopWith.yield("Received \(number == SIGTERM ? "SIGTERM" : "SIGINT")")
        }
        let forwarding = stop.map { stop in
            Task { if let reason = await stop.first(where: { _ in true }) { stopWith.yield(reason) } }
        }
        let engines = Engines(context: context, log: log)
        await engines.reload()
        let reloading = Task {
            for await _ in changes {
                await engines.reload()
            }
        }
        let reason = await stops.first { _ in true } ?? "Stopping"
        log("\(reason); stopping", false)
        reloading.cancel()
        forwarding?.cancel()
        await engines.stopAll()
        log("Stopped", false)
        withExtendedLifetime(signals) {}
        return 0
    }

    private var log: @Sendable (String, Bool) -> Void {
        { [logger, context] message, error in
            if error {
                logger.error("\(message, privacy: .public)")
            } else {
                logger.notice("\(message, privacy: .public)")
            }
            context.errorOutput(message)
        }
    }
}

/// The credentials as last read, read again when an engine needs them and
/// none were readable.
private final class CurrentCredentials: Sendable {
    private let store: any CredentialStore
    private let cached = Mutex<S3Credentials?>(nil)

    init(store: any CredentialStore) {
        self.store = store
    }

    /// Reads the store again; whether the credentials changed. An error
    /// (a Keychain still locked) keeps what was read before.
    func reload() throws -> Bool {
        let loaded = try store.load()
        return cached.withLock { cached in
            defer { cached = loaded }
            return cached != loaded
        }
    }

    func get() throws -> S3Credentials {
        if let cached = cached.withLock({ $0 }) { return cached }
        guard let loaded = try store.load() else { throw ServiceError.noCredentials }
        cached.withLock { $0 = loaded }
        return loaded
    }
}

/// The graphs being synced: for each configured, unpaused entry, a task
/// that starts its engine (waiting for the lock and retrying failures) and
/// then the engine.
private actor Engines {
    private struct Running {
        var graph: GraphConfiguration
        var starter: Task<Void, Never>
        var engine: SyncEngine?
    }

    private let context: ServiceContext
    private let log: @Sendable (String, Bool) -> Void
    private let credentials: CurrentCredentials
    private var running: [String: Running] = [:]
    private var stopping = false

    init(context: ServiceContext, log: @escaping @Sendable (String, Bool) -> Void) {
        self.context = context
        self.log = log
        self.credentials = CurrentCredentials(store: context.credentials)
    }

    /// Reads the configuration and credentials and starts and stops engines
    /// to match. An unreadable configuration changes nothing.
    func reload() async {
        guard !stopping else { return }
        let configuration: ServiceConfiguration
        do {
            configuration = try ServiceConfiguration.load(from: context.configURL)
        } catch {
            log("Can't read the configuration: \(describe(error)); keeping the graphs as they "
                + "are", true)
            return
        }
        // Read only when a graph needs them: a service syncing only file:
        // remotes never touches the Keychain.
        var credentialsChanged = false
        if configuration.graphs.contains(where: { !$0.paused && $0.needsCredentials }) {
            do {
                credentialsChanged = try credentials.reload()
            } catch {
                log("Can't read the credentials: \(describe(error))", true)
            }
        }
        var wanted: [String: GraphConfiguration] = [:]
        for graph in configuration.graphs where !graph.paused {
            wanted[graph.directory] = graph
        }
        var stops: [(String, Running)] = []
        for (directory, current) in running {
            let restart = credentialsChanged && current.graph.needsCredentials
            if wanted[directory] != current.graph || restart {
                stops.append((directory, current))
                running[directory] = nil
            }
        }
        await withTaskGroup(of: Void.self) { group in
            for (directory, current) in stops {
                group.addTask { await self.stop(directory, current) }
            }
        }
        if configuration.graphs.isEmpty && running.isEmpty {
            log("No graphs are configured in \(context.configURL.path); waiting for one", false)
        }
        for (directory, graph) in wanted.sorted(by: { $0.key < $1.key })
        where running[directory] == nil && !stopping {
            let starter = Task { await self.keepStarting(graph) }
            running[directory] = Running(graph: graph, starter: starter)
        }
    }

    private func stop(_ directory: String, _ current: Running) async {
        current.starter.cancel()
        await current.starter.value
        if let engine = current.engine {
            await engine.stop()
            log("Stopped syncing \(directory)", false)
        }
    }

    /// Records a started engine; stops it if its entry went away meanwhile.
    private func started(_ engine: SyncEngine, for graph: GraphConfiguration) async -> Bool {
        guard !stopping, running[graph.directory]?.graph == graph else { return false }
        running[graph.directory]?.engine = engine
        return true
    }

    /// Starts the graph's engine, trying again with the engine's backoff
    /// while it fails, until it runs or the entry is stopped.
    private func keepStarting(_ graph: GraphConfiguration) async {
        var failures = 0
        while !Task.isCancelled {
            do {
                let engine = try await start(graph)
                if await started(engine, for: graph) {
                    log("Syncing \(graph.directory)", false)
                } else {
                    await engine.stop()
                }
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
                    true)
                try? await Task.sleep(for: delay)
            }
        }
    }

    private func start(_ graph: GraphConfiguration) async throws -> SyncEngine {
        let store = try await GraphStore.open(at: graph.directoryURL)
        guard try await store.mode() == .synced else { throw GraphStoreError.notSynced }
        let remote = try context.makeRemote(graph) { try credentials.get() }
        if try EngineLock.isHeld(graph: graph.directoryURL) {
            log("Another process runs the sync engine of \(graph.directory); waiting for it to "
                + "exit", false)
        }
        let lock = try await EngineLock.acquireCancellably(graph: graph.directoryURL)
        try Task.checkCancellation()
        // Opened again under the lock: a recovery may have changed the
        // graph's identity while this waited.
        let current = try await GraphStore.open(at: graph.directoryURL)
        let engine = SyncEngine(
            store: current, remote: remote, prefix: graph.prefix, lock: lock,
            policy: context.policy)
        try await engine.start()
        return engine
    }

    /// Flushes and stops every engine; graphs still starting stop trying.
    func stopAll() async {
        stopping = true
        let all = running
        running = [:]
        await withTaskGroup(of: Void.self) { group in
            for (directory, current) in all {
                group.addTask { await self.stop(directory, current) }
            }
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
