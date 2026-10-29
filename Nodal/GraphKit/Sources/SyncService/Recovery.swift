import Foundation
import GraphStore
import GraphSync
import Synchronization

/// The program that syncs a graph, as a recovery sees it
/// (docs/storage-sync.md, Running a recovery): on a Mac the sync service,
/// reached through its configuration (`ServiceHost`); on iOS the app's
/// embedded engine.
public protocol RecoveryHost: Sendable {
    /// Where the graph syncs now; nil if it isn't configured.
    func configuredRemote(_ directory: URL) async throws -> GraphConfiguration?
    /// The object store of a remote, with the stored credentials.
    func objectStore(_ remote: GraphConfiguration) async throws -> any ObjectStore
    /// Step 2: stop syncing the graph (the service: pause its entry, adding
    /// `remote` paused if there is none; the app: stop its engine).
    func letGo(_ directory: URL, remote: GraphConfiguration) async throws
    /// Step 5, still holding the engine lock: sync again with `remote` (the
    /// remote after the step, unpaused), or with nil, as before `letGo`
    /// (the step failed or was never run).
    func resume(_ directory: URL, remote: GraphConfiguration?) async throws
    /// Step 5, after the lock is released (the app: reopen the graph, whose
    /// id may have changed, and start its engine).
    func resumed(_ directory: URL) async
}

extension RecoveryHost {
    public func resumed(_ directory: URL) async {}
}

/// Rebuilding, re-seeding and joining a re-seeded remote, run as the engine
/// (holding the graph's engine lock) once the host has let go of the graph.
/// The engine that runs afterwards finishes the work, as it finishes
/// interrupted maintenance.
public struct Recovery: Sendable {
    public enum Step: Sendable, Equatable {
        /// Download everything again (`beginRebuild`).
        case rebuild
        /// A new graph id and device id, seeded from the current state; to
        /// the given remote, or the configured one.
        case reseed(GraphConfiguration?)
        /// Merge the graph (synced or local) into the graph with this id on
        /// the given remote, or the configured one (`joinReseeded`).
        case join(GraphID, GraphConfiguration?)
    }

    /// What the local step did.
    public struct Outcome: Sendable, Equatable {
        public var step: Step
        public var graphID: GraphID
        public var remote: GraphConfiguration
        /// After a re-seed, the last seed operation, which must be uploaded
        /// before the id is given out.
        public var lastSeedSeq: UInt64
    }

    public var directory: URL
    public var host: any RecoveryHost
    /// How long the host may take to let go of the graph.
    public var lockTimeout: Duration = .seconds(60)
    /// How long another engine may take to take the lock over
    /// (docs/storage-sync.md, One sync engine per database).
    public var handOverTime: Duration = .seconds(1)
    /// Progress lines.
    public var progress: @Sendable (String) -> Void
    /// For opening the graph.
    public var options: GraphStore.Options

    public init(
        directory: URL, host: any RecoveryHost, lockTimeout: Duration = .seconds(60),
        handOverTime: Duration = .seconds(1), options: GraphStore.Options = GraphStore.Options(),
        progress: @escaping @Sendable (String) -> Void
    ) {
        self.options = options
        self.directory = directory
        self.host = host
        self.lockTimeout = lockTimeout
        self.handOverTime = handOverTime
        self.progress = progress
    }

    private var path: String {
        absolutePath(directory.path(percentEncoded: false), relativeTo: URL(filePath: "/"))
    }

    /// Steps 1 to 5: checks, lets the host go of the graph, takes the
    /// engine lock, makes the change, and resumes. A failure after the host
    /// let go resumes it as it was.
    public func run(_ step: Step) async throws -> Outcome {
        // 1. Check.
        guard GraphStore.isGraph(directory) else {
            throw FileManager.default.fileExists(atPath: path)
                ? ServiceError.notASQLiteGraph(path) : ServiceError.noGraphDirectory(path)
        }
        let store = try await GraphStore.open(at: directory, options: options, readOnly: true)
        let mode = try await store.mode()
        if case .join = step {} else if mode != .synced { throw ServiceError.notSynced(path) }
        if let maintenance = try await store.maintenance() {
            throw GraphStoreError.inMaintenance(maintenance)
        }
        let configured = try await host.configuredRemote(directory)
        let remote: GraphConfiguration
        switch step {
        case .rebuild:
            guard let configured else { throw ServiceError.graphNotConfigured(path) }
            remote = configured
            try await checkListing(remote, graph: store.graphID)
        case .reseed(let given):
            guard let chosen = given ?? configured else { throw ServiceError.needsRemote(path) }
            remote = chosen
            try await checkListing(remote, graph: nil)
        case .join(let graph, let given):
            guard graph != store.graphID else {
                throw ServiceError.alreadyThatGraph(directory: path, graphID: graph)
            }
            guard let chosen = given ?? configured else { throw ServiceError.needsRemote(path) }
            remote = chosen
            try await Self.checkHasSegments(
                graph, remote: remote, store: try await host.objectStore(remote))
        }

        // 2. The host lets go of the graph.
        try await host.letGo(directory, remote: configured ?? remote)

        // 3 to 5 hold the engine lock; the engine waiting for it takes it
        // over once it is let go.
        let outcome = try await holdingLock { try await change(step, remote: remote) }
        await host.resumed(directory)
        return outcome
    }

    /// Steps 3 to 5: takes the engine lock (waiting while the host lets go
    /// of the graph), runs `body` and resumes the host, then releases the
    /// lock.
    private func holdingLock(_ body: () async throws -> Outcome) async throws -> Outcome {
        var lock = try await EngineLock.tryAcquire(graph: directory)
        if lock == nil {
            progress("Waiting for the sync service to stop syncing \(path)…")
            lock = try? await EngineLock.acquire(graph: directory, timeout: lockTimeout)
        }
        guard let lock else {
            try await host.resume(directory, remote: nil)
            throw ServiceError.syncServiceBusy(
                directory: path,
                seconds: Double(lockTimeout.components.seconds)
                    + Double(lockTimeout.components.attoseconds) / 1e18)
        }
        defer { withExtendedLifetime(lock) {} }
        let outcome: Outcome
        do {
            outcome = try await body()
        } catch {
            try? await host.resume(directory, remote: nil)
            throw error
        }
        try await host.resume(directory, remote: outcome.remote.with(paused: false))
        return outcome
    }

    /// Step 4, one transaction, with GraphKit's functions.
    private func change(_ step: Step, remote: GraphConfiguration) async throws -> Outcome {
        switch step {
        case .rebuild:
            let store = try await GraphStore.open(at: directory, options: options)
            try await store.beginRebuild()
            return Outcome(step: step, graphID: store.graphID, remote: remote, lastSeedSeq: 0)
        case .reseed:
            let id = try await GraphStore.reseed(at: directory, options: options)
            let store = try await GraphStore.open(at: directory, options: options, readOnly: true)
            return Outcome(
                step: step, graphID: id, remote: remote, lastSeedSeq: try await store.lastOwnSeq())
        case .join(let graph, _):
            try await GraphStore.joinReseeded(at: directory, graphID: graph, options: options)
            return Outcome(step: step, graphID: graph, remote: remote, lastSeedSeq: 0)
        }
    }

    /// Lists the remote with the stored credentials: under the graph's
    /// prefix, or at the remote's prefix for a new graph id.
    private func checkListing(_ remote: GraphConfiguration, graph: GraphID?) async throws {
        let objects = try await host.objectStore(remote)
        let prefix: String
        if let graph {
            prefix = RemoteLayout(prefix: remote.prefix, graph: graph).opsPrefix
        } else {
            let trimmed = remote.prefix.trimmingCharacters(in: CharacterSet(charactersIn: "/"))
            prefix = trimmed.isEmpty ? "" : trimmed + "/"
        }
        _ = try await objects.list(
            prefix: prefix, delimiter: "/", startAfter: nil, continuationToken: nil, maxKeys: 1)
    }

    /// Refuses a graph id with no segments at the remote, so that a mistyped
    /// id doesn't move a graph to an empty remote.
    public static func checkHasSegments(
        _ graph: GraphID, remote: GraphConfiguration, store: any ObjectStore
    ) async throws {
        let page = try await store.list(
            prefix: RemoteLayout(prefix: remote.prefix, graph: graph).opsPrefix, delimiter: nil,
            startAfter: nil, continuationToken: nil, maxKeys: 1)
        guard !page.objects.isEmpty else {
            throw ServiceError.graphNotFound(graph, remote: remote.remoteDescription)
        }
    }

    /// Step 6: waits for the engine to finish the work, watching the
    /// database (the change notification, then the state): a rebuild or join
    /// until the maintenance is clear, a re-seed until every seed operation
    /// is uploaded. False if no engine runs (or it stopped and none took
    /// over): the work then finishes when the sync service runs.
    public func waitForOutcome(_ outcome: Outcome) async throws -> Bool {
        let (events, emit) = AsyncStream.makeStream(
            of: WaitEvent.self, bufferingPolicy: .bufferingNewest(8))
        let notifications = DarwinNotification.observe()
        let forwarding = Task {
            for await _ in notifications { emit.yield(.changed) }
        }
        defer { forwarding.cancel() }
        var lastProgress: String?
        func check() async throws -> Bool {
            let (done, line) = try await state(outcome)
            if let line, line != lastProgress {
                progress(line)
                lastProgress = line
            }
            return done
        }
        if try await check() { return true }
        // The engine may take a moment to take the lock over.
        if try !EngineLock.isHeld(graph: directory) {
            try await Task.sleep(for: handOverTime)
            if try await check() { return true }
            guard try EngineLock.isHeld(graph: directory) else { return false }
        }
        var watcher = watchEngine(emit)
        defer { watcher.cancel() }
        for await event in events {
            if try await check() { return true }
            if event == .engineStopped {
                try await Task.sleep(for: handOverTime)
                if try await check() { return true }
                guard try EngineLock.isHeld(graph: directory) else { return false }
                watcher = watchEngine(emit)
            }
        }
        throw CancellationError()
    }

    private enum WaitEvent { case changed, engineStopped }

    private func watchEngine(_ emit: AsyncStream<WaitEvent>.Continuation) -> Task<Void, Never> {
        Task { [directory] in
            do {
                try await EngineLock.waitUntilFree(graph: directory)
                emit.yield(.engineStopped)
            } catch {}
        }
    }

    /// Whether the outcome holds, and a progress line.
    private func state(_ outcome: Outcome) async throws -> (Bool, String?) {
        let store = try await GraphStore.open(at: directory, options: options, readOnly: true)
        switch outcome.step {
        case .reseed:
            let uploaded = try await store.uploadedSeq()
            if store.graphID == outcome.graphID, uploaded >= outcome.lastSeedSeq {
                return (true, nil)
            }
            return (false, "Uploading: \(min(uploaded, outcome.lastSeedSeq)) of "
                + "\(outcome.lastSeedSeq) operations…")
        case .rebuild, .join:
            guard try await store.maintenance() != nil else { return (true, nil) }
            let applied = try await store.versionVector().values.reduce(0, +)
            return (false, applied == 0
                ? "Downloading the graph from the remote…"
                : "Downloading: \(applied) operations…")
        }
    }
}

/// The sync service as a recovery host: it lets go of a graph when the
/// graph's configuration entry is paused, and takes it up again when the
/// entry is resumed (the configuration-changed notification tells it).
public final class ServiceHost: RecoveryHost {
    private let context: ServiceContext
    /// The entry before `letGo`, to restore if the step fails; `.some(nil)`
    /// when there was none.
    private let original = Mutex<GraphConfiguration??>(nil)

    public init(context: ServiceContext) {
        self.context = context
    }

    private func key(_ directory: URL) -> String {
        absolutePath(directory.path(percentEncoded: false), relativeTo: context.workingDirectory)
    }

    public func configuredRemote(_ directory: URL) async throws -> GraphConfiguration? {
        try ServiceConfiguration.load(from: context.configURL).graph(directory: key(directory))
    }

    public func objectStore(_ remote: GraphConfiguration) async throws -> any ObjectStore {
        let credentials = context.credentials
        return try context.makeRemote(remote) {
            guard let stored = try credentials.load() else { throw ServiceError.noCredentials }
            return stored
        }
    }

    public func letGo(_ directory: URL, remote: GraphConfiguration) async throws {
        var configuration = try ServiceConfiguration.load(from: context.configURL)
        let existing = configuration.graph(directory: key(directory))
        original.withLock { $0 = .some(existing) }
        var entry = existing ?? remote
        entry.directory = key(directory)
        configuration.add(entry.with(paused: true))
        try configuration.save(to: context.configURL)
        context.postConfigurationChanged()
    }

    public func resume(_ directory: URL, remote: GraphConfiguration?) async throws {
        var configuration = try ServiceConfiguration.load(from: context.configURL)
        if var remote {
            remote.directory = key(directory)
            configuration.add(remote.with(paused: false))
        } else if let before = original.withLock({ $0 }) {
            if let before {
                configuration.add(before)
            } else {
                _ = configuration.remove(directory: key(directory))
            }
        }
        try configuration.save(to: context.configURL)
        context.postConfigurationChanged()
    }
}
