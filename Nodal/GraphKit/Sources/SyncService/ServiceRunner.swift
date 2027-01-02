import Darwin
import Dispatch
import Foundation
import GraphLogStore
import GraphStore
import GraphSync
import os

/// `graph-syncd run`: an engine for each graph of the configuration that isn't stopped,
/// until SIGTERM or SIGINT (docs/storage-sync/processes-on-one-device.md, The macOS service).
struct ServiceRunner {
    let context: ServiceContext
    private let logger = Logger(subsystem: LaunchAgent.label, category: "service")

    init(context: ServiceContext) {
        self.context = context
    }

    /// - Parameter stops: a test ends it with an element of this.
    func run(until stops: AsyncStream<Void>? = nil) async throws {
        // A reader of its output that is gone doesn't end it.
        signal(SIGPIPE, SIG_IGN)
        let (ends, end) = AsyncStream.makeStream(of: Void.self)
        let signals = SignalHandlers([SIGTERM, SIGINT]) { _ in end.yield() }
        defer { withExtendedLifetime(signals) {} }
        let forwarding = Task { for await _ in stops ?? AsyncStream(Void.self, { _ in }) { end.yield() } }
        defer { forwarding.cancel() }
        await serve(until: ends)
    }

    /// The same without signals, inside of a program that does more. If the task is
    /// cancelled, the engines don't send what is left, and end as soon as they can.
    func serve(until ends: AsyncStream<Void>) async {
        // Registered before the first look, so that no change is missed.
        let notifications = context.notifications()
        let fileChanges = fileChanges()
        let service = Service(context: context, keys: context.keys, log: log)
        await service.reload()
        // What comes during a reload is one.
        let (news, new) = AsyncStream.makeStream(
            of: Void.self, bufferingPolicy: .bufferingNewest(1))
        let tasks = [
            Task {
                for await _ in notifications {
                    await service.askToLook()
                    new.yield()
                }
                if Task.isCancelled { return }
                log("The system doesn't tell this service of changes, so it finds new credentials only "
                    + "once a bucket refuses the old ones (no-notifications)")
            },
            Task { for await _ in fileChanges { new.yield() } },
            Task {
                for await _ in service.ends.stream {
                    await service.askToLook()
                    new.yield()
                }
            },
            Task { for await _ in news { await service.reload() } },
        ]
        for await _ in ends { break }
        log("Stopping")
        for task in tasks { task.cancel() }
        await withTaskCancellationHandler {
            await service.stop()
        } onCancel: {
            Task { await service.cancel() }
        }
        log("Stopped")
    }

    /// Lets each engine do what it can do now, once, and tries nothing again.
    func syncOnce() async {
        let service = Service(context: context, keys: context.keys, isOnce: true, log: log)
        await withTaskCancellationHandler {
            await service.reload()
            await service.waitForEnd()
        } onCancel: {
            Task { await service.cancel() }
        }
    }

    private func fileChanges() -> AsyncStream<Void> {
        let url = context.configuration.url
        do {
            try FileManager.default.createDirectory(
                at: url.deletingLastPathComponent(), withIntermediateDirectories: true)
            return try context.fileChanges(url)
        } catch {
            log("Can't watch \(url.path), so a change by hand counts only once the service starts "
                + "again: \(describe(error))")
            return AsyncStream(Void.self, { _ in })
        }
    }

    private func log(_ message: String) {
        logger.notice("\(message, privacy: .public)")
        context.errorOutput(message)
    }
}

/// Makes the engines match the configuration.
private actor Service {
    private let context: ServiceContext
    private let keys: any GraphKeyStore
    private let isOnce: Bool
    private let log: @Sendable (String) -> Void
    /// An element after each engine that the service stopped, or that let go because its entry
    /// or directory had changed. Nothing else may tell the service of a change until then.
    let ends = AsyncStream.makeStream(of: Void.self)
    /// By directory, the entries that are to be synced.
    private var runners: [String: EntryRunner] = [:]
    /// The last runner of each directory, which can still be stopping.
    private var latest: [String: EntryRunner] = [:]
    /// Of the buckets of these entries.
    private var credentials: [BucketID: S3Credentials] = [:]
    /// As it was read last.
    private var configuration: ServiceConfiguration?
    /// Its entries that the log has said this of.
    private var unreadable: [UnreadableEntry] = []
    /// Whether to look again even if the file is the same.
    private var mustLook = true
    private var isStopping = false

    init(
        context: ServiceContext, keys: any GraphKeyStore, isOnce: Bool = false,
        log: @escaping @Sendable (String) -> Void
    ) {
        self.context = context
        self.keys = keys
        self.isOnce = isOnce
        self.log = log
    }

    /// The credentials may have changed, or what is in a graph's directory.
    func askToLook() { mustLook = true }

    func reload() async {
        if isStopping { return }
        let configuration: ServiceConfiguration
        do {
            configuration = try context.configuration.load()
        } catch {
            return log("The graphs go on as they were: \(describe(error))")
        }
        if !mustLook, configuration == self.configuration { return }
        (mustLook, self.configuration) = (false, configuration)
        if configuration.unreadable != unreadable {
            unreadable = configuration.unreadable
            for entry in unreadable {
                log("Can't read the configuration's entry for \(entry.directory ?? "a graph"), since "
                    + "\(entry.reason), so no engine runs for it (unreadable-entry)")
            }
        }
        let wanted = Dictionary(
            uniqueKeysWithValues: configuration.entries.filter { !$0.graph.isStopped }
                .map { ($0.directory, $0) })
        let before = credentials
        credentials = [:]
        for bucket in ServiceConfiguration(graphs: Array(wanted.values)).bucketsWithCredentials {
            do {
                credentials[bucket] = try context.credentials.load(for: bucket)
            } catch {
                log("Can't read the credentials for bucket \(bucket.bucket): \(describe(error))")
                credentials[bucket] = before[bucket]
            }
        }
        for (directory, runner) in runners {
            let bucket = runner.entry.remote.bucketID
            if let entry = wanted[directory], credentials[bucket] == before[bucket],
                await runner.goesOn(with: entry), await runner.lookAgain()
            {
                continue
            }
            runners[directory] = nil
            await runner.stop()
        }
        for (directory, entry) in wanted where runners[directory] == nil {
            // It could have begun to stop meanwhile.
            if isStopping { return }
            let runner = EntryRunner(
                entry, context: context, keys: keys, isOnce: isOnce, ends: ends.continuation,
                log: log)
            runners[directory] = runner
            await runner.start(after: latest.updateValue(runner, forKey: directory))
        }
        if configuration.graphs.isEmpty, unreadable.isEmpty {
            log("No graphs are configured in \(context.configuration.url.path)")
        }
    }

    func stop() async {
        isStopping = true
        runners = [:]
        for runner in latest.values { await runner.stop() }
        await waitForEnd()
    }

    func waitForEnd() async {
        for runner in latest.values { await runner.waitForEnd() }
    }

    func cancel() async {
        isStopping = true
        for runner in latest.values { await runner.cancel() }
    }
}

/// Runs the engine of one entry. It waits for the lock of the graph, and tries again if the
/// graph can't be opened, such as on a volume that isn't there.
private actor EntryRunner {
    /// As it was at first.
    nonisolated let entry: GraphConfiguration
    /// What the entry can be without another runner. After the step to a new place it is without
    /// the request for that, which this one removes.
    private var own: [GraphConfiguration]
    /// The entry whose step is done and whose request couldn't be removed, and why it couldn't.
    private var unremoved: (entry: GraphConfiguration, reason: String)?
    /// What the last cycle couldn't record.
    private var unrecorded: String?
    private let context: ServiceContext
    private let keys: any GraphKeyStore
    /// Whether to do only what can be done now.
    private let isOnce: Bool
    /// Those of the service.
    private let ends: AsyncStream<Void>.Continuation
    private let log: @Sendable (String) -> Void
    private var task: Task<Void, Never>?
    private var engine: SyncEngine?
    /// The directory that the engine has open, or waits for.
    private var directory: FileID?
    /// Between two tries.
    private var pause: Task<Void, any Error>?
    /// Whether something has changed since the last try began.
    private var hasNews = false
    private var isStopping = false

    init(
        _ entry: GraphConfiguration, context: ServiceContext, keys: any GraphKeyStore,
        isOnce: Bool, ends: AsyncStream<Void>.Continuation,
        log: @escaping @Sendable (String) -> Void
    ) {
        self.entry = entry
        own = [entry]
        self.context = context
        self.keys = keys
        self.isOnce = isOnce
        self.ends = ends
        self.log = log
    }

    /// - Parameter previous: the runner of the directory before this one.
    func start(after previous: EntryRunner?) {
        if isStopping { return }
        task = Task {
            await previous?.waitForEnd()
            await run()
        }
    }

    func waitForEnd() async { await task?.value }

    /// - Parameter entry: as the service has read it, which can be before this runner removed a request
    ///   from it. That is no change by someone else, so what the file says now counts too.
    func goesOn(with entry: GraphConfiguration) -> Bool {
        if own.contains(entry) { return true }
        let now = try? context.configuration.load().graph(directory: entry.directory)
        return now.map(own.contains) == true
    }

    /// Something of the configuration has changed, and what failed can work now.
    /// - Returns: false if another directory is at the path now, which takes another runner.
    func lookAgain() async -> Bool {
        if let directory, directory != FileID(entry.directory) { return false }
        hasNews = true
        pause?.cancel()
        await engine?.wake(.now)
        return true
    }

    /// Lets the engine send what is left. `waitForEnd` says when it is done.
    func stop() async {
        isStopping = true
        if let engine {
            await engine.stop()
        } else {
            task?.cancel()
            pause?.cancel()
        }
    }

    /// Ends without that.
    func cancel() {
        isStopping = true
        task?.cancel()
        pause?.cancel()
    }

    private func run() async {
        defer { if isStopping { ends.yield() } }
        var (failures, last) = (0, "")
        while !isStopping {
            hasNews = false
            do {
                return try await sync()
            } catch {
                if isStopping { return }
                if error is IsOutOfDate {
                    log("Another program has changed \(entry.directory) or its configuration")
                    ends.yield()
                } else {
                    let text = describe(error)
                    if text != last {
                        log("Can't sync \(entry.directory)\(isOnce ? "" : ", and will try again"): \(text)")
                    }
                    last = text
                }
                if isOnce { return }
                if hasNews { continue }
                let pause: Task<Void, any Error>
                if Self.needsNews(error) {
                    pause = Task { for await _ in AsyncStream(Void.self, { _ in }) {} }
                } else {
                    failures += 1
                    let time = Duration.seconds(min(30 << min(failures - 1, 4), 300))
                    pause = Task { [context] in try await context.sleep(time) }
                }
                self.pause = pause
                _ = await pause.result
            }
        }
    }

    /// Whether time doesn't help: the service reads a changed entry, and an update of this program
    /// starts the service again.
    private static func needsNews(_ error: any Error) -> Bool {
        switch error {
        case is IsOutOfDate, GraphStoreError.newerSchema: true
        default: false
        }
    }

    /// Syncs until the engine ends. The store is opened only once this has the engine lock, and
    /// its connection keeps the lock until the database is closed (`SQLiteConnection.engineLock`).
    /// Whoever gets the lock after that, or has waited for it as a pause does, may move the
    /// directory away next, and no connection of the service is left then that would remove
    /// files at the old path, where another graph can be.
    private func sync() async throws {
        directory = FileID(entry.directory)
        defer { directory = nil }
        // Before the lock, which would make its file where there is no graph.
        try checkGraph(of: entry)
        let url = URL(filePath: entry.directory, directoryHint: .isDirectory)
        let lock: EngineLock
        if let free = try await EngineLock.tryAcquire(graph: url) {
            lock = free
        } else {
            log("Waiting for \(entry.directory): another program syncs or changes it, or this one "
                + "hasn't closed its database yet")
            lock = try await EngineLock.acquireCancellably(graph: url)
        }
        // Whoever had the lock can have changed the entry, before the service has seen it, and
        // the user can have paused the graph meanwhile.
        guard let now = try context.configuration.load().graph(directory: entry.directory),
            own.contains(now), FileID(entry.directory) == directory
        else { throw IsOutOfDate() }
        let store = try LogStore(at: url, options: context.storeOptions, engineLock: lock)
        // The app marks a graph that it removes while it has the lock.
        if try await store.maintenance() == .removing { throw GraphStoreError.inMaintenance(.removing) }
        try await goToItsPlace(store, now)
        let remote = entry.remote
        let bucket = try context.openEngineBucket(remote)
        var options = EngineOptions(
            cache: try cache(), deviceName: context.deviceName, program: context.program)
        options.isStopped = { [configuration = context.configuration, entry] in
            (try? configuration.load().graph(directory: entry.directory)?.graph.isStopped) ?? true
        }
        options.leavesOutGaps = context.leavesOutGaps
        options.pinnedFiles = context.pinnedFiles
        options.conditions = context.conditions(for: remote)
        options.didCycle = { [weak self] in
            await self?.logUnrecorded($0)
            await self?.removeRequest(of: store)
        }
        context.adjustEngine(&options)
        let engine = SyncEngine(
            store: store, lock: lock, bucket: bucket, graph: entry.graphID, remote: remote.remote,
            keys: keys, options: options)
        if isStopping { return }
        self.engine = engine
        defer { self.engine = nil }
        log("Syncing \(entry.directory)")
        if isOnce { logUnrecorded(try await engine.completeCycle()) } else { await engine.run() }
        // The lock goes when the store's database is closed.
        if let newer = await engine.newerDatabase { throw newer }
        log("Stopped syncing \(entry.directory)")
    }

    /// On a failing disk, say, the log is the only place that can tell why nothing syncs.
    private func logUnrecorded(_ cycle: SyncEngine.Cycle) {
        // A cycle that was cancelled doesn't know whether it can be written.
        if Task.isCancelled { return }
        if let text = cycle.unrecorded, text != unrecorded {
            log("The status of \(entry.directory) can't be written, so it doesn't say this: \(text)")
        }
        unrecorded = cycle.unrecorded
    }

    /// The step to a new place, if the entry asks for one.
    private func goToItsPlace(_ store: LogStore, _ now: GraphConfiguration) async throws {
        unremoved = nil
        guard let origin = now.origin else { return }
        let directory = now.directory, after = now.withoutRequest
        do {
            let (_, failure) = try await context.configuration.entry(directory: directory)
                .finishRequest(of: store, as: now.graph) { [weak self] _ in await self?.expect(after) }
            if let failure {
                unremoved = (now, describe(failure))
                return log("The request for \(origin.what) couldn't be removed from the configuration "
                    + "of \(directory). The sync service tries that again: \(describe(failure))")
            }
            own = [after]
        } catch is EntryHasChanged {
            throw IsOutOfDate()
        }
        // A backup of another device's database can have come here meanwhile.
        log(try await store.syncState().place == now.graph.place
            ? "\(directory) is \(now.graph.place) now"
            : "The graph at \(directory) stays where it was, since its configuration asked for "
                + "\(origin.what) for another database")
    }

    /// Tries again to remove the request of a step that is done, if one is left.
    private func removeRequest(of store: LogStore) async {
        guard let (now, last) = unremoved, directory == FileID(now.directory) else { return }
        let after = now.withoutRequest
        do {
            _ = try await context.configuration.entry(directory: now.directory)
                .removeRequest(of: store, as: now.graph) { [weak self] _ in await self?.expect(after) }
            own = [after]
            unremoved = nil
            log("Removed the request that was left in the configuration of \(now.directory)")
        } catch is EntryHasChanged {
            // The service looks at the change.
        } catch {
            let reason = describe(error)
            if reason == last || Task.isCancelled { return }
            unremoved = (now, reason)
            log("The request in the configuration of \(now.directory) still can't be removed: \(reason)")
        }
    }

    /// Another entry that is this runner's.
    private func expect(_ entry: GraphConfiguration) {
        // Each try to write it says this again.
        if !own.contains(entry) { own.append(entry) }
    }

    /// A directory of this graph's own. The engine puts parts of the graph there that aren't
    /// encrypted, and deletes them.
    private func cache() throws -> URL {
        let url = context.cache(of: entry)
        try FileManager.default.createDirectory(
            at: url, withIntermediateDirectories: true,
            attributes: [.posixPermissions: 0o700])
        return url
    }

}

extension LogStore.Options {
    static let service = LogStore.Options(program: Bundle.main.program(named: "graph-syncd"))
}

/// The entry or the directory has changed, so the service has to look at both again.
private struct IsOutOfDate: Error {}

/// Handles these signals, instead of what they do otherwise, while this exists.
final class SignalHandlers: Sendable {
    private let sources: [any DispatchSourceSignal]
    private let signals: [Int32]

    init(_ signals: [Int32], handler: @escaping @Sendable (Int32) -> Void) {
        self.signals = signals
        // Not a global queue, for the reason in `DarwinNotification`.
        let queue = DispatchSerialQueue(label: "SignalHandlers")
        sources = signals.map { number in
            signal(number, SIG_IGN)
            let source = DispatchSource.makeSignalSource(signal: number, queue: queue)
            source.setEventHandler { handler(number) }
            source.resume()
            return source
        }
    }

    deinit {
        for source in sources { source.cancel() }
        for number in signals { signal(number, SIG_DFL) }
    }
}
