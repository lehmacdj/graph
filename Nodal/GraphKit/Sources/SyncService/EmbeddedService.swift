import Foundation
import GraphLogStore
import GraphStore
import GraphSync
import os

/// The service inside of an app that is the only program to use its graphs, as on iOS
/// (docs/storage-sync/processes-on-one-device.md, The iOS app). What it is called for
/// happens in the order of the calls, each once the one before has ended.
@MainActor
public final class EmbeddedService {
    private var context: ServiceContext
    private let logger = Logger(subsystem: LaunchAgent.label, category: "embedded")
    private var last: Task<Void, Never>?
    /// Calls of `refresh` that haven't ended, and of those and `stop` together.
    private var refreshes = 0, endings = 0
    /// Whether what those still do is to be cut short.
    private var isHurried = false
    private var running: (end: AsyncStream<Void>.Continuation, task: Task<Void, Never>)?
    private let graphs: URL?
    /// The graphs that can be used again since their removal was interrupted, and what the user has to
    /// know of other ones. Once `finishInterrupted` has ended.
    public private(set) var removals: (takenBack: [URL], problems: [String]) = ([], [])

    /// - Parameter graphs: the folder of the app's graphs, which it can remove.
    /// - Parameter program: with the system, only to be shown, such as "Nodal 1.0, iOS 27.1".
    public convenience init(
        configuration: ConfigurationFile, keys: any GraphKeyStore, credentials: any CredentialStore,
        options: LogStore.Options, graphs: URL? = nil,
        deviceName: @escaping @Sendable () -> String, program: String,
        conditions: (@Sendable () -> AsyncStream<DeviceConditions>)? = nil
    ) {
        var context = ServiceContext(
            configuration: configuration, workingDirectory: configuration.url, keys: keys,
            credentials: credentials)
        context.storeOptions = options
        context.deviceName = deviceName
        context.program = program
        context.conditions = conditions
        self.init(context: context, graphs: graphs)
    }

    init(context: ServiceContext, graphs: URL? = nil) {
        self.context = context
        self.graphs = graphs
        self.context.leavesOutGaps = false
    }

    private func enqueue(_ work: @escaping @MainActor () async -> Void) -> Task<Void, Never> {
        let task = Task { [last] in
            await last?.value
            await work()
        }
        last = task
        return task
    }

    /// Ends the removals and removes the marks of recoveries that were interrupted when the app ended.
    /// Only for the app's start, since later one of them can still run. The user's pause stays.
    @discardableResult
    public func finishInterrupted() -> Task<Void, Never> {
        enqueue { [self] in
            if let graphs { removals = await Self.endRemovals(in: graphs, context) }
            for problem in removals.problems { logger.error("\(problem, privacy: .public)") }
            for entry in (try? context.configuration.load().graphs) ?? [] where !entry.recoveries.isEmpty {
                let path = entry.directory
                do {
                    try await Self.finishInterrupted(entry, context)
                    logger.notice("Finished an interrupted recovery of \(path, privacy: .public)")
                } catch {
                    logger.error("""
                        Can't finish an interrupted recovery of \(path, privacy: .public): \
                        \(describe(error), privacy: .public)
                        """)
                }
            }
        }
    }

    @concurrent private nonisolated static func endRemovals(
        in graphs: URL, _ context: ServiceContext
    ) async -> (takenBack: [URL], problems: [String]) {
        await context.endRemovals(in: graphs)
    }

    @concurrent private nonisolated static func finishInterrupted(
        _ entry: GraphConfiguration, _ context: ServiceContext
    ) async throws {
        try checkGraph(of: entry)
        let store = try LogStore(at: entry.url, options: context.storeOptions)
        try await GraphRecovery(
            store, entry: context.configuration.entry(directory: entry.directory)
        ).resume(keepsPause: true)
    }

    /// How much of a time in which the app wasn't open still counts for a failure. Not all of it: an
    /// app that was left without a connection would say later that syncing has failed for a day. But
    /// some, or a failure that lasts would never count as one in an app that is open for a few minutes
    /// each day.
    private nonisolated static let closedTimeThatCounts = Duration.seconds(6 * 3_600)

    /// When the service stopped last, in milliseconds, if it hasn't started since.
    private nonisolated static func stopTime(_ context: ServiceContext) -> URL {
        context.configuration.url.deletingLastPathComponent().appending(path: "stopped-ms")
    }

    private func recordStop() {
        do {
            try Data("\(context.storeOptions.now())".utf8).write(to: Self.stopTime(context), options: .atomic)
        } catch {
            logger.error("Can't record that the app was left: \(describe(error), privacy: .public)")
        }
    }

    /// Before an engine runs, since the app shows a failure as soon as one does. A paused graph is for
    /// `GraphRecovery.resume`.
    @concurrent private nonisolated static func leaveOutClosedTime(_ context: ServiceContext) async throws {
        let file = stopTime(context)
        guard let stop = (try? String(contentsOf: file, encoding: .utf8)).flatMap(Int64.init) else { return }
        try FileManager.default.removeItem(at: file)
        let uncounted = stop + Int64(closedTimeThatCounts / .milliseconds(1))
        if context.storeOptions.now() <= uncounted { return }
        for entry in try context.configuration.load().graphs where !entry.graph.isStopped {
            // The engine says why it can't use a graph.
            guard (try? checkGraph(of: entry)) != nil,
                let store = try? LogStore(at: entry.url, options: context.storeOptions)
            else { continue }
            try? await store.leaveOutOfFailing(since: Date(timeIntervalSince1970: Double(uncounted) / 1_000))
        }
    }

    /// Syncs the configured graphs until `stop`. Nothing if it does already.
    @discardableResult
    public func start() -> Task<Void, Never> {
        // This does the same, and the user waits.
        if refreshes > 0 { hurry() }
        return enqueue { [self] in
            if running != nil { return }
            do {
                try await Self.leaveOutClosedTime(context)
            } catch {
                logger.error("""
                    Can't leave out the time in which the app wasn't open: \(describe(error), privacy: .public)
                    """)
            }
            let (ends, end) = AsyncStream.makeStream(of: Void.self)
            let runner = ServiceRunner(context: context)
            running = (end, Task.detached { await runner.serve(until: ends) })
        }
    }

    /// Sends and receives what there is now, for an app in the background. Nothing while the
    /// service runs.
    public func refresh() -> Task<Void, Never> {
        refreshes += 1
        return enqueueEnding { [self] in
            defer { refreshes -= 1 }
            if running != nil || isHurried { return }
            let (_, end) = AsyncStream.makeStream(of: Void.self)
            let runner = ServiceRunner(context: context)
            let task = Task.detached { await runner.syncOnce() }
            running = (end, task)
            await task.value
            running = nil
        }
    }

    /// Sends what is left, for which each engine has 15 seconds. No engine runs and no
    /// transaction of one is open when the task ends.
    @discardableResult
    public func stop() -> Task<Void, Never> {
        enqueueEnding { [self] in
            guard let running else { return }
            recordStop()
            running.end.yield()
            if isHurried { running.task.cancel() }
            await running.task.value
            self.running = nil
        }
    }

    private func enqueueEnding(_ step: @escaping @MainActor () async -> Void) -> Task<Void, Never> {
        endings += 1
        return enqueue { [self] in
            await step()
            endings -= 1
            if endings == 0 { isHurried = false }
        }
    }

    /// Cuts short what `stop` still sends, or a `refresh`. What isn't sent stays marked so. A
    /// service that is to go on isn't touched.
    public func hurry() {
        if endings == 0 { return }
        isHurried = true
        running?.task.cancel()
    }
}
