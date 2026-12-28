import Foundation
import GraphLogStore
import GraphStore
import GraphSync
import os

/// The service inside of an app that is the only program to use its graphs, as on iOS
/// (docs/storage-sync-next/processes-on-one-device.md, The iOS app). What it is called for
/// happens in the order of the calls, each once the one before has ended.
@MainActor
public final class EmbeddedService {
    private let context: ServiceContext
    private let logger = Logger(subsystem: LaunchAgent.label, category: "embedded")
    private var last: Task<Void, Never>?
    /// Calls of `refresh` that haven't ended, and of those and `stop` together.
    private var refreshes = 0, endings = 0
    /// Whether what those still do is to be cut short.
    private var isHurried = false
    private var running: (end: AsyncStream<Void>.Continuation, task: Task<Void, Never>)?

    /// - Parameter program: with the system, only to be shown, such as "Nodal 1.0, iOS 27.1".
    public convenience init(
        configuration: ConfigurationFile, keys: any GraphKeyStore, credentials: any CredentialStore,
        options: LogStore.Options, deviceName: @escaping @Sendable () -> String, program: String
    ) {
        var context = ServiceContext(
            configuration: configuration, workingDirectory: configuration.url, keys: keys,
            credentials: credentials)
        context.storeOptions = options
        context.deviceName = deviceName
        context.program = program
        self.init(context: context)
    }

    init(context: ServiceContext) { self.context = context }

    private func enqueue(_ work: @escaping @MainActor () async -> Void) -> Task<Void, Never> {
        let task = Task { [last] in
            await last?.value
            await work()
        }
        last = task
        return task
    }

    /// Ends what recoveries have left that were interrupted when the app ended. Only for the
    /// app's start, since later a mark can be that of a recovery which still runs. The user's
    /// pause stays.
    /// - Parameter graphs: all of the app's. A graph that wasn't configured has no mark.
    @discardableResult
    public func finishInterrupted(in graphs: [URL]) -> Task<Void, Never> {
        enqueue { [self] in
            let configured = (try? context.configuration.load().graphs) ?? []
            var paths = graphs.map { realPath($0.path) }
            paths += configured.map(\.directory).filter { !paths.contains($0) }
            for path in paths {
                do {
                    guard try await Self.finishInterrupted(path, context) else { continue }
                    logger.notice("Finished an interrupted recovery of \(path, privacy: .public)")
                } catch {
                    logger.error("""
                        Can't look for an interrupted recovery of \(path, privacy: .public): \
                        \(describe(error), privacy: .public)
                        """)
                }
            }
        }
    }

    /// - Returns: false if there was none.
    @concurrent private nonisolated static func finishInterrupted(
        _ path: String, _ context: ServiceContext
    ) async throws -> Bool {
        try checkGraph(at: path)
        let store = try LogStore(
            at: URL(filePath: path, directoryHint: .isDirectory), options: context.storeOptions)
        let entry = context.configuration.entry(directory: path)
        let hasMarks = try await entry.read()?.recoveries.isEmpty == false
        guard try await store.pendingMerge() != nil || hasMarks else { return false }
        let before = try context.configuration.load()
        try await GraphRecovery(store, entry: entry).resume(keepsPause: true)
        // Nobody waits for this, so it stays until the user has seen it.
        for loss in before.losses(path, since: context.configuration) {
            try await store.addNotice(.entryReplaced, loss)
        }
        return true
    }

    /// Syncs the configured graphs until `stop`. Nothing if it does already.
    @discardableResult
    public func start() -> Task<Void, Never> {
        // This does the same, and the user waits.
        if refreshes > 0 { hurry() }
        return enqueue { [self] in
            if running != nil { return }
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
