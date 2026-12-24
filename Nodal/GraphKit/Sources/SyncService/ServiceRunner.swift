import CryptoKit
import Darwin
import Dispatch
import Foundation
import GraphLogStore
import GraphStore
import GraphSync
import os

/// `graph-syncd run`: an engine for each graph of the configuration that isn't paused, until
/// SIGTERM or SIGINT (docs/storage-sync-next/processes-on-one-device.md, The macOS service).
struct ServiceRunner {
    let context: ServiceContext
    private let logger = Logger(subsystem: LaunchAgent.label, category: "service")

    init(context: ServiceContext) {
        self.context = context
    }

    /// - Parameter stops: a test ends it with an element of this.
    func run(until stops: AsyncStream<Void>? = nil) async throws {
        guard let keys = context.keys else {
            // No failure, since launchd would start it again and again.
            return log("\(ServiceError.keychainNotBuilt)")
        }
        // Registered before the first look, so that no change is missed.
        let changes = DarwinNotification.observe(ConfigurationFile.changedNotification)
        let (ends, end) = AsyncStream.makeStream(of: Void.self)
        let signals = SignalHandlers([SIGTERM, SIGINT]) { _ in end.yield() }
        defer { withExtendedLifetime(signals) {} }
        let forwarding = Task { for await _ in stops ?? AsyncStream { _ in } { end.yield() } }
        let service = Service(context: context, keys: keys, log: log)
        await service.reload()
        // Notifications that come during a reload are one.
        let reloading = Task { for await _ in changes { await service.reload() } }
        for await _ in ends { break }
        log("Stopping")
        forwarding.cancel()
        reloading.cancel()
        await service.stop()
        log("Stopped")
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
    private let log: @Sendable (String) -> Void
    /// By directory, the entries that are to be synced.
    private var runners: [String: EntryRunner] = [:]
    /// The last runner of each directory, which can still be stopping.
    private var latest: [String: EntryRunner] = [:]
    private var credentials: S3Credentials?
    private var isStopping = false

    init(
        context: ServiceContext, keys: any GraphKeyStore, log: @escaping @Sendable (String) -> Void
    ) {
        self.context = context
        self.keys = keys
        self.log = log
    }

    func reload() async {
        if isStopping { return }
        let configuration: ServiceConfiguration
        do {
            configuration = try context.configuration.load()
        } catch {
            return log("The graphs go on as they were: \(describe(error))")
        }
        let wanted = Dictionary(
            configuration.graphs.filter { !$0.isPaused }.map { ($0.directory, $0) },
            uniquingKeysWith: { $1 })
        var haveCredentialsChanged = false
        if wanted.values.contains(where: \.remote.needsCredentials) {
            do {
                let stored = try context.credentials?.load()
                haveCredentialsChanged = stored != credentials
                credentials = stored
            } catch {
                log("Can't read the credentials: \(describe(error))")
            }
        }
        for (directory, runner) in runners {
            let isSame = wanted[directory] == runner.entry
                && !(haveCredentialsChanged && runner.entry.remote.needsCredentials)
            if isSame {
                await runner.lookAgain()
            } else {
                runners[directory] = nil
                await runner.stop()
            }
        }
        // It could have begun to stop meanwhile.
        if isStopping { return }
        for (directory, entry) in wanted where runners[directory] == nil {
            let runner = EntryRunner(entry, context: context, keys: keys, log: log)
            runners[directory] = runner
            await runner.start(after: latest.updateValue(runner, forKey: directory))
        }
        if configuration.graphs.isEmpty {
            log("No graphs are configured in \(context.configuration.url.path)")
        }
    }

    func stop() async {
        isStopping = true
        runners = [:]
        for runner in latest.values { await runner.stop() }
        for runner in latest.values { await runner.waitForEnd() }
    }
}

/// Runs the engine of one entry. It waits for the lock of the graph, and tries again if the
/// graph can't be opened, such as on a volume that isn't there.
private actor EntryRunner {
    nonisolated let entry: GraphConfiguration
    private let context: ServiceContext
    private let keys: any GraphKeyStore
    private let log: @Sendable (String) -> Void
    private var task: Task<Void, Never>?
    private var engine: SyncEngine?
    /// Between two tries.
    private var pause: Task<Void, any Error>?
    private var isStopping = false

    init(
        _ entry: GraphConfiguration, context: ServiceContext, keys: any GraphKeyStore,
        log: @escaping @Sendable (String) -> Void
    ) {
        self.entry = entry
        self.context = context
        self.keys = keys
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

    /// Something of the configuration has changed. An engine that found itself out of date
    /// looks at it again, and what failed can work now.
    func lookAgain() async {
        pause?.cancel()
        await engine?.wake(.now)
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

    private func run() async {
        var (failures, last) = (0, "")
        while !isStopping {
            do {
                return try await sync()
            } catch {
                if isStopping { return }
                let text = describe(error)
                if text != last { log("Can't sync \(entry.directory), and will try again: \(text)") }
                last = text
                failures += 1
                let time = Duration.seconds(min(30 << min(failures - 1, 4), 300))
                let pause = Task { try await Task.sleep(for: time) }
                self.pause = pause
                _ = await pause.result
            }
        }
    }

    private func sync() async throws {
        try checkGraph(at: entry.directory)
        let directory = URL(filePath: entry.directory, directoryHint: .isDirectory)
        let remote = entry.remote
        let bucket = try context.openBucket(remote)
        if try EngineLock.isHeld(graph: directory) {
            log("Waiting until another program stops syncing \(entry.directory)")
        }
        let lock = try await EngineLock.acquireCancellably(graph: directory)
        let store = try LogStore(at: directory)
        // Whoever merged the graph held the lock, so this is what it left.
        if try await store.pendingMerge() != nil { throw LogStoreError.mergePending(directory) }
        var options = EngineOptions(
            cache: try cache(), deviceName: Self.hostName, program: Self.program)
        options.configuredRemote = { [configuration = context.configuration, entry] in
            try? configuration.load().graph(directory: entry.directory)?.remote.remote
        }
        let engine = SyncEngine(
            store: store, lock: lock, bucket: bucket, remote: remote.remote, keys: keys,
            options: options)
        if isStopping { return }
        self.engine = engine
        defer { self.engine = nil }
        log("Syncing \(entry.directory)")
        await engine.run()
        log("Stopped syncing \(entry.directory)")
    }

    /// A directory of this graph's own. The engine puts parts of the graph there that aren't
    /// encrypted, and deletes them.
    private func cache() throws -> URL {
        let name = SHA256.hash(data: Data(entry.directory.utf8)).prefix(16)
            .map { String(format: "%02x", $0) }.joined()
        let url = context.configuration.url.deletingLastPathComponent()
            .appending(path: "cache/\(name)", directoryHint: .isDirectory)
        try FileManager.default.createDirectory(
            at: url, withIntermediateDirectories: true,
            attributes: [.posixPermissions: 0o700])
        return url
    }

    @Sendable private static func hostName() -> String {
        var buffer = [CChar](repeating: 0, count: 256)
        guard gethostname(&buffer, buffer.count - 1) == 0 else { return "" }
        return String(decoding: buffer.prefix { $0 != 0 }.map(UInt8.init(bitPattern:)), as: UTF8.self)
    }

    private static let program: String = {
        let version = Bundle.main.infoDictionary?["CFBundleShortVersionString"] as? String
        let system = ProcessInfo.processInfo.operatingSystemVersion
        return "graph-syncd\(version.map { " \($0)" } ?? ""), macOS \(system.majorVersion)."
            + "\(system.minorVersion)"
    }()
}

/// Handles these signals, instead of what they do otherwise, while this exists.
final class SignalHandlers: Sendable {
    private let sources: [any DispatchSourceSignal]
    private let signals: [Int32]

    init(_ signals: [Int32], handler: @escaping @Sendable (Int32) -> Void) {
        self.signals = signals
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
        for number in signals { signal(number, SIG_DFL) }
    }
}
