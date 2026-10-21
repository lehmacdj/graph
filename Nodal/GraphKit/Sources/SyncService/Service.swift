import Darwin
import Foundation
import GraphStore
import GraphSync

/// Everything a command touches outside its arguments, so that tests can
/// redirect it: the configuration file, the credential store, the launch
/// agent's location and launchctl, and the output streams.
public struct ServiceContext: Sendable {
    public var configURL: URL
    /// Arguments the launch agent passes before `run` (`--config <file>`
    /// when the configuration is not at the default location).
    public var agentArguments: [String]
    public var credentials: any CredentialStore
    public var installer: LaunchAgentInstaller
    /// This executable, for the launch agent; nil if unknown.
    public var executable: URL?
    /// Relative graph directories are resolved against this.
    public var workingDirectory: URL
    public var policy: SyncPolicy
    public var output: @Sendable (String) -> Void
    public var errorOutput: @Sendable (String) -> Void
    public var readSecret: @Sendable () throws -> String

    public init(
        configURL: URL, agentArguments: [String] = [], credentials: any CredentialStore,
        installer: LaunchAgentInstaller, executable: URL?, workingDirectory: URL,
        policy: SyncPolicy = SyncPolicy(),
        output: @escaping @Sendable (String) -> Void,
        errorOutput: @escaping @Sendable (String) -> Void,
        readSecret: @escaping @Sendable () throws -> String
    ) {
        self.configURL = configURL
        self.agentArguments = agentArguments
        self.credentials = credentials
        self.installer = installer
        self.executable = executable
        self.workingDirectory = workingDirectory
        self.policy = policy
        self.output = output
        self.errorOutput = errorOutput
        self.readSecret = readSecret
    }

    /// The real environment. `GRAPH_SYNCD_CONFIG` names the configuration
    /// file when `--config` does not; `GRAPH_SYNCD_DISCOVERY_SECONDS` sets
    /// the discovery interval (for tests: there is no push channel, so
    /// another device's changes otherwise take up to 30 seconds to appear).
    public static func system(
        for invocation: Invocation,
        environment: [String: String] = ProcessInfo.processInfo.environment
    ) -> ServiceContext {
        let cwd = URL(filePath: FileManager.default.currentDirectoryPath, directoryHint: .isDirectory)
        var agentArguments: [String] = []
        let configURL: URL
        if let path = invocation.configPath ?? environment["GRAPH_SYNCD_CONFIG"] {
            let absolute = absolutePath(path, relativeTo: cwd)
            configURL = URL(filePath: absolute)
            agentArguments = ["--config", absolute]
        } else {
            configURL = ServiceConfiguration.defaultURL
        }
        let agentsDirectory = invocation.launchAgentsDirectory.map {
            URL(filePath: absolutePath($0, relativeTo: cwd), directoryHint: .isDirectory)
        } ?? LaunchAgent.userAgentsDirectory
        #if os(macOS)
        let launchctl: (any Launchctl)? = invocation.skipLaunchctl ? nil : SystemLaunchctl()
        #else
        let launchctl: (any Launchctl)? = nil
        #endif
        var policy = SyncPolicy()
        if let seconds = environment["GRAPH_SYNCD_DISCOVERY_SECONDS"].flatMap(Double.init),
            seconds > 0
        {
            policy.activeDiscoveryInterval = .milliseconds(Int64(seconds * 1000))
            policy.idleDiscoveryInterval = policy.activeDiscoveryInterval
        }
        return ServiceContext(
            configURL: configURL, agentArguments: agentArguments,
            credentials: KeychainCredentialStore(),
            installer: LaunchAgentInstaller(agentsDirectory: agentsDirectory, launchctl: launchctl),
            executable: Bundle.main.executableURL?.resolvingSymlinksInPath(),
            workingDirectory: cwd, policy: policy,
            output: { print($0) },
            errorOutput: { FileHandle.standardError.write(Data(($0 + "\n").utf8)) },
            readSecret: readSecretFromStandardInput)
    }
}

/// Reads the secret access key: without echo from a terminal, or all of
/// standard input otherwise.
@Sendable func readSecretFromStandardInput() throws -> String {
    if isatty(STDIN_FILENO) != 0 {
        var buffer = [CChar](repeating: 0, count: 1024)
        guard readpassphrase("Secret access key: ", &buffer, buffer.count, 0) != nil else {
            throw ServiceError.emptySecret
        }
        let bytes = buffer.prefix { $0 != 0 }.map { UInt8(bitPattern: $0) }
        return String(decoding: bytes, as: UTF8.self)
    }
    let data = FileHandle.standardInput.readDataToEndOfFile()
    return String(decoding: data, as: UTF8.self)
}

/// The `graph-syncd` program.
public enum GraphSyncd {
    /// Runs a command line (without the program name) and returns the exit
    /// status.
    public static func main(_ arguments: [String]) async -> Int32 {
        let invocation: Invocation
        do {
            invocation = try Invocation.parse(arguments)
        } catch {
            FileHandle.standardError.write(Data((error.description + "\n").utf8))
            return EX_USAGE
        }
        return await execute(invocation, context: .system(for: invocation))
    }

    /// Runs a parsed command in `context`, reporting errors on its error
    /// output.
    public static func execute(_ invocation: Invocation, context: ServiceContext) async -> Int32 {
        do {
            return try await Commands(context: context).execute(invocation.command)
        } catch {
            context.errorOutput("graph-syncd: \(describe(error))")
            if case ServiceError.usage = error { return EX_USAGE }
            return 1
        }
    }
}

struct Commands {
    let context: ServiceContext

    func execute(_ command: Invocation.Command) async throws -> Int32 {
        switch command {
        case .help:
            context.output(Invocation.usage)
        case .run:
            return try await ServiceRunner(context: context).run()
        case .install:
            guard let executable = context.executable else { throw ServiceError.executableNotFound }
            try context.installer.install(executable: executable, arguments: context.agentArguments)
            context.output("Installed \(context.installer.plistURL.path)"
                + (context.installer.launchctl == nil ? " (not loaded: --no-launchctl)" : ""))
        case .uninstall:
            let removed = try context.installer.uninstall()
            context.output(removed
                ? "Uninstalled \(context.installer.plistURL.path)"
                : "The launch agent was not installed")
        case .addGraph(let directory, let endpoint, let bucket, let region, let prefix, let join):
            try await addGraph(
                GraphConfiguration(
                    directory: absolutePath(directory, relativeTo: context.workingDirectory),
                    endpoint: endpoint, bucket: bucket, region: region, prefix: prefix),
                join: join)
        case .removeGraph(let directory):
            let path = absolutePath(directory, relativeTo: context.workingDirectory)
            var configuration = try ServiceConfiguration.load(from: context.configURL)
            guard configuration.remove(directory: path) else {
                throw ServiceError.graphNotConfigured(path)
            }
            try configuration.save(to: context.configURL)
            context.output("No longer syncing \(path)")
            try restartService()
        case .setCredentials(let accessKeyID):
            let secret = try context.readSecret().trimmingCharacters(in: .whitespacesAndNewlines)
            guard !secret.isEmpty else { throw ServiceError.emptySecret }
            try context.credentials.save(
                S3Credentials(accessKeyID: accessKeyID, secretAccessKey: secret))
            context.output("Stored the credentials for \(accessKeyID) in the Keychain")
            try restartService()
        case .status:
            return try await status()
        case .dismiss(let directory):
            let url = URL(
                filePath: absolutePath(directory, relativeTo: context.workingDirectory),
                directoryHint: .isDirectory)
            try await GraphStore.open(at: url).dismissNotices()
            context.output("Dismissed the notices of \(url.path)")
        case .printPlist(let bundleProgram):
            let program: LaunchAgent.Program
            if let bundleProgram {
                program = .bundleProgram(bundleProgram)
            } else {
                guard let executable = context.executable else {
                    throw ServiceError.executableNotFound
                }
                program = .path(executable.path)
            }
            let data = try LaunchAgent.plist(program: program, arguments: context.agentArguments)
            context.output(String(decoding: data, as: UTF8.self))
        }
        return 0
    }

    /// The running service reads the configuration and credentials when it
    /// starts, so it is restarted after they change.
    private func restartService() throws {
        if try context.installer.restartIfLoaded() {
            context.output("Restarted the sync service")
        }
    }

    private func addGraph(_ graph: GraphConfiguration, join: GraphID?) async throws {
        guard let scheme = URL(string: graph.endpoint)?.scheme?.lowercased(),
            ["https", "http", "file"].contains(scheme)
        else { throw ServiceError.invalidEndpoint(graph.endpoint) }
        let url = graph.directoryURL
        if join != nil {
            guard !GraphStore.isGraph(url) else { throw GraphStoreError.alreadyExists(url) }
        } else {
            guard GraphStore.isGraph(url) else {
                throw ServiceError.usage(
                    "\(graph.directory) is not a SQLite graph (it has no graph.sqlite3); to "
                        + "sync a graph from another device, pass --join <graph id> (graph-syncd "
                        + "status on that device shows it)")
            }
        }
        // Saved before the graph becomes synced: a synced graph missing from
        // the configuration would never be uploaded. If switching fails, the
        // entry is taken out again.
        let original = try ServiceConfiguration.load(from: context.configURL)
        var configuration = original
        configuration.add(graph)
        try configuration.save(to: context.configURL)
        do {
            if let join {
                _ = try await GraphStore.create(at: url, mode: .synced, graphID: join)
                context.output("Created \(graph.directory) as a new device of graph \(join.hex)")
            } else {
                let store = try await GraphStore.open(at: url)
                if try await store.mode() == .local {
                    try await store.enableSync()
                    context.output("Switched \(graph.directory) from local to synced")
                }
            }
        } catch {
            try? original.save(to: context.configURL)
            throw error
        }
        if let warning = protectedLocationWarning(graph.directory) {
            context.errorOutput("warning: \(warning)")
        }
        context.output("Syncing \(graph.directory) with \(graph.endpoint) bucket \(graph.bucket) "
            + "prefix \(graph.prefix)")
        if graph.needsCredentials, try context.credentials.load() == nil {
            context.errorOutput("warning: \(ServiceError.noCredentials.description)")
        }
        try restartService()
    }

    /// macOS keeps programs the user has not approved out of these folders
    /// (docs/storage-sync.md, Processes on one device).
    private func protectedLocationWarning(_ path: String) -> String? {
        let home = URL.homeDirectory.path(percentEncoded: false)
        let protected = ["Documents", "Desktop", "Downloads", "Library/Mobile Documents"]
        guard protected.contains(where: { path == "\(home)/\($0)" || path.hasPrefix("\(home)/\($0)/") })
        else { return nil }
        return "\(path) is in a folder macOS protects from background programs; the sync "
            + "service may be refused access. Keep graphs elsewhere, for example ~/Graphs"
    }

    // MARK: Status

    private func status() async throws -> Int32 {
        let configuration = try ServiceConfiguration.load(from: context.configURL)
        let installer = context.installer
        let plistExists = FileManager.default.fileExists(atPath: installer.plistURL.path)
        var agent = plistExists ? "installed at \(installer.plistURL.path)" : "not installed"
        if installer.launchctl != nil {
            agent += (try? installer.isLoaded()) == true ? ", loaded" : ", not loaded"
        }
        context.output("Launch agent: \(agent)")
        context.output("Configuration: \(context.configURL.path)")
        guard !configuration.graphs.isEmpty else {
            context.output("No graphs are configured; add one with graph-syncd add-graph")
            return 0
        }
        var failed = false
        for graph in configuration.graphs {
            context.output("")
            context.output(graph.directory)
            context.output("  remote: \(graph.endpoint) bucket \(graph.bucket) prefix "
                + "\(graph.prefix) region \(graph.region)")
            do {
                for line in try await GraphStatus.read(graph.directoryURL).lines {
                    context.output("  " + line)
                }
            } catch {
                failed = true
                context.output("  error: \(describe(error))")
            }
        }
        return failed ? 1 : 0
    }
}

/// One graph's sync state as a client sees it.
struct GraphStatus: Equatable {
    var graphID: GraphID
    var deviceID: DeviceID
    var mode: GraphStore.Mode
    var engineRunning: Bool
    var pendingOperations: UInt64
    var deferred: DeferredSummary
    var invalidOperations: Int64
    /// The engine's clock minus object storage's (ms).
    var clockOffset: Int64?
    var maxDrift: UInt64
    /// The maintenance in progress, or why it can't be read.
    var maintenance: String?
    var lastError: String?
    var notices: [String] = []

    /// Reads the graph without writing to it (not even a new identity for a
    /// copy, which the next program that writes takes).
    static func read(_ directory: URL) async throws -> GraphStatus {
        guard GraphStore.isGraph(directory) else { throw GraphStoreError.notAGraph(directory) }
        let engineRunning = try EngineLock.isHeld(graph: directory)
        let store = try await GraphStore.open(at: directory, readOnly: true)
        let mode = try await store.mode()
        let maintenance: String?
        do {
            maintenance = try await store.maintenance()?.rawValue
        } catch {
            maintenance = describe(error)
        }
        var pending: UInt64 = 0
        if mode == .synced {
            let lastOwn = try await store.lastOwnSeq()
            pending = lastOwn - min(try await store.uploadedSeq(), lastOwn)
        }
        return GraphStatus(
            graphID: store.graphID, deviceID: store.deviceID, mode: mode,
            engineRunning: engineRunning, pendingOperations: pending,
            deferred: try await store.deferredSummary(),
            invalidOperations: try await store.syncInteger("invalid_ops") ?? 0,
            clockOffset: try await store.syncInteger("clock_offset_ms"),
            maxDrift: store.options.maxDrift, maintenance: maintenance,
            lastError: try await store.syncText("last_error"),
            notices: try await store.notices())
    }

    var lines: [String] {
        var lines = ["graph id: \(graphID.hex)", "device id: \(deviceID.hex)"]
        guard mode == .synced else {
            lines.append("mode: local (not synced; run graph-syncd add-graph to switch it)")
            return lines
        }
        lines.append("engine: " + (engineRunning ? "running" : "not running"))
        if let maintenance { lines.append("maintenance: \(maintenance)") }
        lines.append("pending own operations: \(pendingOperations)")
        var deferredLine = "deferred operations: \(deferred.count)"
        if !deferred.reasons.isEmpty {
            deferredLine += " (" + deferred.reasons.sorted { $0.key < $1.key }
                .map { "\($0.key): \($0.value)" }.joined(separator: ", ") + ")"
        }
        lines.append(deferredLine)
        if let skew = deferred.maxSkew {
            lines.append("warning: operations from a device whose clock is "
                + "\(Self.seconds(Int64(clamping: skew))) ahead of this one are waiting until "
                + "this clock catches up")
        }
        if invalidOperations > 0 {
            lines.append("invalid operations (applied as empty): \(invalidOperations)")
        }
        if let offset = clockOffset {
            var line = "clock offset from object storage: \(offset >= 0 ? "+" : "-")"
                + Self.seconds(offset.magnitude)
            if offset.magnitude > maxDrift / 2 {
                line += " (warning: more than half the allowed drift of "
                    + "\(Self.seconds(maxDrift)); check this Mac's date and time settings)"
            }
            lines.append(line)
        }
        if let lastError { lines.append("last error: \(lastError)") }
        lines += notices.map { "notice: \($0)" }
        if !notices.isEmpty {
            lines.append("(graph-syncd dismiss <dir> dismisses the notices)")
        }
        return lines
    }

    private static func seconds(_ millis: some BinaryInteger) -> String {
        let value = Double(millis) / 1000
        return value.formatted(.number.precision(.fractionLength(0...1))) + " s"
    }
}
