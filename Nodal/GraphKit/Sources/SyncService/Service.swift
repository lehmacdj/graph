import Darwin
import Foundation
import GraphStore
import GraphSync

/// Everything a command touches outside its arguments, so that tests can
/// redirect it: the configuration file, the credential store, launchctl,
/// the terminal and the output streams.
public struct ServiceContext: Sendable {
    /// `ge sync` or `graph-syncd`, for usage and errors.
    public var programName: String
    public var configURL: URL
    /// The link to the service's executable that the app maintains.
    public var programLinkURL: URL
    /// Arguments the launch agent passes before `run` (`--config <file>`
    /// when the configuration is not at the default location).
    public var agentArguments: [String]
    public var credentials: any CredentialStore
    /// nil: don't ask launchctl whether the service is loaded.
    public var launchctl: (any Launchctl)?
    public var userID: uid_t
    /// Relative graph directories are resolved against this.
    public var workingDirectory: URL
    public var policy: SyncPolicy
    public var output: @Sendable (String) -> Void
    public var errorOutput: @Sendable (String) -> Void
    /// Whether standard input is a terminal, where commands may ask.
    public var interactive: Bool
    /// Asks for a line, showing the prompt.
    public var readLine: @Sendable (_ prompt: String) throws -> String
    /// Asks for a secret, without echo on a terminal; all of standard input
    /// otherwise.
    public var readSecret: @Sendable (_ prompt: String) throws -> String
    /// Posted after the configuration or the credentials change.
    public var configurationChangedNotification: String
    /// The object store of a remote; `credentials` is called only for
    /// endpoints that need them.
    public var makeRemote:
        @Sendable (GraphConfiguration, _ credentials: () throws -> S3Credentials) throws
            -> any ObjectStore
    /// How long a recovery waits for the service to let go of a graph.
    public var lockTimeout: Duration
    /// How long another engine may take to take a graph's lock over.
    public var handOverTime: Duration

    public init(
        programName: String = Invocation.defaultName, configURL: URL,
        programLinkURL: URL? = nil, agentArguments: [String] = [],
        credentials: any CredentialStore, launchctl: (any Launchctl)? = nil,
        userID: uid_t = getuid(), workingDirectory: URL, policy: SyncPolicy = SyncPolicy(),
        output: @escaping @Sendable (String) -> Void,
        errorOutput: @escaping @Sendable (String) -> Void,
        interactive: Bool = false,
        readLine: @escaping @Sendable (String) throws -> String = { _ in "" },
        readSecret: @escaping @Sendable (String) throws -> String = { _ in "" },
        configurationChangedNotification: String = ServiceConfiguration.changedNotification,
        makeRemote: @escaping @Sendable (GraphConfiguration, () throws -> S3Credentials) throws
            -> any ObjectStore = { graph, credentials in
                try graph.objectStore(credentials: credentials)
            },
        lockTimeout: Duration = .seconds(60), handOverTime: Duration = .seconds(1)
    ) {
        self.programName = programName
        self.configURL = configURL
        self.programLinkURL = programLinkURL ?? ProgramLink.url(besideConfiguration: configURL)
        self.agentArguments = agentArguments
        self.credentials = credentials
        self.launchctl = launchctl
        self.userID = userID
        self.workingDirectory = workingDirectory
        self.policy = policy
        self.output = output
        self.errorOutput = errorOutput
        self.interactive = interactive
        self.readLine = readLine
        self.readSecret = readSecret
        self.configurationChangedNotification = configurationChangedNotification
        self.makeRemote = makeRemote
        self.lockTimeout = lockTimeout
        self.handOverTime = handOverTime
    }

    /// The real environment. `GRAPH_SYNCD_CONFIG` names the configuration
    /// file when `--config` does not; `GRAPH_SYNCD_DISCOVERY_SECONDS` sets
    /// the discovery interval (for tests: there is no push channel, so
    /// another device's changes otherwise take up to 30 seconds to appear).
    public static func system(
        configPath: String? = nil, programName: String = Invocation.defaultName,
        skipLaunchctl: Bool = false, credentialsPath: String? = nil,
        environment: [String: String] = ProcessInfo.processInfo.environment
    ) -> ServiceContext {
        let cwd = URL(filePath: FileManager.default.currentDirectoryPath, directoryHint: .isDirectory)
        var agentArguments: [String] = []
        var credentials: any CredentialStore = KeychainCredentialStore.shared
        if let credentialsPath {
            let absolute = absolutePath(credentialsPath, relativeTo: cwd)
            credentials = FileCredentialStore(url: URL(filePath: absolute))
            agentArguments += ["--credentials-file", absolute]
        }
        let configURL: URL
        if let path = configPath ?? environment["GRAPH_SYNCD_CONFIG"] {
            let absolute = absolutePath(path, relativeTo: cwd)
            configURL = URL(filePath: absolute)
            agentArguments += ["--config", absolute]
        } else {
            configURL = ServiceConfiguration.defaultURL
        }
        #if os(macOS)
        let launchctl: (any Launchctl)? = skipLaunchctl ? nil : SystemLaunchctl()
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
            programName: programName, configURL: configURL, agentArguments: agentArguments,
            credentials: credentials, launchctl: launchctl,
            workingDirectory: cwd, policy: policy,
            output: { line in
                print(line)
                fflush(stdout)
            },
            errorOutput: { FileHandle.standardError.write(Data(($0 + "\n").utf8)) },
            interactive: isatty(STDIN_FILENO) != 0,
            readLine: readLineFromStandardInput, readSecret: readSecretFromStandardInput)
    }

    public static func system(for invocation: Invocation) -> ServiceContext {
        system(
            configPath: invocation.configPath, programName: invocation.programName,
            skipLaunchctl: invocation.skipLaunchctl, credentialsPath: invocation.credentialsPath)
    }

    /// Tells the service to read its configuration and credentials again.
    public func postConfigurationChanged() {
        DarwinNotification.post(configurationChangedNotification)
    }
}

@Sendable func readLineFromStandardInput(_ prompt: String) throws -> String {
    FileHandle.standardOutput.write(Data(prompt.utf8))
    return Swift.readLine(strippingNewline: true) ?? ""
}

/// Reads a secret: without echo from a terminal, or all of standard input
/// otherwise.
@Sendable func readSecretFromStandardInput(_ prompt: String) throws -> String {
    if isatty(STDIN_FILENO) != 0 {
        var buffer = [CChar](repeating: 0, count: 1024)
        guard readpassphrase(prompt, &buffer, buffer.count, 0) != nil else {
            throw ServiceError.emptySecret
        }
        let bytes = buffer.prefix { $0 != 0 }.map { UInt8(bitPattern: $0) }
        return String(decoding: bytes, as: UTF8.self)
    }
    let data = FileHandle.standardInput.readDataToEndOfFile()
    return String(decoding: data, as: UTF8.self)
}

/// The `graph-syncd` program, which `ge sync` runs.
public enum GraphSyncd {
    /// Runs a command line (`argv`, the program name first) and returns the
    /// exit status. The program calls itself after `argv[0]`: `ge sync` when
    /// `ge` runs it.
    public static func main(_ argv: [String]) async -> Int32 {
        let name = Invocation.programName(argv0: argv.first)
        let invocation: Invocation
        do {
            invocation = try Invocation.parse(Array(argv.dropFirst()), programName: name)
        } catch {
            FileHandle.standardError.write(Data(("\(name): \(error.description)\n").utf8))
            return EX_USAGE
        }
        return await execute(invocation, context: .system(for: invocation))
    }

    /// Runs a parsed command in `context`, reporting errors on its error
    /// output.
    public static func execute(_ invocation: Invocation, context: ServiceContext) async -> Int32 {
        do {
            return try await SyncSetup(context: context).execute(invocation.command)
        } catch {
            context.errorOutput("\(context.programName): \(describe(error))")
            if case ServiceError.usage = error { return EX_USAGE }
            return 1
        }
    }
}

/// The setup commands (docs/storage-sync.md, Sync configuration), for
/// `graph-syncd` and the app. Each writes what it did to the context's
/// output.
public struct SyncSetup: Sendable {
    public let context: ServiceContext

    public init(context: ServiceContext) {
        self.context = context
    }

    func execute(_ command: Invocation.Command) async throws -> Int32 {
        switch command {
        case .help:
            context.output(Invocation.usage(context.programName))
        case .run:
            return try await ServiceRunner(context: context).run()
        case .setCredentials(let accessKeyID):
            try setCredentials(accessKeyID: accessKeyID)
        case .add(let directory, let remote):
            try await add(directory, remote: remote)
        case .remove(let directory):
            try remove(directory)
        case .join(let directory, let graph, let remote, let merge):
            return try await join(directory, graph: graph, remote: remote, merge: merge)
        case .status(let directory):
            return try await status(directory)
        case .dismiss(let directory):
            let url = directoryURL(directory)
            try await GraphStore.open(at: url).dismissNotices()
            context.output("Dismissed the notices of \(url.path)")
        case .rebuild(let directory):
            return try await rebuild(directory)
        case .reseed(let directory, let remote):
            return try await reseed(directory, remote: remote)
        case .printPlist(let bundleProgram):
            let data = try LaunchAgent.plist(
                bundleProgram: bundleProgram ?? LaunchAgent.embeddedProgram,
                arguments: context.agentArguments)
            context.output(String(decoding: data, as: UTF8.self))
        }
        return 0
    }

    private func path(_ directory: String) -> String {
        absolutePath(directory, relativeTo: context.workingDirectory)
    }

    private func directoryURL(_ directory: String) -> URL {
        URL(filePath: path(directory), directoryHint: .isDirectory)
    }

    private func loadConfiguration() throws -> ServiceConfiguration {
        try ServiceConfiguration.load(from: context.configURL)
    }

    // MARK: Credentials

    /// `set-credentials`: asks for the access key id (unless given) and the
    /// secret on a terminal; otherwise needs the id and reads the secret from
    /// standard input.
    public func setCredentials(accessKeyID given: String?) throws {
        let id: String
        if let given {
            id = given
        } else {
            guard context.interactive else { throw ServiceError.accessKeyIDNeeded }
            id = try context.readLine("Access key id: ")
        }
        let trimmedID = id.trimmingCharacters(in: .whitespacesAndNewlines)
        guard !trimmedID.isEmpty else { throw ServiceError.emptyAccessKeyID }
        let secret = try context.readSecret("Secret access key: ")
            .trimmingCharacters(in: .whitespacesAndNewlines)
        guard !secret.isEmpty else { throw ServiceError.emptySecret }
        try storeCredentials(S3Credentials(accessKeyID: trimmedID, secretAccessKey: secret))
    }

    /// Stores the credentials and tells the service.
    public func storeCredentials(_ credentials: S3Credentials) throws {
        try context.credentials.save(credentials)
        context.postConfigurationChanged()
        context.output("Stored the credentials for \(credentials.accessKeyID) in the Keychain")
    }

    // MARK: Adding and removing

    /// The graph in a directory that must hold a SQLite graph.
    private func requireGraph(_ path: String) throws -> URL {
        let url = URL(filePath: path, directoryHint: .isDirectory)
        guard GraphStore.isGraph(url) else {
            throw FileManager.default.fileExists(atPath: path)
                ? ServiceError.notASQLiteGraph(path) : ServiceError.noGraphDirectory(path)
        }
        return url
    }

    private func checkEndpoint(_ graph: GraphConfiguration) throws {
        guard let scheme = URL(string: graph.endpoint)?.scheme?.lowercased(),
            ["https", "http", "file"].contains(scheme)
        else { throw ServiceError.invalidEndpoint(graph.endpoint) }
    }

    /// `add`: syncs the graph in `directory`, switching a local graph to
    /// synced, and writes its configuration entry (unpaused). Without a
    /// remote, the configured one: how a paused graph is resumed.
    public func add(_ directory: String, remote: RemoteOptions?) async throws {
        let path = path(directory)
        let url = try requireGraph(path)
        let original = try loadConfiguration()
        guard let graph = remote?.configuration(directory: path)
            ?? original.graph(directory: path)?.with(paused: false)
        else { throw ServiceError.needsRemote(path) }
        try checkEndpoint(graph)
        // Saved before the graph becomes synced: a synced graph missing from
        // the configuration would never be uploaded. If switching fails, the
        // entry is taken out again.
        var configuration = original
        configuration.add(graph)
        try configuration.save(to: context.configURL)
        let store: GraphStore
        do {
            store = try await GraphStore.open(at: url)
            if try await store.mode() == .local {
                try await store.enableSync()
                context.output("Switched \(path) from local to synced")
            }
        } catch {
            try? original.save(to: context.configURL)
            throw error
        }
        if let warning = protectedLocationWarning(path) {
            context.errorOutput("warning: \(warning)")
        }
        try askForCredentialsIfNeeded(graph)
        context.postConfigurationChanged()
        context.output("Syncing \(path) (graph \(store.graphID.hex)) with "
            + graph.remoteDescription)
        context.output("On another device: ge sync join <dir> \(store.graphID.hex) "
            + remoteArguments(graph))
    }

    /// When the endpoint needs credentials and none are stored: asks for
    /// them on a terminal, and warns otherwise.
    private func askForCredentialsIfNeeded(_ graph: GraphConfiguration) throws {
        guard graph.needsCredentials, try context.credentials.accessKeyID() == nil else { return }
        if context.interactive {
            context.output("No object storage credentials are stored on this Mac yet.")
            try setCredentials(accessKeyID: nil)
        } else {
            context.errorOutput("warning: \(ServiceError.noCredentials.description)")
        }
    }

    private func remoteArguments(_ graph: GraphConfiguration) -> String {
        var words = [
            "--endpoint", graph.endpoint, "--bucket", graph.bucket, "--prefix", graph.prefix,
        ]
        if graph.region != "auto" { words += ["--region", graph.region] }
        return words.map(shellQuoted).joined(separator: " ")
    }

    /// `remove`: the service flushes and stops the graph's engine.
    public func remove(_ directory: String) throws {
        let path = path(directory)
        var configuration = try loadConfiguration()
        guard configuration.remove(directory: path) else {
            throw ServiceError.graphNotConfigured(path)
        }
        try configuration.save(to: context.configURL)
        context.postConfigurationChanged()
        context.output("No longer syncing \(path)")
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

    // MARK: Joining and recovering

    private var host: ServiceHost { ServiceHost(context: context) }

    private func recovery(_ url: URL) -> Recovery {
        Recovery(
            directory: url, host: host, lockTimeout: context.lockTimeout,
            handOverTime: context.handOverTime, progress: context.output)
    }

    /// `join`: a missing or empty directory becomes a new device of the
    /// graph; a graph already there (synced or local) is merged into it with
    /// `merge`, through the recovery procedure.
    public func join(
        _ directory: String, graph: GraphID, remote given: RemoteOptions?, merge: Bool
    ) async throws -> Int32 {
        let path = path(directory)
        let url = URL(filePath: path, directoryHint: .isDirectory)
        let configured = try loadConfiguration().graph(directory: path)
        let remote = given?.configuration(directory: path) ?? configured
        if let remote { try checkEndpoint(remote) }
        guard GraphStore.isGraph(url) else {
            let contents = try? FileManager.default.contentsOfDirectory(atPath: path)
            if let contents, !contents.filter({ $0 != ".DS_Store" }).isEmpty {
                throw ServiceError.notASQLiteGraph(path)
            }
            guard let remote else { throw ServiceError.needsRemote(path) }
            try await Recovery.checkHasSegments(
                graph, remote: remote, store: try host.objectStore(remote))
            return try await joinNew(url, graph: graph, remote: remote)
        }
        guard merge else { throw ServiceError.mergeNeeded(directory: path, graphID: graph) }
        context.output("Merging \(path) into graph \(graph.hex)")
        let recovery = recovery(url)
        let outcome = try await recovery.run(.join(graph, given?.configuration(directory: path)))
        guard try await recovery.waitForOutcome(outcome) else {
            notRunning("the join finishes")
            return 0
        }
        context.output("Joined \(path) to graph \(graph.hex)")
        try await printNotices(url)
        return 0
    }

    /// A new, empty synced store with that graph id, which the service
    /// fills by downloading everything.
    private func joinNew(_ url: URL, graph: GraphID, remote: GraphConfiguration) async throws
        -> Int32
    {
        let path = absolutePath(url.path(percentEncoded: false), relativeTo: URL(filePath: "/"))
        let original = try loadConfiguration()
        var configuration = original
        configuration.add(remote.with(paused: false))
        try configuration.save(to: context.configURL)
        do {
            _ = try await GraphStore.create(at: url, mode: .synced, graphID: graph)
        } catch {
            try? original.save(to: context.configURL)
            throw error
        }
        try askForCredentialsIfNeeded(remote)
        context.postConfigurationChanged()
        context.output("Created \(path) as a new device of graph \(graph.hex); the sync "
            + "service downloads it from \(remote.remoteDescription)")
        return 0
    }

    private func printNotices(_ url: URL) async throws {
        let notices = try await GraphStore.open(at: url, readOnly: true).notices()
        for notice in notices { context.output("notice: \(notice)") }
        if !notices.isEmpty {
            context.output("(ge sync dismiss <dir> dismisses the notices)")
        }
    }

    private func notRunning(_ what: String) {
        context.output("The sync service isn't running, so \(what) when it runs "
            + "(sync-service-not-running); ge sync status says why")
    }

    /// `rebuild`: the service downloads everything again, keeping the
    /// device's own operations that aren't uploaded.
    public func rebuild(_ directory: String) async throws -> Int32 {
        let path = path(directory)
        let url = try requireGraph(path)
        context.output("Rebuilding \(path) from its remote; its changes that aren't uploaded "
            + "are kept")
        let recovery = recovery(url)
        let outcome = try await recovery.run(.rebuild)
        guard try await recovery.waitForOutcome(outcome) else {
            notRunning("the rebuild finishes")
            return 0
        }
        context.output("Rebuilt \(path)")
        try await printNotices(url)
        return 0
    }

    /// `reseed`: a new graph id and device id; the id is shown only once
    /// every seed operation is uploaded.
    public func reseed(_ directory: String, remote: RemoteOptions?) async throws -> Int32 {
        let path = path(directory)
        let url = try requireGraph(path)
        let target = remote?.configuration(directory: path)
        if let target { try checkEndpoint(target) }
        context.output("Re-seeding \(path) under a new graph id; history before now is not "
            + "kept")
        let recovery = recovery(url)
        let outcome = try await recovery.run(.reseed(target))
        guard try await recovery.waitForOutcome(outcome) else {
            notRunning("the upload finishes; ge sync status shows the new graph id once "
                + "nothing is pending, and only then may other devices join it")
            return 0
        }
        context.output("Re-seeded \(path) as graph \(outcome.graphID.hex)")
        context.output("On each other device: ge sync join --merge <dir> \(outcome.graphID.hex)"
            + (remote == nil ? "" : " " + remoteArguments(outcome.remote)))
        return 0
    }

    // MARK: Status

    func status(_ directory: String?) async throws -> Int32 {
        var service = "Sync service: " + ProgramLink.installation(link: context.programLinkURL)
        if let launchctl = context.launchctl {
            switch Result(catching: {
                try LaunchAgent.isLoaded(launchctl: launchctl, userID: context.userID)
            }) {
            case .success(let loaded): service += loaded ? "; loaded" : "; not loaded"
            case .failure(let error): service += "; can't tell whether it is loaded: \(describe(error))"
            }
        }
        context.output(service)
        do {
            if let id = try context.credentials.accessKeyID() {
                context.output("Credentials: stored for \(id)")
            } else {
                context.output("Credentials: none (ge sync set-credentials stores them)")
            }
        } catch {
            context.output("Credentials: can't be read: \(describe(error))")
        }
        context.output("Configuration: \(context.configURL.path)")
        let configuration = try loadConfiguration()
        var graphs = configuration.graphs.map { (path: $0.directory, entry: Optional($0)) }
        if let directory {
            let path = path(directory)
            graphs = [(path, configuration.graph(directory: path))]
        } else if graphs.isEmpty {
            context.output("No graphs are configured; ge sync add <dir> syncs one")
            return 0
        }
        var failed = false
        for (path, entry) in graphs {
            context.output("")
            context.output(path)
            if let entry {
                context.output("  remote: \(entry.remoteDescription)")
                if entry.paused {
                    context.output("  paused by a recovery that didn't finish; ge sync add "
                        + "\(shellQuoted(path)) resumes it")
                }
            } else {
                context.output("  not synced by the sync service (ge sync add <dir> syncs it)")
            }
            do {
                for line in try await GraphStatus.read(
                    URL(filePath: path, directoryHint: .isDirectory)
                ).lines {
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

/// A word for a shell command line, quoted when it needs to be.
func shellQuoted(_ word: String) -> String {
    let safe = CharacterSet(
        charactersIn: "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-_./:=@%+,")
    if !word.isEmpty, word.unicodeScalars.allSatisfy(safe.contains) { return word }
    return "'" + word.replacingOccurrences(of: "'", with: "'\\''") + "'"
}
