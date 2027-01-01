import CryptoKit
import Darwin
import Foundation
import GraphLogStore
import GraphStore
import GraphSync
import Synchronization

/// What a user answers who can type a name to agree to a loss.
public enum NameAnswer: Sendable, Equatable {
    case name
    /// One of the other choices, by its index.
    case other(Int)
}

/// What a command touches outside its arguments, so that tests can redirect it.
public struct ServiceContext: Sendable {
    /// `ge sync` or `graph-syncd`, for usage and errors.
    public var programName = Invocation.defaultName
    public var configuration: ConfigurationFile
    /// The arguments before `run` that give the service this context.
    public var agentArguments: [String] = []
    public var credentials: any CredentialStore
    /// What messages call that place.
    public var credentialsPlace = "the Keychain"
    public var keys: any GraphKeyStore
    /// nil: don't ask launchctl whether the service is loaded.
    public var launchctl: (any Launchctl)?
    /// Relative graph directories are resolved against this.
    public var workingDirectory: URL
    /// Which places aren't for graphs.
    public var places = GraphPlaces()
    public var output: @Sendable (String) -> Void = { _ in }
    public var errorOutput: @Sendable (String) -> Void = { _ in }
    /// Whether standard input is a terminal, where commands may ask.
    public var isInteractive = false
    /// Asks for a line, showing the prompt.
    public var readLine: @Sendable (_ prompt: String) -> String = { _ in "" }
    /// Asks for a secret, without echo on a terminal; all of standard input
    /// otherwise.
    public var readSecret: @Sendable (_ prompt: String) -> String = { _ in "" }
    /// For whom the actions say what else to do.
    public var advice = SyncAdvice.ge
    /// Asks a question before something is done, and returns the index of the choice that the user
    /// made, or nil for none of them. nil: `readLine` asks for a yes, which is the first.
    public var confirm: (@Sendable (_ text: String, _ choices: [String]) async -> Int?)?
    /// Asks before something is lost for good. The user agrees by typing the name, makes one of the
    /// other choices, which lose nothing, or answers nothing. nil: nobody can agree.
    public var confirmByName: (@Sendable (_ text: String, _ name: String, _ others: [String]) async -> NameAnswer?)?
    /// Gets how far an action is, in place of what it got before. nil: it goes to the output.
    public var showProgress: (@Sendable (String) -> Void)?
    /// Where a graph's folder goes that is removed from this device. Nil if it is deleted, as on iOS,
    /// where the user has no Trash.
    public var trash: Trash?
    /// Whether SIGINT and the like cut short what an action waits for. Otherwise only a
    /// cancellation of its task does.
    public var handlesSignals = true
    /// The bucket that a remote names.
    public var bucket: @Sendable (RemoteOptions, () throws -> S3Credentials) throws
        -> any ObjectStore = { remote, credentials in
            try remote.objectStore(credentials: credentials)
        }
    /// The postings that the configuration or the credentials have changed. The stream ends
    /// only if there can be none.
    var notifications: @Sendable () -> AsyncStream<Void> = {
        DarwinNotification.observe(ConfigurationFile.changedNotification)
    }
    /// Posts that the credentials or a key have changed. `ConfigurationFile` posts its own changes.
    var tellService: @Sendable () -> Void = {
        DarwinNotification.post(ConfigurationFile.changedNotification)
    }
    /// The changes of the configuration file, whoever makes them.
    var fileChanges: @Sendable (URL) throws -> AsyncStream<Void> = { try FileWatch.changes(of: $0) }
    /// What the service calls this device in the bucket, and itself.
    var deviceName: @Sendable () -> String = hostName
    var program = ServiceContext.serviceProgram
    /// See `EngineOptions`. Nil for tests, which must not depend on the machine.
    public var conditions: (@Sendable () -> AsyncStream<DeviceConditions>)?
    /// How the service and the commands open graphs.
    var storeOptions = LogStore.Options.service
    /// See `EngineOptions`.
    var leavesOutGaps = true
    /// Of all engines that run with this context or a copy of it.
    let pinnedFiles = PinnedFilesMemory()
    /// Changes the options of the service's engines.
    var adjustEngine: @Sendable (inout EngineOptions) -> Void = { _ in }
    /// The service's pause before it tries again what failed.
    var sleep: @Sendable (Duration) async throws -> Void = { try await Task.sleep(for: $0) }
    /// How long the service, or another recovery, has to let go of a graph.
    public var lockPatience = Duration.seconds(60)
    /// How long a command waits while there is a problem and nothing gets on. An engine
    /// tries again 30 seconds after a failure, and then after a minute.
    public var patience = Duration.seconds(100)

    public init(
        configuration: ConfigurationFile, workingDirectory: URL, keys: any GraphKeyStore,
        credentials: any CredentialStore
    ) {
        self.configuration = configuration
        self.workingDirectory = workingDirectory
        self.keys = keys
        self.credentials = credentials
    }

    /// The real one, with what the command line redirects.
    public init(for invocation: Invocation) {
        let current = URL(
            filePath: FileManager.default.currentDirectoryPath, directoryHint: .isDirectory)
        var arguments: [String] = []
        func file(_ option: String, _ path: String?) -> URL? {
            guard let path else { return nil }
            let absolute = absolutePath(path, relativeTo: current)
            arguments += [option, absolute]
            return URL(filePath: absolute, directoryHint: .notDirectory)
        }
        self.init(
            configuration: ConfigurationFile(
                url: file("--config", invocation.configPath) ?? ConfigurationFile.defaultURL),
            workingDirectory: current,
            keys: file("--keys-file", invocation.keysPath).map(FileGraphKeyStore.init)
                ?? KeychainGraphKeyStore(),
            credentials: KeychainCredentialStore())
        if let url = file("--credentials-file", invocation.credentialsPath) {
            credentials = FileCredentialStore(url: url)
            credentialsPlace = url.path
        }
        if invocation.skipLaunchctl { arguments.append("--no-launchctl") }
        agentArguments = arguments
        programName = invocation.programName
        #if os(macOS)
        launchctl = invocation.skipLaunchctl ? nil : SystemLaunchctl()
        #endif
        output = { line in
            print(line)
            fflush(stdout)
        }
        // Whoever reads it can be gone.
        errorOutput = { try? FileHandle.standardError.write(contentsOf: Data(($0 + "\n").utf8)) }
        isInteractive = isatty(STDIN_FILENO) != 0
        readLine = { prompt in
            try? FileHandle.standardOutput.write(contentsOf: Data(prompt.utf8))
            return Swift.readLine(strippingNewline: true) ?? ""
        }
        readSecret = readSecretFromStandardInput
    }

    /// The bucket, with the credentials that are stored now.
    func openBucket(_ remote: RemoteOptions) throws -> any ObjectStore {
        try bucket(remote) { try storedCredentials(remote) }
    }

    /// The same for an engine, which outlasts credentials.
    func openEngineBucket(_ remote: RemoteOptions) throws -> any ObjectStore {
        var first: S3Credentials?
        let opened = try bucket(remote) {
            let stored = try storedCredentials(remote)
            first = stored
            return stored
        }
        // One that is a local directory asks for none.
        guard let first else { return opened }
        return EngineBucket(
            opened, first, stored: { [credentials] in try credentials.load(for: remote.bucketID) },
            open: { [bucket] credentials in try bucket(remote) { credentials } })
    }

    /// See `EngineOptions`. A bucket in a directory needs no connection, and little power.
    func conditions(for remote: RemoteOptions) -> (@Sendable () -> AsyncStream<DeviceConditions>)? {
        remote.localBucket == nil ? conditions : nil
    }

    /// Where the engine of a graph puts what it doesn't keep.
    func cache(of entry: GraphConfiguration) -> URL {
        let name = SHA256.hash(data: Data(configuration.stored(entry.directory).utf8)).prefix(16)
            .map { String(format: "%02x", $0) }.joined()
        return configuration.url.deletingLastPathComponent()
            .appending(path: "cache/\(name)", directoryHint: .isDirectory)
    }

    /// Why the service can't start an engine for a graph that can be opened, found without the
    /// secret and without writing. Otherwise only the service's log would say it.
    func obstacle(to entry: GraphConfiguration) -> String? {
        do {
            try entry.remote.checkEndpoint()
            if entry.remote.needsCredentials, try accessKeyID(for: entry.remote) == nil {
                throw ServiceError.noCredentials(entry.remote.bucketID)
            }
            let cache = cache(of: entry), all = cache.deletingLastPathComponent()
            for path in [cache, all, all.deletingLastPathComponent()].map(\.path)
            where access(path, F_OK) == 0 {
                if access(path, W_OK) == 0 { break }
                throw GraphStoreError.fileSystem(path: path, errno: errno)
            }
            return nil
        } catch {
            return describe(error)
        }
    }

    private func storedCredentials(_ remote: RemoteOptions) throws -> S3Credentials {
        guard let stored = try credentials.load(for: remote.bucketID) else {
            throw ServiceError.noCredentials(remote.bucketID)
        }
        return stored
    }
}

/// Reads a secret: without echo from a terminal, or all of standard input
/// otherwise.
@Sendable private func readSecretFromStandardInput(_ prompt: String) -> String {
    if isatty(STDIN_FILENO) != 0 {
        var buffer = [CChar](repeating: 0, count: 1024)
        guard readpassphrase(prompt, &buffer, buffer.count, 0) != nil else { return "" }
        return String(decoding: buffer.prefix { $0 != 0 }.map(UInt8.init(bitPattern:)), as: UTF8.self)
    }
    return String(decoding: FileHandle.standardInput.readDataToEndOfFile(), as: UTF8.self)
}

extension ServiceContext {
    fileprivate static let serviceProgram: String = {
        let version = Bundle.main.infoDictionary?["CFBundleShortVersionString"] as? String
        let system = ProcessInfo.processInfo.operatingSystemVersion
        return "graph-syncd\(version.map { " \($0)" } ?? ""), macOS \(system.majorVersion)."
            + "\(system.minorVersion)"
    }()
}

@Sendable private func hostName() -> String {
    var buffer = [CChar](repeating: 0, count: 256)
    guard gethostname(&buffer, buffer.count - 1) == 0 else { return "" }
    return String(decoding: buffer.prefix { $0 != 0 }.map(UInt8.init(bitPattern:)), as: UTF8.self)
}

extension ServiceContext {
    /// Asks a question that takes a yes to go on.
    func requireYes(_ text: String, _ prompt: String, isAgreed: Bool) async throws {
        if !isAgreed, let confirm {
            guard await confirm(text, ["Go on"]) != nil else { throw ServiceError.declined }
            return
        }
        guard isAgreed || isInteractive else {
            errorOutput(text)
            throw ServiceError.needsConfirmation
        }
        output(text)
        if isAgreed { return }
        let answer = readLine(prompt).trimmingCharacters(in: .whitespaces).lowercased()
        guard ["y", "yes"].contains(answer) else { throw ServiceError.declined }
    }

    /// Runs what an interruption by the user only cuts short.
    /// - Parameter rest: a sentence about what goes on then.
    func interruptible<T: Sendable>(
        _ rest: @autoclosure () -> String, _ body: @escaping @Sendable () async throws -> T
    ) async throws -> T {
        let task = Task { try await body() }
        // The system lets go of a handler later, and the result can be a lock.
        let current = Mutex(Optional(task))
        // SIGHUP: its terminal was closed. SIGPIPE: nobody reads its output any more.
        // An app cancels the task of the action instead.
        let signals = !handlesSignals ? nil
            : SignalHandlers([SIGINT, SIGTERM, SIGHUP, SIGPIPE]) { _ in
                current.withLock { $0?.cancel() }
            }
        defer {
            withExtendedLifetime(signals) {}
            current.withLock { $0 = nil }
        }
        do {
            return try await withTaskCancellationHandler {
                try await task.value
            } onCancel: {
                task.cancel()
            }
        } catch where task.isCancelled {
            // The user has to know this all the same.
            if let error = error as? RecoveryError, case .stillPaused = error { throw error }
            throw ServiceError.interrupted(rest())
        }
    }
}
