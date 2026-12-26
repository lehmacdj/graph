import Darwin
import Foundation
import GraphStore
import GraphSync

/// What a command touches outside its arguments, so that tests can redirect it.
public struct ServiceContext: Sendable {
    /// `ge sync` or `graph-syncd`, for usage and errors.
    public var programName = Invocation.defaultName
    public var configuration: ConfigurationFile
    /// The arguments before `run` that give the service this context.
    public var agentArguments: [String] = []
    /// Nil if there is no place for them.
    public var credentials: (any CredentialStore)?
    /// What messages call that place.
    public var credentialsPlace = "the Keychain"
    public var keys: (any GraphKeyStore)?
    /// nil: don't ask launchctl whether the service is loaded.
    public var launchctl: (any Launchctl)?
    /// Relative graph directories are resolved against this.
    public var workingDirectory: URL
    public var output: @Sendable (String) -> Void = { _ in }
    public var errorOutput: @Sendable (String) -> Void = { _ in }
    /// Whether standard input is a terminal, where commands may ask.
    public var isInteractive = false
    /// Asks for a line, showing the prompt.
    public var readLine: @Sendable (_ prompt: String) -> String = { _ in "" }
    /// Asks for a secret, without echo on a terminal; all of standard input
    /// otherwise.
    public var readSecret: @Sendable (_ prompt: String) -> String = { _ in "" }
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
    /// The changes of the configuration file, whoever makes them.
    var fileChanges: @Sendable (URL) throws -> AsyncStream<Void> = { try FileWatch.changes(of: $0) }
    /// The service's pause before it tries again what failed.
    var sleep: @Sendable (Duration) async throws -> Void = { try await Task.sleep(for: $0) }
    /// How long the service, or another recovery, has to let go of a graph.
    public var lockPatience = Duration.seconds(60)
    /// How long a command waits while there is a problem and nothing gets on. An engine
    /// tries again 30 seconds after a failure, and then after a minute.
    public var patience = Duration.seconds(100)

    public init(configuration: ConfigurationFile, workingDirectory: URL) {
        self.configuration = configuration
        self.workingDirectory = workingDirectory
    }

    /// The real one, with what the command line redirects.
    ///
    /// The Keychain isn't built yet, neither for keys nor for credentials. Without a file
    /// for them, there is no place.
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
            workingDirectory: current)
        if let url = file("--credentials-file", invocation.credentialsPath) {
            credentials = FileCredentialStore(url: url)
            credentialsPlace = url.path
        }
        keys = file("--keys-file", invocation.keysPath).map(FileGraphKeyStore.init)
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

    func requireCredentials() throws -> any CredentialStore {
        guard let credentials else { throw ServiceError.keychainNotBuilt }
        return credentials
    }

    func requireKeys() throws -> any GraphKeyStore {
        guard let keys else { throw ServiceError.keychainNotBuilt }
        return keys
    }

    /// The bucket, with the credentials that are stored now.
    func openBucket(_ remote: RemoteOptions) throws -> any ObjectStore {
        try bucket(remote) {
            guard let stored = try requireCredentials().load(for: remote.bucketID) else {
                throw ServiceError.noCredentials(remote.bucketID)
            }
            return stored
        }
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

/// A word for a shell command line, quoted when it needs to be.
func shellQuoted(_ word: String) -> String {
    let safe = CharacterSet(
        charactersIn: "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-_./:=@%+,")
    if !word.isEmpty, word.unicodeScalars.allSatisfy(safe.contains) { return word }
    return "'" + word.replacingOccurrences(of: "'", with: "'\\''") + "'"
}
