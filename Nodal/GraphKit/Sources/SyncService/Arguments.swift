import Foundation
import GraphStore

/// Where a graph syncs, as given on the command line: `--endpoint`,
/// `--bucket`, `--prefix` and optionally `--region`.
public struct RemoteOptions: Sendable, Equatable {
    public var endpoint: String
    public var bucket: String
    public var prefix: String
    public var region: String

    public init(endpoint: String, bucket: String, prefix: String, region: String = "auto") {
        self.endpoint = endpoint
        self.bucket = bucket
        self.prefix = prefix
        self.region = region
    }

    /// The configuration entry of the graph in `directory` with this remote.
    public func configuration(directory: String) -> GraphConfiguration {
        GraphConfiguration(
            directory: directory, endpoint: endpoint, bucket: bucket, region: region,
            prefix: prefix)
    }
}

/// A parsed `graph-syncd` command line (docs/archive/storage-sync.md, Sync
/// configuration). `ge sync <command>` runs the same parser.
public struct Invocation: Sendable, Equatable {
    public enum Command: Sendable, Equatable {
        case help
        /// Without an id, asked for on a terminal.
        case setCredentials(accessKeyID: String?)
        /// Without a remote, the configured one (resuming a paused entry).
        case add(directory: String, remote: RemoteOptions?)
        case remove(directory: String)
        /// Makes the directory a device of this graph; `merge` is needed when
        /// it holds a graph already.
        case join(directory: String, graphID: GraphID, remote: RemoteOptions?, merge: Bool)
        /// Every configured graph, or this one only.
        case status(directory: String?)
        /// Dismisses the notices of the graph in this directory.
        case dismiss(directory: String)
        case rebuild(directory: String)
        case reseed(directory: String, remote: RemoteOptions?)
        /// For launchd and tests, not in the help.
        case run
        case printPlist(bundleProgram: String?)
    }

    public var command: Command
    /// What the program calls itself in usage and errors: `ge sync` when
    /// `ge` runs it, else `graph-syncd`.
    public var programName: String
    /// `--config <path>`: the configuration file instead of the default.
    public var configPath: String?
    /// `--no-launchctl`: don't ask launchctl whether the service is loaded.
    public var skipLaunchctl = false
    /// `--credentials-file <file>`: credentials in this file instead of the
    /// Keychain, for tests and scripts.
    public var credentialsPath: String?

    public init(
        command: Command, programName: String = Invocation.defaultName,
        configPath: String? = nil, skipLaunchctl: Bool = false, credentialsPath: String? = nil
    ) {
        self.command = command
        self.programName = programName
        self.configPath = configPath
        self.skipLaunchctl = skipLaunchctl
        self.credentialsPath = credentialsPath
    }

    public static let defaultName = "graph-syncd"

    /// The name to use for `argv[0]`: as given when it is not a path (`ge
    /// sync`), else the last path component.
    public static func programName(argv0: String?) -> String {
        guard let argv0, !argv0.isEmpty else { return defaultName }
        return argv0.contains("/") ? (argv0 as NSString).lastPathComponent : argv0
    }

    public static func usage(_ name: String = defaultName) -> String {
        """
        usage: \(name) <command> [options]

        Sets up syncing SQLite graphs with object storage on this Mac
        (docs/archive/storage-sync.md). The sync service comes with the Nodal app.

        commands:
          set-credentials [--access-key-id <id>]
                  store the object storage credentials in the Keychain; the secret
                  access key is asked for on a terminal, or read from standard input
          add <dir> [--endpoint <url> --bucket <name> --prefix <prefix> [--region <region>]]
                  sync the graph in <dir>, switching a local graph to synced; without
                  the remote options, resume a configured graph
          remove <dir>
                  stop syncing the graph in <dir>
          join <dir> <graph id> [--endpoint … --bucket … --prefix … [--region …]] [--merge]
                  make <dir> a device of that graph: a new directory downloads it, and
                  with --merge a graph already in <dir> is merged into it
          status [<dir>]
                  show the sync service, the credentials and each graph's sync state
          dismiss <dir>
                  dismiss the notices status shows for the graph in <dir>
          rebuild <dir>
                  download the graph in <dir> again from its remote, keeping its own
                  changes that aren't uploaded
          reseed <dir> [--endpoint … --bucket … --prefix … [--region …]]
                  upload the graph in <dir> under a new graph id, for a remote that was
                  lost; history before now is not kept
          help    show this
        """
    }

    private struct Spec {
        var positionals: [String] = []
        var optionalPositionals: [String] = []
        var options: Set<String> = []
        var flags: Set<String> = []
    }

    private static let remote: Set<String> = ["--endpoint", "--bucket", "--prefix", "--region"]

    private static let specs: [String: Spec] = [
        "help": Spec(),
        "set-credentials": Spec(options: ["--access-key-id"]),
        "add": Spec(positionals: ["<dir>"], options: remote),
        "remove": Spec(positionals: ["<dir>"]),
        "join": Spec(positionals: ["<dir>", "<graph id>"], options: remote, flags: ["--merge"]),
        "status": Spec(optionalPositionals: ["<dir>"]),
        "dismiss": Spec(positionals: ["<dir>"]),
        "rebuild": Spec(positionals: ["<dir>"]),
        "reseed": Spec(positionals: ["<dir>"], options: remote),
        "run": Spec(),
        "print-plist": Spec(options: ["--bundle-program"]),
    ]

    /// Options every command takes, for tests; not in the help.
    private static let generalOptions: Set<String> = ["--config", "--credentials-file"]
    private static let generalFlags: Set<String> = ["--no-launchctl"]
    private static let allFlags: Set<String> = generalFlags.union(["--merge"])

    /// Parses arguments (without the program name). Options may come
    /// anywhere.
    public static func parse(
        _ arguments: [String], programName name: String = defaultName
    ) throws(ServiceError) -> Invocation {
        let usage = usage(name)
        var words: [String] = []
        var options: [String: String] = [:]
        var flags: Set<String> = []
        var i = 0
        while i < arguments.count {
            let argument = arguments[i]
            i += 1
            if allFlags.contains(argument) {
                flags.insert(argument)
            } else if argument == "--help" || argument == "-h" {
                words.insert("help", at: 0)
            } else if argument.hasPrefix("--") {
                var option = argument
                var value: String
                if let equals = argument.firstIndex(of: "=") {
                    option = String(argument[..<equals])
                    value = String(argument[argument.index(after: equals)...])
                } else {
                    guard i < arguments.count else {
                        throw .usage("\(argument) needs a value\n\n\(usage)")
                    }
                    value = arguments[i]
                    i += 1
                }
                guard options[option] == nil else { throw .usage("\(option) is given twice") }
                options[option] = value
            } else {
                words.append(argument)
            }
        }
        guard let command = words.first else { throw .usage(usage) }
        guard let spec = specs[command] else {
            throw .usage("Unknown command \(command)\n\n\(usage)")
        }
        let positionals = Array(words.dropFirst())
        if command != "help" {
            let range = spec.positionals.count
                ... spec.positionals.count + spec.optionalPositionals.count
            guard range.contains(positionals.count) else {
                let all = spec.positionals + spec.optionalPositionals.map { "[\($0)]" }
                let expected = all.isEmpty ? "no arguments" : all.joined(separator: " ")
                throw .usage("\(command) takes \(expected)\n\n\(usage)")
            }
        }
        for option in options.keys
        where !generalOptions.contains(option) && !spec.options.contains(option) {
            throw .usage("\(command) does not take \(option)\n\n\(usage)")
        }
        for flag in flags where !generalFlags.contains(flag) && !spec.flags.contains(flag) {
            throw .usage("\(command) does not take \(flag)\n\n\(usage)")
        }
        let parsed: Command
        switch command {
        case "set-credentials":
            parsed = .setCredentials(accessKeyID: options["--access-key-id"])
        case "add":
            parsed = .add(directory: positionals[0], remote: try remoteOptions(options, command))
        case "remove": parsed = .remove(directory: positionals[0])
        case "join":
            let hex = positionals[1].lowercased()
            guard let id = GraphID(hex: hex) else {
                throw .usage(
                    "join needs a graph id of 32 hexadecimal digits, not \(positionals[1])")
            }
            parsed = .join(
                directory: positionals[0], graphID: id,
                remote: try remoteOptions(options, command), merge: flags.contains("--merge"))
        case "status": parsed = .status(directory: positionals.first)
        case "dismiss": parsed = .dismiss(directory: positionals[0])
        case "rebuild": parsed = .rebuild(directory: positionals[0])
        case "reseed":
            parsed = .reseed(
                directory: positionals[0], remote: try remoteOptions(options, command))
        case "run": parsed = .run
        case "print-plist": parsed = .printPlist(bundleProgram: options["--bundle-program"])
        default: parsed = .help
        }
        return Invocation(
            command: parsed, programName: name, configPath: options["--config"],
            skipLaunchctl: flags.contains("--no-launchctl"),
            credentialsPath: options["--credentials-file"])
    }

    /// The remote options: none, or at least the endpoint, bucket and
    /// prefix.
    private static func remoteOptions(
        _ options: [String: String], _ command: String
    ) throws(ServiceError) -> RemoteOptions? {
        guard !remote.isDisjoint(with: options.keys) else { return nil }
        for option in ["--endpoint", "--bucket", "--prefix"] where options[option] == nil {
            throw .usage("\(command) needs \(option) with the other remote options")
        }
        return RemoteOptions(
            endpoint: options["--endpoint"]!, bucket: options["--bucket"]!,
            prefix: options["--prefix"]!, region: options["--region"] ?? "auto")
    }
}
