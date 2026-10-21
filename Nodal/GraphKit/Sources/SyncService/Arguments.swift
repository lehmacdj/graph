import Foundation
import GraphStore

/// A parsed `graph-syncd` command line.
public struct Invocation: Sendable, Equatable {
    public enum Command: Sendable, Equatable {
        case run
        case install
        case uninstall
        /// `join`: create the graph directory as a new device of this graph.
        case addGraph(directory: String, endpoint: String, bucket: String, region: String,
                      prefix: String, join: GraphID?)
        case removeGraph(directory: String)
        case setCredentials(accessKeyID: String)
        case status
        /// Dismisses the notices of the graph in this directory.
        case dismiss(directory: String)
        case printPlist(bundleProgram: String?)
        case help
    }

    public var command: Command
    /// `--config <path>`: the configuration file instead of the default.
    public var configPath: String?
    /// `--launch-agents-dir <dir>`: where install/uninstall put the plist.
    public var launchAgentsDirectory: String?
    /// `--no-launchctl`: write and remove files without calling launchctl.
    public var skipLaunchctl = false

    public init(command: Command, configPath: String? = nil,
                launchAgentsDirectory: String? = nil, skipLaunchctl: Bool = false) {
        self.command = command
        self.configPath = configPath
        self.launchAgentsDirectory = launchAgentsDirectory
        self.skipLaunchctl = skipLaunchctl
    }

    public static let usage = """
        usage: graph-syncd [--config <file>] <command> [options]

        Syncs SQLite graphs with object storage (docs/storage-sync.md).

        commands:
          run                 sync every configured graph until stopped (launchd runs this)
          install             install and load the launch agent for this executable
          uninstall           unload and remove the launch agent
          add-graph <dir> --endpoint <url> --bucket <name> --prefix <prefix>
                    [--region <region>] [--join <graph id>]
                              sync the graph in <dir>; a local graph is switched to synced;
                              with --join, <dir> is created as a new device of that graph
          remove-graph <dir>  stop syncing the graph in <dir>
          set-credentials --access-key-id <id>
                              store object storage credentials in the Keychain; the secret
                              access key is read from standard input
          status              show each graph's sync state
          dismiss <dir>       dismiss the notices status shows for the graph in <dir>
          print-plist [--bundle-program <path in app bundle>]
                              print the launch agent property list

        options:
          --config <file>             configuration file (default: \
        ~/Library/Application Support/graph-syncd/config.json, or $GRAPH_SYNCD_CONFIG)
          --launch-agents-dir <dir>   where install puts the plist (default: \
        ~/Library/LaunchAgents)
          --no-launchctl              don't call launchctl (install, uninstall, and the
                                      restart after changing the configuration)
        """

    private struct Spec {
        var positionals: [String] = []
        var required: Set<String> = []
        var optional: Set<String> = []
    }

    private static let specs: [String: Spec] = [
        "run": Spec(),
        "install": Spec(),
        "uninstall": Spec(),
        "add-graph": Spec(
            positionals: ["<dir>"], required: ["--endpoint", "--bucket", "--prefix"],
            optional: ["--region", "--join"]),
        "remove-graph": Spec(positionals: ["<dir>"]),
        "set-credentials": Spec(required: ["--access-key-id"]),
        "status": Spec(),
        "dismiss": Spec(positionals: ["<dir>"]),
        "print-plist": Spec(optional: ["--bundle-program"]),
        "help": Spec(),
    ]

    private static let globalOptions: Set<String> = ["--config", "--launch-agents-dir"]

    /// Parses arguments (without the program name). Global options may come
    /// anywhere.
    public static func parse(_ arguments: [String]) throws(ServiceError) -> Invocation {
        var words: [String] = []
        var options: [String: String] = [:]
        var skipLaunchctl = false
        var i = 0
        while i < arguments.count {
            let argument = arguments[i]
            i += 1
            if argument == "--no-launchctl" {
                skipLaunchctl = true
            } else if argument == "--help" || argument == "-h" {
                words.insert("help", at: 0)
            } else if argument.hasPrefix("--") {
                var name = argument
                var value: String
                if let equals = argument.firstIndex(of: "=") {
                    name = String(argument[..<equals])
                    value = String(argument[argument.index(after: equals)...])
                } else {
                    guard i < arguments.count else {
                        throw .usage("\(argument) needs a value\n\n\(usage)")
                    }
                    value = arguments[i]
                    i += 1
                }
                guard options[name] == nil else { throw .usage("\(name) is given twice") }
                options[name] = value
            } else {
                words.append(argument)
            }
        }
        guard let name = words.first else { throw .usage(usage) }
        guard let spec = specs[name] else {
            throw .usage("Unknown command \(name)\n\n\(usage)")
        }
        let positionals = Array(words.dropFirst())
        if name != "help" {
            guard positionals.count == spec.positionals.count else {
                let expected = spec.positionals.isEmpty
                    ? "no arguments" : spec.positionals.joined(separator: " ")
                throw .usage("\(name) takes \(expected)\n\n\(usage)")
            }
        }
        for option in options.keys
        where !globalOptions.contains(option) && !spec.required.contains(option)
            && !spec.optional.contains(option)
        {
            throw .usage("\(name) does not take \(option)\n\n\(usage)")
        }
        for option in spec.required.sorted() where options[option] == nil {
            throw .usage("\(name) needs \(option)\n\n\(usage)")
        }
        let command: Command
        switch name {
        case "run": command = .run
        case "install": command = .install
        case "uninstall": command = .uninstall
        case "add-graph":
            var join: GraphID?
            if let hex = options["--join"] {
                guard let id = GraphID(hex: hex) else {
                    throw .usage("--join needs a graph id of 32 hexadecimal digits, not \(hex)")
                }
                join = id
            }
            command = .addGraph(
                directory: positionals[0], endpoint: options["--endpoint"]!,
                bucket: options["--bucket"]!, region: options["--region"] ?? "auto",
                prefix: options["--prefix"]!, join: join)
        case "remove-graph": command = .removeGraph(directory: positionals[0])
        case "set-credentials": command = .setCredentials(accessKeyID: options["--access-key-id"]!)
        case "status": command = .status
        case "dismiss": command = .dismiss(directory: positionals[0])
        case "print-plist": command = .printPlist(bundleProgram: options["--bundle-program"])
        default: command = .help
        }
        return Invocation(
            command: command, configPath: options["--config"],
            launchAgentsDirectory: options["--launch-agents-dir"], skipLaunchctl: skipLaunchctl)
    }
}
