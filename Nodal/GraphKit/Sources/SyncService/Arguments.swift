import Foundation
import GraphStore

/// A parsed `graph-syncd` command line 
/// (docs/storage-sync/commands-and-configuration.md, `ge sync`). `ge sync
/// <command>` runs the same parser.
public struct Invocation: Sendable, Equatable {
    public enum Command: Sendable, Equatable {
        case help
        /// Without a bucket, that of the configured graphs. Without an id, asked for on a
        /// terminal.
        case setCredentials(bucket: BucketID? = nil, region: String? = nil, accessKeyID: String?)
        /// Without a remote, the configured one.
        case add(directory: String, remote: RemoteOptions?, isAgreed: Bool = false)
        /// Makes the directory a device of this graph. Without a graph or a remote, the buckets
        /// whose credentials are here have to hold exactly one that fits.
        case join(directory: String, graphID: GraphID?, remote: RemoteOptions?)
        /// The same for a directory that holds a graph already.
        case merge(
            directory: String, graphID: GraphID, remote: RemoteOptions?, isAgreed: Bool = false)
        /// Every configured graph, or this one only.
        case status(directory: String?)
        /// Every configured graph, or this one only.
        case now(directory: String?, sendsLargeFiles: Bool = false)
        /// Dismisses the notices of the graph in this directory.
        case dismiss(directory: String)
        /// With the remote of another bucket, moves the graph there.
        case repair(directory: String, remote: RemoteOptions? = nil, isAgreed: Bool = false)
        /// `into`: makes a new graph there instead, for one that can't be rebuilt in place.
        case rebuild(directory: String, into: String? = nil)
        /// Without a device, retires this one. Only that can be forced, and only another
        /// one needs an agreement.
        case retire(directory: String, device: String?, isForced: Bool, isAgreed: Bool)
        case rejoin(directory: String)
        case pause(directory: String)
        case resume(directory: String)
        case allFiles(directory: String, isOn: Bool)
        /// Removes the entry of a graph whose directory is gone.
        case forget(directory: String, isAgreed: Bool = false)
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
    /// `--keys-file <file>`: the same for the keys of graphs.
    public var keysPath: String?

    public init(
        command: Command, programName: String = Invocation.defaultName,
        configPath: String? = nil, skipLaunchctl: Bool = false, credentialsPath: String? = nil,
        keysPath: String? = nil
    ) {
        self.command = command
        self.programName = programName
        self.configPath = configPath
        self.skipLaunchctl = skipLaunchctl
        self.credentialsPath = credentialsPath
        self.keysPath = keysPath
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

        Sets up syncing SQLite graphs with object storage on this Mac. The sync
        service comes with the Nodal app.

        commands:
          set-credentials [--endpoint <url> --bucket <name> [--region <region>]]
                          [--access-key-id <id>]
                  store the credentials of a bucket in the Keychain, once the bucket
                  accepts them, by default of the one that the graphs use; iCloud Keychain
                  brings them to your other devices; the secret access key is asked for on a
                  terminal, or read from standard input; on Azure, it is a shared
                  access signature (SAS), which has its id in it
          add <dir> [<bucket options>] [--yes]
                  sync the graph in <dir>, switching a local graph to synced; the bucket
                  options can be left out if the graph is synced already; --yes also if
                  another graph is configured there
          join <dir> [<graph id>] [<bucket options>]
                  make <dir>, which is missing or empty, a new device of that graph; what
                  is left out is looked for in the buckets whose credentials are here
          join --merge <dir> <graph id> [<bucket options>] [--yes]
                  merge the graph in <dir> into that graph, which can't be undone
          status [<dir>]
                  show the sync service, the credentials and each graph's sync state
          now [<dir>] [--large-files]
                  look now what other devices have sent, instead of within 5 minutes; with
                  --large-files, also send the files above 20 MB that wait for Wi-Fi
          dismiss <dir>
                  dismiss the notices that status shows for the graph in <dir>
          pause <dir>, resume <dir>
                  stop syncing the graph in <dir> on this device, and start it again
          repair <dir> [<bucket options>] [--yes]
                  put back into the bucket what this device holds and the bucket lacks;
                  the options of another bucket move the graph there
          rebuild <dir>
                  compute the graph in <dir> again from its log, without the network
          rebuild <dir> --into <new dir>
                  make a new graph of what can be read of a damaged one, which stays as
                  it is
          retire <dir> [--force]
                  take this device out of the graph, once everything is sent, or with
                  --force without waiting for that
          retire <dir> <device> [--yes]
                  take another device out of the graph; status shows the devices, and
                  <device> is a name, or the first 6 digits of an id or more
          rejoin <dir>
                  let a retired device sync again, as a new one
          forget <dir> [--yes]
                  remove the configuration of a graph whose folder is gone, which deletes
                  nothing else; --yes also if a move or a merge of it waits
          all-files <dir> on|off
                  keep every file on this device, those of replaced versions too, or
                  stop doing so
          help    show this

        bucket options:
          --endpoint <url> --bucket <name> --prefix <prefix> [--region <region>]

        Buckets on Cloudflare R2, Amazon S3 and Azure Blob Storage, and the credential that
        your devices share: infra/buckets in the repository makes them (infra/README.md).
        Without it:
          - make one credential for the bucket, with rights to read, write and list, but not to
            delete where the provider can do that (R2 can't)
          - on Azure, the endpoint is https://<account>.blob.core.windows.net, the bucket is a
            container, and the credential is a SAS from a stored access policy of the
            container. The storage account must allow access with its key, and have no
            hierarchical namespace. Never use the name of a deleted policy again, since that
            would let in whoever has the old credential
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
        "set-credentials": Spec(
            options: ["--endpoint", "--bucket", "--region", "--access-key-id"]),
        "add": Spec(positionals: ["<dir>"], options: remote, flags: ["--yes"]),
        "join": Spec(
            positionals: ["<dir>"], optionalPositionals: ["<graph id>"], options: remote,
            flags: ["--merge", "--yes"]),
        "status": Spec(optionalPositionals: ["<dir>"]),
        "now": Spec(optionalPositionals: ["<dir>"], flags: ["--large-files"]),
        "dismiss": Spec(positionals: ["<dir>"]),
        "repair": Spec(positionals: ["<dir>"], options: remote, flags: ["--yes"]),
        "rebuild": Spec(positionals: ["<dir>"], options: ["--into"]),
        "retire": Spec(
            positionals: ["<dir>"], optionalPositionals: ["<device>"], flags: ["--force", "--yes"]),
        "rejoin": Spec(positionals: ["<dir>"]),
        "forget": Spec(positionals: ["<dir>"], flags: ["--yes"]),
        "pause": Spec(positionals: ["<dir>"]),
        "resume": Spec(positionals: ["<dir>"]),
        "all-files": Spec(positionals: ["<dir>", "on|off"]),
        "run": Spec(),
        "print-plist": Spec(options: ["--bundle-program"]),
    ]

    /// Options every command takes, for tests; not in the help.
    private static let generalOptions: Set<String> = [
        "--config", "--credentials-file", "--keys-file",
    ]
    private static let generalFlags: Set<String> = ["--no-launchctl"]
    private static let allFlags: Set<String> = generalFlags.union([
        "--merge", "--yes", "--force", "--large-files",
    ])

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
            var bucket: BucketID?
            switch (options["--endpoint"], options["--bucket"]) {
            case (let endpoint?, let name?): bucket = BucketID(endpoint: endpoint, bucket: name)
            case (nil, nil) where options["--region"] == nil: break
            case (nil, _): throw .usage("\(command) needs --endpoint with --bucket")
            case (_, nil): throw .usage("\(command) needs --bucket with --endpoint")
            }
            parsed = .setCredentials(
                bucket: bucket, region: options["--region"], accessKeyID: options["--access-key-id"])
        case "add":
            parsed = .add(
                directory: positionals[0], remote: try remoteOptions(options, command),
                isAgreed: flags.contains("--yes"))
        case "join":
            var graph: GraphID?
            if let given = positionals.dropFirst().first {
                graph = GraphID(hex: given.lowercased())
                if graph == nil {
                    throw .usage("join needs a graph id of 32 hexadecimal digits, not \(given)")
                }
            }
            let remote = try remoteOptions(options, command)
            if flags.contains("--merge") {
                // It can't be undone, so nothing is chosen for the user.
                guard let graph else { throw .usage("join --merge needs a graph id\n\n\(usage)") }
                parsed = .merge(
                    directory: positionals[0], graphID: graph, remote: remote,
                    isAgreed: flags.contains("--yes"))
            } else if flags.contains("--yes") {
                throw .usage("join takes --yes only with --merge\n\n\(usage)")
            } else {
                parsed = .join(directory: positionals[0], graphID: graph, remote: remote)
            }
        case "forget":
            parsed = .forget(directory: positionals[0], isAgreed: flags.contains("--yes"))
        case "status": parsed = .status(directory: positionals.first)
        case "now":
            parsed = .now(
                directory: positionals.first, sendsLargeFiles: flags.contains("--large-files"))
        case "dismiss": parsed = .dismiss(directory: positionals[0])
        case "repair":
            parsed = .repair(
                directory: positionals[0], remote: try remoteOptions(options, command),
                isAgreed: flags.contains("--yes"))
        case "rebuild": parsed = .rebuild(directory: positionals[0], into: options["--into"])
        case "retire":
            let device = positionals.dropFirst().first
            if device != nil, flags.contains("--force") {
                throw .usage("retire takes --force only for this device, without <device>\n\n\(usage)")
            }
            if device == nil, flags.contains("--yes") {
                throw .usage("retire takes --yes only with <device>\n\n\(usage)")
            }
            parsed = .retire(
                directory: positionals[0], device: device, isForced: flags.contains("--force"),
                isAgreed: flags.contains("--yes"))
        case "rejoin": parsed = .rejoin(directory: positionals[0])
        case "pause": parsed = .pause(directory: positionals[0])
        case "resume": parsed = .resume(directory: positionals[0])
        case "all-files":
            guard ["on", "off"].contains(positionals[1]) else {
                throw .usage("all-files needs on or off, not \(positionals[1])")
            }
            parsed = .allFiles(directory: positionals[0], isOn: positionals[1] == "on")
        case "run": parsed = .run
        case "print-plist": parsed = .printPlist(bundleProgram: options["--bundle-program"])
        default: parsed = .help
        }
        return Invocation(
            command: parsed, programName: name, configPath: options["--config"],
            skipLaunchctl: flags.contains("--no-launchctl"),
            credentialsPath: options["--credentials-file"], keysPath: options["--keys-file"])
    }

    /// The bucket options: none, or at least the endpoint, bucket and
    /// prefix.
    private static func remoteOptions(
        _ options: [String: String], _ command: String
    ) throws(ServiceError) -> RemoteOptions? {
        guard !remote.isDisjoint(with: options.keys) else { return nil }
        for option in ["--endpoint", "--bucket", "--prefix"] where options[option] == nil {
            throw .usage("\(command) needs \(option) with the other bucket options")
        }
        // The names of objects put one after the prefix.
        let prefix = options["--prefix"]!.trimmingCharacters(in: CharacterSet(charactersIn: "/"))
        return RemoteOptions(
            endpoint: options["--endpoint"]!, bucket: options["--bucket"]!, prefix: prefix,
            region: options["--region"] ?? "auto")
    }
}
