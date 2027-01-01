import Foundation
import GraphLogStore
import GraphStore
import GraphSync
import Security

public enum ServiceError: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// The command line could not be parsed; the message says why.
    case usage(String)
    case invalidEndpoint(String)
    /// An option with a query or a signature, which can be a SAS.
    case endpointWithQuery
    case invalidAzureEndpoint
    /// Of R2 or S3.
    case endpointWithPath(String)
    case invalidContainerName
    case invalidPrefix(String, fault: String)
    /// It isn't shown.
    case secretAsAccessKeyID
    /// The configuration, or a file of keys or credentials.
    case file(path: String, reason: String)
    case noCredentials(BucketID)
    /// What a user has entered can't be tried, or the bucket refuses it.
    case credentialsNotAccepted(BucketID, reason: String)
    /// `set-credentials` without a bucket, when the graphs that need credentials don't use
    /// one and the same. These are theirs.
    case whichBucket([BucketID])
    case emptySecret
    case emptyAccessKeyID
    /// `set-credentials` without `--access-key-id` when standard input is
    /// not a terminal.
    case accessKeyIDNeeded
    /// A Keychain call failed with `status` (an `OSStatus`).
    case keychain(operation: String, status: OSStatus)
    /// `launchctl` exited with `status`; `output` is what it printed.
    case launchctl(arguments: [String], status: Int32, output: String)
    /// A directory that holds no SQLite graph (a graph of node files).
    case notASQLiteGraph(String)
    /// Nothing at the path.
    case noGraphDirectory(String)
    /// Nothing where the entry says that a graph is.
    case noGraphOfEntry(GraphConfiguration)
    /// Something is at the path of an entry that is to be forgotten.
    case directoryStillThere(String, GraphConfiguration?, holdsGraph: Bool)
    case nothingToForget(String)
    /// The directory holds a graph that its entry doesn't name.
    case entryOfAnotherGraph(GraphConfiguration, holds: GraphID)
    /// A graph that is not configured, without bucket options.
    /// - Parameter unreadable: why the graph's entry can't be read, if it has one.
    case needsRemote(String, unreadable: String? = nil)
    /// A join that doesn't say which graph, or where it is, when nothing shows that exactly one fits.
    /// - Parameter at: the place that was given, or nil if it looked into the known buckets.
    /// - Parameter unasked: the buckets that couldn't be asked, each with the reason.
    case whichGraph(String, at: RemoteOptions?, found: [FoundGraph], unasked: [String])
    /// The configuration has an entry for the graph that nobody can go by.
    case unreadableEntry(String, reason: String, isBucketKnown: Bool)
    /// There is no terminal to ask on.
    case needsConfirmation
    case declined
    /// The engine gets no further.
    case stoppedWaiting(problem: String)
    case engineNotRunning(String)
    case lookFailed(String, problem: String)
    case lookNotEnded(String)
    /// The user interrupted the command. This says what goes on.
    case interrupted(String)
    /// The user chose that a graph isn't removed from this device after all. This says so.
    case graphStays(String)
    /// The key of the graph isn't in the Keychain of this device.
    case keyNotHere
    case programLink(path: String, reason: String)

    public var description: String {
        switch self {
        case .usage(let message):
            return message
        case .invalidEndpoint(let endpoint):
            return "The endpoint \(endpoint) is neither an https: URL of object storage nor "
                + "a file: URL of a directory (invalid-endpoint)"
        case .endpointWithQuery:
            return "An endpoint or a bucket can't have a query (what follows a \"?\"), and no option "
                + "can have a signature (sig=). If that was a shared access signature (SAS) of "
                + "Azure, give it to ge sync set-credentials when it asks for it, and remove it "
                + "from the history of your shell (endpoint-with-query)"
        case .invalidAzureEndpoint:
            return "The endpoint of an Azure storage account is https://<account>.blob.core.windows.net "
                + "without a path. The container is the bucket (invalid-azure-endpoint)"
        case .endpointWithPath(let endpoint):
            return "The endpoint \(endpoint) has a path, but those of Cloudflare R2 and Amazon S3 "
                + "have none. Leave out what follows the host, and give the name of the bucket "
                + "as the bucket (endpoint-with-path)"
        case .invalidContainerName:
            return "The bucket is the name of the container on Azure, which has 3 to 63 lowercase "
                + "letters, digits and single hyphens (invalid-container-name)"
        case .invalidPrefix(let prefix, let fault):
            return "The prefix \"\(SyncRemote.shown(prefix))\" can't be used: \(fault). Between the "
                + "\"/\", a prefix can have the letters a to z and A to Z, digits, \"-\", \"_\" and "
                + "\".\", but no part can be empty or end with a dot (invalid-prefix)"
        case .secretAsAccessKeyID:
            return "The access key id looks like a shared access signature (SAS) of Azure. Leave it "
                + "out, and give the SAS to ge sync set-credentials when it asks for it. Remove it "
                + "from the history of your shell (secret-as-access-key-id)"
        case .file(let path, let reason):
            return "Can't use the file \(path): \(reason) (unusable-file)"
        case .noCredentials(let bucket):
            return "No credentials for bucket \(bucket.bucket) are stored on this Mac. If another of "
                + "your devices has them, iCloud Keychain brings them. Otherwise "
                + "\(shellCommand("ge sync set-credentials", bucket.arguments)) stores them (no-credentials)"
        case .credentialsNotAccepted(let bucket, let reason):
            return "These credentials weren't stored, since all of your devices would use them, and "
                + "bucket \(bucket.bucket) didn't accept them: \(reason) (credentials-not-accepted)"
        case .whichBucket(let buckets):
            if buckets.isEmpty {
                return "No configured graph needs credentials, so set-credentials needs --endpoint "
                    + "and --bucket (which-bucket)"
            }
            return "The configured graphs use several buckets. Say which one the credentials are for "
                + "(which-bucket):\n" + buckets.map { "  \($0.arguments)" }.joined(separator: "\n")
        case .emptySecret:
            return "No secret was given (empty-secret)"
        case .emptyAccessKeyID:
            return "No access key id was given (empty-access-key-id)"
        case .accessKeyIDNeeded:
            return "set-credentials needs --access-key-id <id> when standard input isn't a "
                + "terminal; the secret access key is then read from standard input "
                + "(access-key-id-needed)"
        case .keychain(let operation, let status):
            return Self.keychainDescription(operation: operation, status: status)
        case .launchctl(let arguments, let status, let output):
            let trimmed = output.trimmingCharacters(in: .whitespacesAndNewlines)
            return "launchctl \(arguments.joined(separator: " ")) failed with exit status "
                + "\(status)" + (trimmed.isEmpty ? "" : ": \(trimmed)")
        case .notASQLiteGraph(let directory):
            return "\(directory) is not a SQLite graph: it has no graph.sqlite3. For a graph of "
                + "node files, ge --import-node-files \(shellQuoted(directory)) <new dir> makes a "
                + "SQLite graph of it (not-a-sqlite-graph)"
        case .noGraphDirectory(let directory):
            let word = shellQuoted(directory)
            return "There is nothing at \(directory). \(shellCommand("ge --new --sqlite", word)) creates a graph, "
                + "and ge sync join \(word) <graph id> makes it a device of a synced graph "
                + "(no-graph-directory)"
        case .noGraphOfEntry(let entry):
            if let origin = entry.origin {
                return "There is no graph at \(entry.directory), and its configuration asks for "
                    + "\(origin.what). If the directory was moved, move it back, or run ge sync add with "
                    + "its new path, which says how to go on there. If the graph was deleted on purpose, "
                    + "\(Self.forget(entry.directory)) removes its configuration (move-pending)"
            }
            return "There is no graph at \(entry.directory). If a join was interrupted, \(entry.joinCommand) "
                + "goes on with it. If the graph was moved away, ge sync add configures it where it "
                + "is now. After that, or if the graph was deleted on purpose, "
                + "\(Self.forget(entry.directory)) removes its configuration (no-graph-directory)"
        case .directoryStillThere(let directory, _, holdsGraph: true):
            let word = shellQuoted(directory)
            return "There is still a graph at \(directory), so nothing was changed. "
                + "\(shellCommand("ge sync pause", word)) stops syncing it for a while. To give it up on "
                + "this Mac, run \(shellCommand("ge sync retire", word)), which sends everything first, then "
                + "delete the folder, and run this again (directory-still-there)"
        case .directoryStillThere(let directory, let entry, holdsGraph: false):
            return "There is still something at \(directory), but no graph, so nothing was changed. "
                + (entry.map { "If a join was interrupted, \($0.joinCommand) goes on with it. Otherwise move" }
                    ?? "Move")
                + " it away or delete it, and run this again (directory-still-there)"
        case .nothingToForget(let directory):
            return "The sync configuration has nothing for \(directory), so there is nothing to forget. "
                + "ge sync status shows what it has (not-configured)"
        case .entryOfAnotherGraph(let entry, let graph):
            let path = shellQuoted(entry.directory)
            return "\(entry.directory) holds graph \(graph.hex) already, but its configuration names "
                + "\(entry.graph.place). \(shellCommand("ge sync add", path)) says what can be done. "
                + "Nothing was changed (remote-changed)"
        case .needsRemote(let directory, let reason?):
            return "The sync configuration has an entry for \(directory) that can't be read, since "
                + "\(reason), and nothing else says which bucket the graph syncs with. So this needs "
                + "--endpoint, --bucket and --prefix, and --region if the bucket needs another one than "
                + "auto (needs-remote)"
        case .whichGraph(let directory, let place, let found, let unasked):
            var lines: [String] = []
            if !unasked.isEmpty {
                lines = ["These buckets couldn't be asked for their graphs:"] + unasked.map { "  \($0)" }
            }
            if found.isEmpty {
                let places = place.map { "\($0.remote), and one level below," }
                    ?? (unasked.isEmpty ? "The buckets" : "The other buckets")
                        + " whose credentials are on this Mac"
                let advice = place?.remote.prefixAdvice.map { "\($0). " } ?? ""
                lines.append("\(places) have no such graph. \(advice)ge sync status on a device that syncs it "
                    + "shows its id, endpoint, bucket and prefix, which this then needs (which-graph)")
            } else {
                lines.append(found.count > 1
                    ? "There are several graphs. Say which one to join (which-graph):"
                    : "So there may be more graphs than this one. To join it (which-graph):")
                lines += found.map { found in
                    "  " + shellCommand(
                        "ge sync join", shellQuoted(directory), found.graph.hex, found.remote.arguments)
                }
            }
            return lines.joined(separator: "\n")
        case .needsRemote(let directory, nil):
            return "\(directory) isn't configured yet, so this needs --endpoint, --bucket and "
                + "--prefix, and --region if the bucket needs another one than auto (needs-remote)"
        case .unreadableEntry(let directory, let reason, let isBucketKnown):
            let command = GraphSyncState.addCommand(directory, isBucketKnown: isBucketKnown)
            return "The sync configuration has an entry for \(directory) that can't be read, since "
                + "\(reason). \(command) replaces it (unreadable-entry)"
        case .needsConfirmation:
            return "This needs an answer to the question above: run it on a terminal, or give --yes "
                + "to agree. Nothing was changed (needs-confirmation)"
        case .declined:
            return "Nothing was changed (declined)"
        case .stoppedWaiting(let problem):
            return "Nothing has got on for a while, so this command stopped waiting. The sync "
                + "service goes on trying (stopped-waiting): \(problem)"
        case .engineNotRunning(let directory):
            return "The sync service doesn't sync \(directory) now. "
                + "\(shellCommand("ge sync status", shellQuoted(directory))) says more "
                + "(sync-service-not-running)"
        case .lookFailed(let directory, let problem):
            return "Couldn't look into the bucket of \(directory): \(problem)"
        case .lookNotEnded(let directory):
            return "The look into the bucket of \(directory) hasn't ended yet. Sync goes on by itself. "
                + "\(shellCommand("ge sync status", shellQuoted(directory))) says what the sync "
                + "service does (look-not-ended)"
        case .interrupted(let what):
            return "Interrupted. \(what) (interrupted)"
        case .graphStays(let text):
            return text
        case .keyNotHere:
            return "This device doesn't have the graph's key, so it can't show it. A device that "
                + "syncs the graph can (key-not-here)"
        case .programLink(let path, let reason):
            return "Can't update the link to the sync service \(path): \(reason)"
        }
    }

    static func forget(_ directory: String) -> String {
        shellCommand("ge sync forget", shellQuoted(directory))
    }

    /// Of a command that fails with this.
    var exitStatus: Int32 {
        switch self {
        case .usage: EX_USAGE
        case .interrupted: 130
        default: 1
        }
    }

    public var errorDescription: String? { description }

    /// Readable Keychain errors (the codes are `SecBase.h`'s).
    static func keychainDescription(operation: String, status: OSStatus) -> String {
        switch status {
        case errSecMissingEntitlement:
            return "This program isn't signed with the Keychain group that the sync service "
                + "uses (keychain-group-missing, OSStatus \(status)): use the graph-syncd.app "
                + "and Nodal that Xcode builds, with their provisioning profiles"
        case errSecInteractionNotAllowed, errSecNotAvailable:
            #if os(macOS) || targetEnvironment(macCatalyst)
            let hint = "log in at the Mac's screen first"
            #else
            let hint = "unlock the device first"
            #endif
            return "The Keychain of this device isn't available (keychain-not-available, "
                + "OSStatus \(status)): \(hint)"
        default:
            let message = SecCopyErrorMessageString(status, nil) as String? ?? "unknown error"
            return "Can't \(operation) in the Keychain: \(message) (keychain-error, OSStatus "
                + "\(status))"
        }
    }
}
