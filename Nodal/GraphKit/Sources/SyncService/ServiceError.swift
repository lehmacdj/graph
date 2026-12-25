import Foundation
import GraphStore
import Security

public enum ServiceError: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// The command line could not be parsed; the message says why.
    case usage(String)
    case notBuilt(String)
    case invalidEndpoint(String)
    /// The configuration, or a file of keys or credentials.
    case file(path: String, reason: String)
    /// Another program changed the entry of a graph while this one was about to.
    case configurationChanged(String)
    /// There is no `--credentials-file` or `--keys-file`.
    case keychainNotBuilt
    case noCredentials(BucketID)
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
    /// A graph that is not configured, without remote options.
    case needsRemote(String)
    /// The graph is to move to the bucket that it hasn't left.
    case configuredElsewhere(String, database: RemoteOptions, entry: RemoteOptions)
    /// There is no terminal to ask on.
    case needsConfirmation
    case declined
    /// The sync service did not let go of a graph in time.
    case serviceBusy(String, isPaused: Bool)
    /// A rebuild couldn't let the graph sync again. It is done if there is no failure.
    case stillPaused(String, failure: String?, reason: String)
    /// The engine gets no further.
    case stoppedWaiting(problem: String)
    /// The user interrupted the command. This says what goes on.
    case interrupted(String)
    case programLink(path: String, reason: String)

    public var description: String {
        switch self {
        case .usage(let message):
            return message
        case .notBuilt(let what):
            return "\(what) isn't built yet in this version (not-built)"
        case .invalidEndpoint(let endpoint):
            return "The endpoint \(endpoint) is neither an https: URL of object storage nor "
                + "a file: URL of a directory (invalid-endpoint)"
        case .file(let path, let reason):
            return "Can't use the file \(path): \(reason) (unusable-file)"
        case .configurationChanged(let directory):
            return "Another program changed the configuration of \(directory) at the same moment. "
                + "Try again (configuration-changed)"
        case .keychainNotBuilt:
            return "This version can't store keys and credentials in the Keychain yet, so nothing "
                + "was changed (keychain-not-built)"
        case .noCredentials(let bucket):
            return "No credentials for bucket \(bucket.bucket) are stored on this Mac. ge sync "
                + "set-credentials \(bucket.arguments) stores them (no-credentials)"
        case .whichBucket(let buckets):
            if buckets.isEmpty {
                return "No configured graph needs credentials, so set-credentials needs --endpoint "
                    + "and --bucket (which-bucket)"
            }
            return "The configured graphs use several buckets. Say which one the credentials are for "
                + "(which-bucket):\n" + buckets.map { "  \($0.arguments)" }.joined(separator: "\n")
        case .emptySecret:
            return "No secret access key was given (empty-secret)"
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
            return "There is nothing at \(directory). ge --new --sqlite \(word) creates a graph, "
                + "and ge sync join \(word) <graph id> makes it a device of a synced graph "
                + "(no-graph-directory)"
        case .needsRemote(let directory):
            return "\(directory) isn't configured yet, so this needs --endpoint, --bucket and "
                + "--prefix (needs-remote)"
        case .configuredElsewhere(let directory, let database, let entry):
            return "\(directory) syncs with \(database.remote) already, but its configuration names "
                + "\(entry.remote). ge sync add \(shellQuoted(directory)) \(database.arguments) "
                + "corrects that (already-that-graph)"
        case .needsConfirmation:
            return "This needs an answer to the question above: run it on a terminal, or give --yes "
                + "to agree. Nothing was changed (needs-confirmation)"
        case .declined:
            return "Nothing was changed (declined)"
        case .serviceBusy(let directory, let isPaused):
            return "The sync service didn't stop syncing \(directory) within 60 seconds"
                + (isPaused
                    ? ", so something may still be syncing it. The graph stays paused"
                    : ", so nothing was changed. Try again")
                + ". ge sync status says what it is doing (sync-service-busy)"
        case .stillPaused(let directory, let failure, let reason):
            return (failure.map { "The graph wasn't rebuilt: \($0). It" }
                ?? "The graph was rebuilt, but it")
                + " is still paused, since that couldn't be changed: \(reason). ge sync resume "
                + "\(shellQuoted(directory)) starts it again (still-paused)"
        case .stoppedWaiting(let problem):
            return "Nothing has got on for a while, so this command stopped waiting. The sync "
                + "service goes on trying (stopped-waiting): \(problem)"
        case .interrupted(let what):
            return "Interrupted. \(what) (interrupted)"
        case .programLink(let path, let reason):
            return "Can't update the link to the sync service \(path): \(reason)"
        }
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
