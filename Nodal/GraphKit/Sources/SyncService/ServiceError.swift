import Foundation
import GraphStore
import Security

public enum ServiceError: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// The command line could not be parsed; the message says why.
    case usage(String)
    case invalidEndpoint(String)
    case configuration(path: String, reason: String)
    case graphNotConfigured(String)
    case noCredentials
    case emptySecret
    case emptyAccessKeyID
    /// `set-credentials` without `--access-key-id` when standard input is
    /// not a terminal.
    case accessKeyIDNeeded
    /// A Keychain call failed with `status` (an `OSStatus`).
    case keychain(operation: String, status: OSStatus)
    /// `launchctl` exited with `status`; `output` is what it printed.
    case launchctl(arguments: [String], status: Int32, output: String)
    case executableNotFound
    /// A directory that holds no SQLite graph (a graph of node files).
    case notASQLiteGraph(String)
    /// Nothing at the path.
    case noGraphDirectory(String)
    /// `add` of a graph that is not configured, without remote options.
    case needsRemote(String)
    /// The remote has no segments of the graph to join.
    case graphNotFound(GraphID, remote: String)
    /// Joining into a directory that holds a graph needs `--merge`.
    case mergeNeeded(directory: String, graphID: GraphID)
    case alreadyThatGraph(directory: String, graphID: GraphID)
    /// Rebuilding or re-seeding a local graph.
    case notSynced(String)
    /// The sync service did not let go of a graph in time for a recovery.
    case syncServiceBusy(directory: String, seconds: Double)
    case programLink(path: String, reason: String)

    public var description: String {
        switch self {
        case .usage(let message):
            return message
        case .invalidEndpoint(let endpoint):
            return "The endpoint \(endpoint) is neither an https: URL of object storage nor "
                + "a file: URL of a directory (invalid-endpoint)"
        case .configuration(let path, let reason):
            return "Can't use the configuration \(path): \(reason)"
        case .graphNotConfigured(let directory):
            return "The sync service doesn't sync \(directory) (graph-not-configured); "
                + "ge sync add \(directory) syncs it"
        case .noCredentials:
            return "No object storage credentials are stored on this Mac (no-credentials); "
                + "ge sync set-credentials stores them"
        case .emptySecret:
            return "No secret access key was given (empty-secret)"
        case .emptyAccessKeyID:
            return "No access key id was given (empty-access-key-id)"
        case .accessKeyIDNeeded:
            return "set-credentials needs --access-key-id <id> when standard input isn't a "
                + "terminal; the secret access key is then read from standard input"
        case .keychain(let operation, let status):
            return Self.keychainDescription(operation: operation, status: status)
        case .launchctl(let arguments, let status, let output):
            let trimmed = output.trimmingCharacters(in: .whitespacesAndNewlines)
            return "launchctl \(arguments.joined(separator: " ")) failed with exit status "
                + "\(status)" + (trimmed.isEmpty ? "" : ": \(trimmed)")
        case .executableNotFound:
            return "Can't find the path of the graph-syncd executable"
        case .notASQLiteGraph(let directory):
            return "\(directory) is not a SQLite graph: it has no graph.sqlite3 "
                + "(not-a-sqlite-graph); for a graph of node files, ge --import-node-files "
                + "\(directory) <new dir> makes a SQLite graph of it"
        case .noGraphDirectory(let directory):
            return "There is nothing at \(directory) (no-graph-directory); ge --new --sqlite "
                + "\(directory) creates a graph, and ge sync join \(directory) <graph id> makes "
                + "it a device of a synced graph"
        case .needsRemote(let directory):
            return "The sync service doesn't sync \(directory) yet, so this needs --endpoint, "
                + "--bucket and --prefix (needs-remote)"
        case .graphNotFound(let graph, let remote):
            return "Graph \(graph.hex) has nothing at \(remote) (graph-not-found): check the id "
                + "(ge sync status on a device that syncs it shows it)"
        case .mergeNeeded(let directory, let graph):
            return "\(directory) holds a graph already; joining merges it into graph "
                + "\(graph.hex), which can't be undone: give --merge to do that (merge-needed)"
        case .alreadyThatGraph(let directory, let graph):
            return "\(directory) is graph \(graph.hex) already (already-that-graph)"
        case .notSynced(let directory):
            return "\(directory) is a local graph, not synced (not-synced); ge sync add "
                + "\(directory) syncs it"
        case .syncServiceBusy(let directory, let seconds):
            let shown = seconds.formatted(.number.precision(.fractionLength(0...1)))
            return "The sync service didn't stop syncing \(directory) within \(shown) s "
                + "(sync-service-busy); nothing was changed: try again, and ge sync status "
                + "says what it is doing"
        case .programLink(let path, let reason):
            return "Can't update the link to the sync service \(path): \(reason)"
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
