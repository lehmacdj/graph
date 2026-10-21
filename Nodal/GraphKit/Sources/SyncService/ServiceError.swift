import Foundation
import Security

public enum ServiceError: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// The command line could not be parsed; the message says why.
    case usage(String)
    case invalidEndpoint(String)
    case configuration(path: String, reason: String)
    case graphNotConfigured(String)
    case noCredentials
    case emptySecret
    /// A Keychain call failed with `status` (an `OSStatus`).
    case keychain(operation: String, status: OSStatus)
    /// `launchctl` exited with `status`; `output` is what it printed.
    case launchctl(arguments: [String], status: Int32, output: String)
    case launchAgent(path: String, reason: String)
    case executableNotFound

    public var description: String {
        switch self {
        case .usage(let message):
            return message
        case .invalidEndpoint(let endpoint):
            return "The endpoint \(endpoint) is neither an https: URL of object storage nor "
                + "a file: URL of a directory"
        case .configuration(let path, let reason):
            return "Can't use the configuration \(path): \(reason)"
        case .graphNotConfigured(let directory):
            return "\(directory) is not a configured graph"
        case .noCredentials:
            return "No object storage credentials are stored; run "
                + "`graph-syncd set-credentials --access-key-id <id>`"
        case .emptySecret:
            return "No secret access key was given on standard input"
        case .keychain(let operation, let status):
            let message = SecCopyErrorMessageString(status, nil) as String? ?? "unknown error"
            return "Can't \(operation) in the Keychain: \(message) (OSStatus \(status))"
        case .launchctl(let arguments, let status, let output):
            let trimmed = output.trimmingCharacters(in: .whitespacesAndNewlines)
            return "launchctl \(arguments.joined(separator: " ")) failed with exit status "
                + "\(status)" + (trimmed.isEmpty ? "" : ": \(trimmed)")
        case .launchAgent(let path, let reason):
            return "Can't write the launch agent \(path): \(reason)"
        case .executableNotFound:
            return "Can't find the path of the graph-syncd executable"
        }
    }

    public var errorDescription: String? { description }
}
