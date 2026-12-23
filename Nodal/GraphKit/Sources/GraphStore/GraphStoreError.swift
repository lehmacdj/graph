import Foundation
import SQLite3

public enum GraphStoreError: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// A SQLite call failed; `code` is the (extended) SQLite result code.
    case sqlite(code: Int32, message: String, context: String)
    /// The directory has no `graph.sqlite3`.
    case notAGraph(URL)
    /// Creating a graph where one already exists.
    case alreadyExists(URL)
    /// The database's `user_version` is newer than this binary knows.
    case newerSchema(found: Int64, supported: Int64)
    case unexpectedSchema(found: Int64)
    case missingMetadata(key: String)
    /// The removed prototype of syncing synced the graph.
    case prototypeSyncedGraph(URL)
    case blobHashMismatch(expected: BlobHash, actual: BlobHash)
    case blobNotFound(BlobHash)
    case fileSystem(path: String, errno: Int32)
    /// `meta.maintenance` is set: clients may not write.
    case inMaintenance(Maintenance)
    /// `meta.maintenance` has a value this version does not know.
    case unknownMaintenance(String)
    /// A node field that is not a NID (12 base62 characters).
    case invalidNodeID(String)
    /// A label containing U+0000.
    case invalidLabel(String)
    /// The identifier of this machine for the copy marker could not be read
    /// (iOS: the Keychain item; `status` is the `OSStatus`).
    case machineIdentifierUnavailable(status: Int32)

    public var description: String {
        switch self {
        case .sqlite(let code, let message, let context):
            let name = String(cString: sqlite3_errstr(code))
            return "Database error: \(name) (SQLite code \(code)): \(message), "
                + "while \(context.prefix(200))"
        case .notAGraph(let url):
            return "\(url.path) is not a SQLite graph (it has no graph.sqlite3)"
        case .alreadyExists(let url):
            return "A graph already exists at \(url.path)"
        case .newerSchema(let found, let supported):
            return "The database uses schema version \(found), newer than this "
                + "version understands (\(supported)); update the program"
        case .unexpectedSchema(let found):
            return "The database has an unexpected schema version (\(found))"
        case .missingMetadata(let key):
            return "The database is missing its \(key) setting"
        case .prototypeSyncedGraph(let url):
            return "The graph at \(url.path) was synced by the prototype of syncing, which was "
                + "removed; this version can't open it (prototype-synced-graph)"
        case .blobHashMismatch(let expected, let actual):
            return "Blob content does not match its name: expected \(expected.hex), "
                + "got \(actual.hex)"
        case .blobNotFound(let hash):
            return "The data \(hash.hex) isn't on this device (blob-not-downloaded)"
        case .fileSystem(let path, let code):
            return "File system error at \(path): \(String(cString: strerror(code))) "
                + "(errno \(code))"
        case .inMaintenance(.rebuilding):
            return "The graph is being rebuilt from the remote; try again shortly "
                + "(graph-in-maintenance: rebuilding)"
        case .inMaintenance(let what):
            return "The graph is being changed by the sync service (\(what.rawValue)); "
                + "try again shortly (graph-in-maintenance: \(what.rawValue))"
        case .unknownMaintenance(let what):
            return "The graph is in maintenance (\(what)) that this version does not "
                + "know; update the program"
        case .invalidNodeID(let text):
            return "\(text.debugDescription) is not a node id (12 characters 0-9, A-Z, a-z)"
        case .invalidLabel(let text):
            return "The label \(text.debugDescription) contains the character U+0000, "
                + "which labels may not contain"
        case .machineIdentifierUnavailable(let status):
            return "Can't read this device's identifier from the Keychain "
                + "(OSStatus \(status)); unlock the device and try again"
        }
    }

    public var errorDescription: String? { description }
}
