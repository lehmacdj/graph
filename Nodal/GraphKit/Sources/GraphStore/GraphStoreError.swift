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
    /// A database of docs/storage-sync-next, which `LogStore` opens.
    case newDesign
    case missingMetadata(key: String)
    /// A synced-mode operation was requested on a local graph.
    case notSynced
    case alreadySynced
    case malformedOperation(String)
    case blobHashMismatch(expected: BlobHash, actual: BlobHash)
    case blobNotFound(BlobHash)
    case fileSystem(path: String, errno: Int32)
    /// Waiting for a wanted blob timed out, or the engine recorded an error.
    case blobFetchFailed(BlobHash, reason: String)
    /// A client needs the sync engine, but no process holds the engine lock.
    case syncEngineNotRunning
    /// `meta.maintenance` is set: clients may not write.
    case inMaintenance(Maintenance)
    /// `meta.maintenance` has a value this version does not know.
    case unknownMaintenance(String)
    /// A node field that is not a NID (12 base62 characters).
    case invalidNodeID(String)
    /// A label containing U+0000.
    case invalidLabel(String)
    /// A transaction whose operation would be larger than 64 MiB.
    case operationTooLarge(bytes: Int)
    /// The identifier of this machine for the copy marker could not be read
    /// (iOS: the Keychain item; `status` is the `OSStatus`).
    case machineIdentifierUnavailable(status: Int32)
    /// Another program gave the database a new device id while the engine
    /// worked under the old one.
    case identityChanged(from: DeviceID, to: DeviceID)
    /// A copy must take a new device id, but one of its own operations not
    /// yet uploaded can't be renumbered (a newer format, or invalid).
    case ownOperationUnreadable(seq: UInt64, reason: String)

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
        case .newDesign:
            return "This graph uses the new storage format, which this program can't open yet "
                + "(new-storage-format)"
        case .missingMetadata(let key):
            return "The database is missing its \(key) setting"
        case .notSynced:
            return "The graph is not synced"
        case .alreadySynced:
            return "The graph is already synced"
        case .malformedOperation(let message):
            return "Received a malformed operation: \(message)"
        case .blobHashMismatch(let expected, let actual):
            return "Blob content does not match its name: expected \(expected.hex), "
                + "got \(actual.hex)"
        case .blobNotFound(let hash):
            return "The data \(hash.hex) is not downloaded"
        case .fileSystem(let path, let code):
            return "File system error at \(path): \(String(cString: strerror(code))) "
                + "(errno \(code))"
        case .blobFetchFailed(let hash, let reason):
            return "Can't download the data \(hash.hex): \(reason)"
        case .syncEngineNotRunning:
            return "Can't download the data: the sync service isn't running"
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
        case .operationTooLarge(let bytes):
            return "The change is too large to sync: its operation would be \(bytes) bytes, "
                + "more than 64 MiB"
        case .machineIdentifierUnavailable(let status):
            return "Can't read this device's identifier from the Keychain "
                + "(OSStatus \(status)); unlock the device and try again"
        case .identityChanged(let old, let new):
            return "Another program gave this database a new device id (\(new.hex), "
                + "replacing \(old.hex)) while the sync engine was working; it starts "
                + "again under the new id"
        case .ownOperationUnreadable(let seq, let reason):
            return "This database is a copy of another one and must take a new device id "
                + "before it is written to, but its own operation \(seq) can't be renumbered: "
                + "\(reason); update the program to write to this graph "
                + "(own-operation-unreadable)"
        }
    }

    public var errorDescription: String? { description }
}
