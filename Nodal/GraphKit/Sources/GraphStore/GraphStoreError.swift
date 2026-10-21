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
        }
    }

    public var errorDescription: String? { description }
}
