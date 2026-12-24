import Foundation
import SQLite3

public enum GraphStoreError: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// A SQLite call failed; `code` is the (extended) SQLite result code.
    case sqlite(code: Int32, message: String, context: String)
    /// The directory has no `graph.sqlite3`, or only what an interrupted
    /// creation left.
    case notAGraph(URL)
    /// Creating a graph where one already exists.
    case alreadyExists(URL)
    /// The database's `user_version` is newer than this binary knows.
    case newerSchema(found: Int64, supported: Int64)
    case unexpectedSchema(found: Int64)
    case missingMetadata(key: String)
    case fileSystem(path: String, errno: Int32)
    /// `meta.maintenance` is set: clients may not write.
    case inMaintenance(Maintenance)
    /// `meta.maintenance` has a value this version does not know.
    case unknownMaintenance(String)

    public var description: String {
        switch self {
        case .sqlite(let code, let message, let context):
            let name = String(cString: sqlite3_errstr(code))
            return "Database error: \(name) (SQLite code \(code)): \(message), "
                + "while \(context.prefix(200))"
        case .notAGraph(let url):
            return "\(url.path) is not a SQLite graph: its graph.sqlite3 is missing or empty"
        case .alreadyExists(let url):
            return "A graph already exists at \(url.path)"
        case .newerSchema(let found, let supported):
            return "The database uses schema version \(found), newer than this "
                + "version understands (\(supported)); update the program (newer-database)"
        case .unexpectedSchema(let found):
            return "The database has an unexpected schema version (\(found))"
        case .missingMetadata(let key):
            return "The database is missing its \(key) setting"
        case .fileSystem(let path, let code):
            return "File system error at \(path): \(String(cString: strerror(code))) "
                + "(errno \(code))"
        case .inMaintenance(.rebuilding):
            return "The graph is being rebuilt; try again shortly "
                + "(graph-in-maintenance: rebuilding)"
        case .inMaintenance(.joining):
            return "This device is still reading the graph's history, and can change it "
                + "when that is done (graph-in-maintenance: joining)"
        case .inMaintenance(let what):
            return "The graph is being changed by the sync service (\(what.rawValue)); "
                + "try again shortly (graph-in-maintenance: \(what.rawValue))"
        case .unknownMaintenance(let what):
            return "The graph is in maintenance (\(what)) that this version does not "
                + "know; update the program"
        }
    }

    public var errorDescription: String? { description }
}
