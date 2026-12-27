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
    /// iCloud Drive would damage the database of a graph there.
    case inICloudDrive(URL)
    /// The database's `user_version` is newer than this binary knows.
    case newerSchema(found: Int64, supported: Int64)
    case unexpectedSchema(found: Int64)
    case missingMetadata(key: String)
    case fileSystem(path: String, errno: Int32)
    /// `meta.maintenance` is set: clients may not write.
    case inMaintenance(Maintenance)
    /// `meta.maintenance` has a value this version does not know.
    case unknownMaintenance(String)

    /// What a failure of SQLite is to the user. `ge` says the same (DAL/SQLite/Database.hs).
    private static func meaning(ofSQLiteCode code: Int32) -> String {
        switch code & 0xff {
        case SQLITE_BUSY:
            "the graph's database was in use by another program for more than 5 seconds; try again"
        case SQLITE_LOCKED: "the graph's database was in use; try again"
        case SQLITE_READONLY: "the graph's database can't be written"
        case SQLITE_PERM: "there is no permission to use the graph's database"
        case SQLITE_CANTOPEN: "the graph's database could not be opened"
        case SQLITE_IOERR:
            "reading or writing the graph's database failed, as it does when the disk is full"
        case SQLITE_CORRUPT: "the graph's database is damaged"
        case SQLITE_NOTADB: "the graph's graph.sqlite3 is not a database"
        case SQLITE_FULL: "the disk with the graph's database is full"
        default: "the graph's database failed"
        }
    }

    public var description: String {
        switch self {
        case .sqlite(let code, let message, let context):
            let name = String(cString: sqlite3_errstr(code))
            return "\(Self.meaning(ofSQLiteCode: code)) (sqlite-error \(code), \(name): \(message); "
                + "in \(context.prefix(200)))"
        case .notAGraph(let url):
            return "\(url.path) is not a SQLite graph: its graph.sqlite3 is missing or empty"
        case .alreadyExists(let url):
            return "A graph already exists at \(url.path)"
        case .inICloudDrive(let url):
            return "\(url.path) is in iCloud Drive, which would damage the graph's database "
                + "(target-in-icloud): choose another place"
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
