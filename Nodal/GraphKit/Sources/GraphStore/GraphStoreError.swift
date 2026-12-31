import CSQLite
import Foundation

public enum GraphStoreError: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// A SQLite call failed; `code` is the (extended) SQLite result code.
    case sqlite(code: Int32, message: String, context: String)
    /// The directory has no `graph.sqlite3`, or only what an interrupted
    /// creation left.
    case notAGraph(URL)
    /// The directory is a graph's, but its `graph.sqlite3` is gone.
    case databaseMissing(URL)
    /// Creating a graph where one already exists.
    case alreadyExists(URL)
    /// iCloud Drive would damage the database of a graph there.
    case inICloudDrive(URL)
    /// SQLite's WAL needs memory that programs share, which a network file system doesn't give.
    case onNetworkDrive(URL)
    /// The database's `user_version` is newer than this binary knows.
    case newerSchema(found: Int64, supported: Int64)
    case unexpectedSchema(found: Int64)
    case missingMetadata(key: String)
    case fileSystem(path: String, errno: Int32)
    /// `meta.maintenance` is set: clients may not write, and with `removing` not even read.
    case inMaintenance(Maintenance)
    /// `meta.maintenance` has a value this version does not know.
    case unknownMaintenance(String)

    /// What a failure of SQLite is to the user. `ge` says the same (DAL/SQLite/Database.hs).
    private static func meaning(ofSQLiteCode code: Int32) -> String {
        switch code & 0xff {
        case SQLITE_BUSY:
            "the graph's database was in use by another program for too long; try again"
        case SQLITE_LOCKED: "the graph's database was in use; try again"
        case SQLITE_READONLY:
            "the graph's database can't be written: its disk, its directory or its file can only "
                + "be read"
        case SQLITE_PERM: "there is no permission to use the graph's database"
        case SQLITE_CANTOPEN:
            "the graph's database could not be opened: its disk may be gone, or its directory or "
                + "file may not be read and written"
        case SQLITE_IOERR:
            "reading or writing the graph's database failed, as it does when the disk is full, "
                + "failing or gone"
        // No program stores a value that SQLite finds too long to read.
        case SQLITE_CORRUPT, SQLITE_TOOBIG: "the graph's database is damaged; keep it"
        case SQLITE_NOTADB: "the graph's graph.sqlite3 is not a database; keep it"
        case SQLITE_FULL:
            "the disk with the graph's database is full, so this wasn't saved; free some space "
                + "and try again"
        default: "the graph's database failed"
        }
    }

    /// The app has other words for it (SyncAdvice).
    package static let adviceOnDamage = "ge <dir> -e fsck says what helps, such as ge sync rebuild "
        + "<dir>, which keeps what was edited since the last backup"

    /// The error where a text goes on with what helps.
    package var withoutAdvice: String {
        description.replacing(". \(Self.adviceOnDamage)", with: "")
    }

    public var description: String {
        switch self {
        case .sqlite(let code, let message, _):
            let isDamage = [SQLITE_CORRUPT, SQLITE_TOOBIG, SQLITE_NOTADB].contains(code & 0xff)
            // The statement is in the system's log (SQLiteConnection).
            return "\(Self.meaning(ofSQLiteCode: code))\(isDamage ? ". \(Self.adviceOnDamage)" : "") "
                + "(\(code & 0xff == SQLITE_FULL ? "disk-full, " : "")sqlite-error \(code): \(message))"
        case .notAGraph(let url):
            return "\(url.path) is not a SQLite graph: its graph.sqlite3 is missing or empty"
        case .databaseMissing(let url):
            // `ge` says the same (DAL/SQLite/Database.hs).
            return "The graph at \(url.path) can't be opened: its database, graph.sqlite3, is missing "
                + "(database-missing). Nothing was written. Put the whole directory back from a "
                + "backup, not only that file. Or, if the graph is synced, join it again in a new "
                + "directory. Keep this one until all is there again, since it can hold files that "
                + "are nowhere else"
        case .alreadyExists(let url):
            return "A graph already exists at \(url.path)"
        case .inICloudDrive(let url):
            return "\(url.path) is in iCloud Drive, which would damage the graph's database "
                + "(target-in-icloud): choose another place"
        case .onNetworkDrive(let url):
            return "\(url.path) is on a network drive, which could damage the graph's database "
                + "(target-on-network-drive): choose another place"
        case .newerSchema(let found, let supported):
            return "The database uses schema version \(found), newer than this "
                + "version understands (\(supported)); update the program (newer-database)"
        case .unexpectedSchema(let found):
            return "The database has an unexpected schema version (\(found))"
        case .missingMetadata(let key):
            return "The database is missing its \(key) setting"
        case .fileSystem(let path, let code):
            return "can't use \(path): \(systemReason(code))"
        case .inMaintenance(.rebuilding):
            return "The graph is being rebuilt; try again shortly "
                + "(graph-in-maintenance: rebuilding)"
        case .inMaintenance(.joining):
            return "This device is still reading the graph's history, and can change it "
                + "when that is done (graph-in-maintenance: joining)"
        case .inMaintenance(.removing):
            return "The graph is being removed from this device by a newer version of the program, "
                + "which has to finish that; this version can't (graph-in-maintenance: removing)"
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
