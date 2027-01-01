import Foundation
import GraphStore

/// How a rebuild leaves the graph that it can't finish, and how what is in it can be kept.
public struct RebuildRefusal: Equatable, Sendable, CustomStringConvertible {
    let directory: String
    /// Whether the tables are empty or incomplete already.
    let isUnfinished: Bool
    /// Whether nothing but another copy of the graph helps, as opposed to an update of the
    /// program, say, or free space.
    let isDamage: Bool
    /// Whether the log has lost a change, of which the tables may still have something.
    let hasLostChanges: Bool
    let isSynced: Bool
    /// Whether the engine can read the database, so that a repair of the bucket can send something.
    let canSync: Bool
    /// Whether no rebuild was tried, since the graph can't even be opened.
    var isClosed = false

    public var description: String {
        let state = isClosed ? "The graph can't be opened" : isUnfinished
            ? "This graph is only partly rebuilt from its log. It can be read, but is incomplete, "
                + "and can't be changed until a rebuild succeeds. That failed now"
            : "The graph wasn't rebuilt, and is as it was before"
        let keep = "\(state). Keep the directory \(directory)"
        if !isDamage { return keep }
        let command = shellCommand(
            "ge sync rebuild", shellQuoted(directory), "--into", shellQuoted("\(directory)-rebuilt"))
        return keep + (hasLostChanges ? ": it may still show what its log has lost. " : ". ")
            + "Nothing repairs the damage in place, and a backup lacks what was edited since it was "
            + "made. \(command) \(Self.newGraph)" + (isSynced ? ". \(syncing)" : "")
    }

    /// What the command does for any graph, also where no engine can run.
    package static let newGraph =
        "makes a new graph of all that can still be read, and says how to go on, also if that is "
        + "nothing"

    private var syncing: String {
        (canSync
            ? "If the sync service still syncs this graph, "
                + "\(shellCommand("ge sync repair", shellQuoted(directory))) is shorter: it sends "
                + "what only this device has, as far as it finds it and can read it. " : "")
            + "The graph can also be joined again beside it, under another name, but that lacks what "
            + "isn't uploaded"
    }
}

extension LogStoreError {
    /// For a rebuild of a graph that can't be opened, or fails before it begins, since pages of its
    /// database are damaged, or tables or settings are gone. Other errors stay as they are.
    /// - Parameter isClosed: see `RebuildRefusal`.
    public static func refusedRebuild(
        of directory: String, isSynced: Bool = false, isClosed: Bool = false, because error: any Error
    ) -> any Error {
        guard let reason = damage(shownBy: error) else { return error }
        return rebuildRefused(
            because: reason,
            RebuildRefusal(
                directory: directory, isUnfinished: false, isDamage: true, hasLostChanges: false,
                isSynced: isSynced, canSync: false, isClosed: isClosed))
    }

    /// What is wrong if pages of a database are damaged, or tables or settings are gone. Nil for other
    /// errors.
    public static func damage(shownBy error: any Error) -> String? {
        switch error {
        case GraphStoreError.sqlite(let code, _, _)
            where [1 /* SQLITE_ERROR */, 11 /* SQLITE_CORRUPT */, 26 /* SQLITE_NOTADB */]
            .contains(code & 0xff):
            (error as? GraphStoreError)?.withoutAdvice
        case GraphStoreError.missingMetadata(let key): "\(missingSetting(key))"
        default: nil
        }
    }

    static func missingSetting(_ key: String) -> LogStoreError {
        .damagedDatabase("its setting \(key) is missing or isn't valid", code: "invalid-row")
    }
}
