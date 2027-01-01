import Darwin
import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// What only this device has of a graph, as far as its database tells. Whoever gives up the graph's
/// directory loses it. `SyncStatus.isEverythingSent` and `requestOwnRetirement` have to agree with it.
public struct OnlyHere: Sendable, Equatable {
    /// Another place, or another device id, makes an answer about this worthless.
    fileprivate var place: GraphPlace
    fileprivate var device: DeviceID
    /// Whether nothing was ever sent, or the graph isn't synced any more, so that the numbers tell nothing.
    public var isUnsynced: Bool
    fileprivate var unsentChanges = RangeSet<Int64>()
    fileprivate var missingChanges = RangeSet<Int64>()
    fileprivate var returnedFiles = Set<ContentHash>()
    public var unsent: Int { Self.count(unsentChanges) }
    /// How many changes the bucket lacks, although they were sent.
    public var missing: Int { Self.count(missingChanges) }
    /// How many files are here again that the bucket lacked.
    public var files: Int { returnedFiles.count }
    /// Whether a repair hasn't ended, so that the bucket can lack more.
    public var isRepairing = false
    /// Whether the log has lost changes, of which nothing says whether they were sent.
    public var hasLost = false

    public var isNothing: Bool {
        !isUnsynced && unsent == 0 && missing == 0 && files == 0 && !isRepairing && !hasLost
    }

    private static func count(_ changes: RangeSet<Int64>) -> Int {
        changes.ranges.reduce(0) { $0 + Int($1.upperBound - $1.lowerBound) }
    }

    /// Whether whoever gave up what there was then has given up all of this.
    public func isWithin(_ agreed: OnlyHere) -> Bool {
        (place, device) == (agreed.place, agreed.device) && isUnsynced == agreed.isUnsynced
            && unsentChanges.isSubset(of: agreed.unsentChanges)
            && missingChanges.isSubset(of: agreed.missingChanges)
            && returnedFiles.isSubset(of: agreed.returnedFiles)
            && (!isRepairing || agreed.isRepairing) && (!hasLost || agreed.hasLost)
    }
}

/// Removing a graph from this device (commands-and-configuration.md, Removing a graph from this device).
/// Whoever does it has the engine lock. Until the folder has its hidden name, all can be taken back, and
/// from then on it has to be finished.
extension LogStore {
    /// This reads the whole log, since the index of what isn't sent can be damaged.
    public func onlyHere() throws -> OnlyHere {
        try read {
            let state = try syncState()
            var here = OnlyHere(
                place: state.place, device: state.device,
                isUnsynced: state.mode != .synced || state.isFirstSyncPending)
            here.unsentChanges = try changes(where: isUnsentAnywhere())
            let missing = try tables.ranges(SyncStateKey.missingChanges)
            if !missing.isEmpty {
                here.missingChanges = try changes(where: "state <> 0").intersection(missing)
            }
            here.returnedFiles = try returnedFiles()
            here.isRepairing = state.repair != nil
            here.hasLost = try tables.lacksNumbers()
            return here
        }
    }

    /// A log can have a million, so this makes ranges of them in SQL.
    private func changes(where condition: String) throws -> RangeSet<Int64> {
        RangeSet(try db.rows(
            """
            SELECT min(n), max(n) FROM
              (SELECT n, n - row_number() OVER (ORDER BY n) AS start FROM change NOT INDEXED WHERE \(condition))
            GROUP BY start
            """
        ).map { $0.int(0)..<($0.int(1) + 1) })
    }

    /// Lets no program use the graph any more, unless more is only here than what the user has given up.
    /// A device that is still joining takes no edits anyway. It stays one that is joining, so that it
    /// still is if this is taken back.
    /// - Returns: what is only here now. If that isn't within `agreed`, nothing was changed.
    public func beginRemoval(givingUp agreed: OnlyHere) async throws -> OnlyHere {
        let here = try await transaction(by: .request, isFlushed: true) {
            let maintenance = try tables.maintenance()
            if let maintenance, maintenance != .joining { throw GraphStoreError.inMaintenance(maintenance) }
            let here = try onlyHere()
            if maintenance == nil, here.isWithin(agreed) { try tables.setMaintenance(.removing) }
            return here
        }
        announceChange()
        return here
    }

    /// Moves the graph's folder away, to the Trash, unless more is only here than what the user has given
    /// up. Nobody can write while `move` runs, and whoever has the graph open notices afterwards that it
    /// is gone (`checkInPlace`). So it needs no mark, which would stay in the folder that the user can
    /// put back.
    /// - Returns: what was only here, and where `move` has put the folder. Nil if nothing was done.
    public func moveAway(
        givingUp agreed: OnlyHere, _ move: @Sendable (URL) throws -> URL?
    ) async throws -> (here: OnlyHere, place: URL?)? {
        let folder = URL(filePath: realPath(directory.path), directoryHint: .isDirectory)
        var moved: (OnlyHere, URL?)?
        do {
            try await transaction(by: .request) {
                try checkInPlace()
                if let maintenance = try tables.maintenance(), maintenance != .joining {
                    throw GraphStoreError.inMaintenance(maintenance)
                }
                let here = try onlyHere()
                if here.isWithin(agreed) { moved = (here, try move(folder)) }
            }
        } catch LogStoreError.graphMoved where moved != nil {
            // The transaction has nothing to write, and notices it too.
        }
        return moved
    }

    /// Lets programs use the graph again, if its removal has begun and its folder still has its name.
    /// Only for whoever has the engine lock.
    /// - Returns: whether it had begun.
    @discardableResult
    public static func takeBackRemoval(at directory: URL) throws -> Bool {
        let db = try openDatabase(in: directory, create: false)
        guard try isBeingRemoved(db) else { return false }
        try db.immediateTransaction {
            try db.run("DELETE FROM meta WHERE key = 'maintenance' AND value = ?", [Maintenance.removing.rawValue])
        }
        return true
    }

    /// Whether the graph in a directory has the mark. False for anything that can't be opened.
    public static func isBeingRemoved(at directory: URL) -> Bool {
        guard isGraph(directory), let db = try? openDatabase(in: directory, create: false) else { return false }
        return (try? isBeingRemoved(db)) == true
    }

    private static func isBeingRemoved(_ db: SQLiteConnection) throws -> Bool {
        if try isEmpty(db) { return false }
        try checkVersion(db)
        return try LogTables(db: db, itemCap: .max).isBeingRemoved()
    }

    /// Gives the graph's folder a hidden name beside it, after `beginRemoval`. If that fails, the folder
    /// is where it was.
    public func hide() throws -> RemovedGraph {
        try checkInPlace()
        let removed = RemovedGraph(graph: try read { try tables.graphID() }, beside: directory)
        func rename(_ from: URL, _ to: URL) throws {
            if renamex_np(from.path, to.path, UInt32(RENAME_EXCL)) != 0 {
                throw GraphStoreError.fileSystem(path: from.path, errno: errno)
            }
        }
        try rename(directory, removed.directory)
        do {
            try DurableFile.flush([directory.deletingLastPathComponent()])
        } catch {
            try rename(removed.directory, directory)
            throw error
        }
        return removed
    }
}

/// The folder of a graph that is being deleted from this device. Its name has the graph's id and a
/// random part, so that no other folder has such a name by chance.
public struct RemovedGraph: Sendable, Equatable {
    public let graph: GraphID
    public let directory: URL

    private static let prefix = ".removed-"

    fileprivate init(graph: GraphID, beside directory: URL) {
        self.graph = graph
        let random = String(format: "%016llx", UInt64.random(in: 0 ... .max))
        self.directory = directory.deletingLastPathComponent()
            .appending(path: "\(Self.prefix)\(graph.hex)-\(random)", directoryHint: .isDirectory)
    }

    /// Nil if the folder isn't one by its name.
    init?(_ directory: URL) {
        let parts = directory.lastPathComponent.dropFirst(Self.prefix.count)
            .split(separator: "-", omittingEmptySubsequences: false)
        guard directory.lastPathComponent.hasPrefix(Self.prefix), parts.count == 2,
            let graph = GraphID(lowercaseHex: String(parts[0])),
            parts[1].utf8.count == 16, parts[1].utf8.allSatisfy("0123456789abcdef".utf8.contains)
        else { return nil }
        (self.graph, self.directory) = (graph, directory)
    }

    /// Those in a folder of graphs.
    public static func all(in folder: URL) -> [RemovedGraph] {
        ((try? FileManager.default.contentsOfDirectory(atPath: folder.path)) ?? []).sorted().compactMap {
            RemovedGraph(folder.appending(path: $0, directoryHint: .isDirectory))
        }
    }

    /// Deletes the folder with all that is in it. The database goes last, since only it shows that the
    /// folder may be deleted: a call after an interruption goes on with a folder that has one, and deletes
    /// one without it only if it is empty.
    public func delete() throws {
        guard Self.isFolder(directory) else {
            throw GraphStoreError.fileSystem(path: directory.path, errno: ENOTDIR)
        }
        if LogStore.isGraph(directory) {
            try checkMark()
            let manager = FileManager.default
            let database = ["-wal", "-shm", "-journal", ""].map { LogStore.databaseFileName + $0 }
            for name in try manager.contentsOfDirectory(atPath: directory.path) where !database.contains(name) {
                // of a link, only the link
                try manager.removeItem(at: directory.appending(path: name))
            }
            try DurableFile.flush([directory])
            // This can need space, which is there once the files are gone.
            try moveMarkToMainFile()
            for name in database where unlink(directory.appending(path: name).path) != 0 && errno != ENOENT {
                throw GraphStoreError.fileSystem(path: directory.appending(path: name).path, errno: errno)
            }
        }
        if rmdir(directory.path) != 0 {
            throw errno == ENOTEMPTY
                ? LogStoreError.notRemoved(directory)
                : GraphStoreError.fileSystem(path: directory.path, errno: errno)
        }
    }

    /// Throws unless the database is that of the graph, and has the mark. A graph that is joining has no mark
    /// of its removal, but nothing was ever edited in it, and only a removal gives it such a name.
    private func checkMark() throws {
        let db = try LogStore.openDatabase(in: directory, create: false)
        guard try !LogStore.isEmpty(db) else { throw LogStoreError.notRemoved(directory) }
        try LogStore.checkVersion(db)
        let tables = LogTables(db: db, itemCap: .max)
        guard try [.removing, .joining].contains(tables.maintenance()), try tables.graphID() == graph
        else { throw LogStoreError.notRemoved(directory) }
    }

    /// The database's main file is the last one to go.
    private func moveMarkToMainFile() throws {
        let db = try LogStore.openDatabase(in: directory, create: false)
        let end = ContinuousClock.now + .seconds(5)
        while try db.row("PRAGMA wal_checkpoint(TRUNCATE)")!.int(0) != 0 {
            guard .now < end else {
                throw GraphStoreError.sqlite(
                    code: 5 /* SQLITE_BUSY */, message: "database is locked", context: "wal_checkpoint")
            }
            usleep(5_000)
        }
    }

    /// Not one that a link leads to.
    private static func isFolder(_ url: URL) -> Bool {
        var status = stat()
        return lstat(url.path, &status) == 0 && status.st_mode & S_IFMT == S_IFDIR
    }
}
