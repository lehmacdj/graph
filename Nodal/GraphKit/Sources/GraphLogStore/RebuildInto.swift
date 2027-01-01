import Darwin
import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// A graph that was made from what can be read of another one's log.
public struct RebuiltGraph: Sendable {
    /// A file that isn't in the new graph, or a directory of them.
    public struct LostFile: Sendable, Equatable {
        public var path: String
        public var reason: String
    }

    public var graph: GraphID
    public enum SourceOfID: Sendable { case database, caller, new }
    /// Where the graph's id is from: the old database, or whoever asked, or it is another one,
    /// since nothing says it.
    public var idIsFrom = SourceOfID.database
    /// The id that `graph` isn't, if the old database and whoever asked name different ones.
    public var otherGraph: GraphID?
    public var changes = 0
    public var losses = LogLosses()
    public var files = 0
    public var lostFiles: [LostFile] = []
    /// How many files the graph names that weren't on this device, and that the bucket should
    /// have.
    public var filesElsewhere = 0
    /// Whether another program may have written into the old database while this read it.
    public var isOutdated = false

    // What the old database says of itself. Nil if it doesn't.
    public var mode: LogStore.Mode?
    public var remote: SyncRemote?
    /// Nil also if it is retired.
    public var device: DeviceID?
    /// Whether it was still reading the graph's history.
    public var wasJoining = false
    /// Whether no engine has begun to upload it, so that the bucket has nothing of it.
    public var isBeforeFirstSync = false

    /// Whether everything that the old directory should have had is in the new one,
    /// and it is certain which graph it is.
    public var isWhole: Bool {
        losses.isEmpty && lostFiles.isEmpty && !isOutdated && otherGraph == nil
    }
}

/// Why no graph was made of another one's log. Nothing was changed, but for `mayNotLast`.
public enum RebuildIntoError: Error, Equatable, CustomStringConvertible, LocalizedError {
    case targetExists(URL)
    case noParent(URL)
    case targetInSource(URL, source: URL)
    case targetNotWritable(URL, errno: Int32)
    /// The database is damaged where nothing else can be read without it.
    case logUnreadable(URL, reason: String)
    /// The new graph is there, but its name may not be on stable storage.
    case mayNotLast(URL, source: URL, reason: GraphStoreError)
    /// SQLite can't make the files that it needs beside a database, also to read it.
    case graphNotReadable(URL, reason: String)
    case notEnoughSpace(URL, needed: Int64, available: Int64)

    /// Where more is said of what a page of the database took along.
    public static let sectionOfDocumentation =
        "“Getting more out of a damaged log” in cli/docs/sqlite-graphs.md"

    public var description: String {
        switch self {
        case .targetExists(let target):
            "There is something at \(target.path) already (target-exists): the new graph can only be "
                + "where nothing is, not even an empty directory. Choose another name"
        case .noParent(let parent):
            "There is no directory \(parent.path) to make the graph in (no-parent-directory)"
        case .targetInSource(let target, let source):
            "\(target.path) is inside the graph at \(source.path) (target-inside-source). The new "
                + "graph has to be apart from it: choose another place"
        case .targetNotWritable(let target, let code):
            "The graph can't be made at \(target.path) (target-not-writable): \(systemReason(code))"
        case .mayNotLast(let target, let source, let reason):
            "The new graph is at \(target.path), but it may not survive a power failure, since its "
                + "name couldn't be flushed to the disk: \(reason.description). Keep the directory "
                + "\(source.path), and make another new graph in another place"
        case .logUnreadable(let source, let reason):
            "Nothing of the log of \(source.path) can be read, so no graph was made of it: \(reason). "
                + "Keep that directory. \(Self.sectionOfDocumentation) says how SQLite's own program "
                + "may still get something out. A backup lacks what was edited since it was made, and "
                + "if the graph is synced, what ge sync join receives lacks what isn't uploaded "
                + "(log-unreadable)"
        case .graphNotReadable(let source, let reason):
            "The graph can't be read: unless another program has it open, its directory "
                + "\(source.path) has to be writable, and its disk needs some free space, since SQLite "
                + "makes files there. The reason: \(reason) (graph-not-readable)"
        case .notEnoughSpace(let target, let needed, let available):
            "The new graph needs about \(LogStoreError.size(needed)) of free space at \(target.path), "
                + "and the disk has \(LogStoreError.size(available)). Nothing was made "
                + "(not-enough-space)"
        }
    }

    public var errorDescription: String? { description }
}

/// Making a new graph from the log of one that no rebuild in place can cure
/// (docs/storage-sync/rebuilding-and-recovery.md, Rebuilding).
extension LogStore {
    /// Makes a local graph at `target` with everything that can be read of the graph at `source`.
    /// This only reads the source, which others may use meanwhile. The new graph is built beside
    /// its place and moved there when it is complete, so whatever stops this leaves no graph
    /// there.
    /// - Parameter known: the id of the graph, in case its database doesn't say it.
    /// - Parameter onWarning: called with what a killed call for the same target has left.
    /// - Parameter onBegin: called once nothing refuses it any more.
    public static func rebuild(
        _ source: URL, into target: URL, graph known: GraphID? = nil, options: Options,
        onWarning: (String) -> Void = { _ in }, onBegin: () -> Void = {}
    ) async throws -> RebuiltGraph {
        let place = try NewGraphPlace(target, source: source)
        try options.places.check(target)
        place.leftovers.forEach(onWarning)
        guard isGraph(source) else { throw GraphStoreError.notAGraph(source) }
        let original = databaseFile(in: source)
        let log = try readableLog(of: source, options)
        let clones = place.canClone(from: source)
        let blobs = ContentStore(root: source.appending(path: "blobs"))
        let listing = blobs.listing()
        let needed = try log.size + 12 * log.largestChange()
            + (clones ? 0 : listing.files.reduce(0) { $0 + blobs.sizeOfFile($1) })
        if let available = options.availableSpace(place.parent), available < needed {
            throw RebuildIntoError.notEnoughSpace(target, needed: needed, available: available)
        }
        onBegin()

        // Programs give random ids. This one is what a disk gives for what it has lost.
        let recorded = log.graph.flatMap { $0.bytes.allSatisfy { $0 == 0 } ? nil : $0 }
        var new = RebuiltGraph(graph: recorded ?? known ?? .random())
        if recorded == nil { new.idIsFrom = known == nil ? .new : .caller }
        if let known, let named = log.graph, named != known {
            new.otherGraph = recorded == nil ? named : known
        }
        (new.mode, new.remote, new.wasJoining) = (log.mode, log.remote, log.isJoining)
        new.isBeforeFirstSync = log.isBeforeFirstSync
        new.device = log.isRetired ? nil : log.device
        let building = try place.makeDirectory()
        do {
            let found = try await fill(building, graph: new.graph, from: log, options)
            (new.changes, new.losses) = (found.count, found.losses)
            if new.changes == 0, !new.losses.isEmpty {
                throw RebuildIntoError.logUnreadable(source, reason: new.losses.count == 0
                    ? "no list of its changes can be read"
                    : "none of its \(new.losses.count) changes is whole")
            }
            // A file is stored before the change that names it and isn't deleted, so all that these
            // changes name are there by now, if they ever were.
            let copies = ContentStore(root: building.appending(path: "blobs"))
            (new.files, new.lostFiles) = try copies.takeFiles(of: blobs)
            let said = Set(new.lostFiles.map(\.path))
            for (file, isOnlyHere) in found.files where !copies.contains(file) {
                let path = blobs.url(for: file)
                let isSaid = [path, path.deletingLastPathComponent(), blobs.root]
                    .contains { said.contains($0.path) }
                if isSaid { continue }
                let isMissing = log.missingFiles.contains(file)
                if !isOnlyHere, !isMissing {
                    new.filesElsewhere += 1
                    continue
                }
                let why =
                    if new.mode == .local { "a graph that isn't synced can't get it from anywhere" }
                    else if isMissing { "the bucket lacked it too when this device last looked" }
                    else { "it may not be uploaded" }
                new.lostFiles.append(.init(
                    path: path.path, reason: "it is missing, and \(why) (blob-missing)"))
            }
            new.lostFiles.sort { $0.path < $1.path }
            // The files were read by their path, and the database from the file that was open.
            guard databaseFile(in: source) == original else {
                throw LogStoreError.graphMoved(source)
            }
            new.isOutdated = log.isChangedMeanwhile()
            // To refuse a graph that has lost something, rather than to go on without that, throw
            // here unless `new.isWhole`.
            try DurableFile.flush([building.appending(path: "blobs"), building])
            try Task.checkCancellation()
            try place.move(building)
        } catch {
            try? FileManager.default.removeItem(at: building)
            throw error
        }
        return new
    }

    /// When this returns, the database is closed, and all of it is in its file.
    private static func fill(
        _ directory: URL, graph: GraphID, from log: DamagedLog, _ options: Options
    ) async throws -> (count: Int, files: [ContentHash: Bool], losses: LogLosses) {
        try await create(at: directory, graph: graph, options: options).takeChanges(of: log)
    }

    private static func readableLog(of source: URL, _ options: Options) throws -> DamagedLog {
        do {
            return try DamagedLog(of: source, itemCap: options.itemCap)
        } catch let error as GraphStoreError {
            switch error {
            case .sqlite(let code, _, _) where [8, 14, 13].contains(code & 0xff):
                // SQLITE_READONLY, SQLITE_CANTOPEN and SQLITE_FULL
                throw RebuildIntoError.graphNotReadable(source, reason: error.description)
            case .sqlite(let code, _, _) where [1, 10, 11, 26].contains(code & 0xff):
                // SQLITE_ERROR, SQLITE_IOERR, SQLITE_CORRUPT and SQLITE_NOTADB
                throw RebuildIntoError.logUnreadable(source, reason: error.withoutAdvice)
            case .unexpectedSchema:
                throw RebuildIntoError.logUnreadable(source, reason: error.description)
            default: throw error
            }
        }
    }
}

/// Where a new graph is to be. `ge` has the same rules for its imports and backups
/// (DAL/Log/NewGraph.hs).
private struct NewGraphPlace {
    let target: URL
    let parent: URL
    private let source: URL
    /// Whoever finds such a directory after a loss of power knows from its name what it is.
    private var prefix: String { ".\(target.lastPathComponent).rebuilding" }

    /// Throws if nothing can be made there.
    init(_ target: URL, source: URL) throws {
        (self.target, self.source) = (target, source)
        parent = target.deletingLastPathComponent()
        try checkNothingIsThere()
        var isDirectory: ObjCBool = false
        guard FileManager.default.fileExists(atPath: parent.path, isDirectory: &isDirectory),
            isDirectory.boolValue
        else { throw RebuildIntoError.noParent(parent) }
        var above = realPath(parent.path)
        while let file = FileID(above) {
            if file == FileID(source.path) {
                throw RebuildIntoError.targetInSource(target, source: source)
            }
            if above == "/" { break }
            above = (above as NSString).deletingLastPathComponent
        }
        guard access(parent.path, W_OK | X_OK) == 0 else {
            throw RebuildIntoError.targetNotWritable(target, errno: errno)
        }
    }

    private func checkNothingIsThere() throws(RebuildIntoError) {
        var status = stat()
        if lstat(target.path, &status) == 0 { throw .targetExists(target) }
    }

    /// What to say of directories that a killed program has left.
    var leftovers: [String] {
        let names = (try? FileManager.default.contentsOfDirectory(atPath: parent.path)) ?? []
        return names.sorted().filter {
            $0.hasPrefix(prefix) && $0.dropFirst(prefix.count).allSatisfy(\.isNumber)
        }.map {
            "\(parent.appending(path: $0).path) is left from a rebuild that was killed, unless one into "
                + "the same place is running now (unfinished-rebuild). Nothing uses it, so you can "
                + "delete it"
        }
    }

    /// Whether files there can share the space of the graph's.
    func canClone(from source: URL) -> Bool {
        var (here, there) = (stat(), stat())
        return stat(parent.path, &here) == 0
            && stat(source.appending(path: "blobs").path, &there) == 0 && here.st_dev == there.st_dev
            && (try? parent.resourceValues(forKeys: [.volumeSupportsFileCloningKey]))?
                .volumeSupportsFileCloning == true
    }

    /// A directory beside the target, which only those may use who may use the old graph.
    func makeDirectory() throws -> URL {
        var status = stat()
        guard stat(source.path, &status) == 0 else {
            throw GraphStoreError.fileSystem(path: source.path, errno: errno)
        }
        let new = parent.appending(path: "\(prefix)\(UInt32.random(in: 0 ... .max))")
        let mode = status.st_mode & 0o777 | 0o700
        guard mkdir(new.path, 0o700) == 0, chmod(new.path, mode) == 0 else {
            throw RebuildIntoError.targetNotWritable(target, errno: errno)
        }
        return new
    }

    func move(_ new: URL) throws {
        if renamex_np(new.path, target.path, UInt32(RENAME_EXCL)) != 0 {
            let code = errno
            try checkNothingIsThere()
            // Not every file system can refuse to replace what is there. But a rename replaces only
            // an empty directory, so this makes one for it.
            guard code == ENOTSUP, mkdir(target.path, 0o700) == 0,
                rename(new.path, target.path) == 0
            else {
                throw RebuildIntoError.targetNotWritable(target, errno: code == ENOTSUP ? errno : code)
            }
        }
        do {
            try DurableFile.flush([parent])
        } catch {
            throw RebuildIntoError.mayNotLast(target, source: source, reason: error)
        }
    }
}

extension ContentStore {
    /// The blobs that have a file, and what can't be listed, with the reasons.
    fileprivate func listing() -> (files: [ContentHash], unreadable: [RebuiltGraph.LostFile]) {
        var (files, unreadable): ([ContentHash], [RebuiltGraph.LostFile]) = ([], [])
        func names(in directory: URL) -> [String] {
            do {
                return try FileManager.default.contentsOfDirectory(atPath: directory.path).sorted()
            } catch {
                let code = ((error as NSError).userInfo[NSUnderlyingErrorKey] as? NSError)?.code
                if code != Int(ENOENT) {
                    unreadable.append(.init(
                        path: directory.path,
                        reason: code.map { systemReason(Int32($0)) } ?? describe(error)))
                }
                return []
            }
        }
        for folder in names(in: root) where folder.count == 2 && Data(hex: folder) != nil {
            for name in names(in: root.appending(path: folder)) where name.hasPrefix(folder) {
                if let hash = ContentHash(lowercaseHex: name) { files.append(hash) }
            }
        }
        return (files, unreadable)
    }

    fileprivate func sizeOfFile(_ hash: ContentHash) -> Int64 {
        var status = stat()
        return stat(url(for: hash).path, &status) == 0 ? Int64(status.st_size) : 0
    }

    /// Takes all files of another store that are whole. Nobody else uses this one yet. The next
    /// full flush makes them and their names durable, but for the folders' names in this store.
    /// - Returns: how many, and the others with the reasons.
    fileprivate func takeFiles(
        of other: ContentStore
    ) throws -> (count: Int, lost: [RebuiltGraph.LostFile]) {
        var (count, (files, lost)) = (0, other.listing())
        var folders: Set<URL> = []
        for file in files {
            try Task.checkCancellation()
            if let reason = try take(file, of: other) {
                lost.append(.init(path: other.url(for: file).path, reason: reason))
            } else {
                count += 1
                folders.insert(url(for: file).deletingLastPathComponent())
            }
        }
        for folder in folders { try LocalFile(folder.path, O_RDONLY).sync() }
        return (count, lost)
    }

    /// - Returns: why it can't be read. Whatever else fails is thrown.
    private func take(_ hash: ContentHash, of other: ContentStore) throws -> String? {
        let (from, to) = (realPath(other.url(for: hash).path), url(for: hash))
        var status = stat()
        guard stat(from, &status) == 0 else { return systemReason(errno) }
        // Reading a pipe could wait for ever.
        guard status.st_mode & S_IFMT == S_IFREG else { return "it is no regular file (blob-damaged)" }
        do {
            _ = try LocalFile(from, O_RDONLY)
        } catch .fileSystem(_, let code) where [EACCES, EPERM, EIO].contains(code) {
            return systemReason(code)
        }
        try Self.makeDirectory(to.deletingLastPathComponent())
        guard copyfile(from, to.path, nil, copyfile_flags_t(COPYFILE_CLONE)) == 0 else {
            let code = errno
            unlink(to.path)
            if code == EIO { return systemReason(code) }
            throw GraphStoreError.fileSystem(path: to.path, errno: code)
        }
        // The new graph's first repair finds out what the bucket has.
        try? setBackupMark?(to, false)
        do {
            if try isIntact(hash) {
                try LocalFile(to.path, O_RDONLY).sync()
                return nil
            }
        } catch GraphStoreError.fileSystem(_, EIO) {
            unlink(to.path)
            return systemReason(EIO)
        }
        unlink(to.path)
        return "it is damaged: it doesn't hold what its name says (blob-damaged)"
    }
}
