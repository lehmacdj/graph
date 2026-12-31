import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore

/// Making a new graph beside a damaged one: its place, its files, and what stops it
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Rebuilding). DamagedLogTests are about
/// what is read of the log.
@Suite struct RebuildIntoTests {
    let scratch: Scratch
    var root: URL { scratch.root }
    var target: URL { root.appending(path: "new") }

    init() throws { scratch = try Scratch() }

    /// A graph with a file for each of these contents, and a node more.
    private func graph(_ contents: [String] = ["a", "b"]) async throws -> LogStore {
        let store = try scratch.store("old")
        for (n, content) in contents.enumerated() {
            let file = try store.blobs.store(Data(content.utf8))
            try await store.write { try $0.setData(file, of: node(n)) }
        }
        try await store.write { try $0.addNode(node(100)) }
        return store
    }

    private func hash(_ content: String) -> ContentHash { ContentHash(of: Data(content.utf8)) }

    private func file(_ content: String) -> URL {
        ContentStore(root: root.appending(path: "old/blobs")).url(for: hash(content))
    }

    /// Everything in a directory, with what a file holds. SQLite may leave an empty WAL and its
    /// index beside a database that was only read.
    private func content(of directory: URL) throws -> [String: Data] {
        var files: [String: Data] = [:]
        for name in try FileManager.default.subpathsOfDirectory(atPath: directory.path)
        where !name.hasSuffix("-shm") {
            let data = (try? Data(contentsOf: directory.appending(path: name))) ?? Data()
            if !(name.hasSuffix("-wal") && data.isEmpty) { files[name] = data }
        }
        return files
    }

    private func hiddenDirectories() throws -> [String] {
        try FileManager.default.contentsOfDirectory(atPath: root.path).filter { $0.hasPrefix(".") }
    }

    private func rebuild(
        into target: URL? = nil, options: LogStore.Options? = nil,
        onWarning: (String) -> Void = { _ in }, onBegin: () -> Void = {}
    ) async throws -> RebuiltGraph {
        let old = root.appending(path: "old")
        let before = try content(of: old)
        let new = await Result {
            try await LogStore.rebuild(
                old, into: target ?? self.target, options: options ?? scratch.options,
                onWarning: onWarning, onBegin: onBegin)
        }
        #expect(try content(of: old) == before)
        return try new.get()
    }

    @Test func takesAllThatIsThere() async throws {
        let old = try await graph()
        // One that no change names, as an edit that was interrupted leaves it. It may be wanted.
        _ = try old.blobs.store(Data("c".utf8))
        try Data().write(to: old.blobs.root.appending(path: ".tmp-1"))
        chmod(old.directory.path, 0o750)
        let made = try await rebuild()
        #expect(made.isWhole && made.changes == 3 && made.files == 3 && made.filesElsewhere == 0)
        #expect(made.graph == testGraph && made.idIsFrom == .database && made.mode == .local)
        #expect(try await made.device == old.deviceID())

        #expect(try hiddenDirectories() == [])
        var status = stat()
        #expect(stat(target.path, &status) == 0 && status.st_mode & 0o777 == 0o750)
        let files = try content(of: target)
        #expect(Set(files.keys.filter { $0.hasPrefix("blobs/") && $0.count > 10 })
            == Set(["a", "b", "c"].map { "blobs/\(hash($0).hex.prefix(2))/\(hash($0).hex)" }))
        #expect(files["graph.sqlite3-wal"] == nil)
        let new = try LogStore(at: target, options: scratch.options)
        #expect(try await new.state() == old.state())
        for content in ["a", "b"] {
            #expect(try new.blobs.read(hash(content)) == Data(content.utf8))
        }
        // It is another device of the graph, which nothing keeps from being edited.
        #expect(try await new.deviceID() != old.deviceID())
        try await new.write { try $0.addNode(node(101)) }
    }

    /// How a file can be lost, and what is said of it.
    static let losses: [(damage: @Sendable (URL) throws -> Void, reason: String)] = [
        ({ try Data("x".utf8).write(to: $0) }, "(blob-damaged)"),
        ({ try Data().write(to: $0) }, "(blob-damaged)"),
        ({ try FileManager.default.removeItem(at: $0) }, "(blob-missing)"),
        ({ chmod($0.path, 0) }, "there is no permission for it (errno 13)"),
        ({
            try FileManager.default.removeItem(at: $0)
            mkfifo($0.path, 0o600)
        }, "(blob-damaged)"),
        ({
            try FileManager.default.removeItem(at: $0)
            try FileManager.default.createDirectory(at: $0, withIntermediateDirectories: false)
        }, "(blob-damaged)"),
        ({
            try FileManager.default.removeItem(at: $0)
            symlink("nowhere", $0.path)
        }, "it isn't there (errno 2)"),
    ]

    @Test(arguments: losses.indices) func namesALostFile(_ index: Int) async throws {
        _ = try await graph()
        try Self.losses[index].damage(file("a"))
        let made = try await rebuild()
        #expect(made.files == 1 && made.changes == 3 && made.losses.isEmpty && !made.isWhole)
        #expect(made.lostFiles.map(\.path) == [file("a").path])
        #expect(made.lostFiles[0].reason.hasSuffix(Self.losses[index].reason))
        let blobs = ContentStore(root: target.appending(path: "blobs"))
        #expect(!blobs.contains(hash("a")) && blobs.contains(hash("b")))
    }

    @Test func unreadableFolder() async throws {
        _ = try await graph()
        let folder = file("a").deletingLastPathComponent()
        chmod(folder.path, 0)
        defer { chmod(folder.path, 0o700) }
        let made = try await LogStore.rebuild(
            root.appending(path: "old"), into: target, options: scratch.options)
        // Once, and not for each file that may be in it
        #expect(made.lostFiles == [
            .init(path: folder.path, reason: "there is no permission for it (errno 13)")
        ])
    }

    /// A file that others have isn't lost.
    @Test func filesOfASyncedGraph() async throws {
        let old = try await graph(["a", "b", "c"])
        try await old.run("""
            UPDATE meta SET value = 'synced' WHERE key = 'mode';
            UPDATE change SET not_sent = 0 WHERE n = 1
            """)
        for content in ["a", "b"] { try FileManager.default.removeItem(at: file(content)) }
        let made = try await rebuild()
        #expect(made.mode == .synced && made.files == 1 && made.filesElsewhere == 1)
        #expect(made.lostFiles == [.init(
            path: file("b").path,
            reason: "it is missing, and it may not be uploaded (blob-missing)")])
    }

    /// The files are kept as before. A retired device is out of the graph already, so the user
    /// isn't told to retire it.
    @Test func whatTheOldDeviceWas() async throws {
        let old = try await graph()
        try await old.run("""
            UPDATE meta SET value = 'synced' WHERE key = 'mode';
            UPDATE meta SET value = 1 WHERE key = 'pin_all';
            INSERT INTO device (device, count, read_to, retired_ms)
              SELECT value, 0, 0, 1 FROM meta WHERE key = 'device_id'
            """)
        let made = try await rebuild()
        #expect(made.device == nil)
        let new = try LogStore(at: target, options: scratch.options)
        #expect(try await new.keepsAllFiles())
    }

    /// Whatever isn't sure to be in the bucket is named.
    @Test(arguments: [
        ("INSERT INTO sync_state VALUES ('missing_files', '[\"HASH\"]')", "lacked it"),
        ("INSERT INTO sync_state VALUES ('repair', 1)", "may not be"),
        ("INSERT INTO sync_state VALUES ('missing_changes', '[[1,1]]')", "may not be"),
        ("UPDATE change SET not_sent = 7 WHERE n = 1", "may not be"),
        ("DROP TABLE sync_state", "may not be"),
    ]) func fileThatMayNotBeUploaded(sql: String, reason: String) async throws {
        let old = try await graph(["a"])
        try await old.run("UPDATE meta SET value = 'synced' WHERE key = 'mode'")
        try await old.run("UPDATE change SET not_sent = 0 WHERE n = 1")
        try await old.run(sql.replacing("HASH", with: hash("a").hex))
        try FileManager.default.removeItem(at: file("a"))
        let made = try await rebuild()
        #expect(made.filesElsewhere == 0 && made.lostFiles.count == 1 && !made.isWhole)
        #expect(made.lostFiles[0].reason.contains(reason), "\(made.lostFiles)")
    }

    /// Whoever edits the old graph meanwhile may lose what they did if nobody says so.
    @Test func editedMeanwhile() async throws {
        let old = try await graph()
        let path = old.directory.appending(path: "graph.sqlite3").path
        let made = try await LogStore.rebuild(
            old.directory, into: target, options: scratch.options, onBegin: {
                let other = try? SQLiteConnection(path: path, create: false)
                try? other?.execute("INSERT INTO change (state, not_sent) VALUES (0, 0)")
            })
        #expect(made.isOutdated && !made.isWhole && made.changes == 3 && made.losses.isEmpty)
    }

    /// What stands at the target or in its way, and the code that is said.
    @Test func refusesATarget() async throws {
        _ = try await graph()
        let old = root.appending(path: "old")
        func refused(_ path: String, _ code: String) async {
            let target = root.appending(path: path)
            let error = await #expect(throws: RebuildIntoError.self) {
                // Reading the log can take long, so it refuses before that.
                try await rebuild(into: target, onBegin: { Issue.record("\(path): it began") })
            }
            #expect(error?.description.contains("(\(code))") == true, "\(path): \(String(describing: error))")
        }
        try FileManager.default.createDirectory(
            at: root.appending(path: "empty"), withIntermediateDirectories: false)
        try Data().write(to: root.appending(path: "file"))
        symlink("nowhere", root.appending(path: "link").path)
        symlink(old.path, root.appending(path: "alias").path)
        for path in ["empty", "file", "link", "alias", "old"] { await refused(path, "target-exists") }
        for path in ["missing/new", "file/new"] { await refused(path, "no-parent-directory") }
        for path in ["old/new", "old/blobs/new", "alias/new"] {
            await refused(path, "target-inside-source")
        }
        let readOnly = root.appending(path: "empty")
        chmod(readOnly.path, 0o500)
        await refused("empty/new", "target-not-writable")
        chmod(readOnly.path, 0o700)

        var options = scratch.options
        options.places = GraphPlaces(isLocal: { _ in false })
        await #expect(throws: GraphStoreError.onNetworkDrive(target)) {
            try await rebuild(options: options)
        }
        #expect(try hiddenDirectories() == [])
    }

    @Test func saysHowMuchSpaceItNeeds() async throws {
        let old = try await graph()
        _ = try await old.rows("PRAGMA wal_checkpoint(TRUNCATE)")
        let space = Mutex<Int64>(1_000)
        var options = scratch.options
        options.availableSpace = { _ in space.withLock { $0 } }
        let size = Int64(try Data(contentsOf: old.directory.appending(path: "graph.sqlite3")).count)
        do {
            _ = try await rebuild(options: options)
            Issue.record("it had enough space")
        } catch RebuildIntoError.notEnoughSpace(target, let needed, available: 1_000) {
            #expect((size...size + 2).contains(needed))
            space.withLock { $0 = needed }
        }
        #expect(try hiddenDirectories() == [])
        #expect(try await rebuild(options: options).isWhole)
    }

    /// The disk fills up meanwhile. A change that can't be applied then isn't left out silently.
    @Test func noSpaceForALargeChange() async throws {
        _ = try await graph()
        var options = scratch.options
        options.itemCap = 10
        options.availableSpace = { [root] in $0.path == root.path ? .max : 100 }
        await #expect {
            try await rebuild(options: options)
        } throws: {
            if case LogStoreError.notEnoughSpace = $0 { true } else { false }
        }
        #expect(try hiddenDirectories() == [])
    }

    /// An error or the user stops it between two transactions.
    @Test(arguments: [true, false]) func leavesNothingBehind(isCancelled: Bool) async throws {
        _ = try await graph()
        let commits = Mutex(0)
        var options = scratch.options
        options.didCommit = {
            guard commits.withLock({ $0 += 1; return $0 }) == 1 else { return }
            if !isCancelled { throw GraphStoreError.fileSystem(path: "x", errno: ENOSPC) }
            withUnsafeCurrentTask { $0?.cancel() }
        }
        let given = options
        await #expect(throws: (any Error).self) {
            try await Task { try await rebuild(options: given) }.value
        }
        #expect(commits.withLock { $0 } >= 1)
        #expect(try FileManager.default.contentsOfDirectory(atPath: root.path) == ["old"])
    }

    /// Files can take longer than the log. Without any, it is still in time before the graph gets
    /// its place.
    @Test(arguments: [["a"], []]) func cancelledAfterTheLog(files: [String]) async throws {
        _ = try await graph(files)
        let commits = Mutex(0)
        var options = scratch.options
        options.didCommit = { commits.withLock { $0 += 1 } }
        _ = try await rebuild(into: root.appending(path: "other"), options: options)
        let folder = "blobs/\(hash("a").hex.prefix(2))"
        options.didCommit = { [root] in
            guard commits.withLock({ $0 -= 1; return $0 }) == 0 else { return }
            withUnsafeCurrentTask { $0?.cancel() }
            // Copying a file fails now.
            let names = try FileManager.default.contentsOfDirectory(atPath: root.path)
            for name in names where name.hasPrefix(".") {
                try Data().write(to: root.appending(path: "\(name)/\(folder)"))
            }
        }
        let given = options
        await #expect(throws: CancellationError.self) {
            try await Task { try await rebuild(options: given) }.value
        }
        #expect(!FileManager.default.fileExists(atPath: target.path))
        #expect(try hiddenDirectories() == [])
    }

    /// A kill in the middle leaves no graph at the target, and doesn't keep another try from
    /// making it.
    @Test(arguments: [1, 2]) func killed(commits: Int) async throws {
        let old = try await graph()
        await #expect(processExitsWith: .signal(SIGKILL)) {
            [source = old.directory.path as String, target = target.path as String, commits] in
            let count = Mutex(0)
            var options = LogStore.Options(program: "test 1")
            options.didCommit = {
                guard count.withLock({ $0 += 1; return $0 }) == commits else { return }
                kill(getpid(), SIGKILL)
                // This thread can go on for a moment, and finish the graph.
                while true { pause() }
            }
            _ = try await LogStore.rebuild(
                URL(filePath: source), into: URL(filePath: target), options: options)
        }
        let left = try hiddenDirectories()
        #expect(left.count == 1 && left[0].hasPrefix(".new.rebuilding"))
        #expect(!FileManager.default.fileExists(atPath: target.path))
        let warnings = Mutex<[String]>([])
        let made = try await rebuild { warning in warnings.withLock { $0.append(warning) } }
        #expect(made.isWhole)
        let said = warnings.withLock { $0 }
        #expect(said.count == 1 && said[0].hasPrefix(root.appending(path: left[0]).path))
        #expect(said[0].contains("(unfinished-rebuild)"))
        #expect(try hiddenDirectories() == left)
        #expect(try await LogStore(at: target, options: scratch.options).state() == old.state())
    }

    /// Else a loss of power could take files of a graph that was called whole, after the user has
    /// deleted the old one. Here the folder of a file can't be opened for a flush, while files can
    /// be made and found in it.
    @Test func flushesTheNamesOfTheFiles() async throws {
        _ = try await graph()
        let folder = String(hash("a").hex.prefix(2))
        let made = Mutex<URL?>(nil)
        defer { if let made = made.withLock({ $0 }) { chmod(made.path, 0o700) } }
        var options = scratch.options
        options.didCommit = { [root] in
            try made.withLock {
                if $0 != nil { return }
                let hidden = try FileManager.default.contentsOfDirectory(atPath: root.path)
                    .first { $0.hasPrefix(".new.rebuilding") }
                let new = root.appending(path: "\(try #require(hidden))/blobs/\(folder)")
                #expect(mkdir(new.path, 0o300) == 0)
                $0 = new
            }
        }
        let given = options
        let error = await #expect(throws: GraphStoreError.self) { try await rebuild(options: given) }
        let path = try #require(made.withLock { $0 }).path
        #expect(error == .fileSystem(path: path, errno: EACCES))
        #expect(!FileManager.default.fileExists(atPath: target.path))
    }

    /// The new graph is there, but the user has to keep the old one.
    @Test func itsOwnNameCannotBeFlushed() async throws {
        _ = try await graph()
        defer { chmod(root.path, 0o700) }
        var options = scratch.options
        options.didCommit = { [root] in #expect(chmod(root.path, 0o300) == 0) }
        let given = options
        let error = await #expect(throws: RebuildIntoError.self) { try await rebuild(options: given) }
        #expect(error?.description == """
            The new graph is at \(target.path), but it may not survive a power failure, since its name \
            couldn't be flushed to the disk: can't use \(root.path): there is no permission for it \
            (errno 13). Keep the directory \(root.appending(path: "old").path), and make another new \
            graph in another place
            """)
        #expect(try await LogStore(at: target, options: scratch.options).count("change") == 3)
    }

    @Test func somethingComesToTheTargetMeanwhile() async throws {
        _ = try await graph()
        var options = scratch.options
        options.didCommit = { [target] in try Data("x".utf8).write(to: target) }
        let given = options
        await #expect(throws: RebuildIntoError.targetExists(target)) {
            try await rebuild(options: given)
        }
        #expect(try Data(contentsOf: target) == Data("x".utf8))
        #expect(try hiddenDirectories() == [])
    }

    /// The files would be those of another graph.
    @Test func theGraphIsReplacedMeanwhile() async throws {
        let old = try await graph().directory
        let away = root.appending(path: "away")
        var options = scratch.options
        options.didCommit = {
            if FileManager.default.fileExists(atPath: away.path) { return }
            try FileManager.default.moveItem(at: old, to: away)
            try FileManager.default.copyItem(at: away, to: old)
        }
        await #expect(throws: LogStoreError.graphMoved(old)) {
            try await LogStore.rebuild(old, into: target, options: options)
        }
        #expect(!FileManager.default.fileExists(atPath: target.path))
    }

    /// An impossible length says nothing of the space.
    @Test func lengthThatCannotBe() async throws {
        let old = try await graph()
        try await old.run("UPDATE change SET length = 9223372036854775807 WHERE n = 1")
        #expect(try await rebuild().isWhole)
    }

    /// Then nothing says how many changes there were.
    @Test func noListOfTheChanges() async throws {
        let old = try await graph()
        let pages = try await old.rows(
            """
            SELECT rootpage FROM sqlite_schema
            WHERE name IN ('change', 'sqlite_autoindex_change_1', 'change_not_sent')
            """)
        _ = try await old.rows("PRAGMA wal_checkpoint(TRUNCATE)")
        let file = old.directory.appending(path: "graph.sqlite3")
        var bytes = try DatabasePages(bytes: Data(contentsOf: file))
        for page in pages { bytes.zero(Int(page[0].int64!)) }
        try bytes.bytes.write(to: file)
        let error = await #expect(throws: RebuildIntoError.self) { try await rebuild() }
        #expect(error?.description.contains("(log-unreadable)") == true)
        #expect(try hiddenDirectories() == [])
    }

    /// A graph with nothing in it would look like one that is saved.
    @Test func nothingCanBeRead() async throws {
        let old = try await graph()
        let database = old.directory.appending(path: "graph.sqlite3")
        try await old.run("DELETE FROM change")
        await #expect(throws: RebuildIntoError.self) { try await rebuild() }
        _ = try await old.rows("PRAGMA wal_checkpoint(TRUNCATE)")
        for damage in [Data(repeating: 1, count: 8_192), Data("SQLite format 3\0".utf8)] {
            try damage.write(to: database)
            let error = await #expect(throws: RebuildIntoError.self) { try await rebuild() }
            #expect(error?.description.contains("(log-unreadable)") == true)
        }
        try FileManager.default.removeItem(at: database)
        await #expect(throws: GraphStoreError.notAGraph(old.directory)) { try await rebuild() }
        #expect(try hiddenDirectories() == [])
    }

    /// Whoever calls it may know the id from elsewhere.
    @Test func idThatIsLost() async throws {
        let old = try await graph()
        try await old.run("DELETE FROM meta")
        let new = try await rebuild()
        #expect(new.idIsFrom == .new && new.graph != testGraph && new.device == nil && new.mode == nil)
        #expect(new.changes == 3)
        let known = try await LogStore.rebuild(
            old.directory, into: root.appending(path: "known"), graph: testGraph,
            options: scratch.options)
        #expect(known.idIsFrom == .caller && known.graph == testGraph)
    }

    /// Nothing else can use such a graph now.
    @Test(arguments: [Maintenance.joining, .rebuilding, .removing])
    func inMaintenance(_ maintenance: Maintenance) async throws {
        let old = try await graph()
        try await old.run("INSERT INTO meta VALUES ('maintenance', '\(maintenance.rawValue)')")
        let made = try await rebuild()
        #expect(made.isWhole && made.changes == 3 && made.wasJoining == (maintenance == .joining))
        #expect(try await LogStore(at: target, options: scratch.options).maintenance() == nil)
    }
}

extension Result where Failure == any Error {
    fileprivate init(_ body: () async throws -> Success) async {
        do { self = .success(try await body()) } catch { self = .failure(error) }
    }
}
