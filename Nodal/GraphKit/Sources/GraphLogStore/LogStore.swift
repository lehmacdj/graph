import Dispatch
import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// One graph on this device: a directory with a SQLite database, which holds
/// the graph's log and the tables made from it, and blob files
/// (docs/storage-sync/local-database.md).
///
/// It works on a queue of its own, so that a write that waits for another
/// process blocks no thread of the cooperative pool.
public actor LogStore {
    /// Whether an engine syncs the graph.
    public enum Mode: String, Sendable {
        case local, synced
    }

    /// What an edit waits for that another program writes, or the engine.
    public enum Wait: Sendable {
        /// It can take minutes.
        case largeChange
        /// They have taken 5 seconds.
        case otherChanges
    }

    public enum Notice: Sendable, Equatable {
        /// Only of an edit. Cancelling its task interrupts the wait, which otherwise lasts at
        /// most 30 seconds for other changes, but as long as it takes for a large one.
        case waits(for: Wait)
        /// Follows each `waits`, also after an interruption.
        case waitEnded(for: Wait)
        /// The change has grown beyond 64 MiB, which it takes to sync too.
        case changeIsLarge
    }

    public struct Options: Sendable {
        /// The physical clock, in milliseconds since the Unix epoch.
        public var now: @Sendable () -> Int64
        /// How far local time is ahead of UTC at a time of that clock, in minutes.
        public var zone: @Sendable (Int64) -> Int
        /// What the changes written say of the program, so that the edits of a faulty
        /// version can be found: see `Bundle.program(named:)`.
        public var program: String
        /// Called with what the user is to be told of a write that goes on.
        public var onNotice: @Sendable (Notice) -> Void
        /// Tests give others.
        var places = GraphPlaces()
        /// Tests make operations large with less.
        var itemCap = ItemReader.itemCap
        var warningSize = LogOperation.warningSize
        var maximumWrittenSize = LogOperation.maximumWrittenSize
        /// Tests stop a program between two transactions with this.
        var didCommit: @Sendable () throws -> Void = {}
        /// What a write does between two tries to begin.
        var betweenTries: @Sendable () async throws -> Void = {
            try await Task.sleep(for: .milliseconds(10))
        }
        /// How long whoever waits for an engine gives another one to take over from the last. Tests
        /// whose service runs, but may begin late on a busy machine, give more.
        var handOver = Duration.seconds(1)
        /// The free space of the volume of a directory, in bytes, if it says.
        var availableSpace: @Sendable (URL) -> Int64? = Options.volumeSpace
        /// Tests do on a Mac what only an iPhone does.
        var setBackupMark = ContentStore.backupMarkOfIPhone

        public init(
            now: @escaping @Sendable () -> Int64 = Options.systemNow,
            zone: @escaping @Sendable (Int64) -> Int = Options.systemZone,
            program: String,
            onNotice: @escaping @Sendable (Notice) -> Void = { _ in }
        ) {
            self.now = now
            self.zone = zone
            self.program = program
            self.onNotice = onNotice
        }

        public static let systemNow: @Sendable () -> Int64 = {
            Int64((Date().timeIntervalSince1970 * 1000).rounded(.down))
        }

        public static let systemZone: @Sendable (Int64) -> Int = {
            minutes(of: .autoupdatingCurrent, at: $0)
        }

        static func minutes(of zone: TimeZone, at time: Int64) -> Int {
            zone.secondsFromGMT(for: Date(timeIntervalSince1970: Double(time) / 1000)) / 60
        }

        /// A URL would keep an old value.
        static let volumeSpace: @Sendable (URL) -> Int64? = { directory in
            var volume = statfs()
            guard statfs(directory.path, &volume) == 0 else { return nil }
            return Int64(clamping: volume.f_bavail) * Int64(volume.f_bsize)
        }
    }

    public static let databaseFileName = "graph.sqlite3"

    public nonisolated let directory: URL
    public nonisolated let blobs: ContentStore
    let options: Options
    private let isReadOnly: Bool
    let db: SQLiteConnection
    private let databaseFile: FileID?
    var tables: LogTables { LogTables(db: db, itemCap: options.itemCap) }

    private let queue: DispatchSerialQueue
    public nonisolated var unownedExecutor: UnownedSerialExecutor {
        queue.asUnownedSerialExecutor()
    }

    /// During a long write transaction.
    private var longWrite: Announcement?
    /// The edits that wait or run, in the order of the calls, and the number of the last one.
    private var edits: [Int] = []
    private var lastEdit = 0
    /// How many tries to begin take about 5 seconds.
    static let triesOfRound = 500
    /// Whether `temp.listed_blob` holds a finished listing.
    var hasBlobListing = false
    /// How many write transactions of this store have ended, whichever way. Together with
    /// SQLite's `data_version`, which is about other connections, it says whether the
    /// tables can have changed.
    var transactions: Int64 = 0
    /// What `unsentChanges` last counted, and when. This relies on every write to the table
    /// `change` going through `checkedTransaction`, which counts the transactions.
    var unsent: (changes: UnsentChanges, version: [Int64])?
    /// How often it did (counted work, for tests).
    var unsentCounts = 0
    /// How often `mendUnsentMarks` read the table (counted work, for tests).
    var unsentMarkChecks = 0
    /// How often `pinArrivals` flushed existing files (counted work, for tests).
    var pinFlushes = 0
    /// How often `want` was called here.
    var wantsAsked: Int64 = 0
    /// What `rareCounts` has counted.
    var lastRareCounts: (version: StatusVersion, counts: (missing: Int, invalid: Int))?

    // MARK: Creating and opening

    /// Whether it has a database, which may still lack its tables: then opening
    /// it says that there is no graph.
    public static func isGraph(_ directory: URL) -> Bool {
        FileManager.default.fileExists(
            atPath: directory.appending(path: databaseFileName).path)
    }

    /// Whether this is a SQLite graph whose database is gone, and no graph of node files: it has
    /// what only a SQLite graph has beside its database. An empty `blobs` folder doesn't count,
    /// since an interrupted creation can leave one without a database. `ge` decides the same
    /// (DAL/SQLite/Database.hs).
    public static func lacksDatabase(_ directory: URL) -> Bool {
        func names(in folder: URL) -> [String] {
            (try? FileManager.default.contentsOfDirectory(atPath: folder.path)) ?? []
        }
        func isBlob(_ name: String, in folder: String) -> Bool {
            name.utf8.count == 64 && name.hasPrefix(folder)
                && name.utf8.allSatisfy { "0123456789abcdef".utf8.contains($0) }
        }
        func isThere(_ name: String) -> Bool {
            access(directory.appending(path: name).path, F_OK) == 0
        }
        let own = ["-wal", "-shm", "-journal"].map { databaseFileName + $0 } + [
            EngineLock.url(forGraph: directory).lastPathComponent,
            Announcement.Kind.longWrite.rawValue, Announcement.Kind.waitingEdit.rawValue,
        ]
        let blobs = directory.appending(path: "blobs")
        guard own.contains(where: isThere)
            || names(in: blobs).contains(where: { folder in
                folder.utf8.count == 2
                    && names(in: blobs.appending(path: folder)).contains { isBlob($0, in: folder) }
            })
        else { return false }
        // After that, since another program can be creating the graph. Without permission to look,
        // the database may be there.
        guard !isThere(databaseFileName), errno == ENOENT else { return false }
        // Last, since listing many takes long.
        return !names(in: directory).contains { name in
            [".json", ".data"].contains { name.hasSuffix($0) && NodeID(String(name.dropLast(5))) != nil }
        }
    }

    /// Creates a graph in a directory that is missing or empty, and not in iCloud Drive or on
    /// a network drive. It goes on with a database that an interrupted creation left without
    /// tables.
    /// - Parameter remote: what a synced graph syncs with. Without one, the engine
    ///   waits until the user asks for a repair.
    /// - Parameter key: that of the synced graph, if it is known.
    /// - Parameter isJoining: whether this is a new device of a graph that has a
    ///   history. Nobody can write until the engine has read it.
    public static func create(
        at directory: URL, mode: Mode = .local, graph: GraphID = .random(),
        remote: SyncRemote? = nil, key: KeyID? = nil, isJoining: Bool = false,
        options: Options
    ) throws -> LogStore {
        try options.places.check(directory)
        if FileManager.default.fileExists(atPath: directory.path) {
            // SQLite would delete the WAL that is left, which can hold the last edits.
            guard !lacksDatabase(directory) else { throw GraphStoreError.databaseMissing(directory) }
            guard try hasOnlyDatabase(directory) else {
                throw GraphStoreError.alreadyExists(directory)
            }
        }
        let made = Array(sequence(first: directory) { $0.deletingLastPathComponent() }
            .prefix { !FileManager.default.fileExists(atPath: $0.path) })
        do {
            try FileManager.default.createDirectory(
                at: directory.appending(path: "blobs"), withIntermediateDirectories: true)
        } catch {
            throw GraphStoreError.fileSystem(
                path: directory.path,
                errno: ((error as NSError).userInfo[NSUnderlyingErrorKey] as? NSError)
                    .map { Int32($0.code) } ?? EIO)
        }
        let db = try openDatabase(in: directory, create: true)
        guard try isEmpty(db) else { throw GraphStoreError.alreadyExists(directory) }
        try useWAL(db)
        // Others learn the device's id from the bucket, so it has to last, as a
        // commit of a new connection does.
        try db.immediateTransaction {
            // Another program may have been faster. Its file stays as it is.
            guard try isEmpty(db) else { throw GraphStoreError.alreadyExists(directory) }
            try db.execute(LogSchema.sql)
            let settings: [(String, any SQLBindable)] = [
                ("graph_id", graph), ("device_id", DeviceID.random()), ("mode", mode.rawValue),
                ("hlc_wall", 0), ("hlc_counter", 0), ("pin_all", 0),
            ]
            let tables = LogTables(db: db, itemCap: options.itemCap)
            for (key, value) in settings { try tables.setMeta(key, value) }
            if let remote { try tables.setRemote(SyncStateKey.remote, remote) }
            if let key { try tables.setSyncState(SyncStateKey.key, key.hex) }
            if isJoining { try tables.setMaintenance(.joining) }
            try db.execute("PRAGMA user_version = \(LogSchema.version)")
        }
        // The names of what was made last as long as the edits.
        try DurableFile.flush([directory] + made.map { $0.deletingLastPathComponent() })
        return try LogStore(at: directory, options: options)
    }

    /// Whether the directory is missing or empty, or has only what an interrupted
    /// creation left.
    public static func isFree(_ directory: URL) throws -> Bool {
        guard FileManager.default.fileExists(atPath: directory.path) else { return true }
        guard try hasOnlyDatabase(directory), !lacksDatabase(directory) else { return false }
        return try !isGraph(directory) || isEmpty(openDatabase(in: directory, create: false))
    }

    /// Whether the directory holds nothing but the database's files and an empty
    /// folder for blobs. `ge` decides the same (DAL/Log/Database.hs).
    private static func hasOnlyDatabase(_ directory: URL) throws -> Bool {
        let own = ["", "-wal", "-shm", "-journal"].map { databaseFileName + $0 }
        let blobs = directory.appending(path: "blobs").path
        // Finder adds its own to a directory that the user looks at.
        let finderFile = directory.appending(path: ".DS_Store")
        let isFinderFile = try? finderFile.resourceValues(forKeys: [.isRegularFileKey]).isRegularFile
        return try FileManager.default.contentsOfDirectory(atPath: directory.path)
            .allSatisfy {
                own.contains($0) || $0 == "blobs" || $0 == ".DS_Store" && isFinderFile == true
            }
            && (!FileManager.default.fileExists(atPath: blobs)
                || FileManager.default.contentsOfDirectory(atPath: blobs).isEmpty)
    }

    /// SQLite doesn't wait by itself if several programs do this at once.
    private static func useWAL(_ db: SQLiteConnection) throws {
        let end = ContinuousClock.now + .seconds(5)
        while true {
            do {
                return try db.execute("PRAGMA journal_mode = WAL")
            } catch GraphStoreError.sqlite(let code, _, _)
                where code & 0xff == 5 /* SQLITE_BUSY */ && .now < end
            {
                usleep(5_000)
            }
        }
    }

    /// Whether the database is what an interrupted creation left.
    static func isEmpty(_ db: SQLiteConnection) throws -> Bool {
        try db.row("SELECT 1 FROM sqlite_schema LIMIT 1") == nil
            && db.row("PRAGMA user_version")?.int(0) == 0
    }

    /// Why this process may not write the files of a graph, which an engine can't record in them.
    /// Nil if it may, as far as the file system says without writing.
    public static func writeRefusal(in directory: URL) -> GraphStoreError? {
        let files = ["", "-wal", "-shm"].map { databaseFileName + $0 } + ["blobs"]
        for path in [directory.path] + files.map({ directory.appending(path: $0).path })
        where access(path, W_OK) != 0 && errno != ENOENT {
            return .fileSystem(path: path, errno: errno)
        }
        return nil
    }

    static func databaseFile(in directory: URL) -> FileID? {
        FileID(directory.appending(path: databaseFileName).path)
    }

    static func openDatabase(in directory: URL, create: Bool) throws -> SQLiteConnection {
        let db = try SQLiteConnection(
            path: directory.appending(path: databaseFileName).path, create: create)
        try db.execute(settings)
        return db
    }

    /// What every connection sets when it opens a graph. Checkpoints reach stable storage
    /// whichever program runs them, and the WAL shrinks again after a long transaction. With
    /// the default cache of 2 MB, receiving many changes writes twice as much: pages that don't
    /// fit go to the WAL before the commit, and again later. SQLite is built with its default
    /// options, so whatever has to be otherwise is set here.
    static let settings = """
        PRAGMA checkpoint_fullfsync = 1; \(flushing);
        PRAGMA foreign_keys = OFF; PRAGMA journal_size_limit = 67108864;
        PRAGMA cache_size = -8000;
        """

    /// Opens an existing graph, unless it is being removed from this device. This writes
    /// nothing, and with `readOnly` nothing else does either.
    public init(at directory: URL, options: Options, readOnly: Bool = false) throws {
        guard Self.isGraph(directory) else {
            throw Self.lacksDatabase(directory)
                ? GraphStoreError.databaseMissing(directory) : .notAGraph(directory)
        }
        self.directory = directory
        self.options = options
        isReadOnly = readOnly
        var blobs = ContentStore(root: directory.appending(path: "blobs"))
        blobs.setBackupMark = options.setBackupMark
        self.blobs = blobs
        queue = DispatchSerialQueue(label: "LogStore \(directory.lastPathComponent)")
        // Before it is opened: if it is replaced in between, nothing can be written.
        databaseFile = Self.databaseFile(in: directory)
        db = try Self.openDatabase(in: directory, create: false)
        guard try !Self.isEmpty(db) else { throw GraphStoreError.notAGraph(directory) }
        if readOnly { try db.execute("PRAGMA query_only = 1") }
        try Self.checkVersion(db)
        guard try !LogTables(db: db, itemCap: options.itemCap).isBeingRemoved() else {
            throw GraphStoreError.inMaintenance(.removing)
        }
    }

    static func checkVersion(_ db: SQLiteConnection) throws {
        let version = try db.row("PRAGMA user_version")?.int(0) ?? 0
        // Those of versions 1 to 3 held only test data.
        guard !(1...3).contains(version) else { throw LogStoreError.prototypeDatabase }
        guard version <= LogSchema.version else {
            throw GraphStoreError.newerSchema(found: version, supported: LogSchema.version)
        }
        guard version == LogSchema.version else {
            throw GraphStoreError.unexpectedSchema(found: version)
        }
    }

    // MARK: Transactions

    /// Makes the commits that follow reach stable storage. `synchronous` reads the database if
    /// the connection is new, and so finishes what a program left that was cut short. So it
    /// comes last.
    private static let flushing = "PRAGMA fullfsync = 1; PRAGMA synchronous = FULL"

    enum Writer {
        case client
        /// It asks the engine for something, takes that back, or takes the graph to another
        /// place, which changes nothing of what the graph holds.
        case request
        /// It also writes while a new device reads the history.
        case engine
        /// Like a request, but no edit is to wait behind it, so it gives up at once if the database
        /// isn't free. Whoever needs it tries again.
        case passing
        /// It may go on where another program was interrupted.
        case rebuild

        /// Whether a person waits for it, so that the engine lets it go first.
        var isEdit: Bool { self == .client || self == .request }

        func mayWrite(during maintenance: Maintenance) -> Bool {
            switch self {
            case .client: false
            case .request, .passing: maintenance == .joining || maintenance == .rebuilding
            case .engine: maintenance == .joining
            case .rebuild: maintenance == .rebuilding
            }
        }
    }

    /// Runs `body` in a write transaction, and tries again and again to begin it while another
    /// program has one. Others can use this store meanwhile, but edits keep their order. An
    /// edit fails after about 30 seconds in which it was the next one, and another writer
    /// after 5, or 10 if it lets edits go first, but all wait for as long as a long write runs.
    /// The program can be suspended during the wait, so this counts its tries, not the time.
    /// Whoever is cancelled during the wait writes nothing, except a rebuild that has begun,
    /// which goes on. Without a wait, this doesn't look for a cancellation.
    /// - Parameter isFlushed: whether it must be on stable storage when this
    ///   returns, as a change of this device, or what something outside the
    ///   database relies on. Everything else can be received or made again.
    /// - Parameter letsEditsGo: whether edits that wait for the database write before this. That
    ///   ends after about 5 seconds, since whoever takes longer has stopped, or others follow
    ///   without end. Then this has its own 5 seconds, in which it competes with them.
    func transaction<T>(
        by writer: Writer = .client, isFlushed: Bool = false, letsEditsGo: Bool = false,
        _ body: () throws -> T
    ) async throws -> T {
        guard !isReadOnly else { throw LogStoreError.readOnly }
        lastEdit += writer.isEdit ? 1 : 0
        let turn = writer.isEdit ? lastEdit : nil
        if let turn { edits.append(turn) }
        defer { edits.removeAll { $0 == turn } }
        let mostTries = (writer.isEdit ? 6 : 1) * Self.triesOfRound
        // Below 0 while this lets edits go first.
        let start = letsEditsGo ? -Self.triesOfRound : 0
        var tries = start
        var waitingEdit: Announcement?
        var told: Wait?
        func tell(_ wait: Wait?) {
            if wait == told { return }
            if let told { options.onNotice(.waitEnded(for: told)) }
            if let wait { options.onNotice(.waits(for: wait)) }
            told = wait
        }
        defer { tell(nil) }
        while true {
            if turn == edits.first || turn == nil {
                // Each time, since another writer of this store may have changed them.
                try db.execute(
                    isFlushed
                        ? Self.flushing
                        : "PRAGMA synchronous = NORMAL; PRAGMA fullfsync = 0")
                if try !db.beginIfFree() {
                    let isBusy = GraphStoreError.sqlite(
                        code: 5 /* SQLITE_BUSY */, message: "database is locked",
                        context: "BEGIN IMMEDIATE")
                    if writer == .passing { throw isBusy }
                    tries += 1
                    if tries > 0, tries % Self.triesOfRound == 0 {
                        let isLong = Announcement.isMade(.longWrite, in: directory)
                        // Only since the database wasn't free once in this round: a program that
                        // was stopped can keep that lock without writing.
                        if isLong { tries = start }
                        if tries == mostTries { throw isBusy }
                        if writer.isEdit { tell(isLong ? .largeChange : .otherChanges) }
                    }
                } else if tries < 0, Announcement.isMade(.waitingEdit, in: directory) {
                    // Looking before it began would miss an edit that comes in between.
                    try db.execute("ROLLBACK")
                    tries += 1
                } else {
                    // The engine may wait for the database again.
                    waitingEdit = nil
                    // Until others can write.
                    defer { longWrite = nil }
                    let result = try finishTransaction(by: writer, body)
                    try options.didCommit()
                    return result
                }
            }
            if writer.isEdit, waitingEdit == nil {
                waitingEdit = Announcement(.waitingEdit, in: directory)
            }
            if writer == .rebuild, try maintenance() == .rebuilding {
                // Nobody can write until it is done, so it goes on though it was cancelled.
                try await Task { [options] in try await options.betweenTries() }.value
            } else {
                try await options.betweenTries()
                // It can come after the pause too, while this store does something else.
                try Task.checkCancellation()
            }
        }
    }

    /// The rest of a write transaction, once it has begun.
    private func finishTransaction<T>(by writer: Writer, _ body: () throws -> T) throws -> T {
        defer { transactions += 1 }
        return try db.finishTransaction {
            // Another process may have changed these since the last write.
            try Self.checkVersion(db)
            if let maintenance = try tables.maintenance(), !writer.mayWrite(during: maintenance) {
                throw GraphStoreError.inMaintenance(maintenance)
            }
            // Without one, nobody can say whether what is written may sync.
            _ = try tables.mode()
            let result = try body()
            try checkInPlace()
            return result
        }
    }

    /// Throws if the graph's directory was moved away. Blob files are found by path, so in a
    /// directory that has taken its place new ones would be lost to this graph, and this
    /// graph's own would seem to be missing (blobs.md, The local store).
    public func checkInPlace() throws {
        guard Self.databaseFile(in: directory) == databaseFile else {
            throw LogStoreError.graphMoved(directory)
        }
    }

    /// Calling it again is of use if the first call failed.
    /// - Parameter pause: what it does between a few tries, since whoever looks at the file has
    ///   it for an instant.
    func announceLongWrite(pause: () -> Void = { usleep(1_000) }) {
        for _ in 0..<5 where longWrite == nil {
            longWrite = Announcement(.longWrite, in: directory)
            if longWrite == nil { pause() }
        }
    }

    /// Writes one change: one command, or one action in the app. If `body`
    /// throws, nothing is written.
    /// - Parameter isImport: whether this imports node files, whose nodes get
    ///   only the times that the edits give.
    @discardableResult
    public func write<T: Sendable>(
        isImport: Bool = false, _ body: @Sendable (LogTransaction) throws -> T
    ) async throws -> T {
        let (result, changed) = try await transaction(isFlushed: true) {
            let change = try LogTransaction(
                tables: tables, options: options, isImport: isImport,
                becameLarge: { self.announceLongWrite() })
            let result = try body(change)
            return (result, try change.finish())
        }
        if changed { announceChange() }
        return result
    }

    /// Content for a set-data: inline if it is at most 1 KiB, and otherwise
    /// stored as a blob.
    public nonisolated func content(_ data: Data) throws -> DataContent {
        data.count <= 1_024 ? .inline(data) : try blobs.store(data)
    }

    // MARK: Following changes

    private var followers: [UUID: AsyncStream<Void>.Continuation] = [:]
    private var otherPrograms: Task<Void, Never>?
    private var lastDataVersion: Int64?

    /// Yields when the graph has changed, through this store or any other
    /// program. Changes that come before the last one was taken are one.
    public func changes() -> AsyncStream<Void> {
        let (stream, continuation) = AsyncStream.makeStream(
            of: Void.self, bufferingPolicy: .bufferingNewest(1))
        let id = UUID()
        followers[id] = continuation
        continuation.onTermination = { [weak self] _ in
            Task { await self?.removeFollower(id) }
        }
        if otherPrograms == nil {
            lastDataVersion = try? db.row("PRAGMA data_version")?.int(0)
            let notifications = DarwinNotification.observe()
            otherPrograms = Task { [weak self] in
                for await _ in notifications { await self?.lookForOtherChanges() }
            }
        }
        return stream
    }

    private func removeFollower(_ id: UUID) {
        followers[id] = nil
        if followers.isEmpty {
            otherPrograms?.cancel()
            otherPrograms = nil
        }
    }

    /// The notification is for every graph, and comes for this store's own
    /// changes too. The data version changes when another connection commits.
    private func lookForOtherChanges() {
        guard let version = try? db.row("PRAGMA data_version")?.int(0),
            version != lastDataVersion
        else { return }
        lastDataVersion = version
        for follower in followers.values { follower.yield() }
    }

    /// Announces what only programs that show how the graph syncs want to know. An engine that
    /// woke from its own news would never rest.
    func tellOtherPrograms() { DarwinNotification.post() }

    func announceChange() {
        tellOtherPrograms()
        for follower in followers.values { follower.yield() }
    }

    deinit {
        otherPrograms?.cancel()
        for follower in followers.values { follower.finish() }
    }

    // MARK: Received changes

    static let changesWait = "changes wait for an update of this program (upgrade-needed)"

    /// Small changes share a transaction up to this many bytes, and up to this many of
    /// them, so that it takes about a second at most.
    static let batchSize = 1_024 * 1_024
    static let batchCount = 5_000
    /// Fewer while others may write, since an edit waits for one transaction. Each page that
    /// makes the WAL longer waits for the flushes of all programs, and a change in a large
    /// graph writes up to ten pages that no other one does. So on a busy disk this takes
    /// seconds, but not the 30 that an edit waits.
    static let sharedBatchSize = 128 * 1_024
    static let sharedBatchCount = 100

    /// - Parameter isShared: whether others may write meanwhile.
    private static func batchLimit(isShared: Bool) -> (count: Int, size: Int) {
        isShared ? (sharedBatchCount, sharedBatchSize) : (batchCount, batchSize)
    }

    /// A segment from the bucket, opened.
    public struct OpenedSegment {
        var content: ByteSource
        var device: DeviceID
        var positions: ClosedRange<UInt64>
        var tag: TagPrefix

        public init(
            _ content: sending ByteSource, of device: DeviceID, positions: ClosedRange<UInt64>,
            tag: TagPrefix
        ) {
            self.content = content
            self.device = device
            self.positions = positions
            self.tag = tag
        }
    }

    /// Stores one segment.
    public func receive(
        segment: sending ByteSource, of device: DeviceID, positions: ClosedRange<UInt64>,
        tag: TagPrefix
    ) async throws -> LogSegment.Verdict {
        try await receive([OpenedSegment(segment, of: device, positions: positions, tag: tag)])[0]
    }

    /// Stores the changes of opened segments that this device doesn't have,
    /// applies those that can apply now, and records what each segment holds. A
    /// segment that isn't valid changes nothing. Small segments share a
    /// transaction as small changes do. It can be cancelled between two transactions, and what
    /// is stored by then stays.
    /// - Returns: the verdict on each.
    public func receive(
        _ segments: sending [OpenedSegment]
    ) async throws -> [LogSegment.Verdict] {
        let graph = try graphID()
        var verdicts: [LogSegment.Verdict] = []
        var left: [Reading] = []
        for segment in segments {
            let verdict = try LogSegment.read(
                segment.content, graph: graph, device: segment.device,
                positions: segment.positions)
            verdicts.append(verdict)
            guard case .valid = verdict else { continue }
            left.append(Reading(segment, rest: try LogSegment.Changes(of: segment.content)))
        }
        while !left.isEmpty {
            let isShared = try maintenance() == nil
            let limit = Self.batchLimit(isShared: isShared)
            // Read before the lock is taken, since a large one takes a while.
            var batches: [Batch] = []
            var (count, size) = (0, 0)
            repeat {
                batches.append(
                    try nextBatch(
                        of: &left[batches.count].rest, upTo: limit, count: &count, size: &size))
            } while left[batches.count - 1].rest.isAtEnd && batches.count < left.count
            left = try await transaction(by: .engine, letsEditsGo: isShared) { [left] in
                var left = left
                for (index, batch) in batches.enumerated() {
                    try store(batch, of: &left[index])
                }
                return left
            }
            // One without entries that hasn't had its turn is at its end too.
            let isLastAtEnd = left[batches.count - 1].rest.isAtEnd
            left.removeFirst(isLastAtEnd ? batches.count : batches.count - 1)
            announceChange()
            if !left.isEmpty { try Task.checkCancellation() }
        }
        return verdicts
    }

    /// How far a segment is stored.
    private struct Reading {
        let segment: OpenedSegment
        var rest: LogSegment.Changes
        /// The numbers of the changes so far.
        var changes: [Int64] = []
        var skipped: (count: Int, reason: String) = (0, "")

        init(_ segment: OpenedSegment, rest: LogSegment.Changes) {
            self.segment = segment
            self.rest = rest
        }
    }

    /// Changes that share a transaction.
    private typealias Batch = [(verdict: OperationVerdict, bytes: ByteSource)]

    /// Stores the next changes of a segment, and after the last ones what it holds.
    private func store(_ batch: Batch, of reading: inout Reading) throws {
        let earlier = reading.changes.count
        for (verdict, bytes) in batch {
            if let id = verdict.id {
                reading.changes.append(try receive(bytes, verdict, id))
            } else if case .noID(let reason) = verdict {
                if reading.skipped.count == 0 { reading.skipped.reason = reason }
                reading.skipped.count += 1
            }
        }
        // Also before the last batch, so that the notice is never behind.
        try noLongerMissing(reading.changes[earlier...])
        guard reading.rest.isAtEnd else { return }
        let segment = reading.segment
        let name = ObjectName.segment(
            device: segment.device, positions: segment.positions, tag: segment.tag)
        try addNotice(
            ofSkipped: reading.skipped.count, in: name.path, because: reading.skipped.reason)
        try tables.recordRead(
            segment.positions, segment.tag, of: segment.device, changes: reading.changes)
    }

    /// The next changes of a segment that fit into a transaction which has so many
    /// already, of so many bytes.
    private func nextBatch(
        of changes: inout LogSegment.Changes, upTo limit: (count: Int, size: Int), count: inout Int,
        size: inout Int
    ) throws -> Batch {
        var batch: Batch = []
        while count < limit.count {
            var rest = changes
            guard var bytes = try rest.next(), count == 0 || size + bytes.count <= limit.size
            else { break }
            // Read once, so that what is checked is what is stored and applied.
            if bytes.count <= options.itemCap {
                bytes = ByteSource(try bytes.read(0..<bytes.count))
            }
            batch.append((try LogOperation.read(bytes), bytes))
            count += 1
            size += bytes.count
            changes = rest
        }
        return batch
    }

    /// One for each object, however many of its changes have no id.
    private func addNotice(ofSkipped count: Int, in object: String, because reason: String) throws {
        if count == 0 { return }
        let what = count == 1
            ? "a change in \(object) was skipped, since nothing can name it: "
            : "\(count) changes in \(object) were skipped, since nothing can name them. The first "
                + "one: "
        try tables.addNotice(.invalidChange, what + "\(reason) (invalid-change)")
    }

    /// Stores and settles a change, unless it is here already. Returns its
    /// number.
    func receive(
        _ bytes: ByteSource, _ verdict: OperationVerdict, _ id: ChangeID
    ) throws -> Int64 {
        let (change, state) = try tables.change(id)
        guard state == .named else { return change }
        if bytes.count > options.itemCap { announceLongWrite() }
        try tables.store(bytes, of: change)
        // A large change isn't held in memory, so what was stored is read again.
        let stored = bytes.count > options.itemCap ? try tables.bytes(of: change)! : bytes
        do {
            try settle(change, stored, verdict, was: state)
        } catch LogStoreError.notEnoughSpace {
            // It doesn't hold up the others. `applyPendingChanges` tries it again,
            // and says why it can't apply.
            guard case .valid(_, let header) = verdict else { throw LogStoreError.damagedChange(id.hex) }
            try tables.setState(.pending, of: change, header)
        }
        return change
    }

    /// Applies a stored change if this program knows it, and records its state.
    /// - Returns: whether that changed anything.
    @discardableResult
    private func settle(
        _ change: Int64, _ bytes: ByteSource, _ verdict: OperationVerdict, was state: ChangeState
    ) throws -> Bool {
        switch verdict {
        case .valid(_, let header):
            if bytes.count > options.itemCap {
                announceLongWrite()
                try checkSpace(forChangeOf: Int64(bytes.count))
            }
            var applier = try ChangeApplier(
                change, timestamp: header.timestamp, isImport: header.isImport, tables: tables)
            let applied = try LogOperation.read(bytes) { index, action in
                try applier.apply(action, index: UInt64(index))
            }
            guard applied == verdict else {
                throw LogStoreError.changedWhileRead(try tables.id(of: change))
            }
            try tables.setClock(
                try tables.clock().receiving(header.timestamp, now: options.now()))
            try tables.setState(.applied, of: change, header)
        case .waits:
            if state != .waiting { try tables.setState(.waiting, of: change) }
            return try tables.addNotice(.upgradeNeeded, Self.changesWait) || state != .waiting
        case .invalid(let id, let device, let reason):
            try tables.setState(.invalid, of: change, device: device)
            let writer = device.map { " of device \($0.hex)" } ?? ""
            try tables.addNotice(
                .invalidChange,
                "the change \(id.hex)\(writer) is invalid and was skipped: \(reason) "
                    + "(invalid-change)")
        case .noID: throw LogStoreError.damagedChange("\(change)")
        }
        return true
    }

    /// What became of changes that waited.
    public struct SettledChanges: Sendable {
        /// The devices whose changes this program knows and has applied.
        public var devices: Set<DeviceID> = []
        /// Why some couldn't be settled. The next call tries them again.
        public var errors: [any Error] = []
        /// Whether all were tried. A locked database ends it early.
        public var isComplete = true
    }

    /// The changes in one state after another, in the order of their numbers. The
    /// second condition lets it use an index.
    static let changeToSettle = """
        SELECT n, length FROM change WHERE state = ? AND state IN (1, 2) AND n >= ?
        ORDER BY n LIMIT 1
        """

    /// Settles every change in this state again. One that fails doesn't hold up
    /// the others, unless it meets a damaged page: SQLite commits nothing after that. The engine
    /// can be stopped between two transactions.
    func settleChanges(in state: ChangeState, by writer: Writer) async -> SettledChanges {
        var all = SettledChanges()
        // Damage can give a change any number.
        var from: Int64? = .min
        while let first = from {
            do {
                let isShared = try maintenance() == nil
                let (settled, next, hasChanged) = try await transaction(
                    by: writer, letsEditsGo: isShared
                ) {
                    try settleBatch(
                        of: state, from: first, upTo: Self.batchLimit(isShared: isShared))
                }
                all.devices.formUnion(settled.devices)
                all.errors += settled.errors
                from = next
                if hasChanged { announceChange() }
                // A rebuild goes on, since nobody can write until it is done.
                if from != nil, writer == .engine { try Task.checkCancellation() }
            } catch {
                all.errors.append(error)
                all.isComplete = false
                return all
            }
        }
        return all
    }

    /// Settles as many changes as a transaction may hold.
    /// - Returns: also the number to go on from, or nil if there are no more.
    private func settleBatch(
        of state: ChangeState, from first: Int64, upTo limit: (count: Int, size: Int)
    ) throws -> (SettledChanges, next: Int64?, hasChanged: Bool) {
        var settled = SettledChanges()
        var hasChanged = false
        var (next, size, count) = (Optional(first), 0, 0)
        while let from = next, let row = try db.row(Self.changeToSettle, [state.rawValue, from]) {
            // A large change gets a transaction of its own.
            if count == limit.count || size > 0 && size + Int(row.int(1)) > limit.size {
                return (settled, from, hasChanged)
            }
            let change = row.int(0)
            next = change == .max ? nil : change + 1
            size += Int(row.int(1))
            count += 1
            do {
                try db.savepoint {
                    let (bytes, verdict) = try readChange(change)
                    if try settle(change, bytes, verdict, was: state) { hasChanged = true }
                    if case .valid(_, let header) = verdict { settled.devices.insert(header.device) }
                }
            } catch LogStoreError.notEnoughSpace where state == .waiting && db.isInTransaction {
                // It waits only for space now, like any other that this program knows.
                guard case .valid(_, let header) = try readChange(change).1 else { continue }
                try tables.setState(.pending, of: change, header)
                settled.devices.insert(header.device)
                hasChanged = true
            } catch {
                guard db.isInTransaction else { throw error }
                settled.errors.append(error)
            }
        }
        return (settled, nil, hasChanged)
    }

    /// Reads a change of the log and checks that its bytes give its id.
    func readChange(
        _ change: Int64, onAction: (Int, LogAction) throws -> Void = { _, _ in }
    ) throws -> (ByteSource, OperationVerdict) {
        var name = "\(change)"
        do {
            let id = try tables.id(of: change)
            name = id.hex
            guard let bytes = try tables.bytes(of: change) else {
                throw LogStoreError.damagedChange(name)
            }
            let verdict = try LogOperation.read(bytes, onAction: onAction)
            guard verdict.id == id else { throw LogStoreError.damagedChange(name) }
            return (bytes, verdict)
        } catch GraphStoreError.sqlite(let code, _, _)
            where [11 /* SQLITE_CORRUPT */, 18 /* SQLITE_TOOBIG */].contains(code & 0xff)
        {
            // No program stores a value that SQLite finds too long to read.
            throw LogStoreError.damagedChange(name)
        }
    }

    /// Applies the changes that waited for free space, if there is enough now.
    @discardableResult
    public func applyPendingChanges() async -> SettledChanges {
        await settleChanges(in: .pending, by: .engine)
    }

    /// After an update of the program, applies the changes that waited for it
    /// and that it knows.
    @discardableResult
    public func applyChangesThatWaitedForAnUpdate() async -> SettledChanges {
        await settleChanges(in: .waiting, by: .engine)
    }

    /// A large change can grow the WAL to about twelve times its size.
    func checkSpace(forChangeOf size: Int64) throws {
        guard size > options.itemCap, let available = options.availableSpace(directory) else {
            return
        }
        guard available >= 12 * size else {
            throw LogStoreError.notEnoughSpace(
                change: size, needed: 12 * size, available: available)
        }
    }

    // MARK: Reading

    /// Runs `body` on the graph as of one moment. A newer program may have
    /// changed the format since the last time.
    func read<T>(_ body: () throws -> T) throws -> T {
        if db.isInTransaction { return try body() }
        return try db.readTransaction {
            try Self.checkVersion(db)
            return try body()
        }
    }

    public func graphID() throws -> GraphID { try read { try tables.graphID() } }
    public func deviceID() throws -> DeviceID { try read { try tables.deviceID() } }
    public func mode() throws -> Mode { try read { try tables.mode() } }
    public func maintenance() throws -> Maintenance? { try read { try tables.maintenance() } }
    public func clock() throws -> HLC { try read { try tables.clock() } }
    public func notices() throws -> [String] { try read { try tables.notices() } }

    /// The bytes of a change in the log, whole. Nil if this device doesn't hold
    /// it.
    public func change(_ id: ChangeID) throws -> Data? {
        try read {
            guard let row = try db.row("SELECT n FROM change WHERE id = ?", [id]) else {
                return nil
            }
            return try tables.bytes(of: row.int(0)).map { try $0.read(0..<$0.count) }
        }
    }

    public func nodeExists(_ node: NodeID) throws -> Bool {
        try read { try tables.nodeExists(node) }
    }

    /// The edges in which the node has this place.
    public func edges(_ place: EdgePlace, _ node: NodeID) throws -> [LogEdge] {
        try read { try tables.edges(place, node) }
    }

    /// Every edge.
    public func edges() throws -> Set<LogEdge> {
        Set(try read { try db.rows("SELECT DISTINCT s, l, o FROM edge").map(LogTables.edge) })
    }

    /// Every node that exists.
    public func nodes() throws -> Set<NodeID> {
        let rows = try read {
            try db.rows(
                """
                SELECT n FROM node UNION SELECT s FROM edge UNION SELECT o FROM edge
                UNION SELECT l FROM edge UNION SELECT n FROM data WHERE hash IS NOT NULL
                """)
        }
        return Set(try rows.map { try $0.node(0) }).union([.origin])
    }

    public func dataVersions(of node: NodeID) throws -> [DataVersion] {
        try read { try tables.dataVersions(node) }
    }

    public func data(of node: NodeID) throws -> NodeData { NodeData(try dataVersions(of: node)) }

    public func times(of node: NodeID) throws -> NodeTimes {
        try read { try tables.times(node) ?? NodeTimes() }
    }
}
