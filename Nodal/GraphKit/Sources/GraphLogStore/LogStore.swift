import Dispatch
import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// One graph on this device: a directory with a SQLite database, which holds
/// the graph's log and the tables made from it, and blob files
/// (docs/storage-sync-next/local-database.md).
///
/// It works on a queue of its own, so that a write that waits for another
/// process blocks no thread of the cooperative pool.
public actor LogStore {
    /// Whether an engine syncs the graph.
    public enum Mode: String, Sendable {
        case local, synced
    }

    public enum Notice: Sendable {
        /// Another program is writing a large change, which can take minutes.
        /// Cancelling the task of the write interrupts the wait.
        case waitsForLargeChange
        /// Follows each `waitsForLargeChange`, also after an interruption.
        case waitEnded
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
        /// Tests stop a program between two transactions with this.
        var didCommit: @Sendable () throws -> Void = {}
        /// The free space of the volume of a directory, in bytes, if it says.
        var availableSpace: @Sendable (URL) -> Int64? = Options.volumeSpace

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

    /// Held during a long write transaction.
    private var longWriteLock: LongWriteLock?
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

    // MARK: Creating and opening

    /// Whether it has a database, which may still lack its tables: then opening
    /// it says that there is no graph.
    public static func isGraph(_ directory: URL) -> Bool {
        FileManager.default.fileExists(
            atPath: directory.appending(path: databaseFileName).path)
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
            guard try hasOnlyDatabase(directory) else {
                throw GraphStoreError.alreadyExists(directory)
            }
        }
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
        return try LogStore(at: directory, options: options)
    }

    /// Whether the directory is missing or empty, or has only what an interrupted
    /// creation left.
    public static func isFree(_ directory: URL) throws -> Bool {
        guard FileManager.default.fileExists(atPath: directory.path) else { return true }
        guard try hasOnlyDatabase(directory) else { return false }
        return try !isGraph(directory) || isEmpty(openDatabase(in: directory, create: false))
    }

    /// Whether the directory holds nothing but the database's files and an empty
    /// folder for blobs.
    private static func hasOnlyDatabase(_ directory: URL) throws -> Bool {
        let own = ["", "-wal", "-shm", "-journal"].map { databaseFileName + $0 }
        let blobs = directory.appending(path: "blobs").path
        return try FileManager.default.contentsOfDirectory(atPath: directory.path)
            .allSatisfy { own.contains($0) || $0 == "blobs" }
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
    private static func isEmpty(_ db: SQLiteConnection) throws -> Bool {
        try db.row("SELECT 1 FROM sqlite_schema LIMIT 1") == nil
            && db.row("PRAGMA user_version")?.int(0) == 0
    }

    private static func databaseFile(in directory: URL) -> FileID? {
        FileID(directory.appending(path: databaseFileName).path)
    }

    static func openDatabase(in directory: URL, create: Bool) throws -> SQLiteConnection {
        let db = try SQLiteConnection(
            path: directory.appending(path: databaseFileName).path, create: create)
        // Checkpoints reach stable storage whichever program runs them, and
        // the WAL shrinks again after a long transaction. With the default cache of
        // 2 MB, receiving many changes writes twice as much: pages that don't fit go
        // to the WAL before the commit, and again later. SQLite is built with its
        // default options, so whatever has to be otherwise is set here.
        try db.execute(
            """
            PRAGMA checkpoint_fullfsync = 1; \(flushing);
            PRAGMA foreign_keys = OFF; PRAGMA journal_size_limit = 67108864;
            PRAGMA cache_size = -8000;
            """)
        return db
    }

    /// Opens an existing graph, unless it is being removed from this device. This writes
    /// nothing, and with `readOnly` nothing else does either.
    public init(at directory: URL, options: Options, readOnly: Bool = false) throws {
        guard Self.isGraph(directory) else { throw GraphStoreError.notAGraph(directory) }
        self.directory = directory
        self.options = options
        isReadOnly = readOnly
        blobs = ContentStore(root: directory.appending(path: "blobs"))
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

    private static func checkVersion(_ db: SQLiteConnection) throws {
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
        /// It asks the engine for something, or takes that back, which changes nothing
        /// of the graph.
        case request
        /// It also writes while a new device reads the history.
        case engine
        /// It may go on where another program was interrupted.
        case rebuild

        func mayWrite(during maintenance: Maintenance) -> Bool {
            switch self {
            case .client: false
            case .request: maintenance != .removing
            case .engine: maintenance == .joining
            case .rebuild: maintenance == .rebuilding
            }
        }
    }

    /// Runs `body` in a write transaction. A writer that finds the database
    /// locked fails after 5 seconds, unless a long write is running, which it
    /// waits for.
    /// - Parameter isFlushed: whether it must be on stable storage when this
    ///   returns, as a change of this device, or what something outside the
    ///   database relies on. Everything else can be received or made again.
    func transaction<T>(
        by writer: Writer = .client, isFlushed: Bool = false, _ body: () throws -> T
    ) async throws -> T {
        guard !isReadOnly else { throw LogStoreError.readOnly }
        while true {
            do {
                try db.execute(
                    isFlushed
                        ? Self.flushing
                        : "PRAGMA synchronous = NORMAL; PRAGMA fullfsync = 0")
                let result = try checkedTransaction(by: writer, body)
                try options.didCommit()
                return result
            } catch GraphStoreError.sqlite(let code, let message, let context)
                where code & 0xff == 5 /* SQLITE_BUSY */ && context == "BEGIN IMMEDIATE"
            {
                guard try LongWriteLock.isHeld(in: directory) else {
                    throw GraphStoreError.sqlite(code: code, message: message, context: context)
                }
                options.onNotice(.waitsForLargeChange)
                defer { options.onNotice(.waitEnded) }
                try await LongWriteLock.waitUntilFree(in: directory)
            }
        }
    }

    private func checkedTransaction<T>(by writer: Writer, _ body: () throws -> T) throws -> T {
        defer {
            longWriteLock = nil
            transactions += 1
        }
        return try db.immediateTransaction {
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

    func announceLongWrite() throws {
        if longWriteLock == nil { longWriteLock = try LongWriteLock(directory: directory) }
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
                becameLarge: announceLongWrite)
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

    func announceChange() {
        DarwinNotification.post()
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
    /// transaction as small changes do.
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
            // Read before the lock is taken, since a large one takes a while.
            var batches: [Batch] = []
            var (count, size) = (0, 0)
            repeat {
                batches.append(
                    try nextBatch(of: &left[batches.count].rest, count: &count, size: &size))
            } while left[batches.count - 1].rest.isAtEnd && batches.count < left.count
            left = try await transaction(by: .engine) { [left] in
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
        of changes: inout LogSegment.Changes, count: inout Int, size: inout Int
    ) throws -> Batch {
        var batch: Batch = []
        while count < Self.batchCount {
            var rest = changes
            guard var bytes = try rest.next(), size == 0 || size + bytes.count <= Self.batchSize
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
    private func receive(
        _ bytes: ByteSource, _ verdict: OperationVerdict, _ id: ChangeID
    ) throws -> Int64 {
        let (change, state) = try tables.change(id)
        guard state == .named else { return change }
        if bytes.count > options.itemCap { try announceLongWrite() }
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
    private func settle(
        _ change: Int64, _ bytes: ByteSource, _ verdict: OperationVerdict, was state: ChangeState
    ) throws {
        switch verdict {
        case .valid(_, let header):
            if bytes.count > options.itemCap {
                try announceLongWrite()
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
            try tables.addNotice(.upgradeNeeded, Self.changesWait)
        case .invalid(let id, let device, let reason):
            try tables.setState(.invalid, of: change, device: device)
            let writer = device.map { " of device \($0.hex)" } ?? ""
            try tables.addNotice(
                .invalidChange,
                "the change \(id.hex)\(writer) is invalid and was skipped: \(reason) "
                    + "(invalid-change)")
        case .noID: throw LogStoreError.damagedChange("\(change)")
        }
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
        SELECT n, length FROM change WHERE state = ? AND state IN (1, 2) AND n > ?
        ORDER BY n LIMIT 1
        """

    /// Settles every change in this state again. One that fails doesn't hold up
    /// the others.
    func settleChanges(in state: ChangeState, by writer: Writer) async -> SettledChanges {
        var all = SettledChanges()
        var last: Int64? = 0
        while let first = last {
            do {
                let (settled, next) = try await transaction(by: writer) {
                    try settleBatch(of: state, after: first)
                }
                all.devices.formUnion(settled.devices)
                all.errors += settled.errors
                last = next
                if !settled.devices.isEmpty { announceChange() }
            } catch {
                all.errors.append(error)
                all.isComplete = false
                return all
            }
        }
        return all
    }

    /// Settles as many changes as a transaction may hold.
    /// - Returns: also the last of them, or nil if there are no more.
    private func settleBatch(
        of state: ChangeState, after first: Int64
    ) throws -> (SettledChanges, last: Int64?) {
        var settled = SettledChanges()
        var (last, size, count) = (first, 0, 0)
        while let row = try db.row(Self.changeToSettle, [state.rawValue, last]) {
            // A large change gets a transaction of its own.
            if count == Self.batchCount || size > 0 && size + Int(row.int(1)) > Self.batchSize {
                return (settled, last)
            }
            last = row.int(0)
            size += Int(row.int(1))
            count += 1
            do {
                try db.savepoint {
                    let (bytes, verdict) = try readChange(last)
                    try settle(last, bytes, verdict, was: state)
                    if case .valid(_, let header) = verdict { settled.devices.insert(header.device) }
                }
            } catch LogStoreError.notEnoughSpace where state == .waiting && db.isInTransaction {
                // It waits only for space now, like any other that this program knows.
                guard case .valid(_, let header) = try readChange(last).1 else { continue }
                try tables.setState(.pending, of: last, header)
                settled.devices.insert(header.device)
            } catch {
                guard db.isInTransaction else { throw error }
                settled.errors.append(error)
            }
        }
        return (settled, nil)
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
        } catch GraphStoreError.sqlite(let code, _, _) where code & 0xff == 11 /* SQLITE_CORRUPT */ {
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
        return Set(rows.map { NodeID($0.text(0))! }).union([.origin])
    }

    public func dataVersions(of node: NodeID) throws -> [DataVersion] {
        try read { try tables.dataVersions(node) }
    }

    public func data(of node: NodeID) throws -> NodeData { NodeData(try dataVersions(of: node)) }

    public func times(of node: NodeID) throws -> NodeTimes {
        try read { try tables.times(node) ?? NodeTimes() }
    }
}
