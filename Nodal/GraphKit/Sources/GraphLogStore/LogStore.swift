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
        /// Changes from further ahead of the clock wait.
        public var maxDrift: Int64
        /// The identifier of this machine for the copy marker.
        public var machineID: @Sendable () throws -> Data
        /// Called with what the user is to be told of a write that goes on.
        public var onNotice: @Sendable (Notice) -> Void
        /// Tests make operations large with less.
        var itemCap = ItemReader.itemCap
        var warningSize = LogOperation.warningSize

        public init(
            now: @escaping @Sendable () -> Int64 = Options.systemNow,
            maxDrift: Int64 = HLC.maxDrift,
            machineID: @escaping @Sendable () throws -> Data = MachineIdentity.current,
            onNotice: @escaping @Sendable (Notice) -> Void = { _ in }
        ) {
            self.now = now
            self.maxDrift = maxDrift
            self.machineID = machineID
            self.onNotice = onNotice
        }

        public static let systemNow: @Sendable () -> Int64 = {
            Int64((Date().timeIntervalSince1970 * 1000).rounded(.down))
        }
    }

    public static let databaseFileName = "graph.sqlite3"

    public nonisolated let directory: URL
    public nonisolated let blobs: ContentStore
    let options: Options
    private let isReadOnly: Bool
    let db: SQLiteConnection
    var tables: LogTables { LogTables(db: db, itemCap: options.itemCap) }

    private let queue: DispatchSerialQueue
    public nonisolated var unownedExecutor: UnownedSerialExecutor {
        queue.asUnownedSerialExecutor()
    }

    private var isKnownNotToBeACopy = false
    /// Held during a long write transaction.
    private var longWriteLock: LongWriteLock?

    // MARK: Creating and opening

    public static func isGraph(_ directory: URL) -> Bool {
        FileManager.default.fileExists(
            atPath: directory.appending(path: databaseFileName).path)
    }

    /// Creates a graph in a directory that has none.
    /// - Parameter keepsFullLog: whether a synced graph keeps every operation
    ///   on this device. By default it does on a Mac.
    public static func create(
        at directory: URL, mode: Mode = .local, graph: GraphID = .random(),
        keepsFullLog: Bool = keepsFullLogByDefault, options: Options = Options()
    ) throws -> LogStore {
        guard !isGraph(directory) else {
            throw GraphStoreError.alreadyExists(directory)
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
        let path = directory.appending(path: databaseFileName).path
        var isComplete = false
        // Half a graph would be in the way of another attempt.
        defer {
            if !isComplete {
                for suffix in ["", "-wal", "-shm"] {
                    try? FileManager.default.removeItem(atPath: path + suffix)
                }
            }
        }
        let db = try SQLiteConnection(path: path, create: true)
        try db.execute("PRAGMA journal_mode = WAL")
        let marker = try MachineIdentity.copyMarker(
            machine: try options.machineID(), databasePath: path)
        try db.immediateTransaction {
            try db.execute(LogSchema.v1)
            let settings: [(String, any SQLBindable)] = [
                ("graph_id", graph), ("device_id", DeviceID.random()), ("mode", mode.rawValue),
                ("hlc_wall", 0), ("hlc_counter", 0), ("next_seq", 1),
                ("maintenance", SQLValue.null), ("copy_marker", marker), ("pin_all", 0),
                ("full_log", keepsFullLog ? 1 : 0),
            ]
            for (key, value) in settings {
                try LogTables(db: db, itemCap: options.itemCap).setMeta(key, value)
            }
            try db.execute("PRAGMA user_version = \(LogSchema.version)")
        }
        isComplete = true
        return try LogStore(at: directory, options: options)
    }

    public static var keepsFullLogByDefault: Bool {
        #if os(macOS) || targetEnvironment(macCatalyst)
        true
        #else
        false
        #endif
    }

    /// Opens an existing graph. This writes nothing, and with `readOnly`
    /// nothing else does either.
    public init(at directory: URL, options: Options = Options(), readOnly: Bool = false) throws {
        guard Self.isGraph(directory) else { throw GraphStoreError.notAGraph(directory) }
        self.directory = directory
        self.options = options
        isReadOnly = readOnly
        blobs = ContentStore(root: directory.appending(path: "blobs"))
        queue = DispatchSerialQueue(label: "LogStore \(directory.lastPathComponent)")
        db = try SQLiteConnection(
            path: directory.appending(path: Self.databaseFileName).path, create: false)
        // Checkpoints reach stable storage whichever program runs them, and
        // the WAL shrinks again after a long transaction.
        try db.execute(
            """
            PRAGMA foreign_keys = OFF; PRAGMA checkpoint_fullfsync = 1;
            PRAGMA journal_size_limit = 67108864;
            """)
        if readOnly { try db.execute("PRAGMA query_only = 1") }
        try Self.checkVersion(db)
    }

    private static func checkVersion(_ db: SQLiteConnection) throws {
        let version = try db.row("PRAGMA user_version")?.int(0) ?? 0
        // The prototype's.
        guard version != 1 else { throw LogStoreError.prototypeDatabase }
        guard version <= LogSchema.version else {
            throw GraphStoreError.newerSchema(found: version, supported: LogSchema.version)
        }
        guard version == LogSchema.version else {
            throw GraphStoreError.unexpectedSchema(found: version)
        }
    }

    // MARK: Transactions

    /// Runs `body` in a write transaction. A writer that finds the database
    /// locked fails after 5 seconds, unless a long write is running, which it
    /// waits for.
    /// - Parameter isOwnChange: whether it writes an operation of this device,
    ///   which must be on stable storage when this returns. Everything else
    ///   can be received or made again.
    /// - Parameter isRebuilding: whether it is part of a rebuild from the log,
    ///   which may go on where another program was interrupted.
    func transaction<T>(
        isOwnChange: Bool = false, isRebuilding: Bool = false, _ body: () throws -> T
    ) async throws -> T {
        guard !isReadOnly else { throw LogStoreError.readOnly }
        while true {
            do {
                try takeNewIdentityIfCopied(isRebuilding: isRebuilding)
                try db.execute(
                    isOwnChange
                        ? "PRAGMA synchronous = FULL; PRAGMA fullfsync = 1"
                        : "PRAGMA synchronous = NORMAL; PRAGMA fullfsync = 0")
                return try checkedTransaction(isRebuilding: isRebuilding, body)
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

    private func checkedTransaction<T>(
        isRebuilding: Bool, _ body: () throws -> T
    ) throws -> T {
        defer { longWriteLock = nil }
        return try db.immediateTransaction {
            // Another process may have changed these since the last write.
            try Self.checkVersion(db)
            if let maintenance = try tables.maintenance(),
                try !(isRebuilding && isUnfinishedReplay())
            {
                throw GraphStoreError.inMaintenance(maintenance)
            }
            return try body()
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
        let (result, changed) = try await transaction(isOwnChange: true) {
            let change = try LogTransaction(
                tables: tables, now: options.now(), isImport: isImport,
                becameLarge: announceLongWrite,
                warningSize: options.warningSize,
                warnOfSize: { [options] in options.onNotice(.changeIsLarge) })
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

    // MARK: Copies

    /// Gives a database that was copied, restored or moved to another volume
    /// a new device id before it writes: two databases must never write under
    /// one id (docs/storage-sync-next/copies-and-device-identity.md).
    private func takeNewIdentityIfCopied(isRebuilding: Bool) throws {
        if isKnownNotToBeACopy { return }
        let marker = try MachineIdentity.copyMarker(
            machine: try options.machineID(),
            databasePath: directory.appending(path: Self.databaseFileName).path)
        if try tables.meta("copy_marker").blob != marker {
            try checkedTransaction(isRebuilding: isRebuilding) {
                if try tables.meta("copy_marker").blob != marker {
                    try takeNewIdentity(marker: marker)
                }
            }
        }
        isKnownNotToBeACopy = true
    }

    /// The old id's operations stay, as history that both copies share. In a
    /// synced graph, those above `uploaded_seq` would have to move to the new
    /// id, for which questions are open.
    private func takeNewIdentity(marker: Data) throws {
        let old = try tables.deviceID()
        if try tables.mode() == .synced {
            let uploaded = try tables.uploadedSeq()
            let pending = try db.row(
                "SELECT count(*) FROM op WHERE device = ? AND seq > ?", [old, uploaded])!.int(0)
            guard pending == 0 else { throw LogStoreError.copyWithPendingChanges(count: pending) }
            try tables.setAppliedSeq(old, uploaded)
        }
        try tables.setMeta("device_id", DeviceID.random())
        try tables.setMeta("copy_marker", marker)
        try tables.setMeta("next_seq", 1)
        try db.execute(
            """
            UPDATE sync_state SET value = 0 WHERE key IN ('uploaded_seq', 'cut_seq');
            DELETE FROM sync_state WHERE key IN ('uploaded_key', 'uploaded_etag');
            """)
    }

    // MARK: Received changes

    /// Records the last seq that another device announced. Only changes up to
    /// it apply.
    public func setHead(_ head: UInt64, of device: DeviceID) async throws {
        try await transaction {
            try db.run(
                """
                INSERT INTO device (device, head) VALUES (?, ?)
                ON CONFLICT (device) DO UPDATE SET head = excluded.head
                """, [device, head])
        }
    }

    /// Small changes share a transaction up to this many bytes.
    static let batchSize = 1_024 * 1_024

    /// Stores the operations of an opened segment that this device doesn't
    /// have, and applies those that can apply. A segment that isn't valid
    /// changes nothing. Operations from `limit` on are left out.
    ///
    /// The bucket's operation replaces a different one that waits here, which
    /// a notice says. The caller has checked that no segment holds the latter.
    ///
    /// Then call `applyWaitingChanges`, since they may apply now.
    public func receive(
        segment: sending ByteSource, of device: DeviceID, seqs: ClosedRange<UInt64>,
        before limit: UInt64 = .max
    ) async throws -> LogSegment.Verdict {
        try await store(segment, of: device, seqs: seqs, before: limit)
    }

    private func store(
        _ segment: ByteSource, of device: DeviceID, seqs: ClosedRange<UInt64>,
        before limit: UInt64
    ) async throws -> LogSegment.Verdict {
        var operations: [(verdict: OperationVerdict, bytes: ByteSource)] = []
        let verdict = try LogSegment.read(
            segment, graph: try tables.graphID(), device: device, seqs: seqs
        ) { verdict, bytes in
            if let id = verdict.id, id.seq < limit { operations.append((verdict, bytes)) }
        }
        guard verdict == .valid else { return verdict }
        var next = 0
        while next < operations.count {
            next = try await transaction {
                guard try tables.deviceID() != device else {
                    throw LogStoreError.ownOperationReceived(seq: seqs.lowerBound)
                }
                var size = 0
                var end = next
                var replaced: [UInt64] = []
                repeat {
                    size += operations[end].bytes.count
                    if try dropDifferentWaitingChange(operations[end].bytes, operations[end].verdict) {
                        replaced.append(operations[end].verdict.id!.seq)
                    }
                    try receive(operations[end].bytes, operations[end].verdict)
                    end += 1
                } while end < operations.count
                    && size + operations[end].bytes.count <= Self.batchSize
                if let first = replaced.first, let last = replaced.last {
                    try tables.addNotice(
                        .copyDiverged,
                        "\(replaced.count) waiting changes of device \(device.hex), with seqs "
                            + "from \(first) to \(last), differed from those in the remote, "
                            + "which replaced them; perhaps one of two histories was deleted from "
                            + "the remote")
                }
                return end
            }
            announceChange()
        }
        return verdict
    }

    /// Forgets the operation in `deferred` with the id of this one if its bytes
    /// differ. Returns whether it did.
    private func dropDifferentWaitingChange(
        _ bytes: ByteSource, _ verdict: OperationVerdict
    ) throws -> Bool {
        guard let id = verdict.id, id.seq > (try tables.appliedSeq(id.device)),
            let waiting = try tables.operation(id, in: .deferred)
        else { return false }
        var isSame = waiting.count == bytes.count
        for start in stride(from: 0, to: bytes.count, by: Self.batchSize) where isSame {
            let range = start..<min(start + Self.batchSize, bytes.count)
            isSame = try waiting.read(range) == bytes.read(range)
        }
        if !isSame { try tables.deleteOperation(id, in: .deferred) }
        return !isSame
    }

    /// Applies the changes in `deferred` that can apply now, such as those
    /// behind a gap that has closed or that an older version didn't know.
    /// - Parameter limits: the devices whose changes may apply, each with a seq
    ///   from which on none may. Without it, those of every device may.
    /// - Returns: when the first change that waits for the clock can apply, in
    ///   milliseconds since the epoch.
    @discardableResult
    public func applyWaitingChanges(
        before limits: [DeviceID: UInt64]? = nil
    ) async throws -> Int64? {
        let devices = try db.rows("SELECT DISTINCT device FROM deferred")
            .map { DeviceID(uncheckedBytes: $0.blob(0)) }
        var due: Int64?
        for device in devices {
            guard let limit = limits.map({ $0[device] }) ?? .max else { continue }
            var goesOn = true
            while goesOn {
                let applied: Int
                (goesOn, applied) = try await transaction {
                    try dropAppliedChanges(of: device)
                    var size = 0
                    while size < Self.batchSize {
                        let id = OperationID(device: device, seq: try tables.appliedSeq(device) + 1)
                        guard id.seq < limit,
                            let bytes = try tables.operation(id, in: .deferred)
                        else {
                            return (false, size)
                        }
                        // A large change gets a transaction of its own.
                        if size > 0, bytes.count > options.itemCap { return (true, size) }
                        let verdict = try LogOperation.read(bytes)
                        guard try receive(bytes, verdict) else {
                            if case .valid(let header) = verdict,
                                try tables.isAnnounced(id)
                            {
                                let wall = max(header.timestamp.wall, .min + options.maxDrift)
                                let time = wall - options.maxDrift
                                due = min(due ?? time, time)
                            }
                            return (false, size)
                        }
                        size += bytes.count
                    }
                    return (true, size)
                }
                if applied > 0 { announceChange() }
            }
        }
        return due
    }

    private func dropAppliedChanges(of device: DeviceID) throws {
        let applied = try tables.appliedSeq(device)
        for table in ["deferred", "deferred_chunk"] {
            try db.run("DELETE FROM \(table) WHERE device = ? AND seq <= ?", [device, applied])
        }
    }

    /// Applies one received operation, or stores it in `deferred` with the
    /// reason why it waits. Returns whether it applied.
    @discardableResult
    func receive(_ bytes: ByteSource, _ verdict: OperationVerdict) throws -> Bool {
        guard let id = verdict.id else { return false }
        let applied = try tables.appliedSeq(id.device)
        if id.seq <= applied {
            try tables.deleteOperation(id, in: .deferred)
            return false
        }
        if bytes.count > options.itemCap { try announceLongWrite() }

        var timestamp: HLC?
        if case .valid(let header) = verdict { timestamp = header.timestamp }
        func wait(_ reason: String) throws -> Bool {
            let row = try db.row(
                "SELECT reason FROM deferred WHERE device = ? AND seq = ?", [id.device, id.seq])
            if row == nil {
                try tables.store(
                    bytes, of: id, in: .deferred, timestamp: timestamp, reason: reason)
            } else if row?.text(0) != reason {
                try db.run(
                    "UPDATE deferred SET reason = ? WHERE device = ? AND seq = ?",
                    [reason, id.device, id.seq])
            }
            return false
        }

        if case .waits(_, let part) = verdict {
            try tables.addNotice(
                .upgradeNeeded,
                "changes of device \(id.device.hex) wait for an update of this program")
            if case .formatVersion(let version) = part {
                return try wait("unknown format version \(version)")
            }
            return try wait("unknown kind or key")
        }
        guard id.seq == applied + 1, try tables.isAnnounced(id) else {
            return try wait("gap")
        }
        if case .valid(let header) = verdict {
            guard try apply(bytes, header) else { return try wait("clock drift") }
        } else if case .invalid(_, let reason) = verdict {
            // It applies as nothing.
            let message =
                "change \(id.seq) of device \(id.device.hex) is invalid and was skipped: "
                + "\(reason) (invalid-operation)"
            try tables.setSyncState(
                SyncStateKey.invalidOperations,
                (try tables.syncState(SyncStateKey.invalidOperations)?.int64 ?? 0) + 1)
            try tables.setSyncState(SyncStateKey.lastError, message)
            try tables.addNotice(.invalidOperation, message)
        }
        if try tables.mode() == .local || tables.keepsFullLog() {
            try tables.store(bytes, of: id, in: .op, timestamp: timestamp)
        }
        try tables.setAppliedSeq(id.device, id.seq)
        try tables.deleteOperation(id, in: .deferred)
        return true
    }

    /// Applies the actions of a valid operation, unless its time is too far
    /// ahead. Returns whether it did.
    func apply(_ bytes: ByteSource, _ header: OperationHeader) throws -> Bool {
        guard let clock = try tables.clock().receiving(
            header.timestamp, now: options.now(), maxDrift: options.maxDrift)
        else { return false }
        _ = try LogOperation.read(bytes) { index, action in
            try tables.apply(
                action,
                tag: ActionTag(
                    device: header.id.device, seq: header.id.seq, index: UInt64(index)),
                timestamp: header.timestamp, isImport: header.isImport)
        }
        try tables.setClock(clock)
        return true
    }

    // MARK: Reading

    public func graphID() throws -> GraphID { try tables.graphID() }
    public func deviceID() throws -> DeviceID { try tables.deviceID() }
    public func mode() throws -> Mode { try tables.mode() }
    public func maintenance() throws -> Maintenance? { try tables.maintenance() }
    public func clock() throws -> HLC { try tables.clock() }
    public func notices() throws -> [String] { try tables.notices() }

    /// The last seq applied of each device.
    public func versionVector() throws -> [DeviceID: UInt64] {
        Dictionary(
            uniqueKeysWithValues: try db.rows("SELECT device, seq FROM version_vector").map {
                (DeviceID(uncheckedBytes: $0.blob(0)), $0.uint(1))
            })
    }

    /// The bytes of an operation in the log, whole.
    public func operation(_ id: OperationID) throws -> Data? {
        try db.readTransaction {
            try tables.operation(id, in: .op).map { try $0.read(0..<$0.count) }
        }
    }

    public func nodeExists(_ node: NodeID) throws -> Bool { try tables.nodeExists(node) }

    /// The edges in which the node has this place.
    public func edges(_ place: EdgePlace, _ node: NodeID) throws -> [LogEdge] {
        try tables.edges(place, node)
    }

    /// Every edge.
    public func edges() throws -> Set<LogEdge> {
        Set(try db.rows("SELECT DISTINCT s, l, o FROM edge").map(LogTables.edge))
    }

    /// Every node that exists.
    public func nodes() throws -> Set<NodeID> {
        let rows = try db.rows(
            """
            SELECT n FROM node UNION SELECT s FROM edge UNION SELECT o FROM edge
            UNION SELECT l FROM edge UNION SELECT n FROM data WHERE hash IS NOT NULL
            """)
        return Set(rows.map { NodeID($0.text(0))! }).union([.origin])
    }

    public func dataVersions(of node: NodeID) throws -> [DataVersion] {
        try tables.dataVersions(node)
    }

    public func data(of node: NodeID) throws -> NodeData { NodeData(try tables.dataVersions(node)) }

    public func times(of node: NodeID) throws -> NodeTimes {
        try tables.times(node) ?? NodeTimes()
    }
}
