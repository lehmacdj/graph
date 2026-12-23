import Dispatch
import Foundation
import Synchronization

/// What changed in a graph, for observers that keep views up to date.
public enum GraphChange: Sendable, Equatable {
    /// A commit in this process touched these nodes: their edges, existence
    /// or data, or their data became available locally.
    case nodes(Set<String>)
    /// Another process committed to the database; anything may have changed.
    case external
}

/// A node's data as seen from this device.
public enum DataState: Sendable, Equatable {
    case none
    case local(BlobRef, URL)
    /// Referenced by the graph, but its file isn't on this device.
    case remote(BlobRef)
}

/// One node's materialized record. Edges are compared exactly (see
/// `GraphEdge`), so labels that differ only in Unicode normalization stay
/// apart.
public struct NodeRecord: Sendable, Equatable {
    public var id: String
    /// Live edges whose source is the node.
    public var outgoing: Set<GraphEdge>
    /// Live edges whose sink is the node.
    public var incoming: Set<GraphEdge>
    public var data: BlobRef?
}

/// One local SQLite graph (a directory with `graph.sqlite3` and `blobs/`),
/// with the tables of the removed prototype (docs/storage-sync.md at 809106c0).
/// Such a graph can't be synced. This store is temporary: `GraphLogStore`
/// (docs/storage-sync-next/local-database.md) replaces it, and it stays only
/// until Nodal's repository uses that one.
///
/// All database access runs on the actor's own serial queue, so a write
/// waiting on another process's lock (up to the 5 s busy timeout) blocks that
/// queue rather than a thread of the cooperative pool.
public actor GraphStore {
    /// `meta.mode`: the prototype's sync engine kept operations in a synced
    /// graph, which this store refuses to open.
    enum Mode: String {
        case local
        case synced
    }

    public struct Options: Sendable {
        /// The physical clock, in milliseconds since the Unix epoch.
        public var now: @Sendable () -> Int64
        /// The 16-byte identifier of this machine for the copy marker
        /// (`MachineIdentity.current` unless a test simulates another
        /// machine).
        public var machineID: @Sendable () throws -> Data

        public init(
            now: @escaping @Sendable () -> Int64 = Options.systemNow,
            machineID: @escaping @Sendable () throws -> Data = MachineIdentity.current
        ) {
            self.now = now
            self.machineID = machineID
        }

        public static let systemNow: @Sendable () -> Int64 = {
            Int64((Date().timeIntervalSince1970 * 1000).rounded(.down))
        }
    }

    public static let databaseFileName = "graph.sqlite3"

    public nonisolated let directory: URL
    public nonisolated let blobs: BlobStore
    public nonisolated let options: Options

    private struct Identity {
        var graph: GraphID
        var device: DeviceID
    }

    /// The graph and device ids as last read from the database. Write
    /// transactions read them again, since another process may give the
    /// database a new identity while this one has it open.
    private nonisolated let identity: Mutex<Identity>
    public nonisolated var graphID: GraphID { identity.withLock { $0.graph } }
    public nonisolated var deviceID: DeviceID { identity.withLock { $0.device } }

    let db: SQLiteConnection
    var tables: GraphTables { GraphTables(db: db) }
    nonisolated var databasePath: String { directory.appending(path: Self.databaseFileName).path }

    private let queue: DispatchSerialQueue
    public nonisolated var unownedExecutor: UnownedSerialExecutor {
        queue.asUnownedSerialExecutor()
    }

    /// Opened only to read: never writes, not even a new identity.
    public nonisolated let isReadOnly: Bool
    /// Whether the copy marker was compared since opening. While maintenance
    /// is set the check waits, and the first write after it is clear checks.
    private var copyMarkerChecked = false

    private var subscribers: [UUID: AsyncStream<GraphChange>.Continuation] = [:]
    private var externalObserver: Task<Void, Never>?
    private var lastDataVersion: Int64 = 0

    // MARK: Creating and opening

    public static func isGraph(_ directory: URL) -> Bool {
        FileManager.default.fileExists(
            atPath: directory.appending(path: databaseFileName).path)
    }

    /// Creates a new graph directory.
    public static func create(
        at directory: URL, graphID: GraphID = .random(),
        options: Options = Options()
    ) async throws -> GraphStore {
        let path = directory.appending(path: databaseFileName)
        guard !isGraph(directory) else { throw GraphStoreError.alreadyExists(directory) }
        do {
            try FileManager.default.createDirectory(
                at: directory.appending(path: "blobs"), withIntermediateDirectories: true)
        } catch {
            throw GraphStoreError.fileSystem(
                path: directory.path, errno: Int32((error as NSError).code))
        }
        let db = try SQLiteConnection(path: path.path, create: true)
        try db.execute("PRAGMA journal_mode = WAL")
        let marker = try MachineIdentity.copyMarker(
            machine: try options.machineID(), databasePath: path.path)
        try db.immediateTransaction {
            try db.execute(Schema.v1)
            let tables = GraphTables(db: db)
            try tables.setMeta("graph_id", graphID)
            try tables.setMeta("device_id", DeviceID.random())
            try tables.setMeta("mode", Mode.local.rawValue)
            try tables.setClock(.zero)
            try tables.setMeta("next_seq", UInt64(1))
            try tables.setMaintenance(nil)
            try tables.setMeta("copy_marker", marker)
            try db.execute("PRAGMA user_version = \(Schema.version)")
        }
        return try await open(at: directory, options: options)
    }

    private init(opening directory: URL, options: Options, readOnly: Bool) throws {
        guard GraphStore.isGraph(directory) else { throw GraphStoreError.notAGraph(directory) }
        self.directory = directory
        self.options = options
        self.isReadOnly = readOnly
        self.blobs = BlobStore(root: directory.appending(path: "blobs"))
        self.queue = DispatchSerialQueue(label: "GraphStore \(directory.lastPathComponent)")
        let db = try SQLiteConnection(
            path: directory.appending(path: GraphStore.databaseFileName).path, create: false)
        self.db = db
        try db.execute("PRAGMA foreign_keys = OFF")
        try db.execute("PRAGMA synchronous = NORMAL")
        if readOnly {
            try db.execute("PRAGMA query_only = 1")
        } else {
            try db.execute("PRAGMA journal_mode = WAL")
        }
        try GraphStore.checkVersion(db)
        let tables = GraphTables(db: db)
        guard try tables.mode() == .local else {
            throw GraphStoreError.prototypeSyncedGraph(directory)
        }
        identity = Mutex(Identity(graph: try tables.graphID(), device: try tables.deviceID()))
        lastDataVersion = try db.row("PRAGMA data_version")?.int(0) ?? 0
    }

    private static func checkVersion(_ db: SQLiteConnection) throws {
        let version = try db.row("PRAGMA user_version")?.int(0) ?? 0
        guard version <= Schema.version else {
            throw GraphStoreError.newerSchema(found: version, supported: Schema.version)
        }
        guard version == Schema.version else {
            throw GraphStoreError.unexpectedSchema(found: version)
        }
    }

    /// Opens an existing graph. Refuses databases with a newer schema, and
    /// those that the prototype synced. A database that was copied (its copy
    /// marker differs) takes a new identity before anything else is written;
    /// opening writes nothing else. With `readOnly`, the store never writes
    /// at all, so it does not check the copy marker either.
    public static func open(
        at directory: URL, options: Options = Options(), readOnly: Bool = false
    ) async throws -> GraphStore {
        let store = try GraphStore(opening: directory, options: options, readOnly: readOnly)
        if !readOnly { try await store.checkCopyMarker() }
        return store
    }

    // MARK: Transactions

    /// Runs `body` in a write transaction (`BEGIN IMMEDIATE`) after checking
    /// the database: a schema this version knows, and no maintenance.
    /// Checking at every write, not only on opening, catches another process
    /// that changed the database meanwhile.
    private func transaction<T>(_ body: () throws -> T) throws -> T {
        try checkCopyMarker()
        return try db.immediateTransaction {
            try GraphStore.checkVersion(db)
            if let maintenance = try tables.maintenance() {
                throw GraphStoreError.inMaintenance(maintenance)
            }
            try refreshIdentity()
            return try body()
        }
    }

    private func refreshIdentity() throws {
        let current = Identity(graph: try tables.graphID(), device: try tables.deviceID())
        identity.withLock { $0 = current }
    }

    // MARK: Copies of a database

    /// The copy marker this database should have: this machine's identifier
    /// and the database file's inode.
    func currentCopyMarker() throws -> Data {
        try MachineIdentity.copyMarker(machine: try options.machineID(), databasePath: databasePath)
    }

    /// Compares the copy marker with this machine and file, once per store:
    /// a database that was copied, restored or moved takes a new identity
    /// before it writes. While maintenance is set the check waits, and
    /// the first write after it is clear checks.
    private func checkCopyMarker() throws {
        guard !copyMarkerChecked, !isReadOnly else { return }
        let current = try currentCopyMarker()
        func waits() -> Bool {
            do {
                return try tables.maintenance() != nil
            } catch {
                return true  // an unknown maintenance value waits too
            }
        }
        if waits() { return }
        if try tables.meta("copy_marker")?.blob == current {
            copyMarkerChecked = true
            return
        }
        let tookNewIdentity: Bool? = try db.immediateTransaction {
            try GraphStore.checkVersion(db)
            if waits() { return nil }
            switch try tables.meta("copy_marker")?.blob {
            case current?:
                return false
            case nil:
                // Created by a version that did not record one.
                try tables.setMeta("copy_marker", current)
                return false
            default:
                try takeNewIdentityInTransaction(marker: current)
                return true
            }
        }
        guard let tookNewIdentity else { return }
        copyMarkerChecked = true
        DarwinNotification.post()
        if tookNewIdentity { emit(.external) }
    }

    /// A fresh device id and copy marker. The tags stay: other tags never
    /// name them.
    private func takeNewIdentityInTransaction(marker: Data) throws {
        try tables.setMeta("device_id", DeviceID.random())
        try tables.setMeta("copy_marker", marker)
        try refreshIdentity()
    }

    // MARK: Reading

    /// The maintenance in progress, if any. While one is, nobody can write.
    public func maintenance() throws -> Maintenance? { try tables.maintenance() }

    public func nodeExists(_ n: String) throws -> Bool { try tables.nodeExists(n) }

    /// The node's record, or nil if the node does not exist.
    public func node(_ n: String) throws -> NodeRecord? {
        try db.readTransaction {
            guard try tables.nodeExists(n) else { return nil }
            return NodeRecord(
                id: n, outgoing: Set(try tables.outgoing(n)), incoming: Set(try tables.incoming(n)),
                data: try tables.data(n))
        }
    }

    public func outgoingEdges(of n: String) throws -> [GraphEdge] { try tables.outgoing(n) }
    public func incomingEdges(of n: String) throws -> [GraphEdge] { try tables.incoming(n) }

    /// Every edge with a live tag.
    public func edges() throws -> Set<GraphEdge> {
        Set(try db.rows("SELECT DISTINCT s, l, o FROM edge").map(tables.edge))
    }

    /// Edges with `label` into `sink` (for example the `tags` edges of a tag).
    public func edges(label: String, sink: String) throws -> [GraphEdge] {
        try db.rows("SELECT DISTINCT s, l, o FROM edge WHERE l = ? AND o = ?", [label, sink])
            .map(tables.edge)
    }

    /// Every existing node: the origin, nodes with a live node tag,
    /// endpoints of live edges, and nodes with data.
    public func nodes() throws -> Set<String> {
        var result: Set<String> = [NID.origin]
        for row in try db.rows(
            """
            SELECT n FROM node UNION SELECT s FROM edge UNION SELECT o FROM edge
            UNION SELECT n FROM data WHERE hash IS NOT NULL
            """)
        {
            result.insert(row.text(0))
        }
        return result
    }

    public func data(of n: String) throws -> BlobRef? { try tables.data(n) }

    /// Whether the node's data is on this device, by the blob file's existence
    /// only (not verified, which would read the whole blob): for display.
    /// Readers verify what they read (`BlobStore.read(_:verify:)`),
    /// where a damaged file counts as absent.
    public func dataState(of n: String) throws -> DataState {
        guard let ref = try tables.data(n) else { return .none }
        return blobs.contains(ref.hash) ? .local(ref, blobs.url(for: ref.hash)) : .remote(ref)
    }

    /// Every node's data hash.
    public func allData() throws -> [String: BlobRef] {
        var result: [String: BlobRef] = [:]
        for row in try db.rows("SELECT n, hash, size FROM data WHERE hash IS NOT NULL") {
            if let hash = BlobHash(bytes: row.blob(1)) {
                result[row.text(0)] = BlobRef(hash: hash, size: row.uint(2))
            }
        }
        return result
    }

    public func clock() throws -> HLC { try tables.clock() }

    // MARK: Writing

    /// Runs `body` as one write transaction (`BEGIN IMMEDIATE`): one command
    /// or app action. After a commit that changed anything the change
    /// notification is posted. Refuses while maintenance is in progress.
    public func write<T: Sendable>(
        _ body: @Sendable (WriteTransaction) throws -> T
    ) throws -> T {
        let (result, actions) = try transaction {
            let tx = try WriteTransaction(tables: tables, device: deviceID, now: options.now())
            defer { tx.isOpen = false }
            let result = try body(tx)
            try tx.commit()
            return (result, tx.actions)
        }
        if !actions.isEmpty {
            DarwinNotification.post()
            emit(.nodes(Set(actions.flatMap(\.affectedNodes))))
        }
        return result
    }

    /// Adds the edge with a fresh tag (see `WriteTransaction.insertEdge`).
    public func insertEdge(_ edge: GraphEdge) throws {
        try write { try $0.insertEdge(edge) }
    }

    @discardableResult
    public func removeEdge(_ edge: GraphEdge) throws -> Bool {
        try write { try $0.removeEdge(edge) }
    }

    /// Adds the node with a fresh tag (see `WriteTransaction.addNode`).
    public func addNode(_ n: String) throws {
        try write { try $0.addNode(n) }
    }

    /// Creates a node with a new random NID.
    public func createNode() throws -> String {
        try write { try $0.createNode() }
    }

    @discardableResult
    public func deleteNode(_ n: String) throws -> Bool {
        try write { try $0.deleteNode(n) }
    }

    /// Stores `content` as a blob and makes it the node's data (nil removes
    /// the data). The blob file is complete on stable storage before the
    /// transaction that refers to it commits.
    @discardableResult
    public func setData(_ content: Data?, for n: String) throws -> Bool {
        let ref = try content.map { try blobs.write($0) }
        return try write { try $0.setData(ref, for: n) }
    }

    // MARK: Change notification

    /// Changes from now on: commits in this process (with the nodes they
    /// touched) and commits by other processes (`.external`), observed
    /// through the Darwin notification and `PRAGMA data_version`, without
    /// polling.
    public func changes() -> AsyncStream<GraphChange> {
        let (stream, continuation) = AsyncStream.makeStream(of: GraphChange.self)
        let id = UUID()
        subscribers[id] = continuation
        continuation.onTermination = { [weak self] _ in
            Task { await self?.removeSubscriber(id) }
        }
        if externalObserver == nil {
            let notifications = DarwinNotification.observe(DarwinNotification.changed)
            externalObserver = Task { [weak self] in
                for await _ in notifications {
                    await self?.checkForExternalChange()
                }
            }
        }
        return stream
    }

    private func removeSubscriber(_ id: UUID) {
        subscribers[id] = nil
        if subscribers.isEmpty {
            externalObserver?.cancel()
            externalObserver = nil
        }
    }

    /// `data_version` changes exactly when another connection committed, so
    /// notifications of this process's own commits are ignored.
    func checkForExternalChange() {
        guard let version = try? db.row("PRAGMA data_version")?.int(0),
            version != lastDataVersion
        else { return }
        lastDataVersion = version
        emit(.external)
    }

    func emit(_ change: GraphChange) {
        for continuation in subscribers.values { continuation.yield(change) }
    }

    deinit {
        externalObserver?.cancel()
        for continuation in subscribers.values { continuation.finish() }
    }
}

// MARK: Write transactions

/// The edits of one write transaction. Each edit is applied to the tables at
/// once (so later edits see earlier ones) and recorded as an action. An add
/// the user asks for (`insertEdge`, `addNode`) always adds, with a fresh tag;
/// writes that only make sure a fact exists (`ensureEdge`, `ensureNode`) and
/// the other edits record nothing when they would change nothing
/// (docs/storage-sync.md at 809106c0, Merge semantics). Node fields must be NIDs and
/// labels may not contain U+0000.
///
/// A transaction is one operation: its actions get tags with one seq.
public final class WriteTransaction {
    private let tables: GraphTables
    private let device: DeviceID
    private let now: Int64
    private let seq: UInt64
    /// The operation's time, once it has an action.
    private var hlc: HLC?
    private(set) var actions: [GraphAction] = []
    fileprivate var isOpen = true

    fileprivate init(tables: GraphTables, device: DeviceID, now: Int64) throws {
        self.tables = tables
        self.device = device
        self.now = now
        seq = try tables.nextSeq()
    }

    private func checkOpen() {
        precondition(isOpen, "WriteTransaction used outside its write closure")
    }

    /// Applies and records an action, unchecked: the edits check theirs.
    private func record(_ action: GraphAction) throws {
        checkOpen()
        let hlc = try self.hlc ?? tables.clock().localEvent(now: now)
        self.hlc = hlc
        let tag = ActionTag(device: device, seq: seq, index: UInt64(actions.count))
        try tables.apply(action, tag: tag, timestamp: Timestamp(hlc: hlc, device: device))
        actions.append(action)
    }

    /// Moves the clock and `next_seq` past the operation.
    fileprivate func commit() throws {
        guard let hlc else { return }
        try tables.setClock(hlc)
        try tables.setMeta("next_seq", seq + 1)
    }

    private static func check(_ n: String) throws {
        guard NID.isValid(n) else { throw GraphStoreError.invalidNodeID(n) }
    }

    private static func check(_ e: GraphEdge) throws {
        try check(e.source)
        try check(e.sink)
        guard GraphEdge.isValidLabel(e.label) else { throw GraphStoreError.invalidLabel(e.label) }
    }

    // Reads, seeing this transaction's edits.

    public func nodeExists(_ n: String) throws -> Bool { try tables.nodeExists(n) }
    public func outgoingEdges(of n: String) throws -> [GraphEdge] { try tables.outgoing(n) }
    public func incomingEdges(of n: String) throws -> [GraphEdge] { try tables.incoming(n) }
    public func edgeExists(_ e: GraphEdge) throws -> Bool { try !tables.edgeTags(e).isEmpty }
    public func data(of n: String) throws -> BlobRef? { try tables.data(n) }

    // Edits. Each returns whether it changed anything.

    /// Adds the edge with a fresh tag, even if it has a live one: an explicit
    /// add survives a concurrent removal that did not see it. Endpoints that
    /// do not exist yet get an add-node action first, so they stay when the
    /// edge is removed (as with node files).
    public func insertEdge(_ e: GraphEdge) throws {
        try Self.check(e)
        try ensureNode(e.source)
        try ensureNode(e.sink)
        try record(.addEdge(e))
    }

    /// Adds the edge unless it has a live tag, for writes that only make
    /// sure it exists (such as the system edges). Returns whether it added.
    @discardableResult
    public func ensureEdge(_ e: GraphEdge) throws -> Bool {
        try Self.check(e)
        guard try tables.edgeTags(e).isEmpty else { return false }
        try insertEdge(e)
        return true
    }

    @discardableResult
    public func removeEdge(_ e: GraphEdge) throws -> Bool {
        try Self.check(e)
        let tags = try tables.edgeTags(e)
        guard !tags.isEmpty else { return false }
        try record(.removeEdge(e, removed: tags.sorted()))
        return true
    }

    /// Adds (touches) the node with a fresh tag, even if it exists.
    public func addNode(_ n: String) throws {
        try Self.check(n)
        try record(.addNode(n))
    }

    /// Adds the node unless it exists, for writes that only make sure it
    /// does (the endpoints of an inserted edge, a node whose data is set,
    /// the system nodes). Returns whether it added.
    @discardableResult
    public func ensureNode(_ n: String) throws -> Bool {
        try Self.check(n)
        guard try !tables.nodeExists(n) else { return false }
        try record(.addNode(n))
        return true
    }

    /// Adds a node with a new random NID and returns it.
    public func createNode() throws -> String {
        while true {
            let n = NID.random()
            if try ensureNode(n) { return n }
        }
    }

    /// Removes every live edge incident to the node, its node tags, and its
    /// data.
    @discardableResult
    public func deleteNode(_ n: String) throws -> Bool {
        try Self.check(n)
        var changed = false
        var incident = Set(try tables.outgoing(n))
        incident.formUnion(try tables.incoming(n))
        for e in incident.sorted() {
            changed = try removeEdge(e) || changed
        }
        changed = try removeNodeTags(n) || changed
        if try tables.data(n) != nil {
            try record(.setData(node: n, blob: nil))
            changed = true
        }
        return changed
    }

    /// Removes the node's live node tags (not its edges or data).
    @discardableResult
    public func removeNodeTags(_ n: String) throws -> Bool {
        try Self.check(n)
        let tags = try tables.nodeTags(n)
        guard !tags.isEmpty else { return false }
        try record(.removeNode(n, removed: tags.sorted()))
        return true
    }

    /// Sets (or with nil, removes) the node's data. The blob must already be
    /// in the blob store. Setting data on a node that does not exist adds the
    /// node first.
    @discardableResult
    public func setData(_ blob: BlobRef?, for n: String) throws -> Bool {
        try Self.check(n)
        guard try tables.data(n) != blob else { return false }
        if blob != nil { try ensureNode(n) }
        try record(.setData(node: n, blob: blob))
        return true
    }
}
