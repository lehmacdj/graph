import Dispatch
import Foundation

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
    /// Referenced by the graph but not downloaded to this device.
    case remote(BlobRef)
}

/// One node's materialized record.
public struct NodeRecord: Sendable, Equatable {
    public var id: String
    /// label → sinks
    public var outgoing: [String: Set<String>]
    /// label → sources
    public var incoming: [String: Set<String>]
    public var data: BlobRef?
}

/// One SQLite graph (a directory with `graph.sqlite3` and `blobs/`), as
/// specified in docs/storage-sync.md.
///
/// All database access runs on the actor's own serial queue, so a write
/// waiting on another process's lock (up to the 5 s busy timeout) blocks that
/// queue rather than a thread of the cooperative pool.
public actor GraphStore {
    public enum Mode: String, Sendable {
        case local
        case synced
    }

    public struct Options: Sendable {
        /// The physical clock, in milliseconds since the Unix epoch.
        public var now: @Sendable () -> UInt64
        /// Receiver policy for remote clocks running ahead.
        public var maxDrift: UInt64
        /// The action kinds this reader implements (tests simulate an older
        /// reader by removing some).
        public var knownActionKinds: Set<UInt64>

        public init(
            now: @escaping @Sendable () -> UInt64 = Options.systemNow,
            maxDrift: UInt64 = HLC.maxDrift,
            knownActionKinds: Set<UInt64> = GraphAction.allKinds
        ) {
            self.now = now
            self.maxDrift = maxDrift
            self.knownActionKinds = knownActionKinds
        }

        public static let systemNow: @Sendable () -> UInt64 = {
            UInt64(max(0, Date().timeIntervalSince1970 * 1000))
        }
    }

    public static let databaseFileName = "graph.sqlite3"

    public nonisolated let directory: URL
    public nonisolated let graphID: GraphID
    public nonisolated let deviceID: DeviceID
    public nonisolated let blobs: BlobStore
    public nonisolated let options: Options

    let db: SQLiteConnection
    var tables: GraphTables { GraphTables(db: db) }

    private let queue: DispatchSerialQueue
    public nonisolated var unownedExecutor: UnownedSerialExecutor {
        queue.asUnownedSerialExecutor()
    }

    private var subscribers: [UUID: AsyncStream<GraphChange>.Continuation] = [:]
    private var externalObserver: Task<Void, Never>?
    private var lastDataVersion: Int64 = 0

    // MARK: Creating and opening

    public static func isGraph(_ directory: URL) -> Bool {
        FileManager.default.fileExists(
            atPath: directory.appending(path: databaseFileName).path)
    }

    /// Creates a new graph directory. A new graph is local; a device joining
    /// an existing synced graph creates an empty synced store with that
    /// graph's id and downloads everything.
    public static func create(
        at directory: URL, mode: Mode = .local, graphID: GraphID = .random(),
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
        try db.immediateTransaction {
            try db.execute(Schema.v1)
            let tables = GraphTables(db: db)
            try tables.setMeta("graph_id", graphID)
            try tables.setMeta("device_id", DeviceID.random())
            try tables.setMeta("mode", mode.rawValue)
            try tables.setClock(.zero)
            try tables.setMeta("next_seq", UInt64(1))
            try db.execute("PRAGMA user_version = \(Schema.version)")
        }
        return try await open(at: directory, options: options)
    }

    private init(opening directory: URL, options: Options) throws {
        guard GraphStore.isGraph(directory) else { throw GraphStoreError.notAGraph(directory) }
        self.directory = directory
        self.options = options
        self.blobs = BlobStore(root: directory.appending(path: "blobs"))
        self.queue = DispatchSerialQueue(label: "GraphStore \(directory.lastPathComponent)")
        let db = try SQLiteConnection(
            path: directory.appending(path: GraphStore.databaseFileName).path, create: false)
        self.db = db
        try db.execute("PRAGMA foreign_keys = OFF")
        try db.execute("PRAGMA synchronous = NORMAL")
        try db.execute("PRAGMA journal_mode = WAL")
        let version = try db.row("PRAGMA user_version")?.int(0) ?? 0
        guard version <= Schema.version else {
            throw GraphStoreError.newerSchema(found: version, supported: Schema.version)
        }
        guard version == Schema.version else {
            throw GraphStoreError.unexpectedSchema(found: version)
        }
        let tables = GraphTables(db: db)
        guard let graphID = try tables.requiredMeta("graph_id").blob.flatMap(GraphID.init(bytes:))
        else { throw GraphStoreError.missingMetadata(key: "graph_id") }
        guard let deviceID = try tables.requiredMeta("device_id").blob
            .flatMap(DeviceID.init(bytes:))
        else { throw GraphStoreError.missingMetadata(key: "device_id") }
        self.graphID = graphID
        self.deviceID = deviceID
        lastDataVersion = try db.row("PRAGMA data_version")?.int(0) ?? 0
    }

    /// Opens an existing graph. Refuses databases with a newer schema.
    /// Kept partially decoded operations are applied again (this version
    /// may know more of them than the one that kept them), and deferred
    /// operations are retried.
    public static func open(
        at directory: URL, options: Options = Options()
    ) async throws -> GraphStore {
        let store = try GraphStore(opening: directory, options: options)
        try await store.prepare()
        return store
    }

    private func prepare() throws {
        guard try tables.mode() == .synced else { return }
        try reapplyKeptOperations()
        if try db.row("SELECT 1 FROM deferred LIMIT 1") != nil {
            _ = try db.immediateTransaction { try retryDeferredInTransaction() }
        }
    }

    /// Applies every kept partially decoded operation again with this
    /// version's decoder (applying is idempotent) and discards those it now
    /// decodes fully.
    func reapplyKeptOperations() throws {
        try db.immediateTransaction {
            for row in try db.rows(
                "SELECT bytes FROM op WHERE fully_decoded = 0 ORDER BY device, seq")
            {
                guard case .v1(let op, let fullyDecoded) = try decode(row.blob(0)) else {
                    continue
                }
                try tables.apply(op)
                if fullyDecoded {
                    try db.run(
                        "DELETE FROM op WHERE device = ? AND seq = ?", [op.device, op.seq])
                }
            }
        }
    }

    func decode(_ bytes: Data) throws -> DecodedOperation {
        do {
            return try GraphOperation.decode(bytes, knownKinds: options.knownActionKinds)
        } catch let error as OperationDecodingError {
            throw GraphStoreError.malformedOperation(error.message)
        }
    }

    // MARK: Reading

    public func mode() throws -> Mode { try tables.mode() }

    public func nodeExists(_ n: String) throws -> Bool { try tables.nodeExists(n) }

    /// The node's record, or nil if the node does not exist.
    public func node(_ n: String) throws -> NodeRecord? {
        try db.readTransaction {
            guard try tables.nodeExists(n) else { return nil }
            var outgoing: [String: Set<String>] = [:]
            for e in try tables.outgoing(n) { outgoing[e.label, default: []].insert(e.sink) }
            var incoming: [String: Set<String>] = [:]
            for e in try tables.incoming(n) { incoming[e.label, default: []].insert(e.source) }
            return NodeRecord(
                id: n, outgoing: outgoing, incoming: incoming, data: try tables.data(n))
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

    /// Every existing node: the origin, nodes with a live node tag, and
    /// endpoints of live edges.
    public func nodes() throws -> Set<String> {
        var result: Set<String> = [NID.origin]
        for row in try db.rows(
            "SELECT n FROM node UNION SELECT s FROM edge UNION SELECT o FROM edge")
        {
            result.insert(row.text(0))
        }
        return result
    }

    public func data(of n: String) throws -> BlobRef? { try tables.data(n) }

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

    public func versionVector() throws -> [DeviceID: UInt64] {
        var result: [DeviceID: UInt64] = [:]
        for row in try db.rows("SELECT device, seq FROM version_vector") {
            result[DeviceID(uncheckedBytes: row.blob(0))] = row.uint(1)
        }
        return result
    }

    public func clock() throws -> HLC { try tables.clock() }

    // MARK: Writing

    /// Runs `body` as one write transaction (`BEGIN IMMEDIATE`): one command
    /// or app action. In synced mode a transaction that changed anything
    /// writes one operation. After a commit that changed anything the change
    /// notification is posted.
    public func write<T: Sendable>(
        _ body: @Sendable (WriteTransaction) throws -> T
    ) throws -> T {
        let (result, actions) = try db.immediateTransaction {
            let tx = try WriteTransaction(store: self)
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

    @discardableResult
    public func insertEdge(_ edge: GraphEdge) throws -> Bool {
        try write { try $0.insertEdge(edge) }
    }

    @discardableResult
    public func removeEdge(_ edge: GraphEdge) throws -> Bool {
        try write { try $0.removeEdge(edge) }
    }

    @discardableResult
    public func addNode(_ n: String) throws -> Bool {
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
    /// the data).
    @discardableResult
    public func setData(_ content: Data?, for n: String) throws -> Bool {
        let ref = try content.map { try blobs.write($0) }
        return try write { try $0.setData(ref, for: n) }
    }

    /// Switches a local graph to synced, in one transaction: the local tags
    /// are dropped and one operation (seq 1) re-adds every live node, edge and
    /// data value under new tags, so every fact is backed by an operation.
    public func enableSync() throws {
        let changed: Set<String> = try db.immediateTransaction {
            guard try tables.mode() == .local else { throw GraphStoreError.alreadySynced }
            try tables.setMeta("mode", Mode.synced.rawValue)
            return try seedFromCurrentState()
        }
        DarwinNotification.post()
        if !changed.isEmpty { emit(.nodes(changed)) }
    }

    /// Replaces the tags of every live fact with those of one new operation
    /// (seq 1) that re-adds them all. Requires the version vector and op
    /// table to be empty.
    private func seedFromCurrentState() throws -> Set<String> {
        let nodes = try db.rows("SELECT DISTINCT n FROM node ORDER BY n").map { $0.text(0) }
        let edges = try db.rows("SELECT DISTINCT s, l, o FROM edge ORDER BY s, l, o")
            .map(tables.edge)
        let data = try db.rows(
            "SELECT n, hash, size FROM data WHERE hash IS NOT NULL ORDER BY n"
        ).map { row in
            GraphAction.setData(
                node: row.text(0),
                blob: BlobRef(hash: BlobHash(uncheckedBytes: row.blob(1)), size: row.uint(2)))
        }
        try tables.clearMaterialized()
        let actions = nodes.map(GraphAction.addNode) + edges.map(GraphAction.addEdge) + data
        guard !actions.isEmpty else {
            try tables.setMeta("next_seq", UInt64(1))
            return []
        }
        let hlc = try tables.clock().localEvent(now: options.now())
        let op = GraphOperation(device: deviceID, seq: 1, hlc: hlc, actions: actions)
        try tables.apply(op)
        try keepOp(op, bytes: op.encoded(), fullyDecoded: true)
        try tables.setClock(hlc)
        try tables.setMeta("next_seq", UInt64(2))
        try tables.setVersionVector(deviceID, 1)
        return Set(actions.flatMap(\.affectedNodes))
    }

    func keepOp(_ op: GraphOperation, bytes: Data, fullyDecoded: Bool) throws {
        try db.run(
            """
            INSERT OR REPLACE INTO op (device, seq, hlc_wall, hlc_counter, bytes, fully_decoded)
            VALUES (?, ?, ?, ?, ?, ?)
            """,
            [op.device, op.seq, op.hlc.wall, UInt64(op.hlc.counter), bytes,
             fullyDecoded ? 1 : 0])
    }

    /// Forgets everything that belongs to the old remote: operations,
    /// deferred operations, the version vector and the engine's state
    /// (except the offline pinning policy), and sets the new graph id.
    private func forgetRemote(newGraphID: GraphID) throws {
        try db.execute(
            """
            DELETE FROM op; DELETE FROM deferred; DELETE FROM version_vector;
            DELETE FROM sync_state WHERE key <> 'pin_all';
            """)
        try tables.setMeta("graph_id", newGraphID)
    }

    /// Re-seeds a new remote after the old one was lost: the graph gets a
    /// new id, and one operation (seq 1) re-adds every live fact under new
    /// tags, to be uploaded to the new prefix. History before the re-seed is
    /// lost; current data is not. Stop the engine first; returns the new
    /// graph id, under which the graph must be reopened.
    public static func reseed(
        at directory: URL, options: Options = Options()
    ) async throws -> GraphID {
        let store = try await open(at: directory, options: options)
        return try await store.reseedClosingRemote()
    }

    private func reseedClosingRemote() throws -> GraphID {
        let newGraphID = GraphID.random()
        try db.immediateTransaction {
            guard try tables.mode() == .synced else { throw GraphStoreError.notSynced }
            try forgetRemote(newGraphID: newGraphID)
            _ = try seedFromCurrentState()
        }
        DarwinNotification.post()
        return newGraphID
    }

    /// Points this device at a re-seeded remote: everything is forgotten
    /// except this device's operations that were not uploaded, which the
    /// engine re-issues as new operations once it has downloaded the new
    /// remote (`reissuePendingOperations`). Stop the engine first; reopen
    /// the graph afterwards.
    public static func joinReseeded(
        at directory: URL, graphID: GraphID, options: Options = Options()
    ) async throws {
        let store = try await open(at: directory, options: options)
        try await store.forgetForJoining(graphID)
    }

    private func forgetForJoining(_ newGraphID: GraphID) throws {
        try db.immediateTransaction {
            guard try tables.mode() == .synced else { throw GraphStoreError.notSynced }
            let uploaded = UInt64(clamping: try syncInteger("uploaded_seq") ?? 0)
            let pending = try db.rows(
                "SELECT bytes FROM op WHERE device = ? AND seq > ? ORDER BY seq",
                [deviceID, uploaded]
            ).map { CBOR.bytes($0.blob(0)) }
            try forgetRemote(newGraphID: newGraphID)
            try tables.clearMaterialized()
            try tables.setMeta("next_seq", UInt64(1))
            if !pending.isEmpty {
                try setSyncValue("reissue", .blob(CBOR.array(pending).encoded()))
            }
        }
        DarwinNotification.post()
    }

    /// Whether operations from before joining a re-seeded remote wait to be
    /// re-issued.
    public func hasOperationsToReissue() throws -> Bool {
        try db.row("SELECT 1 FROM sync_state WHERE key = 'reissue'") != nil
    }

    /// Re-issues the operations saved by `joinReseeded` as one new
    /// operation, judged against the current state (removals remove the
    /// tags live now). Call after the new remote has been downloaded.
    public func reissuePendingOperations() throws {
        guard let saved = try db.row(
            "SELECT value FROM sync_state WHERE key = 'reissue'")?[0].blob
        else { return }
        let ops = try CBOR.decode(saved).arrayValue?.compactMap(\.bytesValue) ?? []
        let decoded = try ops.compactMap { bytes -> GraphOperation? in
            if case .v1(let op, _) = try decode(bytes) { op } else { nil }
        }
        try write { tx in
            for op in decoded {
                for action in op.actions {
                    switch action {
                    case .addEdge(let e): try tx.insertEdge(e)
                    case .removeEdge(let e, _): try tx.removeEdge(e)
                    case .addNode(let n): try tx.addNode(n)
                    case .removeNode(let n, _): try tx.removeNodeTags(n)
                    case .setData(let n, let blob): try tx.setData(blob, for: n)
                    case .unknown: break
                    }
                }
            }
            try tx.deleteSyncState("reissue")
        }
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
/// once (so later edits see earlier ones) and recorded as an action; edits
/// that would change nothing record nothing.
public final class WriteTransaction {
    private let tables: GraphTables
    private let device: DeviceID
    private let mode: GraphStore.Mode
    private let seq: UInt64
    private let now: UInt64
    private var hlc: HLC?
    private(set) var actions: [GraphAction] = []
    fileprivate var isOpen = true

    fileprivate init(store: isolated GraphStore) throws {
        tables = store.tables
        device = store.deviceID
        mode = try tables.mode()
        seq = try tables.nextSeq()
        now = store.options.now()
    }

    private func checkOpen() {
        precondition(isOpen, "WriteTransaction used outside its write closure")
    }

    private func record(_ action: GraphAction) throws {
        checkOpen()
        if hlc == nil { hlc = try tables.clock().localEvent(now: now) }
        let tag = ActionTag(device: device, seq: seq, index: UInt64(actions.count))
        try tables.apply(action, tag: tag, timestamp: Timestamp(hlc: hlc!, device: device))
        actions.append(action)
    }

    fileprivate func commit() throws {
        guard let hlc, !actions.isEmpty else { return }
        try tables.setClock(hlc)
        try tables.setMeta("next_seq", seq + 1)
        if mode == .synced {
            let op = GraphOperation(device: device, seq: seq, hlc: hlc, actions: actions)
            try tables.db.run(
                """
                INSERT INTO op (device, seq, hlc_wall, hlc_counter, bytes, fully_decoded)
                VALUES (?, ?, ?, ?, ?, 1)
                """,
                [device, seq, hlc.wall, UInt64(hlc.counter), op.encoded()])
            // Contiguous only: during a rebuild the version vector restarts
            // from zero, and this device's operations are applied again in
            // order (applying is idempotent).
            if try tables.versionVector(device) == seq - 1 {
                try tables.setVersionVector(device, seq)
            }
        }
    }

    // Reads, seeing this transaction's edits.

    public func nodeExists(_ n: String) throws -> Bool { try tables.nodeExists(n) }
    public func outgoingEdges(of n: String) throws -> [GraphEdge] { try tables.outgoing(n) }
    public func incomingEdges(of n: String) throws -> [GraphEdge] { try tables.incoming(n) }
    public func edgeExists(_ e: GraphEdge) throws -> Bool { try !tables.edgeTags(e).isEmpty }
    public func data(of n: String) throws -> BlobRef? { try tables.data(n) }

    // Edits. Each returns whether it changed anything.

    @discardableResult
    public func insertEdge(_ e: GraphEdge) throws -> Bool {
        guard try tables.edgeTags(e).isEmpty else { return false }
        try record(.addEdge(e))
        return true
    }

    @discardableResult
    public func removeEdge(_ e: GraphEdge) throws -> Bool {
        let tags = try tables.edgeTags(e)
        guard !tags.isEmpty else { return false }
        try record(.removeEdge(e, removed: tags.sorted()))
        return true
    }

    @discardableResult
    public func addNode(_ n: String) throws -> Bool {
        guard try !tables.nodeExists(n) else { return false }
        try record(.addNode(n))
        return true
    }

    /// Adds a node with a new random NID and returns it.
    public func createNode() throws -> String {
        while true {
            let n = NID.random()
            if try addNode(n) { return n }
        }
    }

    /// Removes every live edge incident to the node, its node tags, and its
    /// data.
    @discardableResult
    public func deleteNode(_ n: String) throws -> Bool {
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
        let tags = try tables.nodeTags(n)
        guard !tags.isEmpty else { return false }
        try record(.removeNode(n, removed: tags.sorted()))
        return true
    }

    func deleteSyncState(_ key: String) throws {
        try tables.db.run("DELETE FROM sync_state WHERE key = ?", [key])
    }

    /// Sets (or with nil, removes) the node's data. The blob must already be
    /// in the blob store.
    @discardableResult
    public func setData(_ blob: BlobRef?, for n: String) throws -> Bool {
        guard try tables.data(n) != blob else { return false }
        try record(.setData(node: n, blob: blob))
        return true
    }
}
