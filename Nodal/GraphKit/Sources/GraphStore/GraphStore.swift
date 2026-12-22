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
    /// Referenced by the graph but not downloaded to this device.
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

/// Which process role a write transaction belongs to: clients refuse to
/// write while `meta.maintenance` is set; the sync engine continues the
/// rebuild or the new identity it started, and stops only for a migration.
/// The engine recording its last error stops only for a migration too,
/// even under a maintenance value this version does not know, so that the
/// other programs can show why it waits.
enum Writer { case client, engine, engineError }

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
        /// The 16-byte identifier of this machine for the copy marker
        /// (`MachineIdentity.current` unless a test simulates another
        /// machine).
        public var machineID: @Sendable () throws -> Data

        public init(
            now: @escaping @Sendable () -> UInt64 = Options.systemNow,
            maxDrift: UInt64 = HLC.maxDrift,
            knownActionKinds: Set<UInt64> = GraphAction.allKinds,
            machineID: @escaping @Sendable () throws -> Data = MachineIdentity.current
        ) {
            self.now = now
            self.maxDrift = maxDrift
            self.knownActionKinds = knownActionKinds
            self.machineID = machineID
        }

        public static let systemNow: @Sendable () -> UInt64 = {
            UInt64(max(0, Date().timeIntervalSince1970 * 1000))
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

    /// Received operations decoded, rows written and write transactions
    /// begun so far (counted work, for tests).
    var receivedOperationsDecoded = 0
    var rowsWritten: Int64 { db.totalChanges }
    var writeTransactions = 0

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
        let marker = try MachineIdentity.copyMarker(
            machine: try options.machineID(), databasePath: path.path)
        try db.immediateTransaction {
            try db.execute(Schema.v1)
            let tables = GraphTables(db: db)
            try tables.setMeta("graph_id", graphID)
            try tables.setMeta("device_id", DeviceID.random())
            try tables.setMeta("mode", mode.rawValue)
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
        guard try !GraphStore.isNewDesign(db) else { throw GraphStoreError.newDesign }
        let tables = GraphTables(db: db)
        identity = Mutex(Identity(graph: try tables.graphID(), device: try tables.deviceID()))
        lastDataVersion = try db.row("PRAGMA data_version")?.int(0) ?? 0
    }

    /// Whether the database is one of docs/storage-sync-next, whose schema has
    /// the same version number as the prototype's.
    package static func isNewDesign(_ db: SQLiteConnection) throws -> Bool {
        try db.row("SELECT 1 FROM sqlite_master WHERE name = 'op_chunk'") != nil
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

    /// Opens an existing graph. Refuses databases with a newer schema. A
    /// database that was copied (its copy marker differs) takes a new
    /// identity before anything else is written; opening writes nothing
    /// else (re-applying kept operations and retrying deferred ones are the
    /// sync engine's, `applyKeptAndDeferredOperations`). With `readOnly`,
    /// the store never writes at all, so it does not check the copy marker
    /// either: for status reports.
    public static func open(
        at directory: URL, options: Options = Options(), readOnly: Bool = false
    ) async throws -> GraphStore {
        let store = try GraphStore(opening: directory, options: options, readOnly: readOnly)
        do {
            if !readOnly { try await store.checkCopyMarker() }
        } catch GraphStoreError.ownOperationUnreadable {
            // Readable all the same; every write checks again, and refuses.
        }
        return store
    }

    // MARK: Transactions

    /// Runs `body` in a write transaction (`BEGIN IMMEDIATE`) after checking
    /// the database: a schema this version knows, and no maintenance that
    /// `writer` must wait for. Checking at every write, not only on opening,
    /// catches another process migrating or starting a rebuild. With
    /// `durable`, the commit reaches stable storage before this returns.
    func transaction<T>(
        _ writer: Writer, durable: Bool = false, _ body: () throws -> T
    ) throws -> T {
        try checkCopyMarker()
        let checked = { () throws -> T in
            try self.checkWritable(writer)
            return try body()
        }
        writeTransactions += 1
        return durable
            ? try db.durableTransaction(checked)
            : try db.immediateTransaction(checked)
    }

    private func checkWritable(_ writer: Writer) throws {
        try GraphStore.checkVersion(db)
        let maintenance: Maintenance?
        do {
            maintenance = try tables.maintenance()
        } catch GraphStoreError.unknownMaintenance(_) where writer == .engineError {
            maintenance = nil
        }
        if let maintenance, writer == .client || maintenance == .migrating {
            throw GraphStoreError.inMaintenance(maintenance)
        }
        try refreshIdentity()
    }

    /// Reads the graph and device ids again, for a program that keeps the
    /// store open while another one (a recovery) gives the database a new
    /// identity: `graphID` and `deviceID` then name the new one.
    public func reloadIdentity() throws {
        try refreshIdentity()
    }

    func refreshIdentity() throws {
        let current = Identity(graph: try tables.graphID(), device: try tables.deviceID())
        identity.withLock { $0 = current }
    }

    /// The sync engine's, when it starts (docs/storage-sync.md, Re-applying
    /// kept operations after an upgrade): applies every kept partially
    /// decoded operation again with this version's decoder, and retries the
    /// deferred operations (this version may know their format), each in
    /// transactions of bounded work: kept operations while a transaction's
    /// budget of `applyBatchBytes` lasts (so at most one operation beyond
    /// it), and the deferred ones as `retryDeferred` does. Writes only if
    /// there is something to apply.
    public func applyKeptAndDeferredOperations() throws {
        let kept = try keptOperations()
        var next = kept.startIndex
        while next < kept.endIndex {
            try transaction(.engine) {
                var budget = Self.applyBatchBytes
                while next < kept.endIndex, budget > 0 {
                    budget -= kept[next].size
                    try reapplyKeptOperation(kept[next].id)
                    next += 1
                }
            }
            DarwinNotification.post()
        }
        if !kept.isEmpty { emit(.external) }
        if try db.row("SELECT 1 FROM deferred LIMIT 1") != nil {
            try retryDeferred()
        }
    }

    /// Applies every kept partially decoded operation again, in the current
    /// transaction however long it takes (for rebuilding, which is one
    /// transaction).
    func reapplyKeptOperationsInTransaction() throws {
        for op in try keptOperations() { try reapplyKeptOperation(op.id) }
    }

    /// The kept partially decoded operations, in (device, seq) order, with
    /// their sizes.
    private func keptOperations() throws -> [(id: OperationID, size: Int)] {
        try db.rows(
            """
            SELECT device, seq, length(bytes) FROM op WHERE fully_decoded = 0
            ORDER BY device, seq
            """
        ).map {
            (OperationID(device: DeviceID(uncheckedBytes: $0.blob(0)), seq: $0.uint(1)),
             Int($0.int(2)))
        }
    }

    /// Applies a kept partially decoded operation again, without the seq
    /// check and without changing the version vector (applying is
    /// idempotent), and discards it if it now decodes fully (or is invalid:
    /// it applies as nothing).
    private func reapplyKeptOperation(_ id: OperationID) throws {
        let arguments: [any SQLBindable] = [id.device, id.seq]
        guard let row = try db.row(
            "SELECT bytes FROM op WHERE device = ? AND seq = ? AND fully_decoded = 0", arguments)
        else { return }
        switch try? GraphOperation.decode(row.blob(0), knownKinds: options.knownActionKinds) {
        case .v1(let op, let fullyDecoded):
            try tables.apply(op)
            try pinByRule(op.actions)
            if fullyDecoded {
                try db.run("DELETE FROM op WHERE device = ? AND seq = ?", arguments)
            }
        case .unknownVersion:
            break
        case nil:
            try db.run("DELETE FROM op WHERE device = ? AND seq = ?", arguments)
        }
    }

    func decode(_ bytes: Data) throws -> DecodedOperation {
        receivedOperationsDecoded += 1
        do {
            return try GraphOperation.decode(bytes, knownKinds: options.knownActionKinds)
        } catch {
            throw GraphStoreError.malformedOperation(error.message)
        }
    }

    // MARK: Copies of a database

    /// The copy marker this database should have: this machine's identifier
    /// and the database file's inode.
    func currentCopyMarker() throws -> Data {
        try MachineIdentity.copyMarker(machine: try options.machineID(), databasePath: databasePath)
    }

    /// Compares the copy marker with this machine and file, once per store:
    /// a database that was copied, restored or moved takes a new identity
    /// before it writes. While maintenance is set the check waits (a copy
    /// taken during a rebuild or join must not get a version vector entry
    /// that skips operations still to be downloaded), and the first write
    /// after it is clear checks.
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

    /// Takes a new identity (docs/storage-sync.md, Copies of a database):
    /// the sync engine does this when the remote shows that this database is
    /// a copy that its marker missed.
    /// `device` is the id the engine found to be shared with a copy: if
    /// another program gave the database a new identity since, that is not
    /// done again, and this throws `identityChanged`.
    public func takeNewIdentity(replacing device: DeviceID) throws {
        let marker = try currentCopyMarker()
        try transaction(.engine) {
            try checkIdentity(device)
            try takeNewIdentityInTransaction(marker: marker)
        }
        copyMarkerChecked = true
        DarwinNotification.post()
        emit(.external)
    }

    /// A fresh device id and copy marker. In synced mode, the own operations
    /// above `uploaded_seq` in `op` (which no device has from this copy) are
    /// renumbered by position, in seq order, as seq 1, 2, ... under the new
    /// id (their old seqs need not be contiguous), and every reference to a
    /// tag one of them created is rewritten, in their encodings and in the
    /// live tables; no other tag is, since tags of the old id that these
    /// operations did not create belong to operations other devices may
    /// have. The old id's version vector entry drops to `uploaded_seq`, so
    /// that what the other copy uploaded under it is downloaded.
    func takeNewIdentityInTransaction(marker: Data) throws {
        let maintenance = try tables.maintenance()
        try tables.setMaintenance(.newIdentity)
        let old = try tables.deviceID()
        let new = DeviceID.random()
        try tables.setMeta("device_id", new)
        try tables.setMeta("copy_marker", marker)
        if try tables.mode() == .synced {
            let uploaded = try tables.uploadedSeq()
            var ops: [(op: GraphOperation, bytes: Data, fullyDecoded: Bool)] = []
            for row in try db.rows(
                "SELECT seq, bytes, fully_decoded FROM op WHERE device = ? AND seq > ? ORDER BY seq",
                [old, uploaded])
            {
                let decoded: DecodedOperation
                do {
                    decoded = try GraphOperation.decode(
                        row.blob(1), knownKinds: options.knownActionKinds)
                } catch {
                    throw GraphStoreError.ownOperationUnreadable(
                        seq: row.uint(0), reason: error.message)
                }
                switch decoded {
                case .v1(let op, _):
                    ops.append((op, row.blob(1), row.int(2) != 0))
                case .unknownVersion(let version, _):
                    throw GraphStoreError.ownOperationUnreadable(
                        seq: row.uint(0), reason: "it uses format version \(version)")
                }
            }
            let newSeq = Dictionary(
                uniqueKeysWithValues: ops.enumerated().map { ($1.op.seq, UInt64($0 + 1)) })
            func renumber(_ tag: ActionTag) -> ActionTag {
                guard tag.device == old, let seq = newSeq[tag.seq] else { return tag }
                return ActionTag(device: new, seq: seq, index: tag.index)
            }
            try db.run("DELETE FROM op WHERE device = ? AND seq > ?", [old, uploaded])
            for (op, bytes, fullyDecoded) in ops {
                let seq = newSeq[op.seq]!
                let renumbered = GraphOperation(
                    device: new, seq: seq, hlc: op.hlc, actions: op.actions)
                try keepOp(
                    renumbered,
                    bytes: try Self.renumbered(bytes, op, device: new, seq: seq, tags: renumber),
                    fullyDecoded: fullyDecoded)
                for table in ["edge", "node", "tombstone"] {
                    try db.run(
                        "UPDATE \(table) SET device = ?, seq = ? WHERE device = ? AND seq = ?",
                        [new, seq, old, op.seq])
                }
                // Own timestamps are unique, so the data this operation wrote
                // is the data with its timestamp.
                try db.run(
                    "UPDATE data SET device = ? WHERE device = ? AND hlc_wall = ? AND hlc_counter = ?",
                    [new, old, op.hlc.wall, UInt64(op.hlc.counter)])
            }
            if uploaded > 0 {
                try tables.setVersionVector(old, uploaded)
            } else {
                try db.run("DELETE FROM version_vector WHERE device = ?", [old])
            }
            if !ops.isEmpty { try tables.setVersionVector(new, UInt64(ops.count)) }
            try tables.setMeta("next_seq", UInt64(ops.count) + 1)
            // 0 where they are recorded, as the CLI does.
            try db.run(
                "UPDATE sync_state SET value = 0 WHERE key IN (?, ?)",
                [SyncStateKey.uploadedSeq, SyncStateKey.cutSeq])
        }
        try tables.setMaintenance(maintenance)
        try refreshIdentity()
    }

    /// The encoding of an own operation renumbered as `seq` of `device`,
    /// with the tags its removals list renumbered by `tags` (and sorted
    /// again); every other entry, including keys this version does not
    /// know in the operation and its actions, stays as it was.
    static func renumbered(
        _ bytes: Data, _ op: GraphOperation, device: DeviceID, seq: UInt64,
        tags: (ActionTag) -> ActionTag
    ) throws -> Data {
        guard case .array(var actions)? = try CBOR.decode(bytes).entry(5) else {
            throw GraphStoreError.malformedOperation("an own operation has no actions")
        }
        for (index, action) in op.actions.enumerated() {
            switch action {
            case .removeEdge(_, let removed), .removeNode(_, let removed):
                actions[index] = actions[index].setting(
                    4, .array(removed.map(tags).sorted().map(\.cbor)))
            default:
                break
            }
        }
        return try CBOR.decode(bytes)
            .setting(1, .bytes(device.bytes)).setting(2, .unsigned(seq))
            .setting(5, .array(actions)).encoded()
    }

    // MARK: Reading

    public func mode() throws -> Mode { try tables.mode() }

    /// The maintenance in progress, if any. While one is, clients cannot
    /// write, and during a rebuild or while joining a re-seeded remote the
    /// graph is incomplete.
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

    /// Whether the node's data is downloaded, by the blob file's existence
    /// only (not verified, which would read the whole blob): for display.
    /// Readers verify what they read (`BlobStore.read(_:verify:)`,
    /// `fetchBlob`), where a damaged file counts as absent.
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
    /// notification is posted. Refuses while maintenance is in progress.
    public func write<T: Sendable>(
        _ body: @Sendable (WriteTransaction) throws -> T
    ) throws -> T {
        try write(.client, body)
    }

    /// With `seed`, the transaction writes seed operations: as many
    /// consecutive operations as its actions need (docs/storage-sync.md,
    /// Seed operations).
    func write<T>(
        _ writer: Writer, seed: Bool = false, _ body: (WriteTransaction) throws -> T
    ) throws -> T {
        let (result, actions) = try transaction(writer) {
            let tx = try WriteTransaction(
                tables: tables, device: deviceID, now: options.now(), seed: seed)
            defer { tx.isOpen = false }
            let result = try body(tx)
            try tx.commit()
            return (result, tx.allActions)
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

    /// Switches a local graph to synced, in one transaction: the local tags
    /// are dropped and seed operations (seq 1 onwards) re-add every live node,
    /// edge and data value under new tags, so every fact is backed by an
    /// operation.
    public func enableSync() throws {
        let changed: Set<String> = try transaction(.client) {
            guard try tables.mode() == .local else { throw GraphStoreError.alreadySynced }
            try db.execute(Schema.blobWant)
            try tables.setMeta("mode", Mode.synced.rawValue)
            return try seedFromCurrentState()
        }
        DarwinNotification.post()
        if !changed.isEmpty { emit(.nodes(changed)) }
    }

    /// Replaces the tags of every live fact with those of seed operations
    /// (seq 1 onwards, under the current device id) that re-add them all.
    /// Requires the version vector and op table to be empty, and synced mode.
    func seedFromCurrentState() throws -> Set<String> {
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
        try tables.setMeta("next_seq", UInt64(1))
        let actions = nodes.map(GraphAction.addNode) + edges.map(GraphAction.addEdge) + data
        let tx = try WriteTransaction(
            tables: tables, device: try tables.deviceID(), now: options.now(), seed: true)
        defer { tx.isOpen = false }
        for action in actions { try tx.record(action) }
        try tx.commit()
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
/// (docs/storage-sync.md, Merge semantics). Node fields must be NIDs and
/// labels may not contain U+0000.
///
/// A transaction is one operation, except one that writes seed operations
/// (docs/storage-sync.md, Seed operations): it starts the next operation
/// whenever the next action would take the current one past
/// `GraphOperation.seedOperationSize`.
public final class WriteTransaction {
    private let tables: GraphTables
    private let device: DeviceID
    private let mode: GraphStore.Mode
    private let now: UInt64
    private let seed: Bool
    /// The current operation: its seq, timestamp (once it has an action),
    /// actions, and the sizes of its encoding without actions and of its
    /// actions' encodings.
    private var seq: UInt64
    private var hlc: HLC?
    private var actions: [GraphAction] = []
    private var emptySize = 0
    private var actionBytes = 0
    /// The actions of every operation of the transaction.
    private(set) var allActions: [GraphAction] = []
    fileprivate var isOpen = true

    fileprivate init(
        tables: GraphTables, device: DeviceID, now: UInt64, seed: Bool = false
    ) throws {
        self.tables = tables
        self.device = device
        self.now = now
        self.seed = seed
        mode = try tables.mode()
        seq = try tables.nextSeq()
    }

    private func checkOpen() {
        precondition(isOpen, "WriteTransaction used outside its write closure")
    }

    /// Applies and records an action, unchecked: the edits check theirs, and
    /// `seedFromCurrentState` re-adds facts that the tables had.
    fileprivate func record(_ action: GraphAction) throws {
        checkOpen()
        let size = seed ? action.cbor().encoded().count : 0
        if seed, !actions.isEmpty,
            GraphOperation.encodedSize(
                withoutActions: emptySize, actionBytes: actionBytes + size,
                actionCount: actions.count + 1) > GraphOperation.seedOperationSize
        {
            try finishOperation()
        }
        if hlc == nil {
            hlc = try tables.clock().localEvent(now: now)
            emptySize = GraphOperation(device: device, seq: seq, hlc: hlc!, actions: [])
                .encoded().count
            actionBytes = 0
        }
        let tag = ActionTag(device: device, seq: seq, index: UInt64(actions.count))
        try tables.apply(action, tag: tag, timestamp: Timestamp(hlc: hlc!, device: device))
        actions.append(action)
        allActions.append(action)
        actionBytes += size
    }

    fileprivate func commit() throws {
        try finishOperation()
    }

    /// Writes the current operation (in synced mode) and moves the clock
    /// and `next_seq` past it, so that the next action starts the next one.
    private func finishOperation() throws {
        defer {
            hlc = nil
            actions = []
        }
        guard let hlc, !actions.isEmpty else { return }
        try tables.setClock(hlc)
        try tables.setMeta("next_seq", seq + 1)
        defer { seq += 1 }
        if mode == .synced {
            let op = GraphOperation(device: device, seq: seq, hlc: hlc, actions: actions)
            let bytes = op.encoded()
            guard bytes.count <= GraphOperation.maximumEncodedSize else {
                throw GraphStoreError.operationTooLarge(bytes: bytes.count)
            }
            try tables.db.run(
                """
                INSERT INTO op (device, seq, hlc_wall, hlc_counter, bytes, fully_decoded)
                VALUES (?, ?, ?, ?, ?, 1)
                """,
                [device, seq, hlc.wall, UInt64(hlc.counter), bytes])
            // Contiguous only, so that a write never hides own operations
            // that a rebuild has yet to download.
            if try tables.versionVector(device) == seq - 1 {
                try tables.setVersionVector(device, seq)
            }
        }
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
