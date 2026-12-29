import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// The edits of one change (docs/storage-sync-next/writing-and-applying-changes.md,
/// Writing a change). Each edit is applied at once, so that later ones see
/// it.
///
/// An add that the user asks for (`insertEdge`, `addNode`) always adds, with
/// a fresh tag. The other edits write nothing when they would change nothing.
public final class LogTransaction {
    private let tables: LogTables
    private let device: DeviceID
    /// The change that this database wrote before.
    private let previous: Int64?
    private let timestamp: HLC
    private let isImport: Bool
    private let program: String
    private let zone: Int
    /// Announces a long write to waiting writers. Called for each row, in case it failed.
    private let becameLarge: () -> Void

    /// Nil until something changes.
    private var applier: ChangeApplier?
    private var hasher = ActionsHasher()
    private var actionCount = 0
    /// Encoded actions that aren't in a row yet, and the rows written.
    private var buffer = Data()
    private var rows: Int64 = 0
    /// Called if the change is larger than `LogStore.Options.warningSize`.
    private let warnOfSize: () -> Void
    private let warningSize: Int
    private let maximumWrittenSize: Int
    /// The size of the encoded actions so far.
    private var encodedSize = 0

    init(
        tables: LogTables, options: LogStore.Options, isImport: Bool,
        becameLarge: @escaping () -> Void
    ) throws {
        self.tables = tables
        device = try tables.deviceID()
        previous = try tables.previous()
        let now = options.now()
        guard let timestamp = try tables.clock().localEvent(now: now) else {
            throw LogStoreError.clockAtItsEnd
        }
        self.timestamp = timestamp
        zone = options.zone(now)
        program = options.program
        self.isImport = isImport
        self.becameLarge = becameLarge
        warningSize = options.warningSize
        maximumWrittenSize = options.maximumWrittenSize
        warnOfSize = { options.onNotice(.changeIsLarge) }
    }

    // MARK: Writing the change

    /// Runs an edit that takes several steps. If it throws, it leaves nothing, so a program
    /// may show the error and go on.
    func whole<T>(_ edit: () throws -> T) throws -> T {
        let (applier, hasher, actionCount, encodedSize) =
            (applier, hasher, actionCount, encodedSize)
        let (rows, buffered) = (rows, buffer.count)
        return try tables.db.savepoint {
            do {
                return try edit()
            } catch {
                // What was buffered before is at the start of the first row written since.
                if self.rows > rows, let change = self.applier?.change {
                    buffer = try tables.part(rows + 1, of: change)
                }
                buffer = Data(buffer.prefix(buffered))
                (self.applier, self.hasher, self.actionCount, self.encodedSize, self.rows) =
                    (applier, hasher, actionCount, encodedSize, rows)
                throw error
            }
        }
    }

    /// Inserts the change's row, which `finish` completes. It has its place in
    /// the order of the changes already, for what reads the tables before.
    private func begin() throws -> ChangeApplier {
        let row = try tables.db.row(
            """
            INSERT INTO change (state, not_sent, previous, device, hlc_wall, hlc_counter)
            VALUES (?, 1, ?, ?, ?, ?) RETURNING n
            """,
            [
                ChangeState.applied.rawValue, previous.map(SQLValue.integer) ?? .null, device,
                timestamp.wall, UInt64(timestamp.counter),
            ])!
        return try ChangeApplier(
            row.int(0), timestamp: timestamp, isImport: isImport, tables: tables)
    }

    /// Only tests call it from elsewhere.
    func record(_ action: LogAction) throws {
        // One that is refused must leave nothing, not even an empty change.
        try tables.checkTags(of: action, in: applier?.change)
        let parts = try action.divided().map { ($0, try $0.encoded()) }
        let size = parts.reduce(encodedSize) { $0 + $1.1.encoding.count }
        guard size <= maximumWrittenSize else {
            throw OperationLimitError.changeTooLarge(size: size)
        }
        encodedSize = size
        var applier = try self.applier ?? begin()
        defer { self.applier = applier }
        for (action, (item, encoding)) in parts {
            if buffer.count + encoding.count > tables.itemCap { try writeRow(of: applier.change) }
            buffer.append(encoding)
            hasher.add(item, encoding: encoding)
            try applier.apply(action, index: UInt64(actionCount))
            actionCount += 1
        }
    }

    /// Moves the buffered actions to a row. Row 0 is for what comes before
    /// the actions, which has their number.
    private func writeRow(of change: Int64) throws {
        if buffer.isEmpty { return }
        becameLarge()
        rows += 1
        try tables.storePart(buffer, rows, of: change)
        buffer = Data()
    }

    /// Completes the change, unless it changed nothing. Returns whether it did.
    func finish() throws -> Bool {
        guard let change = applier?.change else { return false }
        let header = OperationHeader(
            device: device, previous: try previous.map(tables.id), timestamp: timestamp,
            isImport: isImport, random: .random(), program: program, zone: zone,
            actionCount: actionCount)
        let around = header.encodedAroundActions
        let length = around.before.count + around.count.count + encodedSize + around.after.count
        guard length <= maximumWrittenSize else {
            throw OperationLimitError.changeTooLarge(size: length)
        }
        if length > warningSize { warnOfSize() }
        let fits = length <= tables.itemCap
        if !fits {
            try writeRow(of: change)
            try tables.storePart(around.before + around.count, 0, of: change)
            try tables.storePart(around.after, rows + 1, of: change)
        }
        let id = header.id(hasher)
        try tables.db.run(
            "UPDATE change SET id = ?, length = ?, bytes = ? WHERE n = ?",
            [
                id, length,
                fits ? SQLValue.blob(around.before + around.count + buffer + around.after) : .null,
                change,
            ])

        // A change that readers would refuse must not get into the log.
        let verdict = try LogOperation.read(try tables.bytes(of: change)!)
        guard verdict == .valid(id, header) else {
            throw LogStoreError.wroteInvalidChange(reason: "\(verdict)")
        }

        try tables.setClock(timestamp)
        try tables.setMeta("previous", change)
        return true
    }

    /// The names of these tags in this change.
    private func names(of tags: [LocalTag]) throws -> [ActionTag] {
        try tables.names(of: tags, in: applier?.change)
    }

    // MARK: Reading, with this change's edits

    public func nodeExists(_ node: NodeID) throws -> Bool { try tables.nodeExists(node) }
    public func edgeExists(_ edge: LogEdge) throws -> Bool { try !tables.edgeTags(edge).isEmpty }
    public func edges(_ place: EdgePlace, _ node: NodeID) throws -> [LogEdge] {
        try tables.edges(place, node)
    }
    public func dataVersions(of node: NodeID) throws -> [DataVersion] {
        try tables.dataVersions(node)
    }
    public func data(of node: NodeID) throws -> NodeData { NodeData(try tables.dataVersions(node)) }

    func labelReader(_ blobs: ContentStore) -> LabelReader {
        LabelReader(tables: tables, blobs: blobs)
    }

    // MARK: Edges

    /// Adds the edge, also if it exists, so that it survives a concurrent
    /// removal. A source or sink that doesn't exist yet is added too, so that
    /// it stays when the edge is removed.
    public func insertEdge(_ edge: LogEdge) throws {
        try whole {
            try ensureNode(edge.source)
            try ensureNode(edge.sink)
            try record(.addEdge(edge))
        }
    }

    /// Makes sure that the edge exists. Returns whether it added it.
    @discardableResult
    public func ensureEdge(_ edge: LogEdge) throws -> Bool {
        if try edgeExists(edge) { return false }
        try insertEdge(edge)
        return true
    }

    /// Returns whether the edge existed.
    @discardableResult
    public func removeEdge(_ edge: LogEdge) throws -> Bool {
        let tags = try tables.edgeTags(edge)
        if tags.isEmpty { return false }
        try record(.removeEdge(edge, removed: try names(of: tags)))
        return true
    }

    // MARK: Nodes

    /// Adds the node, also if it exists. `created` is its creation time if
    /// it is older than this change.
    public func addNode(_ node: NodeID, created: HLC? = nil) throws {
        try record(.addNode(node, created: created))
    }

    /// Makes sure that the node exists. Returns whether it added it.
    @discardableResult
    public func ensureNode(_ node: NodeID) throws -> Bool {
        if try nodeExists(node) { return false }
        try addNode(node)
        return true
    }

    /// Adds a node with a new random id.
    public func createNode() throws -> NodeID {
        while true {
            let node = NodeID(NID.random())!
            if try ensureNode(node) { return node }
        }
    }

    /// Removes the node with every edge that it is part of, also as the
    /// label. Data that it has is deleted with a version of its own, so that
    /// a concurrent edit of it becomes a conflict. Returns whether the node
    /// existed.
    @discardableResult
    public func deleteNode(_ node: NodeID) throws -> Bool {
        guard try nodeExists(node) else { return false }
        try whole {
            for place in EdgePlace.allCases {
                for edge in try edges(place, node) { try removeEdge(edge) }
            }
            let tags = try tables.nodeTags(node)
            if !tags.isEmpty { try record(.removeNode(node, removed: try names(of: tags))) }
            let versions = try dataVersions(of: node)
            if versions.contains(where: { $0.content.hash != nil }) {
                try record(.setData(node, .deleted, replaces: try names(of: versions.map(\.tag))))
            }
        }
        return true
    }

    // MARK: Data

    /// Sets or deletes the node's data. A blob must be stored already.
    ///
    /// `seen` are the versions that the new one replaces, if the user saw
    /// them before this change began: a version that arrived since then stays,
    /// and the node is in conflict. Otherwise it replaces all current ones.
    ///
    /// Writes nothing if the node has this content already and isn't in
    /// conflict. Returns whether it wrote.
    @discardableResult
    public func setData(
        _ content: DataContent, of node: NodeID, replacing seen: SeenVersions? = nil
    ) throws -> Bool {
        let versions = try dataVersions(of: node)
        switch NodeData(versions) {
        case .none where content.hash == nil: return false
        case .content(let hash, _, _) where content.hash == hash: return false
        default: break
        }
        try whole {
            if content.hash != nil { try ensureNode(node) }
            try record(
                .setData(
                    node, content, replaces: try names(of: seen?.tags ?? versions.map(\.tag))))
        }
        return true
    }
}
