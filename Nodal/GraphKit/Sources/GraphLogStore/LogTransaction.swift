import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// The edits of one change (docs/storage-sync-next/writing-and-applying-changes.md,
/// Writing a change). Each edit is applied at once, so that later ones see
/// it, and becomes actions of the change's one operation.
///
/// An add that the user asks for (`insertEdge`, `addNode`) always adds, with
/// a fresh tag. The other edits write nothing when they would change nothing.
public final class LogTransaction {
    private let tables: LogTables
    private let id: OperationID
    private let timestamp: HLC
    private let isImport: Bool
    /// Announces a long write to waiting writers.
    private let becameLarge: () throws -> Void

    private var actionCount = 0
    /// Encoded actions that aren't in a row yet, and the rows written.
    private var buffer = Data()
    private var rows: Int64 = 0
    /// Called once if the change grows beyond `warningSize`.
    private let warnOfSize: () -> Void
    private let warningSize: Int
    /// The size of the encoded actions so far.
    private var encodedSize = 0

    init(
        tables: LogTables, now: Int64, isImport: Bool, becameLarge: @escaping () throws -> Void,
        warningSize: Int, warnOfSize: @escaping () -> Void
    ) throws {
        self.tables = tables
        id = OperationID(device: try tables.deviceID(), seq: try tables.nextSeq())
        timestamp = try tables.clock().localEvent(now: now)
        self.isImport = isImport
        self.becameLarge = becameLarge
        self.warningSize = warningSize
        self.warnOfSize = warnOfSize
    }

    // MARK: Writing the operation

    private func record(_ action: LogAction) throws {
        for action in action.divided() {
            let encoded = try action.encoded()
            let wasLarge = encodedSize > warningSize
            encodedSize += encoded.count
            if !wasLarge, encodedSize > warningSize { warnOfSize() }
            guard encodedSize <= LogOperation.maximumWrittenSize else {
                throw OperationLimitError.changeTooLarge(size: encodedSize)
            }
            if buffer.count + encoded.count > tables.itemCap { try writeRow() }
            buffer.append(encoded)
            let tag = ActionTag(device: id.device, seq: id.seq, index: UInt64(actionCount))
            try tables.apply(action, tag: tag, timestamp: timestamp, isImport: isImport)
            actionCount += 1
        }
    }

    /// Moves the buffered actions to a row. Row 0 is for what comes before
    /// the actions, which has their number.
    private func writeRow() throws {
        if buffer.isEmpty { return }
        if rows == 0 { try becameLarge() }
        rows += 1
        try tables.storeChunk(buffer, n: rows, of: id, in: .op)
        buffer = Data()
    }

    /// Writes the operation, unless the change changed nothing. Returns
    /// whether it did.
    func finish() throws -> Bool {
        guard actionCount > 0 else { return false }
        let header = OperationHeader(
            id: id, timestamp: timestamp, isImport: isImport, actionCount: actionCount)
        let (before, after) = header.encodedAroundActions
        let length = before.count + encodedSize + after.count
        guard length <= LogOperation.maximumWrittenSize else {
            throw OperationLimitError.changeTooLarge(size: length)
        }
        let fits = length <= tables.itemCap
        if !fits {
            try writeRow()
            try tables.storeChunk(before, n: 0, of: id, in: .op)
            if !after.isEmpty { try tables.storeChunk(after, n: rows + 1, of: id, in: .op) }
        }
        try tables.storeRow(
            of: id, in: .op, timestamp: timestamp, length: length,
            bytes: fits ? before + buffer + after : nil)

        // A change that readers would refuse must not get into the log.
        let verdict = try LogOperation.read(
            try tables.operation(id, in: .op)!, itemCap: ItemReader.itemCap)
        guard verdict == .valid(header) else {
            throw LogStoreError.wroteInvalidChange(reason: "\(verdict)")
        }

        try tables.setClock(timestamp)
        try tables.setMeta("next_seq", id.seq + 1)
        // Otherwise a rebuild has yet to download own operations before it.
        if try tables.appliedSeq(id.device) == id.seq - 1 {
            try tables.setAppliedSeq(id.device, id.seq)
        }
        return true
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
        try ensureNode(edge.source)
        try ensureNode(edge.sink)
        try record(.addEdge(edge))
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
        try record(.removeEdge(edge, removed: tags))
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
        for place in EdgePlace.allCases {
            for edge in try edges(place, node) { try removeEdge(edge) }
        }
        let tags = try tables.nodeTags(node)
        if !tags.isEmpty { try record(.removeNode(node, removed: tags)) }
        let versions = try dataVersions(of: node)
        if versions.contains(where: { $0.content.hash != nil }) {
            try record(.setData(node, .deleted, replaces: versions.map(\.tag)))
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
        try setData(content, of: node, replacingTags: try seen.map(tags))
    }

    /// The tags of versions that were read before this change began.
    func tags(of seen: SeenVersions) throws -> [ActionTag] {
        guard try tables.tagGeneration() == seen.generation else {
            throw LogStoreError.versionsRenamed
        }
        return seen.tags
    }

    @discardableResult
    func setData(
        _ content: DataContent, of node: NodeID, replacingTags seen: [ActionTag]?
    ) throws -> Bool {
        let versions = try dataVersions(of: node)
        switch NodeData(versions) {
        case .none where content.hash == nil: return false
        case .content(let hash, _, _) where content.hash == hash: return false
        default: break
        }
        if content.hash != nil { try ensureNode(node) }
        try record(.setData(node, content, replaces: seen ?? versions.map(\.tag)))
        return true
    }
}
