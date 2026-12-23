import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// An edit that a graph refuses. The codes are those of `ge`, which has none
/// for deleting a system node.
public enum GraphEditError: Error, Equatable, CustomStringConvertible, LocalizedError {
    case labelWithNul(String)
    /// A new edge needs one label, and the text finds several.
    case ambiguousLabel(String, [NodeID])
    case labelMissing(NodeID)
    case labelIsMerged(NodeID, [NodeID])
    case mergedIntoSeveral(NodeID, [NodeID])
    case indexKeyNotPlain(NodeID)
    case indexPlainSink(NodeID)
    case plainLabelsByPath
    case systemNode(NodeID)
    case systemNodeData(NodeID)
    case splitPlainLabel(NodeID)
    case nothingToSplit(NodeID)

    public var description: String {
        switch self {
        case .labelWithNul(let text):
            "A label can't have the character U+0000 in it: \(text.debugDescription) (label-with-nul)"
        case .ambiguousLabel(let text, let labels):
            "The text \(text.debugDescription) finds several labels: "
                + "\(Self.list(labels, "and")); choose one by its id (AmbiguousLabel)"
        case .labelMissing(let label):
            "The label @\(label) doesn't exist (no-such-label)"
        case .labelIsMerged(let label, let survivors):
            "The label @\(label) was merged into \(Self.list(survivors, "and")); label the edge "
                + "with that (label-is-merged)"
        case .mergedIntoSeveral(let node, let survivors):
            "@\(node) was merged into \(Self.list(survivors, "and")); finish the merge with "
                + "`ge`'s mg (merged-into-several)"
        case .indexKeyNotPlain(let label):
            "An entry of the label index must have a plain label as its key, and @\(label) isn't "
                + "one (index-key-not-plain)"
        case .indexPlainSink(let node):
            "@\(node) is a plain label, which its text finds already; the label index is for "
                + "other labels (index-plain-sink)"
        case .plainLabelsByPath:
            "The edges out of plain-labels say which nodes are plain labels, and only creating or "
                + "deleting a label changes them (plain-labels-by-path)"
        case .systemNode(let node):
            "@\(node) is a system node, which can't be deleted (system-node)"
        case .systemNodeData(let node):
            "@\(node) is a system node, and its data can't be changed (system-node-data)"
        case .splitPlainLabel(let node):
            "@\(node) is a plain label, which its text makes one, so it can't be split; choose one "
                + "text (split-plain-label)"
        case .nothingToSplit(let node):
            "The data of @\(node) isn't in conflict between two versions any more, so there is "
                + "nothing to split (nothing-to-split)"
        }
    }

    public var errorDescription: String? { description }

    private static func list(_ nodes: [NodeID], _ word: String) -> String {
        nodes.map { "@\($0)" }.joined(separator: " \(word) ")
    }
}

/// The edits that a user makes, with the rules of labels and system nodes
/// (docs/storage-sync-next/labels-and-system-nodes.md). `LogTransaction` below
/// it writes any fact.
public struct GraphEditor {
    let change: LogTransaction
    let reader: LabelReader

    // MARK: Labels

    /// The label for a new edge. A plain label is created only if there is no
    /// other, so the edge must be certain to be written.
    private func label(for choice: LabelChoice, from source: NodeID) throws -> NodeID {
        switch choice {
        case .node(let label):
            guard try change.nodeExists(label) else { throw GraphEditError.labelMissing(label) }
            return label
        case .text(let text):
            // An entry of the index needs a plain label as its key.
            if source != SystemNodes.labels {
                let found = try reader.labels(withText: text).indexed
                if found.count > 1 { throw GraphEditError.ambiguousLabel(text, found) }
                if let label = found.first { return label }
            }
            return try plainLabel(for: text)
        }
    }

    /// The plain label for a text: the first one by id, or a new one.
    private func plainLabel(for typed: String) throws -> NodeID {
        let text = LabelReader.normalized(typed)
        guard !text.utf8.contains(0) else { throw GraphEditError.labelWithNul(text) }
        if let label = SystemNodes.hierarchyLabels[text] {
            try ensurePlainLabel(label, text)
            return label
        }
        if let label = try reader.labels(withText: text).plain.first { return label }
        let label = try change.createNode()
        try change.insertEdge(LabelReader.membership(label))
        try setText(text, of: label)
        return label
    }

    private func setText(_ text: String, of node: NodeID) throws {
        let bytes = Data(text.utf8)
        try change.setData(
            bytes.count <= 1_024 ? .inline(bytes) : try reader.blobs.store(bytes), of: node)
    }

    // MARK: System nodes

    /// Makes sure that the system nodes are there, with the edges, texts and
    /// index entries that every graph has. What is there is left alone, and
    /// so is data that was deleted.
    func ensureSystemNodes() throws {
        for (text, label) in SystemNodes.hierarchyLabels.sorted(by: { $0.key < $1.key }) {
            try ensurePlainLabel(label, text)
        }
        for edge in SystemNodes.edges { try change.ensureEdge(edge) }
        for node in SystemNodes.all {
            if let (id, text) = node.description { try ensureText(text, of: id) }
        }
    }

    private func ensurePlainLabel(_ label: NodeID, _ text: String) throws {
        try change.ensureEdge(LabelReader.membership(label))
        try ensureText(text, of: label)
    }

    private func ensureText(_ text: String, of node: NodeID) throws {
        if try change.dataVersions(of: node).isEmpty { try setText(text, of: node) }
    }

    // MARK: Nodes

    public func createNode() throws -> NodeID { try change.createNode() }

    /// Deletes the node with its edges, those that it labels included.
    /// Returns whether it existed.
    @discardableResult
    public func deleteNode(_ node: NodeID) throws -> Bool {
        if SystemNodes.fixedIDs.contains(node) { throw GraphEditError.systemNode(node) }
        return try change.deleteNode(node)
    }

    /// Sets or deletes the node's data. A blob must be stored already.
    /// `seen` is as in `LogTransaction.setData`.
    public func setData(
        _ content: DataContent, of node: NodeID, replacing seen: SeenVersions? = nil
    ) throws {
        if SystemNodes.fixedIDs.contains(node) { throw GraphEditError.systemNodeData(node) }
        try change.setData(content, of: node, replacing: seen)
    }

    // MARK: Edges

    /// Adds the edge, also if it exists.
    public func insertEdge(from source: NodeID, _ choice: LabelChoice, to sink: NodeID) throws {
        if source == SystemNodes.plainLabels { throw GraphEditError.plainLabelsByPath }
        let label = try label(for: choice, from: source)
        let survivors = try reader.redirects(from: label)
        guard survivors.isEmpty else { throw GraphEditError.labelIsMerged(label, survivors) }
        if source == SystemNodes.labels, try !reader.isPlain(label) {
            throw GraphEditError.indexKeyNotPlain(label)
        }
        if source == SystemNodes.labels, try reader.isPlain(sink) {
            throw GraphEditError.indexPlainSink(sink)
        }
        try change.insertEdge(LogEdge(source: source, label: label, sink: sink))
    }

    /// Removes the edge between these nodes, with every edge between them
    /// whose label is a twin of its label.
    public func removeEdge(
        from source: NodeID, _ identity: GraphLabel.Identity, to sink: NodeID
    ) throws {
        if source == SystemNodes.plainLabels { throw GraphEditError.plainLabelsByPath }
        for edge in try change.edges(.source, source)
        where try edge.sink == sink && reader.label(edge.label).identity == identity {
            try change.removeEdge(edge)
        }
    }

    // MARK: Data in conflict

    /// Gives each content that these versions of the node's data have, but the
    /// oldest, a node of its own, with copies of the node's edges. The node
    /// keeps the oldest. A deletion gets no node, and a version that isn't
    /// among those that the user saw stays
    /// (docs/storage-sync-next/commands-that-rearrange-facts.md, `split`).
    public func split(_ node: NodeID, replacing seen: SeenVersions) throws {
        let tags = try change.tags(of: seen)
        if try reader.isPlain(node) { throw GraphEditError.splitPlainLabel(node) }
        let contents = DataVersion.contents(
            of: try change.dataVersions(of: node).filter { tags.contains($0.tag) }
        ).map(\.content).filter { $0.hash != nil }
        // Also if another program resolved the conflict since the user saw it.
        guard contents.count > 1 else { throw GraphEditError.nothingToSplit(node) }
        for content in contents.dropFirst() {
            let copy = try createNode()
            for edge in Set(try change.edges(.source, node) + change.edges(.sink, node))
            // A copied redirect would lead an id to two nodes, and a copied
            // entry of the index would make its key ambiguous.
            where edge.label != SystemNodes.mergedInto && edge.source != SystemNodes.labels {
                try insertEdge(
                    from: edge.source == node ? copy : edge.source, .node(edge.label),
                    to: edge.sink == node ? copy : edge.sink)
            }
            try setData(content, of: copy)
        }
        try setData(contents[0], of: node, replacing: seen)
    }

    // MARK: Tags and lists

    /// Tags the node, creating the tag if there is none of this name. White
    /// space around the name doesn't count.
    public func addTag(_ tag: String, to node: NodeID) throws {
        let tag = tag.trimmingCharacters(in: .whitespacesAndNewlines)
        let labels = try reader.labels(withText: tag)
        let tags = try (labels.plain + labels.indexed).flatMap {
            try reader.sinks(of: SystemNodes.tags, $0)
        }
        let tagNode: NodeID
        if let first = tags.min(by: { $0.text < $1.text }) {
            tagNode = first
        } else {
            tagNode = try createNode()
            try insertEdge(from: SystemNodes.tags, .text(tag), to: tagNode)
        }
        try insertEdge(from: tagNode, .node(SystemNodes.member), to: node)
    }

    /// Puts the node in the parent's list, or takes it out of it. The list is
    /// its system label, `SystemNodes.favorites`, say.
    public func set(
        _ node: NodeID, of parent: NodeID, inList list: NodeID, included: Bool
    ) throws {
        let listNodes = try reader.sinks(of: parent, list)
        guard included else {
            for listNode in listNodes {
                try change.removeEdge(
                    LogEdge(source: listNode, label: SystemNodes.member, sink: node))
            }
            return
        }
        let listNode: NodeID
        if let first = listNodes.first {
            listNode = first
        } else {
            listNode = try createNode()
            try insertEdge(from: parent, .node(list), to: listNode)
        }
        try insertEdge(from: listNode, .node(SystemNodes.member), to: node)
    }
}

/// A node with its edges, data and times, as of one moment.
public struct NodeView: Hashable, Sendable {
    public struct Edge: Hashable, Sendable {
        public let label: GraphLabel
        /// The node at the other end.
        public let node: NodeID
    }

    public let node: NodeID
    public let outgoing: Set<Edge>
    public let incoming: Set<Edge>
    /// One of the different contents of the node's data.
    public struct Content: Hashable, Sendable {
        public let content: DataContent
        /// What the user calls the device that wrote it first.
        public let device: String
        public let written: HLC
    }

    /// A node whose data is in conflict.
    public struct Conflict: Hashable, Sendable {
        public let node: NodeID
        /// The different contents, the earliest first.
        public let contents: [Content]
        /// Every version that they are from.
        public let versions: SeenVersions
        /// Whether `GraphEditor.split` can give each content a node.
        public let canSplit: Bool
    }

    public let versions: [DataVersion]
    /// If the node's data is in conflict.
    public let conflict: Conflict?
    /// Of the nodes that name this one.
    public let nameConflicts: [Conflict]
    public let times: NodeTimes
    /// Whether the node was merged into another, and has something new.
    public let isReappearedStub: Bool

    public var data: NodeData { NodeData(versions) }
}

extension LogStore {
    private var labelReader: LabelReader { LabelReader(tables: tables, blobs: blobs) }

    /// Makes one change as a user does, as `write` does.
    @discardableResult
    public func edit<T: Sendable>(
        _ body: @Sendable (GraphEditor) throws -> T
    ) async throws -> T {
        let blobs = blobs
        return try await write { change in
            try body(GraphEditor(change: change, reader: change.labelReader(blobs)))
        }
    }

    /// Makes sure that the graph has every system node. Programs call it when
    /// they create or open a graph that they may write.
    public func ensureSystemNodes() async throws {
        let isComplete = try db.readTransaction {
            try SystemNodes.edges.allSatisfy { try !tables.edgeTags($0).isEmpty }
                && SystemNodes.hierarchyLabels.values.allSatisfy {
                    try labelReader.isPlain($0) && !tables.dataVersions($0).isEmpty
                }
                && SystemNodes.all.compactMap(\.description?.id).allSatisfy {
                    try !tables.dataVersions($0).isEmpty
                }
        }
        if !isComplete { try await edit { try $0.ensureSystemNodes() } }
    }

    /// The node as it is now. One that doesn't exist has nothing.
    public func view(of node: NodeID) throws -> NodeView {
        try db.readTransaction {
            let reader = labelReader
            var labels: [NodeID: GraphLabel] = [:]
            func label(_ id: NodeID) throws -> GraphLabel {
                if let known = labels[id] { return known }
                let label = try reader.label(id)
                labels[id] = label
                return label
            }
            return NodeView(
                node: node,
                outgoing: Set(try tables.edges(.source, node).map {
                    NodeView.Edge(label: try label($0.label), node: $0.sink)
                }),
                incoming: Set(try tables.edges(.sink, node).map {
                    NodeView.Edge(label: try label($0.label), node: $0.source)
                }),
                versions: try tables.dataVersions(node),
                conflict: try conflict(of: node),
                nameConflicts: try reader.sinks(of: node, SystemNodes.name)
                    .filter { $0 != node }.compactMap(conflict),
                times: try tables.times(node) ?? NodeTimes(),
                isReappearedStub: try reader.isReappearedStub(node))
        }
    }

    private func conflict(of node: NodeID) throws -> NodeView.Conflict? {
        let versions = try tables.dataVersions(node)
        let contents = DataVersion.contents(of: versions)
        guard contents.count > 1 else { return nil }
        return NodeView.Conflict(
            node: node,
            contents: try contents.map {
                NodeView.Content(
                    content: $0.content, device: try deviceLabel($0.tag.device),
                    written: $0.timestamp)
            },
            versions: try tables.seenVersions(node),
            canSplit: try contents.count { $0.content.hash != nil } > 1
                && !labelReader.isPlain(node))
    }

    /// The device's name, which the sync engine learned, with the first digits
    /// of its id where two have that name.
    private func deviceLabel(_ device: DeviceID) throws -> String {
        let names = try db.rows("SELECT device, name FROM device WHERE name IS NOT NULL").map {
            (device: $0.blob(0), name: $0.text(1).trimmingCharacters(in: .whitespacesAndNewlines))
        }
        let shortID = String(device.hex.prefix(6))
        let name = names.first { $0.device == device.bytes }?.name ?? ""
        let isShared = names.filter { $0.name == name }.count > 1
        let label = name.isEmpty ? nil : isShared ? "\(name) (\(shortID))" : name
        guard try device == tables.deviceID() else { return label ?? shortID }
        return label.map { "\($0) (this device)" } ?? "this device"
    }

    /// The label as it is now.
    public func label(_ node: NodeID) throws -> GraphLabel {
        try db.readTransaction { try labelReader.label(node) }
    }
}
