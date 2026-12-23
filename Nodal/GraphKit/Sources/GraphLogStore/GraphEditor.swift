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
        _ content: DataContent, of node: NodeID, replacing seen: [ActionTag]? = nil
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
    public let versions: [DataVersion]
    public let times: NodeTimes
    /// Whether the node was merged into another, and has something new.
    public let isReappearedStub: Bool

    public var data: NodeData { NodeData(versions) }

    /// How many different contents the data is in conflict between, or 0.
    public var contentsInConflict: Int {
        let contents = Set(versions.map(\.content.hash)).count
        return contents > 1 ? contents : 0
    }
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
                times: try tables.times(node) ?? NodeTimes(),
                isReappearedStub: try reader.isReappearedStub(node))
        }
    }

    /// The label as it is now.
    public func label(_ node: NodeID) throws -> GraphLabel {
        try db.readTransaction { try labelReader.label(node) }
    }
}
