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
    case edgeMissing(NodeID, NodeID)
    case tagMissing(NodeID)
    case wouldBeLost(NodeID)
    case labelIsMerged(NodeID, [NodeID])
    case mergedIntoSeveral(NodeID, [NodeID])
    case indexKeyNotPlain(NodeID)
    case indexPlainSink(NodeID)
    case plainLabelsByPath
    case systemNode(NodeID)
    case systemNodeData(NodeID)
    case splitPlainLabel(NodeID)
    case nothingToSplit(NodeID)
    /// A version that the user chose is neither current any more nor on this device.
    case versionGone(NodeID)

    public var description: String {
        switch self {
        case .labelWithNul(let text):
            "A label can't have the character U+0000 in it: \(text.debugDescription) (label-with-nul)"
        case .ambiguousLabel(let text, let labels):
            "The text \(text.debugDescription) finds several labels: "
                + "\(Self.list(labels, "and")); choose one by its id (AmbiguousLabel)"
        case .labelMissing(let label):
            "The label @\(label) doesn't exist (no-such-label)"
        case .edgeMissing(let source, let sink):
            "There is no edge with this label from @\(source) to @\(sink) any more, so nothing was "
                + "removed (no-such-edge)"
        case .tagMissing(let node):
            "@\(node) doesn't have this tag any more, so nothing was removed (no-such-edge)"
        case .wouldBeLost(let node):
            "Nothing else leads to @\(node), so nothing was removed (would-be-lost)"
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
        case .versionGone(let node):
            "The version chosen for @\(node) was replaced meanwhile, and its data isn't on this "
                + "device, so nothing was changed. Choose among the versions that are there now "
                + "(no-such-version)"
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
    func plainLabel(for typed: String) throws -> NodeID {
        let text = LabelReader.normalized(typed)
        guard !text.utf8.contains(0) else { throw GraphEditError.labelWithNul(text) }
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
            try change.ensureEdge(LabelReader.membership(label))
            try ensureText(text, of: label)
        }
        for edge in SystemNodes.edges { try change.ensureEdge(edge) }
        for node in SystemNodes.all {
            if let (id, text) = node.description { try ensureText(text, of: id) }
        }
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

    /// Sets or deletes the node's data. A blob must be stored already, or be that of a
    /// current version. `seen` is as in `LogTransaction.setData`.
    public func setData(
        _ content: DataContent, of node: NodeID, replacing seen: SeenVersions? = nil
    ) throws {
        if SystemNodes.idsWithFixedData.contains(node) {
            throw GraphEditError.systemNodeData(node)
        }
        if case .content(let hash, _, inline: nil) = content, !reader.blobs.contains(hash),
            try !reader.tables.isBlobOfVersion(hash)
        {
            throw GraphEditError.versionGone(node)
        }
        // of a version that the user keeps
        if case .content(let hash, _, let inline?) = content { _ = try hash.checked(inline) }
        try change.setData(reader.blobs.withLengthOfIntactFile(content), of: node, replacing: seen)
    }

    // MARK: Edges

    /// Adds the edge, also if it exists.
    public func insertEdge(from source: NodeID, _ choice: LabelChoice, to sink: NodeID) throws {
        if source == SystemNodes.plainLabels { throw GraphEditError.plainLabelsByPath }
        try change.whole {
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
    }

    /// Removes the edge between these nodes, with every edge between them
    /// whose label is a twin of its label. Throws if there is none, since the
    /// user would take the edge for removed.
    public func removeEdge(
        from source: NodeID, _ identity: GraphLabel.Identity, to sink: NodeID
    ) throws {
        let edges = try edges(from: source, identity, to: sink)
        try change.whole {
            for edge in edges { try change.removeEdge(edge) }
        }
    }

    private func edges(
        from source: NodeID, _ identity: GraphLabel.Identity, to sink: NodeID
    ) throws -> [LogEdge] {
        if source == SystemNodes.plainLabels { throw GraphEditError.plainLabelsByPath }
        let edges = try change.edges(.source, source).filter {
            try $0.sink == sink && reader.label($0.label).identity == identity
        }
        if edges.isEmpty { throw GraphEditError.edgeMissing(source, sink) }
        return edges
    }

    /// Does `removeEdge` for a user who sees the links of `source`: without a link left to `sink`,
    /// `sink` also leaves the lists of `source`, whose members are its children.
    ///
    /// Throws if `sink` could be reached before, and not any more, unless `evenIfLost`. That a node
    /// can't be reached means that `gc` in `ge` lists it.
    public func removeLink(
        from source: NodeID, _ identity: GraphLabel.Identity, to sink: NodeID, evenIfLost: Bool
    ) throws {
        try remove(edges(from: source, identity, to: sink), to: sink, evenIfLost: evenIfLost)
    }

    /// Takes the tag, whichever nodes with its name it consists of, away from the node, which also
    /// leaves the lists of these nodes. `evenIfLost` is as in `removeLink`.
    public func removeTag(
        _ identity: GraphLabel.Identity, from node: NodeID, evenIfLost: Bool
    ) throws {
        let tags = Set(
            try change.edges(.source, SystemNodes.tags)
                .filter { try reader.label($0.label).identity == identity }.map(\.sink))
        let edges = try change.edges(.sink, node).filter {
            try tags.contains($0.source) && reader.label($0.label).identity.isMembership
        }
        if edges.isEmpty { throw GraphEditError.tagMissing(node) }
        try remove(edges, to: node, evenIfLost: evenIfLost)
    }

    /// Only `node` itself is looked at: what can be reached only through it, where `gc` never lists it
    /// (a type or a label, say), is lost without a question.
    private func remove(_ edges: [LogEdge], to node: NodeID, evenIfLost: Bool) throws {
        let mayBeUnreached = try evenIfLost || reader.isUnreached(node)
        try change.whole {
            for edge in edges {
                try change.removeEdge(edge)
                if try change.edges(.source, edge.source).contains(where: { $0.sink == node }) { continue }
                for list in [SystemNodes.favorites, SystemNodes.worse] {
                    try set(node, of: edge.source, inList: list, included: false)
                }
            }
            if try !mayBeUnreached && reader.isUnreached(node) { throw GraphEditError.wouldBeLost(node) }
        }
    }

    // MARK: Data in conflict

    /// Gives each content that these versions of the node's data have, but the
    /// oldest, a node of its own, with copies of the node's edges. The node
    /// keeps the oldest. A deletion gets no node, and a version that isn't
    /// among those that the user saw stays
    /// (docs/storage-sync-next/commands-that-rearrange-facts.md, `split`).
    public func split(_ node: NodeID, replacing seen: SeenVersions) throws {
        if try reader.isPlain(node) { throw GraphEditError.splitPlainLabel(node) }
        let contents = DataVersion.contents(
            of: try change.dataVersions(of: node).filter { seen.tags.contains($0.tag) }
        ).map(\.content).filter { $0.hash != nil }
        // Also if another program resolved the conflict since the user saw it.
        guard contents.count > 1 else { throw GraphEditError.nothingToSplit(node) }
        try change.whole {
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
        try change.whole {
            let tagNode: NodeID
            if let first = tags.min(by: { $0.text < $1.text }) {
                tagNode = first
            } else {
                tagNode = try createNode()
                try insertEdge(from: SystemNodes.tags, .text(tag), to: tagNode)
            }
            try insertEdge(from: tagNode, .node(SystemNodes.member), to: node)
        }
    }

    /// Puts the node in the parent's list, or takes it out of it. The list is
    /// its system label, `SystemNodes.favorites`, say.
    public func set(
        _ node: NodeID, of parent: NodeID, inList list: NodeID, included: Bool
    ) throws {
        let listNodes = try reader.sinks(of: parent, list)
        guard included else {
            try change.whole {
                for listNode in listNodes {
                    try change.removeEdge(
                        LogEdge(source: listNode, label: SystemNodes.member, sink: node))
                }
            }
            return
        }
        try change.whole {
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
    /// When the nodes at the other ends of the edges were last changed, if that is known.
    public let neighborsModified: [NodeID: HLC]
    /// Whether the node was merged into another, and has something new.
    public let isReappearedStub: Bool
    /// Not if it was deleted, say.
    public let exists: Bool

    public var data: NodeData { NodeData(versions) }
}

/// What a link to a node shows of it, besides its data.
public struct NodeSummary: Hashable, Sendable {
    /// The names of the tags that it has. A tag can have several.
    public let tags: Set<GraphLabel>
    /// Whether its data is in conflict.
    public let isInConflict: Bool
    /// As in `NodeView`.
    public let isReappearedStub: Bool
}

/// The edges that go with a node that is deleted.
public struct DeletedEdges: Hashable, Sendable {
    /// Those from or to the node.
    public let ofNode: Int
    /// Those between other nodes that the node labels.
    public let labelled: Int

    public init(ofNode: Int, labelled: Int) {
        (self.ofNode, self.labelled) = (ofNode, labelled)
    }
}

extension LogStore {
    var labelReader: LabelReader { LabelReader(tables: tables, blobs: blobs) }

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
        let isComplete = try read {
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
        try read {
            let reader = labelReader
            let (outgoing, incoming) = (try tables.edges(.source, node), try tables.edges(.sink, node))
            let labels = try reader.labels(Set(outgoing.map(\.label)).union(incoming.map(\.label)))
            return NodeView(
                node: node,
                outgoing: Set(outgoing.map { NodeView.Edge(label: labels[$0.label]!, node: $0.sink) }),
                incoming: Set(incoming.map { NodeView.Edge(label: labels[$0.label]!, node: $0.source) }),
                versions: try tables.dataVersions(node),
                conflict: try conflict(of: node),
                nameConflicts: try reader.sinks(of: node, SystemNodes.name)
                    .filter { $0 != node }.compactMap(conflict),
                times: try tables.times(node) ?? NodeTimes(),
                neighborsModified: try tables.neighborsModified(node),
                isReappearedStub: try reader.isReappearedStub(node),
                exists: try tables.nodeExists(node))
        }
    }

    /// Unlike `view`, this reads all edges only of a stub, for whether it reappeared.
    public func summary(of node: NodeID) throws -> NodeSummary {
        try read {
            // The plus keeps SQLite from going through every tag for each node that this one is in.
            let names = try db.rows(
                """
                SELECT DISTINCT t.l FROM edge m CROSS JOIN edge t ON t.o = m.s AND +t.s = ?3
                WHERE m.o = ?1 AND m.l = ?2
                """, [node, SystemNodes.member, SystemNodes.tags])
            let reader = labelReader
            let isInConflict =
                if case .conflict = NodeData(try tables.dataVersions(node)) { true } else { false }
            return NodeSummary(
                tags: Set(try reader.labels(Set(names.map { NodeID($0.text(0))! })).values),
                isInConflict: isInConflict,
                isReappearedStub: try reader.isReappearedStub(node))
        }
    }

    /// What `GraphEditor.deleteNode` would delete along with the node now. Throws if it would refuse.
    public func edgesDeleted(with node: NodeID) throws -> DeletedEdges {
        if SystemNodes.fixedIDs.contains(node) { throw GraphEditError.systemNode(node) }
        return try read {
            let ofNode = Set(try tables.edges(.source, node) + tables.edges(.sink, node))
            let labelled = Set(try tables.edges(.label, node)).subtracting(ofNode)
            return DeletedEdges(ofNode: ofNode.count, labelled: labelled.count)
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
                    content: blobs.withLengthOfIntactFile($0.content), device: try tables.label(of: $0.device),
                    written: $0.timestamp)
            },
            versions: try tables.seenVersions(node),
            canSplit: try contents.count { $0.content.hash != nil } > 1
                && !labelReader.isPlain(node))
    }

    /// The label as it is now.
    public func label(_ node: NodeID) throws -> GraphLabel {
        try read { try labelReader.label(node) }
    }
}
