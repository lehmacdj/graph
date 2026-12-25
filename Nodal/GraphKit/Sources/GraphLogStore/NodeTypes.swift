import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// The media types of nodes, which are edges like any others:
/// `@mime-types -image-> K -png-> T -.-> file`
/// (docs/storage-sync-next/imports-types-and-migration.md, Media types and
/// file extensions).
extension LogStore {
    /// The types of each of these nodes that has one, in code point order. A
    /// type whose text isn't on this device is left out.
    public func types(of nodes: Set<NodeID>) throws -> [NodeID: [MediaType]] {
        try read { try labelReader.types(of: nodes) }
    }
}

extension LabelReader {
    func types(of nodes: Set<NodeID>) throws -> [NodeID: [MediaType]] {
        let list = String(decoding: try JSONEncoder().encode(nodes.map(\.text)), as: UTF8.self)
        let rows = try tables.db.rows(
            """
            SELECT DISTINCT m.o, k.l, t.l FROM json_each(?1) wanted
              CROSS JOIN edge m ON m.o = wanted.value AND m.l = ?2
              CROSS JOIN edge t ON t.o = m.s
              CROSS JOIN edge k ON k.o = t.s AND k.s = ?3
            """, [list, SystemNodes.member, SystemNodes.mimeTypes])
        var texts: [NodeID: String?] = [:]
        func text(_ label: NodeID) throws -> String? {
            if let known = texts[label] { return known }
            let label = try self.label(label)
            texts[label.id] = .some(label.isPlain ? label.shownText : nil)
            return label.isPlain ? label.shownText : nil
        }
        var types: [NodeID: Set<MediaType>] = [:]
        for row in rows {
            guard let type = try text(NodeID(row.text(1))!),
                let subtype = try text(NodeID(row.text(2))!)
            else { continue }
            types[NodeID(row.text(0))!, default: []].insert(MediaType(type, subtype))
        }
        return types.mapValues {
            $0.sorted { $0.description.utf8.lexicographicallyPrecedes($1.description.utf8) }
        }
    }
}

extension GraphEditor {
    /// Makes a text the node's data. If the node had none, it gets the type of
    /// the text too, unless it has a type already, is a label or holds the name
    /// of one. `seen` is as in `LogTransaction.setData`.
    public func write(
        _ text: String, to node: NodeID, replacing seen: SeenVersions? = nil
    ) throws {
        let isFirst = try change.dataVersions(of: node).allSatisfy { $0.content == .deleted }
        let bytes = Data(text.utf8)
        try change.whole {
            try setData(
                bytes.count <= 1_024 ? .inline(bytes) : try reader.blobs.store(bytes), of: node,
                replacing: seen)
            if isFirst, let type = MediaType(ofText: bytes) { try write(type, of: node) }
        }
    }

    private func write(_ type: MediaType, of node: NodeID) throws {
        let isPartOfLabel = try SystemNodes.fixedIDs.contains(node) || reader.isPlain(node)
            || change.edges(.sink, node).contains { $0.label == SystemNodes.name }
        guard !isPartOfLabel, try reader.types(of: [node]).isEmpty else { return }
        let kinds = try children(type.type, of: SystemNodes.mimeTypes)
        let types = try kinds.flatMap { try children(type.subtype, of: $0) }
        var typeNode = types.min { $0.text < $1.text }
        if typeNode == nil {
            let kind = try kinds.first ?? child(type.type, of: SystemNodes.mimeTypes)
            typeNode = try child(type.subtype, of: kind)
        }
        try insertEdge(from: typeNode!, .node(SystemNodes.member), to: node)
    }

    /// The nodes that an edge with a plain label of this text leads to, by id.
    private func children(_ text: String, of parent: NodeID) throws -> [NodeID] {
        let found = try reader.labels(withText: text).plain.flatMap { try reader.sinks(of: parent, $0) }
        return Set(found).sorted { $0.text < $1.text }
    }

    private func child(_ text: String, of parent: NodeID) throws -> NodeID {
        let node = try createNode()
        try insertEdge(from: parent, .node(plainLabel(for: text)), to: node)
        return node
    }
}
