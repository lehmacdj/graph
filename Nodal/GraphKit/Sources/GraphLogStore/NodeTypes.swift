import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// The media types of nodes, which are edges like any others:
/// `@mime-types -image-> K -jpeg-> T -.-> file`, `@file-extensions -jpg-> T` and
/// `T -kind-of-> a more general type`
/// (docs/storage-sync-next/imports-types-and-migration.md, Media types and
/// file extensions).
extension LogStore {
    /// The MIME types of each of these nodes that has one, in code point order. A
    /// type that has none, or whose text isn't on this device, is left out.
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
                let subtype = try text(NodeID(row.text(2))!),
                // an edge without a text names nothing
                !type.isEmpty, !subtype.isEmpty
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
            if isFirst, let type = MediaType(ofText: text) { try write(type, of: node) }
        }
    }

    private func write(_ type: MediaType, of node: NodeID) throws {
        let isPartOfLabel = try SystemNodes.fixedIDs.contains(node) || reader.isPlain(node)
            || change.edges(.sink, node).contains { $0.label == SystemNodes.name }
        guard !isPartOfLabel, try !hasType(node) else { return }
        try insertEdge(from: typeNode(type), .node(SystemNodes.member), to: node)
    }

    /// Whether the node is a member of a type, also of one without a MIME type.
    private func hasType(_ node: NodeID) throws -> Bool {
        if try reader.types(of: [node])[node] != nil { return true }
        return try change.edges(.sink, node).contains { edge in
            try edge.label == SystemNodes.member
                && change.edges(.sink, edge.source).contains {
                    guard $0.source == SystemNodes.fileExtensions else { return false }
                    let label = try reader.label($0.label)
                    return label.isPlain && label.shownText != ""
                }
        }
    }

    /// The node of a type, which is made if there is none, with all the names
    /// that the table has for it and what it is a kind of.
    private func typeNode(_ type: MediaType) throws -> NodeID {
        let tops = try children(type.type, of: SystemNodes.mimeTypes)
        let named = try Set(tops.flatMap { try children(type.subtype, of: $0) })
        // a variant, which is a kind of another type with the name, is only for
        // files with its extension
        let general = try named.filter { try generalTypes(of: $0).isDisjoint(with: named) }
        if let node = (general.isEmpty ? named : general).min(by: { $0.text < $1.text }) {
            return node
        }
        let node = try child(
            type.subtype, of: tops.first ?? child(type.type, of: SystemNodes.mimeTypes))
        let known = FileType.byMediaType[type]
        for name in known?.extensions ?? [] {
            try insertEdge(
                from: SystemNodes.fileExtensions, .node(plainLabel(for: name)), to: node)
        }
        for general in known?.kindOf ?? [] {
            try insertEdge(from: node, .node(SystemNodes.kindOf), to: typeNode(general))
        }
        return node
    }

    /// All other types that this one is a kind of.
    private func generalTypes(of type: NodeID) throws -> Set<NodeID> {
        var found: Set<NodeID> = [type]
        var new = [type]
        while let next = new.popLast() {
            for node in try reader.sinks(of: next, SystemNodes.kindOf)
            where found.insert(node).inserted {
                new.append(node)
            }
        }
        return found.subtracting([type])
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
