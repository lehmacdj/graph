import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// A label and what is known of it. What it is, and its texts, are worked out
/// from the graph at every read
/// (docs/storage-sync/labels-and-system-nodes.md, Kinds of labels).
public struct GraphLabel: Hashable, Sendable {
    public enum Text: Hashable, Sendable {
        /// In NFC, so that `==` compares it exactly.
        case known(String)
        /// The data isn't UTF-8 in NFC, so it counts as no text.
        case invalid
        /// The data is a blob that isn't on this device, or that is damaged here.
        case notOnDevice(ContentHash)
        /// The data is so long that it isn't read to show it, its file is here and can't be read, or
        /// the database has bytes that don't give its hash. No download helps.
        case notShown(ContentHash)
    }

    public enum Kind: Hashable, Sendable {
        /// With its texts: several while its data is in conflict.
        case plain(Set<Text>)
        /// Any other node, with its names, which are only for display, and its
        /// keys, by which the index finds it.
        case other(names: Set<Text>, keys: Set<Text>)
    }

    public let id: NodeID
    public let kind: Kind
    /// Whether the data of a plain label, or of a node that names another
    /// label, is in conflict.
    public let isNameInConflict: Bool

    public init(id: NodeID, kind: Kind, isNameInConflict: Bool = false) {
        self.id = id
        self.kind = kind
        self.isNameInConflict = isNameInConflict
    }

    public var isPlain: Bool {
        if case .plain = kind { true } else { false }
    }

    /// The text that the label is shown by, if one is known: of a system label
    /// the one in the program's table, of a plain label its text, and of any
    /// other its first name, or else its first key. A system label that has
    /// keys in the index, but not that text, goes by its first key: the user
    /// has renamed it.
    public var shownText: String? {
        switch kind {
        case .plain(let texts): Self.first(texts)
        case .other(let names, let keys):
            systemText(keys) ?? Self.first(names) ?? Self.first(keys)
        }
    }

    private func systemText(_ keys: Set<Text>) -> String? {
        guard let name = SystemNodes.labelNames[id] else { return nil }
        guard let key = Self.first(keys), !keys.contains(.known(name)) else { return name }
        return key
    }

    /// The hash of a text that isn't on this device, if that is why none is
    /// shown.
    public var missingText: ContentHash? {
        guard shownText == nil else { return nil }
        let texts = switch kind {
        case .plain(let texts): texts
        case .other(let names, let keys): names.union(keys)
        }
        return texts.compactMap { if case .notOnDevice(let hash) = $0 { hash } else { nil } }.min()
    }

    /// Plain labels with the same text ("twins") count as one label, and have
    /// the same key. Any other label is only itself.
    public enum Identity: Hashable, Sendable {
        /// The hashes of its texts, which stay the same when a text arrives.
        case plain(Set<ContentHash>)
        case node(NodeID)

        /// That of the plain labels with this text.
        public static func plain(text: String) -> Identity { .plain([LabelReader.hash(of: text)]) }

        /// Whether an edge with this label says that its sink is in its source: that it has the tag,
        /// if the source is a tag node.
        public var isMembership: Bool { self == .node(SystemNodes.member) }
    }

    public var identity: Identity {
        guard case .plain(let texts) = kind, !texts.isEmpty else { return .node(id) }
        var hashes: Set<ContentHash> = []
        for text in texts {
            switch text {
            case .known(let text): hashes.insert(LabelReader.hash(of: text))
            case .notOnDevice(let hash), .notShown(let hash): hashes.insert(hash)
            case .invalid: return .node(id)
            }
        }
        return .plain(hashes)
    }

    private static func first(_ texts: Set<Text>) -> String? {
        texts.compactMap { if case .known(let text) = $0 { text } else { nil } }
            .min { $0.utf8.lexicographicallyPrecedes($1.utf8) }
    }

    /// Listings are sorted by the texts that labels are shown by, in code
    /// point order, with those that have none last, and then by id.
    public static func isListed(_ a: GraphLabel, before b: GraphLabel) -> Bool {
        switch (a.shownText, b.shownText) {
        case (let x?, let y?) where !x.utf8.elementsEqual(y.utf8):
            x.utf8.lexicographicallyPrecedes(y.utf8)
        case (_?, nil): true
        case (nil, _?): false
        default: a.id.text < b.id.text
        }
    }
}

/// How a caller names a label.
public enum LabelChoice: Hashable, Sendable {
    /// What a typed text finds.
    case text(String)
    case node(NodeID)
}

/// What typing a text finds.
struct LabelsFound: Hashable {
    /// The plain labels with this text, by id.
    var plain: [NodeID]
    /// The other labels that the index has under it, by id.
    var indexed: [NodeID]
}

/// Where the redirects from a node lead
/// (docs/storage-sync/commands-that-rearrange-facts.md, Stubs).
enum Survivor: Hashable {
    case notMerged
    case mergedInto(NodeID)
    /// It was merged into several nodes, or the redirects lead in a circle.
    case several([NodeID])
}

/// Reads labels inside a transaction of the caller.
struct LabelReader {
    let tables: LogTables
    let blobs: ContentStore

    /// The text in NFC. `precomposedStringWithCanonicalMapping` is wrong for
    /// some Hangul and Kannada and many characters above U+FFFF.
    static func normalized(_ text: String) -> String {
        // The transform takes far longer than all else that is done with a short text.
        if text.utf8.allSatisfy({ $0 < 0x80 }) { return text }
        return text.applyingTransform(StringTransform("Any-NFC"), reverse: false)!
    }

    /// The hash of the data that a plain label with this text has.
    static func hash(of text: String) -> ContentHash {
        ContentHash(of: Data(normalized(text).utf8))
    }

    static func membership(_ node: NodeID) -> LogEdge {
        LogEdge(source: SystemNodes.plainLabels, label: node, sink: node)
    }

    func isPlain(_ node: NodeID) throws -> Bool {
        try !tables.edgeTags(Self.membership(node)).isEmpty
    }

    /// The labels that the text finds. It is matched by its hash, so its
    /// labels are found also when their text isn't on this device.
    func labels(withText text: String) throws -> LabelsFound {
        let hash = Self.hash(of: text)
        let plain = try nodes(
            """
            SELECT DISTINCT d.n FROM data d WHERE d.hash = ?1 AND EXISTS
              (SELECT 1 FROM edge e WHERE e.s = ?2 AND e.l = d.n AND e.o = d.n)
            ORDER BY d.n
            """, [hash, SystemNodes.plainLabels])
        var indexed: Set<NodeID> = []
        for key in plain {
            for entry in try sinks(of: SystemNodes.labels, key) {
                let label: NodeID
                switch try survivor(of: entry) {
                case .notMerged: label = entry
                case .mergedInto(let survivor): label = survivor
                case .several(let survivors):
                    throw GraphEditError.mergedIntoSeveral(entry, survivors)
                }
                if try !isPlain(label) { indexed.insert(label) }
            }
        }
        return LabelsFound(plain: plain, indexed: indexed.sorted { $0.text < $1.text })
    }

    /// Each of these as `label` gives it. All plain ones together take two reads: a node can have
    /// a label of its own for each of a hundred thousand edges.
    func labels(_ nodes: Set<NodeID>) throws -> [NodeID: GraphLabel] {
        let plain = Set(try self.nodes(
            """
            SELECT value FROM json_each(?1) WHERE EXISTS
              (SELECT 1 FROM edge WHERE s = ?2 AND l = value AND o = value)
            """, [LogTables.list(nodes), SystemNodes.plainLabels]))
        let versions = try tables.dataVersions(of: plain)
        var labels: [NodeID: GraphLabel] = [:]
        labels.reserveCapacity(nodes.count)
        for node in nodes {
            labels[node] = plain.contains(node)
                ? plainLabel(node, versions[node] ?? []) : try label(node)
        }
        return labels
    }

    private func plainLabel(_ node: NodeID, _ versions: [DataVersion]) -> GraphLabel {
        GraphLabel(id: node, kind: .plain(texts(versions)), isNameInConflict: isInConflict(versions))
    }

    func label(_ node: NodeID) throws -> GraphLabel {
        if try isPlain(node) { return plainLabel(node, try tables.dataVersions(node)) }
        let names = try sinks(of: node, SystemNodes.name)
        // Also the keys of what was merged into it.
        var keys = try keys(of: node)
        for stub in try everyStub(of: node) where try survivor(of: stub) == .mergedInto(node) {
            keys += try self.keys(of: stub)
        }
        return GraphLabel(
            id: node,
            kind: .other(
                names: try names.reduce(into: []) { $0.formUnion(texts(try tables.dataVersions($1))) },
                keys: try keys.reduce(into: []) { $0.formUnion(texts(try tables.dataVersions($1))) }),
            isNameInConflict: try names.contains { isInConflict(try tables.dataVersions($0)) })
    }

    private func isInConflict(_ versions: [DataVersion]) -> Bool {
        if case .conflict = NodeData(versions) { true } else { false }
    }

    /// The bytes of the longest text that a label is shown by. A label's data can be a
    /// file of any size.
    private static let longestShownText = 64 * 1_024

    /// The texts in the current versions of a node's data.
    private func texts(_ versions: [DataVersion]) -> Set<GraphLabel.Text> {
        var result: Set<GraphLabel.Text> = []
        for version in versions {
            guard case .content(let hash, let size, let inline) =
                blobs.withLengthOfIntactFile(version.content)
            else { continue }
            guard size <= Self.longestShownText else {
                result.insert(.notShown(hash))
                continue
            }
            if let inline, (try? hash.checked(inline)) == nil {
                result.insert(.notShown(hash))
                continue
            }
            let bytes: Data
            do {
                bytes = try inline ?? blobs.read(hash)
            } catch {
                // Any other error is the system's.
                result.insert(error is LogStoreError ? .notOnDevice(hash) : .notShown(hash))
                continue
            }
            if let text = String(validating: bytes, as: UTF8.self),
                Self.normalized(text).utf8.elementsEqual(text.utf8)
            {
                result.insert(.known(text))
            } else {
                result.insert(.invalid)
            }
        }
        return result
    }

    private func keys(of node: NodeID) throws -> [NodeID] {
        try nodes(
            "SELECT DISTINCT l FROM edge WHERE o = ? AND s = ?", [node, SystemNodes.labels]
        ).filter(isPlain)
    }

    // MARK: Stubs

    func survivor(of node: NodeID) throws -> Survivor {
        var next = try redirects(from: node)
        if next.isEmpty { return .notMerged }
        var seen = [node]
        while true {
            if next.count > 1 { return .several(next) }
            let node = next[0]
            if let start = seen.firstIndex(of: node) { return .several(Array(seen[start...])) }
            next = try redirects(from: node)
            if next.isEmpty { return .mergedInto(node) }
            seen.append(node)
        }
    }

    /// The nodes that this one was merged into.
    func redirects(from node: NodeID) throws -> [NodeID] {
        try nodes(
            "SELECT DISTINCT o FROM edge WHERE s = ?1 AND l = ?2 AND o <> ?1 ORDER BY o",
            [node, SystemNodes.mergedInto])
    }

    /// Every node whose redirects lead here, in however many steps.
    private func everyStub(of node: NodeID) throws -> Set<NodeID> {
        var found: Set<NodeID> = []
        var waiting = [node]
        while let next = waiting.popLast() {
            for stub in try nodes(
                "SELECT DISTINCT s FROM edge WHERE o = ?1 AND l = ?2 AND s <> ?1",
                [next, SystemNodes.mergedInto])
            where found.insert(stub).inserted {
                waiting.append(stub)
            }
        }
        return found
    }

    /// Whether the node is a stub that has anything besides its one redirect:
    /// mostly something that another device added while it was merged.
    func isReappearedStub(_ node: NodeID) throws -> Bool {
        let redirects = try redirects(from: node)
        guard redirects.count == 1 else { return !redirects.isEmpty }
        let redirect = LogEdge(
            source: node, label: SystemNodes.mergedInto, sink: redirects[0])
        for place in EdgePlace.allCases
        where try tables.edges(place, node).contains(where: { $0 != redirect }) {
            return true
        }
        return NodeData(try tables.dataVersions(node)) != .none
    }

    // MARK: Queries

    func sinks(of source: NodeID, _ label: NodeID) throws -> [NodeID] {
        try nodes(
            "SELECT DISTINCT o FROM edge WHERE s = ? AND l = ? ORDER BY o", [source, label])
    }

    private func nodes(_ sql: String, _ arguments: [any SQLBindable]) throws -> [NodeID] {
        try tables.db.rows(sql, arguments).map { try $0.node(0) }
    }
}
