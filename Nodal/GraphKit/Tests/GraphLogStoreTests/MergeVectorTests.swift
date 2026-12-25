import Foundation
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore

/// docs/storage-sync-vectors/merge.json; its README describes the fields.
private struct MergeVectors: Decodable {
    let vectors: [MergeVector]
    let arrivals: [ArrivalVector]

    static let shared: MergeVectors = readVectors("merge.json")
}

struct ArrivalVector: Decodable, CustomTestStringConvertible {
    struct Change: Decodable {
        /// Nil for bytes that aren't a change.
        let id: String?
        let outcome, cbor: String
    }
    let name: String
    let state: [Int64]
    let now: Int64
    let changes: [Change]
    /// After each change.
    let clocks: [[Int64]]

    var testDescription: String { name }
}

struct MergeVector: Decodable, CustomTestStringConvertible {
    struct Change: Decodable {
        let id, outcome, cbor: String
    }
    /// The id of a change, and the index of the action in it.
    struct Tag: Decodable, Hashable {
        let change: String
        let index: UInt64

        init(change: String, index: UInt64) {
            self.change = change
            self.index = index
        }

        init(from decoder: any Decoder) throws {
            var parts = try decoder.unkeyedContainer()
            change = try parts.decode(String.self)
            index = try parts.decode(UInt64.self)
        }
    }
    struct Edge: Decodable, Hashable {
        let tag: Tag
        let source, label, sink: String
    }
    struct NodeTag: Decodable, Hashable {
        let tag: Tag
        let node: String
    }
    struct Version: Decodable, Hashable {
        let tag: Tag
        let node: String
        let hash: String?
        let size: UInt64?
    }
    struct Times: Decodable, Hashable {
        /// A wall time and a counter.
        let created, modified: [Int64]?
    }

    let name: String
    let changes: [Change]
    let edges: [Edge]
    let nodeTags: [NodeTag]
    let versions: [Version]
    let values: [String: [String?]]
    /// The values of the nodes in conflict in their order, if there are any.
    let conflicts: [String: [String?]]?
    let nodes: [String]
    let tombstones: [Tag]
    let times: [String: Times]

    var testDescription: String { name }

    /// The order given, reversed, by id, turned by half, and every other
    /// change first.
    var orders: [[Change]] {
        let numbered = Array(changes.enumerated())
        return [
            changes, changes.reversed(), changes.sorted { $0.id < $1.id },
            Array(changes[(changes.count / 2)...] + changes[..<(changes.count / 2)]),
            (numbered.filter { $0.offset % 2 == 1 } + numbered.filter { $0.offset % 2 == 0 })
                .map(\.element),
        ]
    }
}

extension LogStore {
    /// The rows of a query whose first two columns are a tag.
    fileprivate func tagged<Fact>(
        _ sql: String, _ fact: (MergeVector.Tag, SQLRow) -> Fact
    ) throws -> [Fact] {
        try db.rows(sql).map {
            fact(.init(change: ChangeID(bytes: $0.blob(0))!.hex, index: $0.uint(1)), $0)
        }
    }

    fileprivate func versions(of node: String) throws -> [MergeVector.Version] {
        try dataVersions(of: NodeID(node)!).map {
            var size: UInt64?
            if case .content(_, let known, _) = $0.content { size = known }
            return .init(
                tag: .init(change: try tables.id(of: $0.tag.change).hex, index: $0.tag.index),
                node: node, hash: $0.content.hash?.hex, size: size)
        }
    }

    fileprivate func expect(_ vector: MergeVector) throws {
        // What each set-data says, by its tag.
        var contents: [MergeVector.Tag: DataContent] = [:]
        for change in vector.changes {
            let actions = LogOperation.decode(try #require(Data(hex: change.cbor))).valid?.actions
            for (index, action) in (actions ?? []).enumerated() {
                guard case .setData(_, let content, _) = action else { continue }
                contents[.init(change: change.id, index: UInt64(index))] = content
            }
        }

        // none is still to be applied
        let states = try db.rows("SELECT hex(id), state FROM change WHERE state <> 0")
        #expect(
            Dictionary(uniqueKeysWithValues: states.map { ($0.text(0).lowercased(), $0.int(1)) })
                == Dictionary(uniqueKeysWithValues: vector.changes.map {
                    ($0.id, ["valid": 3, "waits": 2, "invalid": 4][$0.outcome]!)
                }))

        let edges = try tagged("SELECT id, idx, s, l, o FROM edge JOIN change c ON c.n = change") {
            MergeVector.Edge(tag: $0, source: $1.text(2), label: $1.text(3), sink: $1.text(4))
        }
        #expect(Set(edges) == Set(vector.edges))
        let nodeTags = try tagged(
            "SELECT id, idx, node.n FROM node JOIN change c ON c.n = change"
        ) { MergeVector.NodeTag(tag: $0, node: $1.text(2)) }
        #expect(Set(nodeTags) == Set(vector.nodeTags))
        let tombstones = try tagged(
            "SELECT id, idx FROM tombstone JOIN change c ON c.n = change"
        ) { tag, _ in tag }
        #expect(Set(tombstones) == Set(vector.tombstones))

        #expect(Set(try nodes().map(\.description)) == Set(vector.nodes))
        #expect(try count("data") == vector.versions.count)
        #expect(Set(try column("SELECT n FROM node_time").map { $0.text! })
            == Set(vector.times.keys))
        for node in Set(vector.nodes).union(vector.times.keys) {
            let id = NodeID(node)!
            #expect(try nodeExists(id) == vector.nodes.contains(node))
            // in their order, which is the same on every device
            let expectedVersions = vector.versions.filter { $0.node == node }
            #expect(try versions(of: node) == expectedVersions)
            // also the bytes that a version carries, which only some do
            #expect(try dataVersions(of: id).map(\.content) == expectedVersions.map { contents[$0.tag] })
            let values: [String?]? = switch try data(of: id) {
            case .none: nil
            case .content(let hash, _, _): [hash.hex]
            case .conflict(let versions):
                DataVersion.contents(of: versions).map { $0.content.hash?.hex }
            }
            let expected = vector.values[node]
            #expect(values?.count == expected?.count)
            #expect(values.map(Set.init) == expected.map(Set.init))
            if let values, values.count > 1 { #expect(values == vector.conflicts?[node]) }
            let times = try times(of: id)
            func pair(_ time: HLC?) -> [Int64]? { time.map { [$0.wall, Int64($0.counter)] } }
            #expect(
                MergeVector.Times(created: pair(times.created), modified: pair(times.modified))
                    == vector.times[node] ?? .init(created: nil, modified: nil))
        }
    }
}

@Suite struct MergeVectorTests {
    @Test(arguments: MergeVectors.shared.vectors)
    func merge(_ vector: MergeVector) async throws {
        let scratch = try Scratch()
        scratch.advance(10_000)  // later than every change
        for (number, order) in vector.orders.enumerated() {
            let store = try scratch.store("\(number)", mode: .synced)
            try await store.receive(order.map { try #require(Data(hex: $0.cbor)) })
            try await store.expect(vector)
        }
    }

    @Test(arguments: MergeVectors.shared.arrivals)
    func arrive(_ vector: ArrivalVector) async throws {
        let scratch = try Scratch()
        scratch.time.withLock { $0 = vector.now }
        let store = try scratch.store("g", mode: .synced)
        try await store.run(
            """
            UPDATE meta SET value = \(vector.state[0]) WHERE key = 'hlc_wall';
            UPDATE meta SET value = \(vector.state[1]) WHERE key = 'hlc_counter'
            """)
        for (position, (change, clock)) in zip(vector.changes, vector.clocks).enumerated() {
            try await store.receive(
                [try #require(Data(hex: change.cbor))], at: UInt64(position + 1))
            #expect(try await store.clock()
                == HLC(wall: clock[0], counter: UInt32(clock[1])))
            if let id = change.id {
                let state = try await store.column(
                    "SELECT state FROM change WHERE hex(id) = upper('\(id)')")
                #expect(state == [
                    .integer(["valid": 3, "waits": 2, "invalid": 4][change.outcome]!)
                ])
            }
        }
        // Bytes without an id leave nothing.
        #expect(try await store.states().count == Set(vector.changes.compactMap(\.id)).count)
    }
}

/// docs/storage-sync-vectors/writer-tags.json; its README describes the fields.
private struct WriterTagVectors: Decodable {
    let changes: [MergeVector.Change]
    let cases: [WriterTagVector]

    static let shared: WriterTagVectors = readVectors("writer-tags.json")
}

struct WriterTagVector: Decodable, CustomTestStringConvertible {
    let name, outcome: String
    let change: MergeVector.Change

    var testDescription: String { name }
}

@Suite struct WriterTagVectorTests {
    @Test(arguments: WriterTagVectors.shared.cases)
    func writerTags(_ vector: WriterTagVector) async throws {
        let scratch = try Scratch()
        scratch.advance(10_000)  // later than every change
        let store = try scratch.store("g", mode: .synced)
        let changes = try WriterTagVectors.shared.changes.map { try #require(Data(hex: $0.cbor)) }
        try await store.receive(changes)
        let bytes = try #require(Data(hex: vector.change.cbor))
        let actions = try #require(LogOperation.decode(bytes).valid).actions
        let before = try await store.state()

        var refusal: String?
        do {
            try await store.write { change in
                for action in actions { try change.record(action) }
            }
        } catch let error as LogStoreError {
            refusal = error.description
        }
        if vector.outcome == "refused" {
            #expect(refusal?.hasSuffix("(wrote-wrong-tag)") == true)
            #expect(try await store.state() == before)
        } else {
            #expect(refusal == nil)
            #expect(try await store.ownChanges().count == 1)
        }

        // Another device's change isn't checked.
        try await store.receive([bytes], at: UInt64(changes.count + 1))
        let state = try await store.column(
            "SELECT state FROM change WHERE hex(id) = upper('\(vector.change.id)')")
        #expect(state == [.integer(3)])
        for case .other(let id, let index) in actions.flatMap(\.listedTags) {
            for table in ["edge", "node", "data"] {
                #expect(try await store.count(
                    """
                    \(table) t JOIN change c ON c.n = t.change
                    WHERE hex(id) = upper('\(id.hex)') AND idx = \(index)
                    """) == 0)
            }
        }
    }
}

extension LogAction {
    fileprivate var listedTags: [ActionTag] {
        switch self {
        case .addEdge, .addNode: []
        case .removeEdge(_, let tags), .removeNode(_, let tags), .setData(_, _, let tags): tags
        }
    }
}

/// docs/storage-sync-vectors/system-nodes.json, which doesn't come from the
/// table that the program reads.
@Suite struct SystemNodeVectorTests {
    private struct Vectors: Decodable {
        struct Edge: Decodable, Hashable {
            let source, label, sink: String
        }
        let nodes: [String]
        let edges: [Edge]
        let texts: [String: String]
    }

    @Test func newGraph() async throws {
        let vectors: Vectors = readVectors("system-nodes.json")
        let store = try Scratch().store("new")
        try await store.ensureSystemNodes()
        let nodes = try await store.nodes()
        #expect(Set(nodes.map(\.description)) == Set(vectors.nodes))
        #expect(Set(try await store.edges().map {
            Vectors.Edge(
                source: $0.source.description, label: $0.label.description,
                sink: $0.sink.description)
        }) == Set(vectors.edges))
        var texts: [String: String] = [:]
        for node in nodes {
            switch try await store.data(of: node) {
            case .none: break
            case .content(_, _, let inline):
                texts[node.description] = String(decoding: try #require(inline), as: UTF8.self)
            case .conflict: Issue.record("\(node) is in conflict")
            }
        }
        #expect(texts == vectors.texts)
    }
}
