import Foundation
import GraphEncryption
import GraphStore
import Testing
@testable import GraphLog

/// docs/storage-sync-vectors/operations.json; its README describes the fields.
struct OperationVectors: Decodable {
    struct Graph: Decodable {
        let id, key: String

        var keys: GraphKeys {
            GraphKeys(graph: GraphID(hex: id)!, key: GraphKey(bytes: Data(hex: key)!)!)
        }
    }
    let itemCap: Int
    let graph: Graph
    let operations: [OperationVector]
    let segments: [SegmentVector]

    static let shared: OperationVectors = readVectors("operations.json")
}

/// docs/storage-sync-vectors/change-ids.json
struct ChangeIDVectors: Decodable {
    struct Change: Decodable, CustomTestStringConvertible {
        let name, change: String
        let id: String?

        var testDescription: String { name }
    }
    struct Segment: Decodable {
        /// The array of changes of a segment.
        let items: String
        /// Null for a change that has none.
        let ids: [String?]
    }
    let changeIds, noId: [Change]
    let changesOfASegment: Segment

    static let shared: ChangeIDVectors = readVectors("change-ids.json")
}

private func readVectors<Vectors: Decodable>(_ name: String) -> Vectors {
    let url = URL(filePath: #filePath)
        .deletingLastPathComponent()  // GraphLogTests
        .deletingLastPathComponent()  // Tests
        .deletingLastPathComponent()  // GraphKit
        .deletingLastPathComponent()  // Nodal
        .deletingLastPathComponent()  // repository root
        .appending(path: "docs/storage-sync-vectors/\(name)")
    return try! JSONDecoder().decode(Vectors.self, from: Data(contentsOf: url))
}

func pattern(_ length: Int) -> Data { Data((0..<length).map { UInt8($0 % 251) }) }

struct Piece: Decodable {
    let hex: String?
    let patternLength: Int?
    let `repeat`: String?
    let count: Int?

    var bytes: Data {
        if let hex { return Data(hex: hex)! }
        if let patternLength { return pattern(patternLength) }
        let unit = [UInt8](Data(hex: `repeat`!)!)
        var bytes: [UInt8] = []
        bytes.reserveCapacity(unit.count * count!)
        for _ in 0..<count! { bytes.append(contentsOf: unit) }
        return Data(bytes)
    }
}

/// Bytes given as hex, or in pieces with their length and hash.
private func vectorBytes(
    cbor: String?, pieces: [Piece]?, length: Int?, sha256: String?
) throws -> Data {
    if let cbor { return try #require(Data(hex: cbor)) }
    let bytes = try #require(pieces).reduce(into: Data()) { $0.append($1.bytes) }
    #expect(bytes.count == length)
    #expect(ContentHash(of: bytes).hex == sha256)
    return bytes
}

struct OperationVector: Decodable, CustomTestStringConvertible {
    let name: String
    let outcome: String
    /// Unless it has none.
    let id: String?
    let operation: StructuredOperation?
    let version: UInt64?
    let cbor: String?
    let pieces: [Piece]?
    let length: Int?
    let sha256: String?

    var testDescription: String { name }

    func bytes() throws -> Data {
        try vectorBytes(cbor: cbor, pieces: pieces, length: length, sha256: sha256)
    }
}

struct SegmentVector: Decodable, CustomTestStringConvertible {
    struct Operation: Decodable, Equatable {
        let length: Int
        let sha256: String
        let id: String?
    }
    struct Listed: Decodable {
        let listed: LogSegment.Listed

        init(from decoder: any Decoder) throws {
            var c = try decoder.unkeyedContainer()
            let (first, last) = (try c.decode(UInt64.self), try c.decode(UInt64.self))
            let tag = TagPrefix(hex: try c.decode(String.self))!
            // The entries of an invalid segment may be no ranges.
            listed = LogSegment.Listed(positions: min(first, last)...last, tag: tag)
        }
    }
    struct Envelope: Decodable {
        let salt: String
        let length: Int
        let sha256: String
    }
    let name: String
    let outcome: String
    let device: String
    let first: UInt64
    let last: UInt64
    let lists: [Listed]?
    let operations: [Operation]?
    let objectName: String
    let envelope: Envelope?
    let cbor: String?
    let pieces: [Piece]?
    let length: Int?
    let sha256: String?

    var testDescription: String { name }

    func bytes() throws -> Data {
        try vectorBytes(cbor: cbor, pieces: pieces, length: length, sha256: sha256)
    }
}

struct StructuredOperation: Decodable {
    let device: String
    let previous: String?
    let random: String
    let wall: Int64
    let counter: UInt32
    let `import`: Bool
    let program: String
    let zone: Int
    let actions: [StructuredAction]

    var operation: LogOperation {
        LogOperation(
            device: DeviceID(hex: device)!, previous: previous.map { ChangeID(hex: $0)! },
            timestamp: HLC(wall: wall, counter: counter), isImport: `import`,
            random: ChangeRandom(hex: random)!, program: program, zone: zone,
            actions: actions.map(\.action))
    }
}

struct StructuredAction: Decodable {
    struct Tag: Decodable {
        let tag: ActionTag

        init(from decoder: any Decoder) throws {
            if let index = try? decoder.singleValueContainer().decode(UInt64.self) {
                tag = .own(index)
                return
            }
            var c = try decoder.unkeyedContainer()
            tag = .other(ChangeID(hex: try c.decode(String.self))!, try c.decode(UInt64.self))
        }
    }
    let kind: Int
    let source, label, sink, node: String?
    let removed, replaces: [Tag]?
    let created: [Int64]?
    let fileModified: Int64?
    let hash: String?
    let size: UInt64?
    let inline: String?
    let inlinePatternLength: Int?

    var action: LogAction {
        func id(_ text: String?) -> NodeID { NodeID(text!)! }
        func tags(_ list: [Tag]?) -> [ActionTag] { list!.map(\.tag) }
        func edge() -> LogEdge { LogEdge(source: id(source), label: id(label), sink: id(sink)) }
        switch kind {
        case 1: return .addEdge(edge())
        case 2: return .removeEdge(edge(), removed: tags(removed))
        case 3:
            return .addNode(
                id(node), created: created.map { HLC(wall: $0[0], counter: UInt32($0[1])) },
                fileModified: fileModified)
        case 4: return .removeNode(id(node), removed: tags(removed))
        default:
            guard let hash else {
                return .setData(id(node), .deleted, replaces: tags(replaces))
            }
            let content = inline.map { Data(hex: $0)! } ?? inlinePatternLength.map(pattern)
            return .setData(
                id(node),
                .content(hash: ContentHash(hex: hash)!, size: size!, inline: content),
                replaces: tags(replaces))
        }
    }
}
