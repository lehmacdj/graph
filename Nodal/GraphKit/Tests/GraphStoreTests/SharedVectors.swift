import Foundation
import GraphStore
import Testing

/// The shared cross-language test vectors in docs/storage-sync-vectors/.
struct SharedVectors: Decodable {
    let maxDrift: UInt64
    let operations: [OperationVector]
    let unknownVersionOperations: [UnknownVersionVector]
    let invalidCBOR: [InvalidVector]
    let invalidOperations: [InvalidVector]
    let blobs: [BlobVector]
    let hlc: [HLCVector]

    static let url = URL(filePath: #filePath)
        .deletingLastPathComponent()  // GraphStoreTests
        .deletingLastPathComponent()  // Tests
        .deletingLastPathComponent()  // GraphKit
        .deletingLastPathComponent()  // Nodal
        .deletingLastPathComponent()  // repository root
        .appending(path: "docs/storage-sync-vectors/vectors.json")

    static func load() throws -> SharedVectors {
        try JSONDecoder().decode(SharedVectors.self, from: Data(contentsOf: url))
    }
}

struct OperationVector: Decodable, CustomTestStringConvertible {
    let name: String
    let operation: StructuredOperation
    let fullyDecoded: Bool
    let cbor: String

    var testDescription: String { name }
}

struct StructuredOperation: Decodable {
    let version: UInt64
    let device: String
    let seq: UInt64
    let wall: UInt64
    let counter: UInt32
    let actions: [StructuredAction]
    let extra: ExtraFields?

    var operation: GraphOperation {
        GraphOperation(
            device: DeviceID(hex: device)!, seq: seq,
            hlc: HLC(wall: wall, counter: counter),
            actions: actions.map(\.action))
    }

    /// The CBOR the vector describes, including unknown keys.
    var cbor: CBOR {
        guard case .map(var fields) = operation.cbor() else { fatalError() }
        guard case .array = fields[5] else { fatalError() }
        fields[5] = .array(actions.map(\.cbor))
        for (key, value) in extra?.fields ?? [] { fields[key] = value }
        return .map(fields)
    }
}

struct StructuredAction: Decodable {
    let kind: UInt64
    let source: String?
    let label: String?
    let sink: String?
    let node: String?
    let removed: [StructuredTag]?
    let hash: String?
    let size: UInt64?
    let extra: ExtraFields?

    /// The action as a version-1 reader decodes it (unknown keys ignored).
    var action: GraphAction {
        let tags = (removed ?? []).map(\.tag)
        switch GraphAction.Kind(rawValue: kind) {
        case .addEdge: return .addEdge(edge)
        case .removeEdge: return .removeEdge(edge, removed: tags)
        case .addNode: return .addNode(node!)
        case .removeNode: return .removeNode(node!, removed: tags)
        case .setData:
            let blob = hash.map { BlobRef(hash: BlobHash(hex: $0)!, size: size!) }
            return .setData(node: node!, blob: blob)
        case nil:
            return .unknown(kind: kind, fields: Dictionary(uniqueKeysWithValues: extra?.fields ?? []))
        }
    }

    var cbor: CBOR {
        guard case .map(var fields) = action.cbor() else { fatalError() }
        for (key, value) in extra?.fields ?? [] { fields[key] = value }
        return .map(fields)
    }

    private var edge: GraphEdge { GraphEdge(source: source!, label: label!, sink: sink!) }
}

struct StructuredTag: Decodable {
    let tag: ActionTag

    init(from decoder: any Decoder) throws {
        var c = try decoder.unkeyedContainer()
        let device = DeviceID(hex: try c.decode(String.self))!
        tag = ActionTag(device: device, seq: try c.decode(UInt64.self), index: try c.decode(UInt64.self))
    }
}

/// `[[key, value], ...]` with values in the JSON form of CBOR.
struct ExtraFields: Decodable {
    let fields: [(UInt64, CBOR)]

    init(from decoder: any Decoder) throws {
        var outer = try decoder.unkeyedContainer()
        var fields: [(UInt64, CBOR)] = []
        while !outer.isAtEnd {
            var pair = try outer.nestedUnkeyedContainer()
            let key = try pair.decode(UInt64.self)
            fields.append((key, try pair.decode(JSONCBOR.self).value))
        }
        self.fields = fields
    }
}

/// `{"uint": n} | {"bytes": hex} | {"text": s} | {"array": [...]}
/// | {"map": [[key, value], ...]} | null`
struct JSONCBOR: Decodable {
    let value: CBOR

    enum Keys: String, CodingKey { case uint, bytes, text, array, map }

    init(from decoder: any Decoder) throws {
        if try decoder.singleValueContainer().decodeNil() {
            value = .null
            return
        }
        let c = try decoder.container(keyedBy: Keys.self)
        if let n = try c.decodeIfPresent(UInt64.self, forKey: .uint) {
            value = .unsigned(n)
        } else if let hex = try c.decodeIfPresent(String.self, forKey: .bytes) {
            value = .bytes(Data(hex: hex)!)
        } else if let text = try c.decodeIfPresent(String.self, forKey: .text) {
            value = .text(text)
        } else if let items = try c.decodeIfPresent([JSONCBOR].self, forKey: .array) {
            value = .array(items.map(\.value))
        } else {
            let extra = try c.decode(ExtraFields.self, forKey: .map)
            value = .map(Dictionary(uniqueKeysWithValues: extra.fields))
        }
    }
}

struct UnknownVersionVector: Decodable, CustomTestStringConvertible {
    let name: String
    let version: UInt64
    let device: String
    let seq: UInt64
    let cbor: String

    var testDescription: String { name }
}

struct InvalidVector: Decodable, CustomTestStringConvertible {
    let name: String
    let cbor: String
    let description: String

    var testDescription: String { name }
}

struct BlobVector: Decodable {
    let content: String
    let hash: String
    let path: String
    let key: String
}

struct HLCVector: Decodable, CustomTestStringConvertible {
    let name: String
    let event: String
    let state: [UInt64]
    let now: UInt64
    let remote: [UInt64]?
    let result: Result

    enum Result: Decodable, Equatable {
        case deferred
        case hlc(HLC)

        init(from decoder: any Decoder) throws {
            let c = try decoder.singleValueContainer()
            if let s = try? c.decode(String.self), s == "defer" {
                self = .deferred
            } else {
                let parts = try c.decode([UInt64].self)
                self = .hlc(HLC(wall: parts[0], counter: UInt32(parts[1])))
            }
        }
    }

    var testDescription: String { name }
}
