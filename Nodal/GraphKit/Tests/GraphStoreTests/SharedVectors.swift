import Foundation
import GraphStore
import Testing

/// The shared cross-language test vectors in docs/storage-sync-vectors/.
struct SharedVectors: Decodable {
    let maxDrift: UInt64
    let operations: [OperationVector]
    let unknownVersionOperations: [UnknownVersionVector]
    let wellFormedCBOR: [InvalidVector]
    let invalidCBOR: [InvalidVector]
    let invalidOperations: [InvalidOperationVector]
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
        fields[5] = .array(actions.map(\.cbor))
        return withExtra(fields, extra)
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
            var fields: [UInt64: CBOR] = [:]
            for (key, value) in extra?.fields ?? [] {
                if case .unsigned(let k) = key { fields[k] = value }
            }
            return .unknown(kind: kind, fields: fields)
        }
    }

    var cbor: CBOR {
        guard case .map(let fields) = action.cbor() else { fatalError() }
        return withExtra(fields, extra)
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

/// A map of known fields plus the unknown keys of `extra`.
func withExtra(_ fields: [UInt64: CBOR], _ extra: ExtraFields?) -> CBOR {
    var entries = fields.map { CBOR.MapEntry(key: .unsigned($0.key), value: $0.value) }
    for (key, value) in extra?.fields ?? [] {
        entries.append(CBOR.MapEntry(key: key, value: value))
    }
    return .anyMap(entries)
}

/// `[[key, value], ...]`, keys being JSON numbers (unsigned integers) or
/// values in the JSON form of CBOR.
struct ExtraFields: Decodable {
    let fields: [(CBOR, CBOR)]

    init(from decoder: any Decoder) throws {
        var outer = try decoder.unkeyedContainer()
        var fields: [(CBOR, CBOR)] = []
        while !outer.isAtEnd {
            var pair = try outer.nestedUnkeyedContainer()
            let key: CBOR
            if let n = try? pair.decode(UInt64.self) {
                key = .unsigned(n)
            } else {
                key = try pair.decode(JSONCBOR.self).value
            }
            fields.append((key, try pair.decode(JSONCBOR.self).value))
        }
        self.fields = fields
    }
}

/// The tagged JSON form of CBOR in docs/storage-sync-vectors/README.md.
struct JSONCBOR: Decodable {
    let value: CBOR

    enum Keys: String, CodingKey {
        case uint, negative, bytes, text, array, map, tag, value, simple
        case float16, float32, float64
    }

    init(from decoder: any Decoder) throws {
        if try decoder.singleValueContainer().decodeNil() {
            value = .null
            return
        }
        let c = try decoder.container(keyedBy: Keys.self)
        func bits(_ key: Keys) throws -> UInt64? {
            try c.decodeIfPresent(String.self, forKey: key).map { UInt64($0, radix: 16)! }
        }
        if let n = try c.decodeIfPresent(UInt64.self, forKey: .uint) {
            value = .unsigned(n)
        } else if let n = try c.decodeIfPresent(UInt64.self, forKey: .negative) {
            value = .negative(n)
        } else if let hex = try c.decodeIfPresent(String.self, forKey: .bytes) {
            value = .bytes(Data(hex: hex)!)
        } else if let text = try c.decodeIfPresent(String.self, forKey: .text) {
            value = .text(text)
        } else if let items = try c.decodeIfPresent([JSONCBOR].self, forKey: .array) {
            value = .array(items.map(\.value))
        } else if let tag = try c.decodeIfPresent(UInt64.self, forKey: .tag) {
            value = .tagged(tag, try c.decode(JSONCBOR.self, forKey: .value).value)
        } else if let n = try c.decodeIfPresent(UInt8.self, forKey: .simple) {
            value = .simple(n)
        } else if let b = try bits(.float16) {
            value = .float16(UInt16(b))
        } else if let b = try bits(.float32) {
            value = .float32(UInt32(b))
        } else if let b = try bits(.float64) {
            value = .float64(b)
        } else {
            let extra = try c.decode(ExtraFields.self, forKey: .map)
            value = .anyMap(extra.fields.map { CBOR.MapEntry(key: $0.0, value: $0.1) })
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

struct InvalidOperationVector: Decodable, CustomTestStringConvertible {
    struct ID: Decodable {
        let device: String
        let seq: UInt64
    }
    let name: String
    let cbor: String
    let description: String
    let id: ID?

    var operationID: OperationID? {
        id.map { OperationID(device: DeviceID(hex: $0.device)!, seq: $0.seq) }
    }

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
