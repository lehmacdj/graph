import Foundation

/// One element of an operation's action array.
public enum GraphAction: Hashable, Sendable {
    case addEdge(GraphEdge)
    case removeEdge(GraphEdge, removed: [ActionTag])
    case addNode(String)
    case removeNode(String, removed: [ActionTag])
    /// `blob == nil` removes the node's data.
    case setData(node: String, blob: BlobRef?)
    /// An action kind this reader does not know, kept so that indices line up
    /// and so that it can be re-encoded in tests.
    case unknown(kind: UInt64, fields: [UInt64: CBOR])

    public enum Kind: UInt64, CaseIterable, Sendable {
        case addEdge = 1
        case removeEdge = 2
        case addNode = 3
        case removeNode = 4
        case setData = 5
    }

    public var kind: UInt64 {
        switch self {
        case .addEdge: Kind.addEdge.rawValue
        case .removeEdge: Kind.removeEdge.rawValue
        case .addNode: Kind.addNode.rawValue
        case .removeNode: Kind.removeNode.rawValue
        case .setData: Kind.setData.rawValue
        case .unknown(let kind, _): kind
        }
    }

    public var isKnown: Bool {
        if case .unknown = self { false } else { true }
    }

    /// The nodes whose records (edges, existence or data) this action touches.
    public var affectedNodes: [String] {
        switch self {
        case .addEdge(let e), .removeEdge(let e, _): [e.source, e.sink]
        case .addNode(let n), .removeNode(let n, _), .setData(let n, _): [n]
        case .unknown: []
        }
    }

    public func cbor() -> CBOR {
        func edgeFields(_ e: GraphEdge) -> [UInt64: CBOR] {
            [1: .text(e.source), 2: .text(e.label), 3: .text(e.sink)]
        }
        func tags(_ tags: [ActionTag]) -> CBOR { .array(tags.map(\.cbor)) }
        var fields: [UInt64: CBOR]
        switch self {
        case .addEdge(let e):
            fields = edgeFields(e)
        case .removeEdge(let e, let removed):
            fields = edgeFields(e)
            fields[4] = tags(removed)
        case .addNode(let n):
            fields = [1: .text(n)]
        case .removeNode(let n, let removed):
            fields = [1: .text(n), 4: tags(removed)]
        case .setData(let n, let blob):
            fields = [1: .text(n)]
            if let blob {
                fields[2] = .bytes(blob.hash.bytes)
                fields[3] = .unsigned(blob.size)
            } else {
                fields[2] = .null
            }
        case .unknown(_, let unknownFields):
            fields = unknownFields
        }
        fields[0] = .unsigned(kind)
        return .map(fields)
    }
}

extension ActionTag {
    public var cbor: CBOR {
        .array([.bytes(device.bytes), .unsigned(seq), .unsigned(index)])
    }
}

/// One transaction's changes, as replicated between devices.
public struct GraphOperation: Hashable, Sendable {
    /// The operation format version (**permanent**).
    public static let formatVersion: UInt64 = 1

    public var device: DeviceID
    public var seq: UInt64
    public var hlc: HLC
    public var actions: [GraphAction]

    public init(device: DeviceID, seq: UInt64, hlc: HLC, actions: [GraphAction]) {
        self.device = device
        self.seq = seq
        self.hlc = hlc
        self.actions = actions
    }

    public var id: OperationID { OperationID(device: device, seq: seq) }
    public var timestamp: Timestamp { Timestamp(hlc: hlc, device: device) }

    public func tag(forActionAt index: Int) -> ActionTag {
        ActionTag(device: device, seq: seq, index: UInt64(index))
    }

    public func cbor() -> CBOR {
        .map([
            0: .unsigned(GraphOperation.formatVersion),
            1: .bytes(device.bytes),
            2: .unsigned(seq),
            3: .unsigned(hlc.wall),
            4: .unsigned(UInt64(hlc.counter)),
            5: .array(actions.map { $0.cbor() }),
        ])
    }

    public func encoded() -> Data { cbor().encoded() }

    /// The most a seed operation takes encoded, unless one action alone
    /// needs more (docs/storage-sync.md, Seed operations): 4 MiB.
    public static let seedOperationSize = 4 << 20

    /// The size of an operation's encoding, from that of the operation
    /// without actions and those of its actions: the action array's head
    /// grows with their count.
    static func encodedSize(withoutActions: Int, actionBytes: Int, actionCount: Int) -> Int {
        let count = UInt64(actionCount)
        let head = count < 24 ? 1 : count < 1 << 8 ? 2 : count < 1 << 16 ? 3
            : count < 1 << 32 ? 5 : 9
        return withoutActions - 1 + head + actionBytes
    }
}

public struct OperationID: Hashable, Sendable, Comparable, CustomStringConvertible {
    public var device: DeviceID
    public var seq: UInt64

    public init(device: DeviceID, seq: UInt64) {
        self.device = device
        self.seq = seq
    }

    public static func < (lhs: OperationID, rhs: OperationID) -> Bool {
        (lhs.device, lhs.seq) < (rhs.device, rhs.seq)
    }

    public var description: String { "\(device.hex)#\(seq)" }
}


// MARK: Decoding

/// The result of decoding a valid operation's bytes.
public enum DecodedOperation: Hashable, Sendable {
    /// Format version 1. Actions of unknown kind decode as `.unknown`.
    /// `fullyDecoded` is false if the operation has an action kind or any
    /// map key (in the operation or an action) that this reader does not
    /// know: such operations are kept and applied again after an upgrade.
    case v1(GraphOperation, fullyDecoded: Bool)
    /// A format version this reader does not know: only the device and seq
    /// (the permanent keys 1 and 2) are read.
    case unknownVersion(UInt64, OperationID)

    public var id: OperationID {
        switch self {
        case .v1(let op, _): op.id
        case .unknownVersion(_, let id): id
        }
    }
}

/// Bytes that are not a valid operation. Validity depends only on the bytes,
/// so every conforming reader agrees on it. When the device and seq (the
/// permanent keys 1 and 2) could be read, `id` has them: such an operation
/// is applied as if it had no actions.
public struct OperationDecodingError: Error, Equatable, CustomStringConvertible {
    public let message: String
    public let id: OperationID?

    init(_ message: String, id: OperationID? = nil) {
        self.message = message
        self.id = id
    }

    func at(_ id: OperationID) -> OperationDecodingError {
        OperationDecodingError(message, id: id)
    }

    public var description: String {
        if let id { "Invalid operation \(id): \(message)" } else { "Invalid operation: \(message)" }
    }
}

extension GraphOperation {
    /// Operations are at most 64 MiB encoded.
    public static let maximumEncodedSize = 64 << 20
    /// Every unsigned integer of format version 1 is below 2^63, so that it
    /// fits SQLite's signed 64-bit integers.
    public static let integerLimit: UInt64 = 1 << 63

    /// Decodes an operation in two phases (docs/storage-sync.md, Encoding):
    /// well-formed deterministic CBOR of any type, then the permanent keys
    /// 0–2 and, for version 1, the types of the known fields. Throws
    /// `OperationDecodingError` for an invalid operation. `knownKinds` is the
    /// set of action kinds this reader implements; it is a parameter so tests
    /// can simulate an older reader.
    public static func decode(
        _ data: Data, knownKinds: Set<UInt64> = GraphAction.allKinds
    ) throws(OperationDecodingError) -> DecodedOperation {
        let (map, id) = try readPermanentKeys(data)
        guard data.count <= maximumEncodedSize else {
            throw OperationDecodingError(
                "\(data.count) bytes, more than the 64 MiB an operation may have", id: id)
        }
        let version = map[0]?.unsignedValue ?? 0
        guard version == formatVersion else { return .unknownVersion(version, id) }
        do {
            return try decodeVersion1(map.fields, otherKeys: map.otherKeys, id: id,
                                      knownKinds: knownKinds)
        } catch {
            throw error.at(id)
        }
    }

    /// The device and seq of an operation of any format version, read from
    /// the permanent keys 1 and 2 after checking that the bytes are
    /// well-formed CBOR. Throws if they cannot be read.
    public static func readID(_ data: Data) throws(OperationDecodingError) -> OperationID {
        try readPermanentKeys(data).1
    }

    struct OperationMap {
        var fields: [UInt64: CBOR]
        /// Whether the map has keys that are not unsigned integers.
        var otherKeys: Bool

        subscript(_ key: UInt64) -> CBOR? { fields[key] }
    }

    private static func readPermanentKeys(
        _ data: Data
    ) throws(OperationDecodingError) -> (OperationMap, OperationID) {
        let value: CBOR
        do {
            value = try CBOR.decode(data)
        } catch {
            throw OperationDecodingError(error.description)
        }
        guard let map = OperationMap(value) else { throw OperationDecodingError("not a map") }
        guard map[0]?.unsignedValue != nil else {
            throw OperationDecodingError("the format version (key 0) is missing or not a uint")
        }
        guard let device = map[1]?.bytesValue.flatMap(DeviceID.init(bytes:)) else {
            throw OperationDecodingError("the device (key 1) is missing or not bytes(16)")
        }
        guard let seq = map[2]?.unsignedValue, seq >= 1, seq < integerLimit else {
            throw OperationDecodingError(
                "the seq (key 2) is missing, not a uint, or not in 1 ..< 2^63")
        }
        return (map, OperationID(device: device, seq: seq))
    }

    private static func decodeVersion1(
        _ map: [UInt64: CBOR], otherKeys: Bool, id: OperationID, knownKinds: Set<UInt64>
    ) throws(OperationDecodingError) -> DecodedOperation {
        let wall = try field(map, 3, "HLC wall", \.unsignedValue)
        guard wall < integerLimit else { throw OperationDecodingError("HLC wall ≥ 2^63") }
        let counter = try field(map, 4, "HLC counter") {
            $0.unsignedValue.flatMap(UInt32.init(exactly:))
        }
        let actionValues = try field(map, 5, "actions", \.arrayValue)
        var fullyDecoded = !otherKeys && map.keys.allSatisfy { $0 <= 5 }
        var actions: [GraphAction] = []
        actions.reserveCapacity(actionValues.count)
        for (index, value) in actionValues.enumerated() {
            do {
                let (action, known) = try GraphAction.decode(value, knownKinds: knownKinds)
                fullyDecoded = fullyDecoded && known
                actions.append(action)
            } catch {
                throw OperationDecodingError("action \(index): \(error.message)")
            }
        }
        let op = GraphOperation(
            device: id.device, seq: id.seq, hlc: HLC(wall: wall, counter: counter),
            actions: actions)
        return .v1(op, fullyDecoded: fullyDecoded)
    }
}

extension GraphOperation.OperationMap {
    init?(_ value: CBOR) {
        switch value {
        case .map(let fields):
            self.init(fields: fields, otherKeys: false)
        case .otherMap(let entries):
            var fields: [UInt64: CBOR] = [:]
            for entry in entries {
                if case .unsigned(let key) = entry.key { fields[key] = entry.value }
            }
            self.init(fields: fields, otherKeys: true)
        default:
            return nil
        }
    }
}

extension GraphAction {
    public static let allKinds = Set(Kind.allCases.map(\.rawValue))

    /// The keys each kind defines; any other key makes the action (and its
    /// operation) partially decoded.
    static func definedKeys(_ kind: Kind) -> Set<UInt64> {
        switch kind {
        case .addEdge: [0, 1, 2, 3]
        case .removeEdge: [0, 1, 2, 3, 4]
        case .addNode: [0, 1]
        case .removeNode: [0, 1, 4]
        case .setData: [0, 1, 2, 3]
        }
    }

    /// The action, and whether this reader knows everything in it.
    static func decode(
        _ value: CBOR, knownKinds: Set<UInt64>
    ) throws(OperationDecodingError) -> (GraphAction, Bool) {
        guard let map = GraphOperation.OperationMap(value) else {
            throw OperationDecodingError("not a map")
        }
        let kindValue = try field(map.fields, 0, "kind", \.unsignedValue)
        guard kindValue < GraphOperation.integerLimit else {
            throw OperationDecodingError("kind ≥ 2^63")
        }
        guard knownKinds.contains(kindValue), let kind = Kind(rawValue: kindValue) else {
            var fields = map.fields
            fields[0] = nil
            return (.unknown(kind: kindValue, fields: fields), false)
        }
        let known = !map.otherKeys && map.fields.keys.allSatisfy(definedKeys(kind).contains)
        return (try decodeKnown(kind, map.fields), known)
    }

    private static func decodeKnown(
        _ kind: Kind, _ map: [UInt64: CBOR]
    ) throws(OperationDecodingError) -> GraphAction {
        func node(_ key: UInt64, _ name: String) throws(OperationDecodingError) -> String {
            let text = try field(map, key, name, \.textValue)
            guard NID.isValid(text) else {
                throw OperationDecodingError("\(name) (key \(key)) is not a NID")
            }
            return text
        }
        func edge() throws(OperationDecodingError) -> GraphEdge {
            let label = try field(map, 2, "label", \.textValue)
            guard GraphEdge.isValidLabel(label) else {
                throw OperationDecodingError("the label (key 2) contains U+0000")
            }
            return GraphEdge(
                source: try node(1, "source"), label: label, sink: try node(3, "sink"))
        }
        func removedTags() throws(OperationDecodingError) -> [ActionTag] {
            let values = try field(map, 4, "removed tags", \.arrayValue)
            var tags: [ActionTag] = []
            tags.reserveCapacity(values.count)
            for value in values {
                guard let parts = value.arrayValue, parts.count == 3,
                    let device = parts[0].bytesValue.flatMap(DeviceID.init(bytes:)),
                    let seq = parts[1].unsignedValue, seq < GraphOperation.integerLimit,
                    let index = parts[2].unsignedValue, index < GraphOperation.integerLimit
                else {
                    throw OperationDecodingError(
                        "a removed tag is not [bytes(16), uint < 2^63, uint < 2^63]")
                }
                let tag = ActionTag(device: device, seq: seq, index: index)
                if let last = tags.last, !(last < tag) {
                    throw OperationDecodingError(
                        "the removed tags are not sorted ascending without duplicates")
                }
                tags.append(tag)
            }
            return tags
        }
        switch kind {
        case .addEdge:
            return .addEdge(try edge())
        case .removeEdge:
            return .removeEdge(try edge(), removed: try removedTags())
        case .addNode:
            return .addNode(try node(1, "node"))
        case .removeNode:
            return .removeNode(try node(1, "node"), removed: try removedTags())
        case .setData:
            let n = try node(1, "node")
            guard let hashValue = map[2] else {
                throw OperationDecodingError("missing blob hash (key 2)")
            }
            if hashValue.isNull {
                guard map[3] == nil else {
                    throw OperationDecodingError("size (key 3) given with a null hash")
                }
                return .setData(node: n, blob: nil)
            }
            guard let hash = hashValue.bytesValue.flatMap(BlobHash.init(bytes:)) else {
                throw OperationDecodingError("blob hash (key 2) is not bytes(32) or null")
            }
            let size = try field(map, 3, "size", \.unsignedValue)
            guard size < GraphOperation.integerLimit else {
                throw OperationDecodingError("size (key 3) ≥ 2^63")
            }
            return .setData(node: n, blob: BlobRef(hash: hash, size: size))
        }
    }
}

private func field<T>(
    _ map: [UInt64: CBOR], _ key: UInt64, _ name: String, _ extract: (CBOR) -> T?
) throws(OperationDecodingError) -> T {
    guard let value = map[key] else {
        throw OperationDecodingError("missing \(name) (key \(key))")
    }
    guard let result = extract(value) else {
        throw OperationDecodingError("\(name) (key \(key)) has the wrong type")
    }
    return result
}
