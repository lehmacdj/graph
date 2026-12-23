/// One change that a write transaction makes to the tables.
enum GraphAction: Hashable, Sendable {
    case addEdge(GraphEdge)
    case removeEdge(GraphEdge, removed: [ActionTag])
    case addNode(String)
    case removeNode(String, removed: [ActionTag])
    /// `blob == nil` removes the node's data.
    case setData(node: String, blob: BlobRef?)

    /// The nodes whose records (edges, existence or data) this action touches.
    var affectedNodes: [String] {
        switch self {
        case .addEdge(let e), .removeEdge(let e, _): [e.source, e.sink]
        case .addNode(let n), .removeNode(let n, _), .setData(let n, _): [n]
        }
    }
}

extension ActionTag {
    public var cbor: CBOR {
        .array([.bytes(device.bytes), .unsigned(seq), .unsigned(index)])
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

extension OperationID {
    /// Every unsigned integer of an operation is below 2^63, so that it fits
    /// SQLite's signed 64-bit integers.
    public static let integerLimit: UInt64 = 1 << 63
}
