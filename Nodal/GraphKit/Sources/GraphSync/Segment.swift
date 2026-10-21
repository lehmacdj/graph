import Foundation
import GraphStore

/// A run of one device's operations, as stored in object storage:
/// `[1, graph id, device, seq start, seq end, [op bytes...]]`, each operation
/// embedded as a byte string holding its original encoding.
public struct Segment: Sendable, Equatable {
    public static let formatVersion: UInt64 = 1

    public var graph: GraphID
    public var device: DeviceID
    public var seqStart: UInt64
    public var seqEnd: UInt64
    public var operations: [Data]

    public init(
        graph: GraphID, device: DeviceID, seqStart: UInt64, seqEnd: UInt64, operations: [Data]
    ) {
        self.graph = graph
        self.device = device
        self.seqStart = seqStart
        self.seqEnd = seqEnd
        self.operations = operations
    }

    public func encoded() -> Data {
        CBOR.array([
            .unsigned(Segment.formatVersion), .bytes(graph.bytes), .bytes(device.bytes),
            .unsigned(seqStart), .unsigned(seqEnd), .array(operations.map(CBOR.bytes)),
        ]).encoded()
    }

    public static func decode(_ data: Data) throws -> Segment {
        func invalid(_ message: String) -> SegmentError { .invalid(message) }
        let value: CBOR
        do {
            value = try CBOR.decode(data)
        } catch {
            throw invalid(error.description)
        }
        guard let items = value.arrayValue, items.count == 6 else {
            throw invalid("not an array of six items")
        }
        guard let version = items[0].unsignedValue else { throw invalid("no format version") }
        guard version == formatVersion else { throw SegmentError.unsupportedVersion(version) }
        guard let graph = items[1].bytesValue.flatMap(GraphID.init(bytes:)),
            let device = items[2].bytesValue.flatMap(DeviceID.init(bytes:)),
            let start = items[3].unsignedValue, let end = items[4].unsignedValue,
            let ops = items[5].arrayValue
        else { throw invalid("fields have the wrong types") }
        let operations = try ops.map { op in
            guard let bytes = op.bytesValue else { throw invalid("an operation is not bytes") }
            return bytes
        }
        guard start >= 1, start <= end, !operations.isEmpty,
            UInt64(operations.count - 1) == end - start
        else {
            throw invalid("\(operations.count) operations for seq \(start)-\(end)")
        }
        return Segment(
            graph: graph, device: device, seqStart: start, seqEnd: end, operations: operations)
    }
}

public enum SegmentError: Error, Equatable, CustomStringConvertible {
    case invalid(String)
    case unsupportedVersion(UInt64)
    case contentHashMismatch(key: String)
    case wrongGraph(key: String, found: GraphID)
    case wrongDevice(key: String)

    public var description: String {
        switch self {
        case .invalid(let message): "Invalid segment: \(message)"
        case .unsupportedVersion(let v):
            "A segment uses format version \(v), which this version does not understand"
        case .contentHashMismatch(let key):
            "The segment \(key) does not match the content hash in its name"
        case .wrongGraph(let key, let found):
            "The segment \(key) belongs to graph \(found.hex), not this graph: "
                + "is the sync configuration pointing at the wrong remote?"
        case .wrongDevice(let key): "The segment \(key) is filed under the wrong device"
        }
    }
}

/// Object keys of one graph: `<prefix>/<graph id hex>/ops/v1/...` and
/// `.../blobs/v1/...`.
public struct RemoteLayout: Sendable, Equatable {
    /// `<prefix>/<graph id hex>/` (no leading slash; just the graph id when
    /// the prefix is empty).
    public let root: String

    public init(prefix: String, graph: GraphID) {
        let trimmed = prefix.trimmingCharacters(in: CharacterSet(charactersIn: "/"))
        root = (trimmed.isEmpty ? "" : trimmed + "/") + graph.hex + "/"
    }

    public var opsPrefix: String { root + "ops/v1/" }

    public func devicePrefix(_ device: DeviceID) -> String { opsPrefix + device.hex + "/" }

    public func blobKey(_ hash: BlobHash) -> String { root + "blobs/v1/" + hash.hex }

    /// The first 16 bytes of the segment's BLAKE3 hash, as 32 hex digits.
    public static func contentHash(_ encodedSegment: Data) -> String {
        Data(BLAKE3.hash(encodedSegment, length: 16)).hexString
    }

    public static func padded(_ seq: UInt64) -> String {
        let digits = String(seq)
        return String(repeating: "0", count: 20 - digits.count) + digits
    }

    /// The key for an encoded segment.
    public func segmentKey(_ segment: Segment, encoded: Data) -> String {
        devicePrefix(segment.device) + "\(Self.padded(segment.seqStart))-"
            + "\(Self.padded(segment.seqEnd))-\(Self.contentHash(encoded)).seg"
    }

    public struct SegmentName: Sendable, Equatable {
        public var device: DeviceID
        public var seqStart: UInt64
        public var seqEnd: UInt64
        public var contentHash: String
    }

    /// Parses a segment key under this root; nil for anything else.
    public func parseSegmentKey(_ key: String) -> SegmentName? {
        guard key.hasPrefix(opsPrefix) else { return nil }
        let parts = key.dropFirst(opsPrefix.count).split(separator: "/")
        guard parts.count == 2, let device = DeviceID(hex: String(parts[0])),
            parts[1].hasSuffix(".seg")
        else { return nil }
        let fields = parts[1].dropLast(4).split(separator: "-")
        guard fields.count == 3, fields[0].count == 20, fields[1].count == 20,
            fields[2].count == 32,
            let start = UInt64(fields[0]), let end = UInt64(fields[1])
        else { return nil }
        return SegmentName(
            device: device, seqStart: start, seqEnd: end, contentHash: String(fields[2]))
    }

    /// The device of a common prefix `…/ops/v1/<device hex>/`.
    public func parseDevicePrefix(_ prefix: String) -> DeviceID? {
        guard prefix.hasPrefix(opsPrefix), prefix.hasSuffix("/") else { return nil }
        return DeviceID(hex: String(prefix.dropFirst(opsPrefix.count).dropLast()))
    }
}
