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

    /// The size of the encoding of a segment from `seqStart` to `seqEnd`
    /// holding operations of these sizes (`encoded().count`, without
    /// encoding it).
    public static func encodedSize(
        seqStart: UInt64, seqEnd: UInt64, operationSizes: some Collection<Int>
    ) -> Int {
        encodedSize(
            seqStart: seqStart, seqEnd: seqEnd, count: operationSizes.count,
            embeddedSize: operationSizes.reduce(0) { $0 + embeddedSize($1) })
    }

    /// The same from the sum of the operations' `embeddedSize`s.
    static func encodedSize(seqStart: UInt64, seqEnd: UInt64, count: Int, embeddedSize: Int) -> Int {
        // The array of six, the version, the two 16-byte ids, the range and
        // the array of operations.
        1 + 1 + 2 * 17 + headSize(seqStart) + headSize(seqEnd) + headSize(UInt64(count))
            + embeddedSize
    }

    /// The size of an operation of `size` bytes embedded as a byte string.
    static func embeddedSize(_ size: Int) -> Int { headSize(UInt64(size)) + size }

    /// The size of a CBOR head holding `argument` (RFC 8949 section 3).
    static func headSize(_ argument: UInt64) -> Int {
        switch argument {
        case ..<24: 1
        case ..<0x100: 2
        case ..<0x1_0000: 3
        case ..<0x1_0000_0000: 5
        default: 9
        }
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
        guard end < GraphOperation.integerLimit else { throw invalid("seq end ≥ 2^63") }
        guard start >= 1, start <= end, !operations.isEmpty,
            UInt64(operations.count - 1) == end - start
        else {
            throw invalid("\(operations.count) operations for seq \(start)-\(end)")
        }
        return Segment(
            graph: graph, device: device, seqStart: start, seqEnd: end, operations: operations)
    }

    /// Checks a segment before anything from it is applied
    /// (docs/storage-sync.md, Object storage): its content hash matches its
    /// key, its graph is `graph`, its device and range match its key, and it
    /// holds exactly the operations from seq start to seq end of that device,
    /// in order, each with that device and seq (read from the permanent keys
    /// 1 and 2). Throws `SegmentError`.
    public static func validated(
        _ data: Data, key: String, name: RemoteLayout.SegmentName, graph: GraphID
    ) throws -> Segment {
        guard RemoteLayout.contentHash(data) == name.contentHash else {
            throw SegmentError.contentHashMismatch(key: key)
        }
        let segment: Segment
        do {
            segment = try decode(data)
        } catch SegmentError.invalid(let message) {
            throw SegmentError.invalid("\(key): \(message)")
        }
        guard segment.graph == graph else {
            throw SegmentError.wrongGraph(key: key, found: segment.graph)
        }
        guard segment.device == name.device, segment.seqStart == name.seqStart,
            segment.seqEnd == name.seqEnd
        else { throw SegmentError.wrongDevice(key: key) }
        for (i, bytes) in segment.operations.enumerated() {
            let expected = OperationID(device: segment.device, seq: segment.seqStart + UInt64(i))
            let id: OperationID
            do {
                id = try GraphOperation.readID(bytes)
            } catch {
                throw SegmentError.invalid("\(key): operation \(expected.seq): \(error.message)")
            }
            guard id == expected else {
                throw SegmentError.invalid("\(key) holds operation \(id) where \(expected) belongs")
            }
        }
        return segment
    }
}

public enum SegmentError: Error, Equatable, CustomStringConvertible {
    case invalid(String)
    case unsupportedVersion(UInt64)
    case contentHashMismatch(key: String)
    case wrongGraph(key: String, found: GraphID)
    case wrongDevice(key: String)
    /// An object under a device's segments whose key is not a segment key.
    case notASegmentKey(String)

    public var description: String {
        switch self {
        case .invalid(let message): "Malformed segment \(message)"
        case .unsupportedVersion(let v):
            "A segment uses format version \(v), which this version does not understand"
        case .contentHashMismatch(let key):
            "The segment \(key) does not match the content hash in its name"
        case .wrongGraph(let key, let found):
            "The segment \(key) belongs to graph \(found.hex), not this graph: "
                + "is the sync configuration pointing at the wrong remote?"
        case .wrongDevice(let key):
            "The segment \(key) does not hold the device and seq range its key names"
        case .notASegmentKey(let key):
            "The object \(key) is not a segment: a segment key is "
                + "<seq end>-<seq start>-<content hash>.seg with 1 ≤ seq start ≤ seq end; "
                + "it was skipped"
        }
    }
}

/// Object keys of one graph: `<prefix>/<graph id hex>/ops/v1/...` and
/// `.../blobs/v1/...`. The prefix has no leading or trailing `/` (they are
/// trimmed) and may be empty; all hex is lower case.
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

    public var blobsPrefix: String { root + "blobs/v1/" }

    public func blobKey(_ hash: BlobHash) -> String { blobsPrefix + hash.hex }

    /// The first 16 bytes of the segment's BLAKE3 hash, as 32 hex digits.
    public static func contentHash(_ encodedSegment: Data) -> String {
        Data(BLAKE3.hash(encodedSegment, length: 16)).hexString
    }

    public static func padded(_ seq: UInt64) -> String {
        let digits = String(seq)
        return String(repeating: "0", count: 20 - digits.count) + digits
    }

    /// The key for an encoded segment:
    /// `ops/v1/<device>/<seq end>-<seq start>-<content hash>.seg`, seqs
    /// padded to 20 digits so that keys sort by their last seq.
    public func segmentKey(_ segment: Segment, encoded: Data) -> String {
        devicePrefix(segment.device) + "\(Self.padded(segment.seqEnd))-"
            + "\(Self.padded(segment.seqStart))-\(Self.contentHash(encoded)).seg"
    }

    /// The `start-after` that lists exactly the segments of `device` whose
    /// last seq is above `seq`: `.` sorts after `-` and before every digit.
    public func startAfter(device: DeviceID, seq: UInt64) -> String {
        devicePrefix(device) + Self.padded(seq) + "."
    }

    public struct SegmentName: Sendable, Equatable {
        public var device: DeviceID
        public var seqStart: UInt64
        public var seqEnd: UInt64
        public var contentHash: String
    }

    /// Parses a segment key under this root; nil for anything else
    /// (including upper-case hex, which no writer produces, and a seq
    /// start of 0 or above the seq end, which no segment has).
    public func parseSegmentKey(_ key: String) -> SegmentName? {
        guard key.hasPrefix(opsPrefix) else { return nil }
        let parts = key.dropFirst(opsPrefix.count).split(separator: "/", omittingEmptySubsequences: false)
        guard parts.count == 2, let device = DeviceID(hex: String(parts[0])),
            device.hex == parts[0], parts[1].hasSuffix(".seg")
        else { return nil }
        let fields = parts[1].dropLast(4).split(separator: "-", omittingEmptySubsequences: false)
        guard fields.count == 3, fields[0].count == 20, fields[1].count == 20,
            fields[0].allSatisfy(\.isASCIIDigit), fields[1].allSatisfy(\.isASCIIDigit),
            fields[2].count == 32, Data(hex: String(fields[2]))?.hexString == String(fields[2]),
            let end = UInt64(fields[0]), let start = UInt64(fields[1]),
            start >= 1, start <= end
        else { return nil }
        return SegmentName(
            device: device, seqStart: start, seqEnd: end, contentHash: String(fields[2]))
    }

    /// `<root>ops/`, whose subdirectories are the segment format versions.
    public var formatsPrefix: String { root + "ops/" }

    /// The format version of a common prefix `…/ops/v<N>/`.
    public func parseFormatPrefix(_ prefix: String) -> UInt64? {
        guard prefix.hasPrefix(formatsPrefix + "v"), prefix.hasSuffix("/") else { return nil }
        return UInt64(prefix.dropFirst(formatsPrefix.count + 1).dropLast())
    }

    /// The device of a common prefix `…/ops/v1/<device hex>/`.
    public func parseDevicePrefix(_ prefix: String) -> DeviceID? {
        guard prefix.hasPrefix(opsPrefix), prefix.hasSuffix("/") else { return nil }
        let hex = prefix.dropFirst(opsPrefix.count).dropLast()
        guard let device = DeviceID(hex: String(hex)), device.hex == hex else { return nil }
        return device
    }
}

private extension Character {
    var isASCIIDigit: Bool { isASCII && isNumber }
}
