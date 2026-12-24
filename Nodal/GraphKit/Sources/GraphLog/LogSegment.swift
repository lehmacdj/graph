import Foundation
import GraphEncryption
import GraphStore

/// Changes, whoever wrote them, as an object in a device's log holds them
/// (docs/storage-sync-next/object-storage.md, Segments).
public enum LogSegment {
    public static let formatVersion: UInt64 = 1
    /// A larger segment is invalid (**permanent**).
    public static let maximumSize = 4 * 1_024 * 1_024 * 1_024
    /// Writers keep a segment of several operations within this size.
    public static let writtenSize = 4 * 1_024 * 1_024

    /// Another segment of the same log whose changes a segment holds, by the
    /// parts of its name.
    public struct Listed: Hashable, Sendable {
        public var positions: ClosedRange<UInt64>
        public var tag: TagPrefix

        public init(positions: ClosedRange<UInt64>, tag: TagPrefix) {
            self.positions = positions
            self.tag = tag
        }
    }

    /// The plaintext of a segment of these operations, given as their bytes.
    /// For segments that are small enough to hold in memory.
    public static func encode(
        graph: GraphID, device: DeviceID, positions: ClosedRange<UInt64>, operations: [Data]
    ) -> Data {
        var out = header(
            graph: graph, device: device, positions: positions, count: operations.count)
        out.reserveCapacity(operations.reduce(out.count) { $0 + $1.count + 9 })
        for operation in operations {
            out.append(operationHeader(length: operation.count))
            out.append(operation)
        }
        return out
    }

    /// What the plaintext of a segment starts with. Its operations follow, each
    /// after its `operationHeader`. It lists no other segments, since this
    /// version merges none.
    public static func header(
        graph: GraphID, device: DeviceID, positions: ClosedRange<UInt64>, count: Int
    ) -> Data {
        var out: [UInt8] = []
        CBOR.appendHead(major: 4, argument: 7, to: &out)
        for item in [
            CBOR.unsigned(formatVersion), .bytes(graph.bytes), .bytes(device.bytes),
            .unsigned(positions.lowerBound), .unsigned(positions.upperBound), .array([]),
        ] {
            item.encode(into: &out)
        }
        CBOR.appendHead(major: 4, argument: UInt64(count), to: &out)
        return Data(out)
    }

    public static func operationHeader(length: Int) -> Data {
        var out: [UInt8] = []
        CBOR.appendHead(major: 2, argument: UInt64(length), to: &out)
        return Data(out)
    }

    public enum Verdict: Equatable, Sendable {
        /// The changes of the segments that it lists are among its own.
        case valid(lists: [Listed])
        /// A newer program wrote it: an upgrade is needed.
        case newerVersion(UInt64)
        case invalid(reason: String)
    }

    /// Checks a segment that was opened under a name with this device and
    /// these positions. `onOperation` gets each operation, also one without an
    /// id, with its bytes, before the verdict on the whole segment is known, so
    /// nothing may be applied until this returns `valid`.
    ///
    /// Throws only what the source or `onOperation` throws.
    public static func read(
        _ source: ByteSource, graph: GraphID, device: DeviceID, positions: ClosedRange<UInt64>,
        onOperation: (OperationVerdict, ByteSource) throws -> Void = { _, _ in }
    ) throws -> Verdict {
        var items = ItemReader(source)
        do {
            // The version comes before everything else, since another one may
            // hold what this reader refuses.
            guard let count = try items.head(4), count >= 1, let version = try items.head(0) else {
                return .invalid(reason: "It has no format version")
            }
            guard version == formatVersion else { return .newerVersion(version) }
            guard source.count <= maximumSize else {
                return .invalid(reason: "It is larger than 4 GiB")
            }
            guard count == 7 else { return .invalid(reason: "It isn't an array of seven items") }
            guard try items.item(depth: 1).bytesValue == graph.bytes else {
                return .invalid(reason: "It belongs to another graph")
            }
            guard try items.item(depth: 1).bytesValue == device.bytes,
                try items.item(depth: 1).naturalValue == positions.lowerBound,
                try items.item(depth: 1).naturalValue == positions.upperBound
            else { return .invalid(reason: "Its name gives another device or range") }
            guard let lists = try readLists(&items, within: positions) else {
                return .invalid(reason: "Its list of other segments is malformed")
            }
            guard let operations = try items.countHead(4, bytesPerElement: 1) else {
                return .invalid(reason: "It has no array of operations")
            }
            for index in 0..<operations {
                guard let size = try items.head(2), size <= UInt64(items.remaining) else {
                    return .invalid(reason: "Operation \(index) isn't a whole byte string")
                }
                let bytes = source.slice(items.position..<(items.position + Int(size)))
                try onOperation(try LogOperation.read(bytes), bytes)
                items.skip(Int(size))
            }
            try items.checkEnd()
            return .valid(lists: lists)
        } catch let error as MalformedBytes {
            return .invalid(reason: error.reason)
        }
    }

    /// Nil if the list is malformed, not in order, or names something outside
    /// of `positions`.
    private static func readLists(
        _ items: inout ItemReader, within positions: ClosedRange<UInt64>
    ) throws -> [Listed]? {
        guard let count = try items.countHead(4, bytesPerElement: 1) else { return nil }
        var lists: [Listed] = []
        var previous: Data?
        for _ in 0..<count {
            let (item, encoding) = try items.itemWithEncoding(depth: 2)
            guard let parts = item.arrayValue, parts.count == 3,
                let first = parts[0].naturalValue, let last = parts[1].naturalValue,
                let tag = parts[2].bytesValue.flatMap(TagPrefix.init(bytes:)),
                first <= last, positions.contains(first), positions.contains(last),
                previous?.lexicographicallyPrecedes(encoding) ?? true
            else { return nil }
            previous = encoding
            lists.append(Listed(positions: first...last, tag: tag))
        }
        return lists
    }
}
