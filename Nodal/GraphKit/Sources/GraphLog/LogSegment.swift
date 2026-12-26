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
    /// after its `operationHeader`.
    public static func header(
        graph: GraphID, device: DeviceID, positions: ClosedRange<UInt64>, count: Int
    ) -> Data {
        var out: [UInt8] = []
        CBOR.appendHead(major: 4, argument: 6, to: &out)
        for item in [
            CBOR.unsigned(formatVersion), .bytes(graph.bytes), .bytes(device.bytes),
            .unsigned(positions.lowerBound), .unsigned(positions.upperBound),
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
        case valid
        /// A newer program wrote it: an upgrade is needed.
        case newerVersion(UInt64)
        case invalid(reason: String)
    }

    /// Checks a segment that was opened under a name with this device and
    /// these positions. `Changes` then gives the changes of a valid one.
    ///
    /// Throws only what the source throws.
    public static func read(
        _ source: ByteSource, graph: GraphID, device: DeviceID, positions: ClosedRange<UInt64>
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
            guard positions.lowerBound > 0 else {
                return .invalid(reason: "Positions are counted from 1")
            }
            guard count == 6 else { return .invalid(reason: "It isn't an array of six items") }
            guard try items.item(depth: 1).bytesValue == graph.bytes else {
                return .invalid(reason: "It belongs to another graph")
            }
            guard try items.item(depth: 1).bytesValue == device.bytes,
                try items.item(depth: 1).naturalValue == positions.lowerBound,
                try items.item(depth: 1).naturalValue == positions.upperBound
            else { return .invalid(reason: "Its name gives another device or range") }
            var changes = try Changes(source, items)
            while try changes.next() != nil {}
            try changes.items.checkEnd()
            return .valid
        } catch let error as MalformedBytes {
            return .invalid(reason: error.reason)
        }
    }

    /// The changes of a segment, one after the other, since there can be billions of tiny
    /// ones.
    public struct Changes {
        private let source: ByteSource
        fileprivate var items: ItemReader
        private let count: Int
        private var index = 0

        /// - Parameter source: a segment that `read` found valid.
        public init(of source: ByteSource) throws {
            var items = ItemReader(source)
            _ = try items.head(4)
            for _ in 0..<5 { _ = try items.item(depth: 1) }
            try self.init(source, items)
        }

        /// - Parameter items: right before the array of the changes.
        fileprivate init(_ source: ByteSource, _ items: ItemReader) throws {
            (self.source, self.items) = (source, items)
            guard let count = try self.items.countHead(4, bytesPerElement: 1) else {
                throw MalformedBytes(reason: "It has no array of operations")
            }
            self.count = count
        }

        public var isAtEnd: Bool { index == count }

        /// The bytes of the next one, also if it is no valid change.
        public mutating func next() throws -> ByteSource? {
            if isAtEnd { return nil }
            guard let size = try items.head(2), size <= UInt64(items.remaining) else {
                throw MalformedBytes(reason: "Operation \(index) isn't a whole byte string")
            }
            let bytes = source.slice(items.position..<(items.position + Int(size)))
            items.skip(Int(size))
            index += 1
            return bytes
        }
    }
}
