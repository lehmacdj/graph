import Foundation
import GraphStore

/// Consecutive operations of one device, as an object or an export file holds
/// them (docs/storage-sync-next/object-storage.md, Segments). The prototype's
/// `Segment` names its objects by another hash.
public enum LogSegment {
    public static let formatVersion: UInt64 = 1
    /// A larger segment is invalid (**permanent**).
    public static let maximumSize = 4 * 1_024 * 1_024 * 1_024

    /// The plaintext of a segment of operations that follow each other from
    /// `start`, given as their bytes. For segments that are small enough to
    /// hold in memory.
    public static func encode(
        graph: GraphID, device: DeviceID, start: UInt64, operations: [Data]
    ) -> Data {
        precondition(!operations.isEmpty, "a segment holds at least one operation")
        let seqs = start...(start + UInt64(operations.count) - 1)
        var out = header(graph: graph, device: device, seqs: seqs)
        out.reserveCapacity(operations.reduce(64) { $0 + $1.count + 9 })
        for operation in operations {
            out.append(operationHeader(length: operation.count))
            out.append(operation)
        }
        return out
    }

    /// What the plaintext of a segment starts with. Its operations follow, each
    /// after its `operationHeader`.
    public static func header(
        graph: GraphID, device: DeviceID, seqs: ClosedRange<UInt64>
    ) -> Data {
        var out: [UInt8] = []
        CBOR.appendHead(major: 4, argument: 6, to: &out)
        for item in [
            CBOR.unsigned(formatVersion), .bytes(graph.bytes), .bytes(device.bytes),
            .unsigned(seqs.lowerBound), .unsigned(seqs.upperBound),
        ] {
            item.encode(into: &out)
        }
        CBOR.appendHead(major: 4, argument: UInt64(seqs.count), to: &out)
        return Data(out)
    }

    public static func operationHeader(length: Int) -> Data {
        var out: [UInt8] = []
        CBOR.appendHead(major: 2, argument: UInt64(length), to: &out)
        return Data(out)
    }

    /// Writers keep a segment of several operations within this size.
    public static let writtenSize = 4 * 1_024 * 1_024

    public enum Verdict: Equatable, Sendable {
        case valid
        /// A newer program wrote it: an upgrade is needed.
        case newerVersion(UInt64)
        case invalid(reason: String)
    }

    /// Checks a segment that was opened under a name with this device and
    /// range. `onOperation` gets each operation in order, with its bytes, before
    /// the verdict on the whole segment is known, so nothing may be applied
    /// until this returns `valid`.
    ///
    /// Throws only what the source or `onOperation` throws.
    public static func read(
        _ source: ByteSource, graph: GraphID, device: DeviceID, seqs: ClosedRange<UInt64>,
        onOperation: (OperationVerdict, ByteSource) throws -> Void = { _, _ in }
    ) throws -> Verdict {
        guard source.count <= maximumSize else {
            return .invalid(reason: "It is larger than 4 GiB")
        }
        var items = ItemReader(source)
        do {
            guard let count = try items.countHead(4, bytesPerElement: 1), count >= 1,
                let version = try items.head(0), version < OperationID.integerLimit
            else { return .invalid(reason: "It has no format version") }
            guard version == formatVersion else { return .newerVersion(version) }
            guard count == 6 else { return .invalid(reason: "It isn't an array of six items") }
            guard try items.item(depth: 1).bytesValue == graph.bytes else {
                return .invalid(reason: "It belongs to another graph")
            }
            guard try items.item(depth: 1).bytesValue == device.bytes,
                try items.item(depth: 1).unsignedValue == seqs.lowerBound,
                try items.item(depth: 1).unsignedValue == seqs.upperBound,
                seqs.lowerBound >= 1, seqs.upperBound < OperationID.integerLimit
            else { return .invalid(reason: "Its name gives another device or range") }
            guard let operations = try items.countHead(4, bytesPerElement: 1), operations > 0,
                UInt64(operations - 1) == seqs.upperBound - seqs.lowerBound
            else { return .invalid(reason: "It doesn't hold one operation for each seq") }
            for seq in seqs {
                guard let size = try items.head(2), size <= UInt64(items.remaining) else {
                    return .invalid(reason: "Operation \(seq) isn't a whole byte string")
                }
                let bytes = source.slice(items.position..<(items.position + Int(size)))
                let verdict = try LogOperation.read(bytes)
                guard verdict.id == OperationID(device: device, seq: seq) else {
                    return .invalid(reason: "It holds something else where operation \(seq) belongs")
                }
                try onOperation(verdict, bytes)
                items.skip(Int(size))
            }
            try items.checkEnd()
            return .valid
        } catch let error as MalformedBytes {
            return .invalid(reason: error.reason)
        }
    }
}
