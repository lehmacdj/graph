import Foundation
import GraphEncryption
import GraphStore
import Testing
@testable import GraphLog

@Suite struct SegmentSizeTests {
    /// Whole segments but for their size, whose one operation is zeros that are
    /// made as they are read.
    @Test func atMostFourGiB() throws {
        let limit = 4_294_967_296
        let graph = GraphID(uncheckedBytes: Data(repeating: 1, count: 16))
        let device = DeviceID(uncheckedBytes: Data(repeating: 2, count: 16))
        func read(size: Int) throws -> LogSegment.Verdict {
            var start = LogSegment.header(graph: graph, device: device, positions: 1...1, count: 1)
            let headLength = LogSegment.operationHeader(length: limit - 1_000).count
            start += LogSegment.operationHeader(length: size - start.count - headLength)
            let source = ByteSource(count: size) { [start] range in
                let given = start.dropFirst(range.lowerBound).prefix(range.count)
                return given + Data(count: range.count - given.count)
            }
            return try LogSegment.read(source, graph: graph, device: device, positions: 1...1)
        }
        #expect(try read(size: limit) == .valid(lists: []))
        #expect(try read(size: limit + 1) == .invalid(reason: "It is larger than 4 GiB"))
    }

    /// A change of the most bytes that one may have, and of one byte more. It has an
    /// unknown version, and its actions are 1,041 byte strings of zeros.
    @Test func changesFitAtEveryPosition() throws {
        let start = Data([0xa3, 0x00, 0x02, 0x05, 0x99, 0x04, 0x11])
        let end = Data([0x07, 0x48]) + Data(count: 8)
        let itemCap = ItemReader.itemCap
        func head(_ item: Int, of size: Int) -> Data {
            let length = item < 1_040 ? itemCap - 5 : size - start.count - 1_040 * itemCap - 5 - end.count
            return Data([0x5a]) + withUnsafeBytes(of: UInt32(length).bigEndian) { Data($0) }
        }
        func change(size: Int) -> ByteSource {
            ByteSource(count: size) { range in
                var bytes = Data(count: range.count)
                func put(_ part: Data, at position: Int) {
                    let (from, to) = (
                        max(position, range.lowerBound), min(position + part.count, range.upperBound))
                    if from >= to { return }
                    bytes.replaceSubrange(
                        (from - range.lowerBound)..<(to - range.lowerBound),
                        with: part.dropFirst(from - position).prefix(to - from))
                }
                put(start, at: 0)
                let items = (range.lowerBound / itemCap - 1)...(range.upperBound / itemCap)
                for item in items where (0...1_040).contains(item) {
                    put(head(item, of: size), at: start.count + item * itemCap)
                }
                put(end, at: size - end.count)
                return bytes
            }
        }
        // The id is from a Python program.
        #expect(try LogOperation.read(change(size: 4_294_967_235))
            == .waits(ChangeID(hex: "bc7b1139d33a85ed1f793b88bad19ca9")!, .formatVersion(2)))
        #expect(try LogOperation.read(change(size: 4_294_967_236)).id == nil)

        // What a segment adds, at the first and the last position.
        let id = Data(count: 16)
        for (position, added) in [(1, 45), (UInt64(Int64.max), 61)] {
            let header = LogSegment.header(
                graph: GraphID(bytes: id)!, device: DeviceID(bytes: id)!,
                positions: position...position, count: 1)
            #expect(
                header.count + LogSegment.operationHeader(length: 4_294_967_235).count == added)
        }
    }
}
