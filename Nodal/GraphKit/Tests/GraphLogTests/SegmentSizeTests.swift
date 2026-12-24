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
}
