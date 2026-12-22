import Foundation
import GraphEncryption
import GraphStore
import Testing
@testable import GraphLog

/// Every vector in operations.json.
@Suite struct OperationVectorTests {
    @Test func itemCap() { #expect(ItemReader.itemCap == OperationVectors.shared.itemCap) }

    @Test(arguments: OperationVectors.shared.operations)
    func operation(_ vector: OperationVector) throws {
        let bytes = try vector.bytes()
        let (verdict, decoded) = LogOperation.decode(bytes)
        #expect(verdict.id == vector.id)
        switch (vector.outcome, verdict) {
        case ("valid", .valid(let header)):
            let operation = try #require(vector.operation).operation
            #expect(decoded == operation)
            #expect(header.actionCount == operation.actions.count)
            #expect(try operation.encoded() == bytes)
        case ("waits", .waits(_, .formatVersion(let version))):
            #expect(version == vector.version)
            #expect(version != 1)
        case ("waits", .waits):
            #expect(vector.version == 1)
        case ("invalid", .invalid), ("no-identity", .noIdentity):
            break
        default:
            Issue.record("expected \(vector.outcome), got \(verdict)")
        }
    }

    @Test(arguments: OperationVectors.shared.segments)
    func segment(_ vector: SegmentVector) throws {
        let content = try vector.bytes()
        let keys = OperationVectors.shared.graph.keys
        let name = try #require(ObjectName(path: vector.objectName))
        guard case .segment(let device, let seqs, _) = name else {
            Issue.record("not a segment name")
            return
        }
        #expect(device.hex == vector.device)
        #expect(seqs == vector.seqStart...vector.seqEnd)

        var operations: [Data] = []
        let verdict = try LogSegment.read(
            ByteSource(content), graph: keys.graph, device: device, seqs: seqs
        ) { _, bytes in operations.append(try bytes.read(0..<bytes.count)) }
        switch (vector.outcome, verdict) {
        case ("valid", .valid):
            #expect(vector.operations == operations.map {
                SegmentVector.Operation(length: $0.count, sha256: ContentHash(of: $0).hex)
            })
            #expect(LogSegment.encode(
                graph: keys.graph, device: device, start: seqs.lowerBound,
                operations: operations) == content)
        case ("invalid", .invalid), ("newer-version", .newerVersion):
            break
        default:
            Issue.record("expected \(vector.outcome), got \(verdict)")
        }
        // The name's tag is right in every vector, also when the segment isn't.
        #expect(try keys.open(keys.seal(content, as: name), as: name) == content)
    }
}
