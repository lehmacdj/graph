import Foundation
import GraphStore
import Testing
@testable import GraphEncryption
@testable import GraphLog

/// Every vector in operations.json.
@Suite struct OperationVectorTests {
    @Test func itemCap() { #expect(ItemReader.itemCap == OperationVectors.shared.itemCap) }

    @Test(arguments: OperationVectors.shared.operations)
    func operation(_ vector: OperationVector) throws {
        let bytes = try vector.bytes()
        let (verdict, decoded) = LogOperation.decode(bytes)
        #expect(verdict.id?.hex == vector.id)
        switch (vector.outcome, verdict) {
        case ("valid", .valid(let id, let header)):
            let operation = try #require(vector.operation).operation
            #expect(decoded == operation)
            #expect(header.actionCount == operation.actions.count)
            #expect(try operation.encoded() == bytes)
            // as a writer computes it
            var hasher = ActionsHasher()
            for action in operation.actions {
                let (item, encoding) = try action.encoded()
                hasher.add(item, encoding: encoding)
            }
            #expect(header.id(hasher) == id)
        case ("waits", .waits(_, .formatVersion(let version))):
            #expect(version == vector.version)
            #expect(version != 1)
        case ("waits", .waits):
            #expect(vector.version == 1)
        case ("invalid", .invalid), ("no-id", .noID):
            break
        default:
            Issue.record("expected \(vector.outcome), got \(verdict)")
        }
    }

    /// Every vector in change-ids.json.
    @Test(arguments: ChangeIDVectors.shared.changeIds + ChangeIDVectors.shared.noId)
    func changeID(_ vector: ChangeIDVectors.Change) throws {
        let bytes = try #require(Data(hex: vector.change))
        let verdict = LogOperation.decode(bytes).verdict
        #expect(verdict.id?.hex == vector.id)
        // whatever part of it a reader has in memory
        for itemCap in [bytes.count, bytes.count + 1] {
            #expect(try LogOperation.read(ByteSource(bytes), itemCap: itemCap) == verdict)
        }
    }

    @Test func changeIDsOfASegment() throws {
        let vector = ChangeIDVectors.shared.changesOfASegment
        let changes = try #require(CBOR.decode(Data(hex: vector.items)!).arrayValue)
            .map { try #require($0.bytesValue) }
        let segment = LogSegment.encode(
            graph: OperationVectors.shared.graph.keys.graph, device: .random(),
            positions: 1...4, operations: changes)
        #expect(segment.suffix(Data(hex: vector.items)!.count) == Data(hex: vector.items))
        #expect(changes.map { LogOperation.decode($0).verdict.id?.hex } == vector.ids)
    }

    @Test(arguments: OperationVectors.shared.segments)
    func segment(_ vector: SegmentVector) throws {
        let content = try vector.bytes()
        let keys = OperationVectors.shared.graph.keys
        let name = try #require(ObjectName(path: vector.objectName))
        guard case .segment(let device, let positions, _) = name else {
            Issue.record("not a segment name")
            return
        }
        #expect(device.hex == vector.device)
        #expect(positions == vector.first...vector.last)

        let verdict = try LogSegment.read(
            ByteSource(content), graph: keys.graph, device: device, positions: positions)
        switch (vector.outcome, verdict) {
        case ("valid", .valid):
            var rest = try LogSegment.Changes(of: ByteSource(content))
            var operations: [Data] = []
            while let bytes = try rest.next() {
                operations.append(try bytes.read(0..<bytes.count))
            }
            let ids = operations.map { LogOperation.decode($0).verdict.id }
            if let many = vector.manyOperations {
                let joined = ids.reduce(into: Data()) { $0 += $1?.bytes ?? Data() }
                #expect(Set(operations.map(\.count)) == [many.length])
                #expect(ids.count == many.count)
                #expect(ContentHash(of: joined).hex == many.idsSha256)
            } else {
                #expect(vector.operations == zip(operations, ids).map {
                    SegmentVector.Operation(
                        length: $0.count, sha256: ContentHash(of: $0).hex, id: $1?.hex)
                })
            }
            #expect(LogSegment.encode(
                graph: keys.graph, device: device, positions: positions,
                operations: operations) == content)
            let envelope = try #require(vector.envelope)
            let sealed = try keys.seal(
                content, as: name, salt: #require(Data(hex: envelope.salt)))
            #expect(sealed.count == envelope.length)
            #expect(ContentHash(of: sealed).hex == envelope.sha256)
        case ("invalid", .invalid), ("newer-version", .newerVersion):
            break
        default:
            Issue.record("expected \(vector.outcome), got \(verdict)")
        }
        // The name's tag is right in every vector, also when the segment isn't.
        #expect(try keys.open(keys.seal(content, as: name), as: name) == content)
    }
}
