import Foundation
import GraphStore
@testable import GraphSync
import Testing

@Suite struct SegmentTests {
    struct Vectors: Decodable {
        struct SegmentVector: Decodable {
            struct Structured: Decodable {
                let version: UInt64
                let graph: String
                let device: String
                let seqStart: UInt64
                let seqEnd: UInt64
                let operations: [String]
            }
            let name: String
            let segment: Structured
            let cbor: String
            let contentHash: String
            let key: String
        }
        struct BlobVector: Decodable {
            let hash: String
            let key: String
        }
        let segments: [SegmentVector]
        let blobs: [BlobVector]
    }

    static let vectorsURL = URL(filePath: #filePath)
        .deletingLastPathComponent().deletingLastPathComponent()
        .deletingLastPathComponent().deletingLastPathComponent()
        .deletingLastPathComponent()
        .appending(path: "docs/storage-sync-vectors/vectors.json")

    static func vectors() throws -> Vectors {
        try JSONDecoder().decode(Vectors.self, from: Data(contentsOf: vectorsURL))
    }

    @Test func sharedVectors() throws {
        let vectors = try Self.vectors()
        #expect(vectors.segments.count == 3)
        for v in vectors.segments {
            let s = v.segment
            let segment = Segment(
                graph: GraphID(hex: s.graph)!, device: DeviceID(hex: s.device)!,
                seqStart: s.seqStart, seqEnd: s.seqEnd,
                operations: s.operations.map { Data(hex: $0)! })
            let encoded = segment.encoded()
            #expect(encoded.hexString == v.cbor, "\(v.name)")
            #expect(try Segment.decode(encoded) == segment)
            #expect(Data(BLAKE3.hash(encoded)).hexString == v.contentHash)
            // Keys in the vectors are relative to <prefix>/<graph id hex>/.
            let layout = RemoteLayout(prefix: "", graph: segment.graph)
            let key = layout.segmentKey(segment, encoded: encoded)
            #expect(key == layout.root + v.key)
            let name = try #require(layout.parseSegmentKey(key))
            #expect(name.seqStart == s.seqStart && name.seqEnd == s.seqEnd)
            #expect(name.device == segment.device)
        }
        for blob in vectors.blobs {
            let layout = RemoteLayout(prefix: "a/b/", graph: GraphID(bytes: Data(count: 16))!)
            #expect(layout.blobKey(BlobHash(hex: blob.hash)!)
                == "a/b/00000000000000000000000000000000/" + blob.key)
        }
    }

    @Test func rejectsInvalidSegments() {
        let g = GraphID.random()
        let d = DeviceID.random()
        let bad: [CBOR] = [
            .array([.unsigned(1), .bytes(g.bytes), .bytes(d.bytes), .unsigned(1), .unsigned(2),
                    .array([.bytes(Data([1]))])]),  // count does not match the range
            .array([.unsigned(1), .bytes(g.bytes), .bytes(d.bytes), .unsigned(1), .unsigned(1),
                    .array([])]),
            .array([.unsigned(1), .bytes(g.bytes), .bytes(d.bytes), .unsigned(0), .unsigned(0),
                    .array([.bytes(Data([1]))])]),
            .map([:]),
        ]
        for value in bad {
            #expect(throws: SegmentError.self) { try Segment.decode(value.encoded()) }
        }
        let v2 = CBOR.array([.unsigned(2), .bytes(g.bytes), .bytes(d.bytes), .unsigned(1),
                             .unsigned(1), .array([.bytes(Data([1]))])])
        #expect(throws: SegmentError.unsupportedVersion(2)) { try Segment.decode(v2.encoded()) }
    }

    @Test func encodedSizeWithoutEncoding() {
        for (count, size, start) in [(1, 10, 1), (3, 23, 30), (2, 300, 70_000), (5, 70_000, 1 << 33)] {
            let segment = Segment(
                graph: .random(), device: .random(), seqStart: UInt64(start),
                seqEnd: UInt64(start + count - 1),
                operations: Array(repeating: Data(repeating: 7, count: size), count: count))
            #expect(Segment.encodedSize(
                seqStart: segment.seqStart, seqEnd: segment.seqEnd,
                operationSizes: segment.operations.map(\.count)) == segment.encoded().count)
        }
    }

    @Test func layout() {
        let g = GraphID(hex: "000102030405060708090a0b0c0d0e0f")!
        #expect(RemoteLayout(prefix: "/x/y/", graph: g).root == "x/y/\(g.hex)/")
        #expect(RemoteLayout(prefix: "", graph: g).root == "\(g.hex)/")
        #expect(RemoteLayout.padded(42) == "00000000000000000042")
        let layout = RemoteLayout(prefix: "x", graph: g)
        #expect(layout.parseSegmentKey(layout.root + "ops/v1/zz/1-2-3.seg") == nil)
        // Seq start 0, or above seq end, is not a segment key.
        let device = layout.devicePrefix(DeviceID(hex: g.hex)!)
        let hash = "-" + String(repeating: "0", count: 32) + ".seg"
        func key(_ end: UInt64, _ start: UInt64) -> String {
            device + RemoteLayout.padded(end) + "-" + RemoteLayout.padded(start) + hash
        }
        #expect(layout.parseSegmentKey(key(5, 0)) == nil)
        #expect(layout.parseSegmentKey(key(3, 4)) == nil)
        #expect(layout.parseSegmentKey(key(0, 0)) == nil)
        #expect(layout.parseSegmentKey(key(4, 4))?.seqStart == 4)
        #expect(layout.parseDevicePrefix(layout.opsPrefix + g.hex + "/") == DeviceID(hex: g.hex))
    }
}
