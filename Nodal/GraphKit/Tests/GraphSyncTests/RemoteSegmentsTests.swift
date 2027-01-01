import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
import VectorBytes
@testable import GraphSync

/// The operation of a device that adds a node.
func testOperation(_ device: UInt8, _ counter: UInt32) throws -> Data {
    try testOperation(of: testDevice(device), counter)
}

func testOperation(of device: DeviceID, _ counter: UInt32) throws -> Data {
    try LogOperation(
        device: device, timestamp: HLC(wall: 1_760_000_000_000, counter: counter),
        program: "test", zone: 0, actions: [.addNode(NodeID("nnnnnnnnnnn1")!, created: nil)]
    ).encoded()
}

extension RemoteGraph {
    /// Uploads a segment of these operations of a device, and gives its name.
    @discardableResult
    func putSegment(
        _ device: UInt8, from start: UInt64, _ operations: [Data]
    ) async throws -> ObjectName {
        try await putSegment(of: testDevice(device), from: start, operations)
    }

    @discardableResult
    func putSegment(
        of device: DeviceID, from start: UInt64, _ operations: [Data]
    ) async throws -> ObjectName {
        let positions = start...(start + UInt64(operations.count) - 1)
        let content = LogSegment.encode(
            graph: graph, device: device, positions: positions, operations: operations)
        var tagger = keys.segmentTagger
        tagger.update(content)
        let name = ObjectName.segment(
            device: device, positions: positions, tag: tagger.tagPrefix)
        try await store.put(key(name), .data(keys.seal(content, as: name)))
        return name
    }
}

@Suite(.removingGraphs) struct RemoteSegmentsTests {
    let store = InMemoryObjectStore(pageSize: 2)
    let remote: RemoteGraph
    let cache = temporaryGraphDirectory("cache")

    init() throws {
        remote = RemoteGraph(
            store: store, prefix: "", keys: testKeys(),
            retries: RetryPolicy(attempts: 3) { _ in })
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
    }

    func bytes(_ reading: RemoteGraph.SegmentReading) throws -> Data? {
        guard case .opened(let content) = reading else { return nil }
        let source = content.source()
        return try source.read(0..<source.count)
    }

    @Test func listing() async throws {
        let first = try await remote.putSegment(1, from: 1, [testOperation(1, 1)])
        let merged = try await remote.putSegment(1, from: 1, (1...12).map { try testOperation(1, $0) })
        let last = try await remote.putSegment(1, from: 10, [testOperation(1, 10)])
        try await remote.putSegment(2, from: 1, [testOperation(2, 1)])
        let zero = "ops/v1/\(testDevice(1).hex)/\(String(repeating: "0", count: 19))9-"
            + "\(String(repeating: "0", count: 20))-\(String(repeating: "a", count: 32)).seg"
        try await store.put(remote.root + zero, .data(Data()))

        let all = try await remote.segments(of: testDevice(1), above: 0)
        #expect(all.segments.map(\.name) == [first, last, merged])
        #expect(all.otherNames == [zero])
        let above = try await remote.segments(of: testDevice(1), above: 9)
        #expect(above.segments.map(\.name) == [last, merged])
        #expect(above.otherNames == [])
        #expect(try await remote.segments(of: testDevice(1), above: 12).segments.isEmpty)
    }

    @Test(arguments: [100, RemoteGraph.partSize]) func fetching(partSize: Int64) async throws {
        try await remote.putSegment(1, from: 1, (1...40).map { try testOperation(1, $0) })
        let segment = try #require(
            await remote.segments(of: testDevice(1), above: 0).segments.first)
        func fetch() async throws -> RemoteGraph.SegmentReading {
            try await remote.fetch(segment, cache: cache, partSize: partSize)
        }
        let content = try #require(try bytes(try await fetch()))
        #expect(try LogSegment.read(
            ByteSource(content), graph: testGraph, device: testDevice(1), positions: 1...40)
            == .valid)

        // Written again, as a retried upload does, in another envelope.
        try await store.put(
            remote.key(segment.name), .data(remote.keys.seal(content, as: segment.name)))
        #expect(try bytes(try await fetch()) == content)

        if partSize < segment.size {
            // An interruption costs one part.
            let before = await store.requestCounts[.get] ?? 0
            await store.inject(.init(.get))
            let now = try #require(
                await remote.segments(of: testDevice(1), above: 0).segments.first)
            #expect(try bytes(try await remote.fetch(
                now, cache: cache, partSize: partSize)) == content)
            let parts = Int((now.size + partSize - 1) / partSize)
            #expect(await store.requestCounts[.get] == before + parts + 1)
        }
        #expect(try FileManager.default.contentsOfDirectory(atPath: cache.path).isEmpty)

        var damaged = try #require(await store.object(remote.key(segment.name)))
        damaged[damaged.count - 1] ^= 1
        try await store.put(remote.key(segment.name), .data(damaged))
        guard case .junk = try await fetch() else {
            Issue.record("a damaged segment was opened")
            return
        }
        try await store.delete(remote.key(segment.name))
        guard case .absent = try await fetch() else {
            Issue.record("a segment that is gone was opened")
            return
        }
    }

    /// Every chunk opens, so only the comparison with the name at the end finds it.
    @Test(arguments: [100, RemoteGraph.partSize])
    func contentOfAnotherName(partSize: Int64) async throws {
        let content = LogSegment.encode(
            graph: testGraph, device: testDevice(1), positions: 1...40,
            operations: try (1...40).map { try testOperation(1, $0) })
        let name = ObjectName.segment(
            device: testDevice(1), positions: 1...40,
            tag: TagPrefix(uncheckedBytes: Data(repeating: 7, count: 16)))
        try await store.put(
            remote.key(name), .data(sealWithoutCheck(content, as: name, keys: testKeys())))
        let segment = try #require(await remote.segments(of: testDevice(1)).segments.first)
        #expect(segment.size > 100)
        let reading = try await remote.fetch(segment, cache: cache, partSize: partSize)
        guard case .junk(.contentDoesNotMatchName) = reading else {
            Issue.record("it was taken for \(reading)")
            return
        }
        #expect(try FileManager.default.contentsOfDirectory(atPath: cache.path).isEmpty)
    }

    /// The name of a large segment is made from a first look at its file. Nothing may be sent if
    /// the file is another one at the second look.
    @Test func fileThatChangesAfterItsNameWasMade() async throws {
        let file = cache.appending(path: "plaintext")
        let content = Data(repeating: 1, count: 200_000)
        var tagger = testKeys().segmentTagger
        tagger.update(content)
        let name = ObjectName.segment(
            device: testDevice(1), positions: 1...1, tag: tagger.tagPrefix)
        for changed in [content.dropLast() + [2], content.dropLast(), content + [1]] {
            try changed.write(to: file)
            await #expect(throws: SealingError.contentChanged) {
                try await remote.putSealed(file, as: name, cache: cache)
            }
        }
        #expect(await store.requestCounts == [:])
        #expect(try FileManager.default.contentsOfDirectory(atPath: cache.path) == ["plaintext"])
        try content.write(to: file)
        try await remote.putSealed(file, as: name, cache: cache)
        let object = try #require(await store.object(remote.key(name)))
        #expect(try testKeys().open(object, as: name) == content)
    }
}
