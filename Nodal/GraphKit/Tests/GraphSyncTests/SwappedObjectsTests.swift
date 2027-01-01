import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// Somebody who has the bucket's credential, but not the graph's key, can still put one valid object
/// in the place of another. Readers refuse it like a damaged one.
@Suite(.removingGraphs) struct SwappedObjectsTests {
    let bucket = InMemoryObjectStore()
    let cache = temporaryGraphDirectory("cache")
    let remote: RemoteGraph
    /// Another graph in the same bucket. It has the same key, which no two graphs should have, so
    /// that only the graph's id tells its objects apart.
    let other: RemoteGraph
    let store: LogStore
    let discovery: Discovery

    init() throws {
        let graph = { [bucket] in
            RemoteGraph(
                store: bucket, prefix: "p", keys: testKeys($0),
                retries: RetryPolicy(attempts: 2) { _ in })
        }
        (remote, other) = (graph(testGraph), graph(targetGraph))
        store = try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph, options: .test())
        discovery = Discovery(remote: remote, store: store, options: testOptions(TimeBox()))
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
    }

    func swap(_ one: ObjectName, _ two: ObjectName) async throws {
        let first = try #require(await bucket.object(remote.key(one)))
        try await bucket.put(
            remote.key(one), .data(#require(await bucket.object(remote.key(two)))))
        try await bucket.put(remote.key(two), .data(first))
    }

    /// Copies an object from the other graph's folder.
    func copy(_ name: ObjectName, to place: ObjectName) async throws {
        try await bucket.put(
            remote.key(place), .data(#require(await bucket.object(other.key(name)))))
    }

    func notices(_ kind: NoticeKind) async throws -> [String] {
        try await store.notices().filter { $0.hasPrefix(kind.rawValue + ": ") }
    }

    /// Each object has a notice with the reason and the code, and no change of them is applied.
    func expectRefused(
        _ segments: [ObjectName], of changes: [Data], _ reason: String
    ) async throws {
        for (name, partSize) in segments.flatMap({ [($0, Int64(100)), ($0, 1 << 20)] }) {
            let size = try #require(await bucket.object(remote.key(name))).count
            let segment = try #require(
                await remote.segments(of: nil).segments.first { $0.name == name })
            #expect(segment.size == size)
            guard case .junk(let junk) = try await remote.fetch(
                segment, cache: cache, partSize: partSize)
            else {
                Issue.record("\(name.path) was opened")
                continue
            }
            #expect(junk.description.contains(reason))
        }
        for _ in 0..<2 { _ = try await discovery.run() }
        let notices = try await notices(.invalidSegment)
        #expect(notices.count == segments.count)
        for name in segments {
            #expect(notices.contains {
                $0.contains("\(remote.key(name)) can't be used: ") && $0.contains(reason)
                    && $0.hasSuffix("(invalid-segment)")
            })
        }
        for change in changes {
            let id = try #require(try LogOperation.read(ByteSource(change)).id)
            #expect(try await store.change(id) == nil)
        }
    }

    /// In one log, and in those of two devices.
    @Test(arguments: [UInt8(1), 2]) func segments(secondDevice: UInt8) async throws {
        let changes = [try testOperation(1, 1), try testOperation(secondDevice, 2)]
        let one = try await remote.putSegment(1, from: 1, [changes[0]])
        let two = try await remote.putSegment(secondDevice, from: 2, [changes[1]])
        try await swap(one, two)
        try await expectRefused([one, two], of: changes, "belongs under another name")
    }

    /// In the place of the same segment of this graph, and under its own name.
    @Test func segmentOfAnotherGraph() async throws {
        let change = try testOperation(1, 1)
        let own = try await remote.putSegment(1, from: 1, [change])
        let foreign = try await other.putSegment(1, from: 1, [change])
        #expect(own != foreign)
        for place in [own, foreign] { try await copy(foreign, to: place) }
        try await expectRefused([own, foreign], of: [change], "encrypted with another key")
    }

    func expectRefused(statusesOf devices: [UInt8], _ reason: String) async throws {
        for _ in 0..<2 { _ = try await discovery.run() }
        let notices = try await notices(.invalidDeviceStatus)
        #expect(notices.count == devices.count)
        for device in devices.map(testDevice) {
            #expect(notices.contains {
                $0.contains(device.hex) && $0.contains(reason)
                    && $0.hasSuffix("(invalid-device-status)")
            })
            #expect(try await !store.devices().contains { $0.device == device && $0.count > 0 })
        }
    }

    @Test func statuses() async throws {
        for device in 1...2 {
            _ = try await remote.write(testStatus(UInt8(device), count: 4), over: nil)
        }
        _ = try await remote.addToDirectory([testDevice(1), testDevice(2)])
        try await swap(.status(testDevice(1)), .status(testDevice(2)))
        try await expectRefused(statusesOf: [1, 2], "belongs under another name")
    }

    @Test func statusOfAnotherGraph() async throws {
        let status = DeviceStatus(
            graph: targetGraph, device: testDevice(1), count: 4, lastIDs: [], name: "Mac",
            program: "test")
        _ = try await other.write(status, over: nil)
        _ = try await remote.addToDirectory([testDevice(1)])
        try await copy(.status(testDevice(1)), to: .status(testDevice(1)))
        try await expectRefused(statusesOf: [1], "encrypted with another key")
    }

    /// A graph has only one directory, so it can only be another graph's. That isn't junk: the
    /// engine stops, and leaves it there.
    @Test func directoryOfAnotherGraph() async throws {
        _ = try await remote.addToDirectory([testDevice(1)])
        _ = try await other.addToDirectory([testDevice(1)])
        try await copy(.directory, to: .directory)
        let object = await bucket.object(remote.key(.directory))
        let error = WrongGraphKey(
            object: remote.key(.directory), found: other.keys.id, expected: remote.keys.id)
        await #expect(throws: error) { try await remote.directory() }
        await #expect(throws: error) { try await discovery.run() }
        #expect(await bucket.object(remote.key(.directory)) == object)
    }

    func upload(_ content: Data, to graph: RemoteGraph) async throws -> ObjectName {
        let name = ObjectName.blob(graph.keys.blobTag(ContentHash(of: content)))
        try await bucket.put(graph.key(name), .data(graph.keys.seal(content, as: name)))
        return name
    }

    func expectRefused(blobsOf contents: [Data], _ reason: String) async throws {
        let transfers = BlobTransfers(remote: remote, store: store, cache: cache)
        for content in contents {
            let hash = ContentHash(of: content)
            try await store.want(hash)
            #expect(try await transfers.serveWants() != nil)
            let error = try #require(try await store.want(for: hash)?.error)
            #expect(error.contains(reason) && error.hasSuffix("(blob-damaged)"))
            #expect(!store.blobs.contains(hash))
        }
    }

    /// Downloaded in one request, and in parts.
    @Test(arguments: [2_000, 5_000_000]) func blobs(size: Int) async throws {
        let contents = [Data(repeating: 1, count: size), Data(repeating: 2, count: size)]
        let one = try await upload(contents[0], to: remote)
        try await swap(one, try await upload(contents[1], to: remote))
        try await expectRefused(blobsOf: contents, "belongs under another name")
    }

    @Test(arguments: [2_000, 5_000_000]) func blobOfAnotherGraph(size: Int) async throws {
        let content = Data(repeating: 1, count: size)
        let own = try await upload(content, to: remote)
        try await copy(try await upload(content, to: other), to: own)
        try await expectRefused(blobsOf: [content], "encrypted with another key")
    }
}
