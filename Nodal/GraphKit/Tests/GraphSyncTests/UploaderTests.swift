import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

@Suite struct UploaderTests {
    let bucket = InMemoryObjectStore()
    let cache = temporaryGraphDirectory("cache")

    init() throws {
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
    }

    var remote: RemoteGraph {
        RemoteGraph(
            store: bucket, prefix: "", keys: testKeys(),
            retries: RetryPolicy(attempts: 3) { _ in })
    }

    func makeStore() throws -> LogStore {
        try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph,
            options: LogStore.Options(now: { 1_760_000_000_000 }))
    }

    /// Uploads every change of the device, and gives the positions of the
    /// segments.
    @discardableResult
    func upload(
        _ store: LogStore, to remote: RemoteGraph? = nil, without unreadable: Set<ContentHash> = []
    ) async throws -> [ClosedRange<UInt64>] {
        let uploader = Uploader(remote: remote ?? self.remote, store: store, cache: cache)
        let file = temporaryGraphDirectory("segment")
        try FileManager.default.createDirectory(
            at: file.deletingLastPathComponent(), withIntermediateDirectories: true)
        var positions: [ClosedRange<UInt64>] = []
        var last: Int64 = 0
        while let segment = try await store.nextSegment(
            after: last, at: (positions.last?.upperBound ?? 0) + 1, without: unreadable,
            file: file
        ).segment {
            positions.append(try await uploader.upload(segment).positions)
            last = segment.changes.last!
        }
        return positions
    }

    /// Reads every segment of the device from the bucket.
    func download(
        _ device: DeviceID, from remote: RemoteGraph? = nil, into store: LogStore
    ) async throws {
        let remote = remote ?? self.remote
        for segment in try await remote.segments(of: device, above: 0).segments {
            guard case .opened(let content) = try await remote.fetch(segment, cache: cache) else {
                Issue.record("\(segment.name.path) was not opened")
                continue
            }
            let verdict = try await store.receive(
                segment: content.source(), of: device, positions: segment.positions,
                tag: segment.tag)
            #expect(verdict == .valid(lists: []))
        }
    }

    /// The large change goes alone, through a file.
    @Test func uploadsChangesAndTheirBlobs() async throws {
        let (a, b) = (try makeStore(), try makeStore())
        let blob = try a.content(Data(repeating: 1, count: 3_000))
        for _ in 0..<2 {
            try await a.write { try $0.setData(blob, of: try $0.createNode()) }
        }
        try await a.write { change in
            for _ in 0..<3 {
                let data = DataContent.inline(Data(repeating: 9, count: 2 * 1_024 * 1_024))
                try change.setData(data, of: try change.createNode())
            }
        }
        try await a.write { _ = try $0.createNode() }
        #expect(try await upload(a) == [1...2, 3...3, 4...4])
        #expect(await bucket.object(remote.key(.blob(testKeys().blobTag(blob.hash!)))) != nil)
        #expect(try FileManager.default.contentsOfDirectory(atPath: cache.path).isEmpty)

        try await download(try await a.deviceID(), into: b)
        #expect(try await a.nodes().count == 7)
        #expect(try await b.nodes() == a.nodes())

        // The same upload again, as after a crash, leaves the same names.
        let keys = await bucket.keys
        try await upload(a)
        #expect(await bucket.keys == keys)
    }

    /// Requests fail with an unclear outcome, and the upload goes on.
    @Test func retriesUnclearWrites() async throws {
        let store = try makeStore()
        try await store.write { _ = try $0.createNode() }
        await bucket.inject(.init(.put, afterApplying: true))
        #expect(try await upload(store) == [1...1])
        #expect(await bucket.keys.count == 1)
    }

    /// Only the change that needs an unreadable file waits.
    @Test func unreadableFiles() async throws {
        let store = try makeStore()
        let contents = try [1, 2].map { try store.content(Data(repeating: $0, count: 2_000)) }
        for content in contents {
            try await store.write { try $0.setData(content, of: try $0.createNode()) }
        }
        let path = store.blobs.url(for: contents[0].hash!).path
        try FileManager.default.setAttributes([.posixPermissions: 0], ofItemAtPath: path)
        let blocked = try await #require(throws: Uploader.UploadBlocked.self) {
            try await upload(store)
        }
        #expect(blocked.blob == contents[0].hash)
        #expect(blocked.reason.contains(path))
        #expect(try await upload(store, without: [blocked.blob]) == [1...1])
        #expect(await bucket.object(remote.key(.blob(testKeys().blobTag(contents[1].hash!)))) != nil)
        try FileManager.default.setAttributes([.posixPermissions: 0o644], ofItemAtPath: path)
        #expect(try await upload(store) == [1...2])
    }

    /// One notice for all, also for changes of other devices, until the bucket
    /// has the files.
    @Test func missingFiles() async throws {
        let store = try makeStore()
        let contents = try (1...3).map { try store.content(Data(repeating: $0, count: 2_000)) }
        var nodes: [NodeID] = []
        for content in contents {
            nodes.append(try await store.write {
                let node = try $0.createNode()
                try $0.setData(content, of: node)
                return node
            })
            try FileManager.default.removeItem(at: store.blobs.url(for: content.hash!))
        }
        try await store.run("UPDATE meta SET value = randomblob(16) WHERE key = 'device_id'")
        let uploader = Uploader(remote: remote, store: store, cache: cache)
        let file = temporaryGraphDirectory("segment")
        let segment = try #require(try await store.nextSegment(at: 1, file: file).segment)
        for (count, blobs) in [(1, 0..<1), (3, 1..<3)] {
            var part = segment
            part.blobs = Set(contents[blobs].map { $0.hash! })
            _ = try await uploader.upload(part)
            let notices = try await store.notices()
            #expect(notices.count == 1)
            #expect(notices[0].hasPrefix("file missing: "))
            #expect(notices[0].contains(count == 1 ? "a file" : "3 files"))
            for node in nodes[..<count] { #expect(notices[0].contains("@\(node.text)")) }
        }
        for content in contents {
            let name = ObjectName.blob(testKeys().blobTag(content.hash!))
            try await bucket.put(remote.key(name), .data(Data()))
        }
        try await uploader.checkMissingFiles()
        #expect(try await store.notices() == [])
    }

    /// What the engine can't write itself is no reason to delete a blob.
    @Test func missingCacheFolder() async throws {
        let store = try makeStore()
        let content = try store.content(Data(repeating: 1, count: 2_000))
        try await store.write { try $0.setData(content, of: try $0.createNode()) }
        try FileManager.default.removeItem(at: cache)
        await #expect(throws: GraphStoreError.self) { try await upload(store) }
        #expect(try await store.notices() == [])
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
        #expect(try await upload(store) == [1...1])
    }
}
