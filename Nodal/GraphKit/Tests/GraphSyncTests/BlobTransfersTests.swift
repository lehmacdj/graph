import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore
@testable import GraphSync

@Suite struct BlobTransfersTests {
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

    func makeStore(_ now: @escaping @Sendable () -> Int64 = { 1_760_000_000_000 }) throws -> LogStore {
        try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph,
            options: LogStore.Options(now: now))
    }

    func key(_ hash: ContentHash) -> String { remote.key(.blob(testKeys().blobTag(hash))) }

    /// A blob in the bucket.
    func upload(_ content: Data) async throws -> ContentHash {
        let hash = ContentHash(of: content)
        let name = ObjectName.blob(testKeys().blobTag(hash))
        try await bucket.put(remote.key(name), .data(try testKeys().seal(content, as: name)))
        return hash
    }

    /// More than one part of the download.
    static let large = Data((0..<9_000_000).map { UInt8(truncatingIfNeeded: $0 &* 31 >> 7) })

    @Test(arguments: [Data(), Data(repeating: 3, count: 2_000), large])
    func downloadsWhatIsWanted(content: Data) async throws {
        let store = try makeStore()
        let hash = try await upload(content)
        try await store.want(hash)
        #expect(try await store.want(for: hash)?.reasons == .client)
        let transfers = BlobTransfers(remote: remote, store: store, cache: cache)
        #expect(try await transfers.serveWants() == nil)
        #expect(try store.blobs.read(hash) == content)
        #expect(try await store.wants() == [])
        #expect(try await store.want(for: hash) == nil)
    }

    /// Clients first, the newest of them first, and then pins, oldest first.
    @Test func order() async throws {
        let time = Mutex(Int64(0))
        let store = try makeStore { time.withLock { $0 += 1; return $0 } }
        let hashes = (0..<5).map { ContentHash(of: Data([$0])) }
        for hash in hashes { try await store.want(hash) }
        try await store.run(
            "UPDATE blob_want SET pinned = 2 WHERE hash IN (SELECT hash FROM blob_want "
                + "ORDER BY wanted_at LIMIT 2)")
        #expect(try await store.wants().map(\.hash)
            == [hashes[4], hashes[3], hashes[2], hashes[0], hashes[1]])
    }

    @Test func keepsPins() async throws {
        let store = try makeStore()
        let hash = try await upload(Data(repeating: 1, count: 2_000))
        try await store.want(hash)
        try await store.run("UPDATE blob_want SET pinned = pinned | 1")
        _ = try await BlobTransfers(remote: remote, store: store, cache: cache).serveWants()
        #expect(try await store.want(for: hash)?.reasons == .pinned)
        #expect(try await store.wants() == [])
    }

    @Test func retriesLater() async throws {
        let store = try makeStore()
        let content = Data(repeating: 1, count: 2_000)
        let hash = ContentHash(of: content)
        try await store.want(hash)
        let start = ContinuousClock.now
        let seconds = Mutex(0)
        let transfers = BlobTransfers(remote: remote, store: store, cache: cache) {
            start + .seconds(seconds.withLock { $0 })
        }
        #expect(try await transfers.serveWants() == start + .seconds(30))
        #expect(try await store.want(for: hash)?.error?.contains("blob-not-in-remote") == true)
        // Not before that, and then after twice the time.
        #expect(try await transfers.serveWants() == start + .seconds(30))
        #expect(try await store.want(for: hash)?.attempts == 1)
        seconds.withLock { $0 = 30 }
        #expect(try await transfers.serveWants() == start + .seconds(90))
        // A client that asks again doesn't wait.
        _ = try await upload(content)
        try await store.want(hash)
        #expect(try await transfers.serveWants() == nil)
        #expect(store.blobs.contains(hash))
    }

    @Test func damagedObjects() async throws {
        let store = try makeStore()
        let hash = try await upload(Data(repeating: 1, count: 2_000))
        var object = try #require(await bucket.object(key(hash)))
        object[object.count - 5] ^= 1
        try await bucket.put(key(hash), .data(object))
        try await store.want(hash)
        let transfers = BlobTransfers(remote: remote, store: store, cache: cache)
        #expect(try await transfers.serveWants() != nil)
        #expect(try await store.want(for: hash)?.error?.contains("blob-damaged") == true)
        #expect(await bucket.requestCounts[.get] == 2)
        #expect(!store.blobs.contains(hash))
        // Nothing is left of the attempts.
        let files = FileManager.default.enumerator(atPath: store.blobs.root.path)
        #expect(files?.allObjects.contains { "\($0)".contains(".tmp-") } == false)
    }

    @Test func replacesADamagedFile() async throws {
        let store = try makeStore()
        let content = Data(repeating: 1, count: 2_000)
        let hash = try await upload(content)
        _ = try store.blobs.store(content)
        try Data("damaged".utf8).write(to: store.blobs.url(for: hash))
        try await store.want(hash)
        _ = try await BlobTransfers(remote: remote, store: store, cache: cache).serveWants()
        #expect(try store.blobs.read(hash) == content)
    }

    @Test func uploadsWhatTheBucketLacks() async throws {
        let store = try makeStore()
        var contents: [DataContent] = []
        // The first version is replaced, and only the log names it.
        for byte in UInt8(1)...3 {
            contents.append(try store.content(Data(repeating: byte, count: 2_000)))
        }
        let node = try await store.write { [contents] in
            let node = try $0.createNode()
            try $0.setData(contents[0], of: node, replacing: SeenVersions(tags: []))
            return node
        }
        try await store.write { [contents] in
            try $0.setData(contents[1], of: node)
            try $0.setData(contents[2], of: try $0.createNode(), replacing: SeenVersions(tags: []))
        }
        let unused = try store.content(Data(repeating: 9, count: 2_000))
        _ = try await upload(Data(repeating: 2, count: 2_000))
        let transfers = BlobTransfers(remote: remote, store: store, cache: cache)
        // A damaged change doesn't hold up the others.
        try await store.write { _ = try $0.createNode() }
        try await store.run("UPDATE change SET bytes = zeroblob(length) WHERE n = 3")
        let repaired = try await transfers.repairBucket()
        #expect(repaired.uploaded == 2)
        #expect(repaired.damaged.count == 1)
        for content in contents { #expect(await bucket.object(key(content.hash!)) != nil) }
        #expect(await bucket.object(key(unused.hash!)) == nil)
        #expect(try await transfers.repairBucket().uploaded == 0)
        #expect(await bucket.requestCounts[.head] == nil)
    }

    /// A file that can't be read doesn't hold up the others.
    @Test func goesOnAfterAnUnreadableFile() async throws {
        let store = try makeStore()
        let contents = try [1, 2].map { try store.content(Data(repeating: $0, count: 2_000)) }
        for content in contents {
            try await store.write {
                try $0.setData(content, of: try $0.createNode(), replacing: SeenVersions(tags: []))
            }
        }
        let first = contents.map { $0.hash! }.min()!
        let path = store.blobs.url(for: first).path
        try FileManager.default.setAttributes([.posixPermissions: 0], ofItemAtPath: path)
        let transfers = BlobTransfers(remote: remote, store: store, cache: cache)
        await #expect(throws: GraphStoreError.self) { try await transfers.repairBucket() }
        #expect(await bucket.keys.count == 1)
        try FileManager.default.setAttributes([.posixPermissions: 0o644], ofItemAtPath: path)
        #expect(try await transfers.repairBucket().uploaded == 1)
    }
}

extension LogStore {
    func run(_ sql: String) throws { try db.execute(sql) }
}
