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
            options: .test(now: now))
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

    /// A device that keeps every file has those of replaced versions too, and of the
    /// changes that come later.
    @Test func keepsAllFiles() async throws {
        let front = HookedStore(bucket), clock = TimeBox()
        let a = try await TestDevice(front, clock), b = try await TestDevice(front, clock)
        let contents = try (1...4).map { try a.store.content(Data(repeating: $0, count: 2_000)) }
        let hashes = contents.map { $0.hash! }
        func write(_ content: DataContent, of node: NodeID? = nil) async throws -> NodeID {
            try await a.store.write {
                let node = try node ?? $0.createNode()
                try $0.setData(content, of: node)
                return node
            }
        }
        func sync() async throws {
            for device in [a, b] { #expect(try await device.engine.completeCycle().error == nil) }
        }
        let node = try await write(contents[0])
        _ = try await write(contents[1], of: node)
        _ = try await write(contents[2])
        try await sync()
        #expect(try await b.engine.serveWants() == nil)
        #expect(!hashes.contains(where: b.store.blobs.contains))

        var expected = FilesToDownload()
        expected.all = .init(files: 3, bytes: 6_000)
        expected.replaced = .init(files: 1, bytes: 2_000)
        #expect(try await b.store.filesToDownload() == expected)
        #expect(try await a.store.filesToDownload() == FilesToDownload())

        // One of them is wanted by a client too.
        try await b.store.want(hashes[2])
        try await b.store.keepAllFiles(true)
        #expect(try await b.engine.serveWants() == nil)
        #expect(hashes.prefix(3).allSatisfy(b.store.blobs.contains))
        #expect(try await b.store.want(for: hashes[2])?.reasons == .pinnedByAll)
        #expect(try await b.store.wants() == [])

        _ = try await write(contents[3])
        try await sync()
        #expect(try await b.engine.serveWants() == nil)
        #expect(b.store.blobs.contains(hashes[3]))

        // Turned off, it deletes no file and fetches no more.
        try await b.store.run("UPDATE blob_want SET pinned = 3 WHERE hash = x'\(hashes[0].hex)'")
        try await b.store.keepAllFiles(false)
        #expect(hashes.allSatisfy(b.store.blobs.contains))
        #expect(try await b.store.want(for: hashes[0])?.reasons == .pinned)
        #expect(try await b.store.want(for: hashes[1]) == nil)
        _ = try await write(try a.store.content(Data(repeating: 9, count: 2_000)))
        try await sync()
        #expect(try await b.engine.serveWants() == nil)
        #expect(try await b.store.filesToDownload().all.files == 1)

        // And turned on again, it takes what came meanwhile.
        try await b.store.keepAllFiles(true)
        #expect(try await b.engine.serveWants() == nil)
        #expect(try await b.store.filesToDownload() == FilesToDownload())
    }

    /// The engine must notice it if the setting was off only for a moment.
    @Test func allFilesOffAndOn() async throws {
        let front = HookedStore(bucket), clock = TimeBox()
        let a = try await TestDevice(front, clock), b = try await TestDevice(front, clock)
        let contents = try (1...6).map { try a.store.content(Data(repeating: $0, count: 2_000)) }
        try await a.store.write { transaction in
            for content in contents {
                try transaction.setData(content, of: try transaction.createNode())
            }
        }
        for device in [a, b] { #expect(try await device.engine.completeCycle().error == nil) }
        try await b.store.keepAllFiles(true)
        let store = b.store
        let count = Shared(0)
        front.after { request, _ in
            guard request == .head else { return }
            count.change { $0 += 1 }
            if count.value == 2 {
                try await store.keepAllFiles(false)
                try await store.keepAllFiles(true)
            }
        }
        #expect(try await b.engine.serveWants() == nil)
        #expect(contents.allSatisfy { store.blobs.contains($0.hash!) })
        // Also between two passes of an engine that found all of them there.
        let transfers = BlobTransfers(
            remote: remote, store: store,
            cache: FileManager.default.temporaryDirectory.appending(path: UUID().uuidString))
        #expect(try await transfers.serveWants() == nil)
        try await store.keepAllFiles(false)
        try FileManager.default.removeItem(at: store.blobs.url(for: contents[1].hash!))
        try await store.keepAllFiles(true)
        _ = try await transfers.serveWants()
        #expect(try await store.want(for: contents[1].hash!)?.reasons == .pinnedByAll)
        #expect(try await b.engine.serveWants() == nil)
        #expect(store.blobs.contains(contents[1].hash!))
        // And of the engine that added them.
        try await store.keepAllFiles(false)
        try FileManager.default.removeItem(at: store.blobs.url(for: contents[0].hash!))
        try await store.keepAllFiles(true)
        #expect(try await b.engine.serveWants() == nil)
        #expect(store.blobs.contains(contents[0].hash!))
    }

    /// What a client asks for while many files are fetched comes next.
    @Test func clientsBeforeAllFiles() async throws {
        let front = HookedStore(bucket), clock = TimeBox()
        let a = try await TestDevice(front, clock), b = try await TestDevice(front, clock)
        let contents = try (1...6).map { try a.store.content(Data(repeating: $0, count: 2_000)) }
        try await a.store.write { transaction in
            for content in contents {
                try transaction.setData(content, of: try transaction.createNode())
            }
        }
        for device in [a, b] { #expect(try await device.engine.completeCycle().error == nil) }
        try await b.store.keepAllFiles(true)
        let store = b.store
        // They come in this order otherwise, as all are pinned at once.
        let hashes = contents.compactMap(\.hash).sorted { $0.hex < $1.hex }
        let order = Shared<[ContentHash]>([])
        front.after { request, key in
            guard request == .head,
                let hash = hashes.first(where: { self.key($0) == key })
            else { return }
            order.change { $0.append(hash) }
            if order.value.count == 1 { try await store.want(hashes[5]) }
        }
        #expect(try await b.engine.serveWants() == nil)
        #expect(order.value == [hashes[0], hashes[5]] + hashes[1...4])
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
        #expect(try await store.missingFiles() == [hash])
        #expect(try await store.notices().contains { $0.contains("(file-missing)") })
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
        let error = try #require(try await store.want(for: hash)?.error)
        for part in ["blob-damaged", key(hash), "delete it in the bucket", "on every device"] {
            #expect(error.contains(part))
        }
        #expect(await bucket.requestCounts[.get] == 2)
        #expect(!store.blobs.contains(hash))
        // Nothing is left of the attempts.
        let files = FileManager.default.enumerator(atPath: store.blobs.root.path)
        #expect(files?.allObjects.contains { "\($0)".contains(".tmp-") } == false)
    }

    /// Somebody is to be told of a failure, and not of a stop.
    @Test func stoppedDownload() async throws {
        let store = try makeStore()
        let hash = try await upload(Data(repeating: 1, count: 2_000))
        try await store.want(hash)
        await bucket.inject(.init(.head, error: CancellationError()))
        let transfers = BlobTransfers(remote: remote, store: store, cache: cache)
        await #expect(throws: CancellationError.self) { try await transfers.serveWants() }
        #expect(try await store.want(for: hash)?.error == nil)
        #expect(try await store.want(for: hash)?.attempts == 0)
        #expect(try await transfers.serveWants() == nil)
    }

    /// An object that changes again and again ends the attempt.
    @Test func replacedDuringEveryDownload() async throws {
        let store = try makeStore()
        let content = Data(repeating: 1, count: 2_000)
        let hash = try await upload(content)
        let replacing = ReplacingStore(bucket: bucket) {
            _ = try await self.upload(content)
        }
        try await store.want(hash)
        let transfers = BlobTransfers(
            remote: RemoteGraph(
                store: replacing, prefix: "", keys: testKeys(),
                retries: RetryPolicy(attempts: 3) { _ in }),
            store: store, cache: cache)
        #expect(try await transfers.serveWants() != nil)
        #expect(try await store.want(for: hash)?.error?.contains("again and again") == true)
        #expect(await bucket.requestCounts[.head] == 3)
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

    /// A wanted file that is there counts only once its name is durable.
    @Test func flushesAFileThatIsThere() async throws {
        let store = try makeStore()
        let content = Data(repeating: 1, count: 2_000)
        let hash = ContentHash(of: content)
        _ = try store.blobs.store(content)
        let folder = store.blobs.url(for: hash).deletingLastPathComponent().path
        try await store.want(hash)
        let transfers = BlobTransfers(remote: remote, store: store, cache: cache)
        #expect(chmod(folder, 0o300) == 0)
        _ = try await transfers.serveWants()
        #expect(chmod(folder, 0o755) == 0)
        #expect(try await store.want(for: hash)?.error != nil)
    }

    /// A file that changes each time between the look at it and its sealing
    /// counts as absent, so that it doesn't hold back the changes that name it.
    @Test func changesWhileItIsSealed() async throws {
        let store = try makeStore()
        let hash = try #require(try store.content(Data(repeating: 1, count: 2_000)).hash)
        try Data(repeating: 2, count: 2_000).write(to: store.blobs.url(for: hash))
        let looks = Shared(0)
        #expect(try await !remote.upload(hash, from: store.blobs, cache: cache) { _ in
            looks.change { $0 += 1 }
            return true
        })
        #expect(looks.value == 2)
        #expect(await bucket.keys == [])
    }
}

/// Runs `before` before each read of a part.
private struct ReplacingStore: ObjectStore {
    let bucket: InMemoryObjectStore
    let before: @Sendable () async throws -> Void

    func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable () -> Void
    ) async throws -> WriteResult { try await bucket.put(key, content, if: condition) }
    func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult {
        try await bucket.get(key, unless: known, limit: limit)
    }
    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        try await before()
        return try await bucket.get(key, range: range, of: etag)
    }
    func head(_ key: String) async throws -> ObjectInfo? { try await bucket.head(key) }
    func delete(_ key: String) async throws { try await bucket.delete(key) }
    func list(
        prefix: String, delimiter: String?, startAfter: String?, continuationToken: String?,
        maxKeys: Int?
    ) async throws -> ListPage {
        try await bucket.list(
            prefix: prefix, delimiter: delimiter, startAfter: startAfter,
            continuationToken: continuationToken, maxKeys: maxKeys)
    }
}

extension LogStore {
    func run(_ sql: String) throws { try db.execute(sql) }
}
