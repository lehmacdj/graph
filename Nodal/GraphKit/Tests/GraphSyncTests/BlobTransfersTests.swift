import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import ObjectStoreTesting
import Synchronization
import Testing
import VectorBytes
@testable import GraphLogStore
@testable import GraphSync

@Suite(.removingGraphs) struct BlobTransfersTests {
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
        var options = LogStore.Options.test(now: now)
        // All tests together can leave so little of a small disk that an engine keeps it free.
        options.availableSpace = { _ in 1 << 40 }
        return try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph, options: options)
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
    static let large = Data((0..<9_000_000).map { UInt8(truncatingIfNeeded: ($0 &* 31) >> 7) })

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
        try await store.run("UPDATE blob_want SET pinned = pinned | 2")
        _ = try await BlobTransfers(remote: remote, store: store, cache: cache).serveWants()
        #expect(try await store.want(for: hash)?.reasons == .pinnedByAll)
        #expect(try await store.wants() == [])
    }

    /// The next one of the same process, which can be of the same engine after a problem.
    @Test func nextEngineReadsNoChangeAgain() async throws {
        let store = try makeStore(), pinned = PinnedFilesMemory()
        try await store.keepAllFiles(true)
        for byte in 1...30 as ClosedRange<UInt8> {
            try await store.write {
                try $0.setData(store.content(Data(repeating: byte, count: 2_000)), of: $0.createNode())
            }
        }
        func steps() async throws -> Int {
            let before = await store.stepsRun()
            let transfers = BlobTransfers(
                remote: remote, store: store, cache: cache, pinnedFiles: pinned)
            #expect(try await transfers.serveWants() == nil)
            return await store.stepsRun() - before
        }
        _ = try await steps()
        let second = try await steps()
        pinned[store] = PinnedFiles()
        #expect(try await steps() > second + 200)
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

        // Turned off, it deletes no file, fetches no more, and leaves what a client wants.
        try await b.store.want(hashes[0])
        try await b.store.keepAllFiles(false)
        #expect(hashes.allSatisfy(b.store.blobs.contains))
        #expect(try await b.store.want(for: hashes[0])?.reasons == .client)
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
            guard request == .get else { return }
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

    /// Files that had arrived and disappeared come again when an engine starts, and when the
    /// setting is turned on although it is on.
    @Test(arguments: [false, true]) func fetchesAgainWhatDisappeared(turnsOn: Bool) async throws {
        let store = try makeStore()
        let contents = (1...3).map { Data(repeating: $0, count: 2_000) }
        for content in contents {
            let hash = try await upload(content)
            try await store.write {
                try $0.setData(
                    .content(hash: hash, size: 2_000, inline: nil), of: try $0.createNode())
            }
        }
        try await store.keepAllFiles(true)
        var transfers = BlobTransfers(remote: remote, store: store, cache: cache)
        #expect(try await transfers.serveWants() == nil)
        #expect(await bucket.requestCounts[.get] == 3)

        let gone = contents.prefix(2).map { ContentHash(of: $0) }
        for hash in gone {
            try FileManager.default.removeItem(
                at: store.blobs.url(for: hash).deletingLastPathComponent())
        }
        if turnsOn {
            // With one, no other program can take the database when only half is done.
            let transactions = await store.transactions
            try await store.keepAllFiles(true)
            #expect(await store.transactions == transactions + 1)
        } else {
            transfers = BlobTransfers(remote: remote, store: store, cache: cache)
        }
        #expect(try await transfers.serveWants() == nil)
        for content in contents {
            #expect(try store.blobs.read(ContentHash(of: content)) == content)
        }
        #expect(await bucket.requestCounts[.get] == 5)
        #expect(try await store.wants() == [])
    }

    /// A rebuild applies a change that waited for an update as an update of the program does.
    /// So its file is fetched as well.
    @Test(arguments: [false, true]) func fileOfAChangeThatWaited(byRebuild: Bool) async throws {
        let clock = TimeBox()
        let a = try await TestDevice(bucket, clock), b = try await TestDevice(bucket, clock)
        let content = try a.store.content(Data(repeating: 1, count: 2_000))
        try await a.store.write { try $0.setData(content, of: $0.createNode()) }
        for device in [a, b] { #expect(try await device.engine.completeCycle().error == nil) }
        let whole = try await b.store.contents()
        #expect(try await b.store.count("data") == 1)
        // As if an older program had received it.
        try await b.store.run(
            """
            UPDATE change SET state = 2, previous = NULL, device = NULL, hlc_wall = NULL,
              hlc_counter = NULL;
            DELETE FROM data; DELETE FROM node; DELETE FROM node_time
            """)
        try await b.store.keepAllFiles(true)

        if byRebuild {
            try await b.store.rebuildFromLog()
        } else {
            await b.store.applyChangesThatWaitedForAnUpdate()
        }
        #expect(try await b.store.contents() == whole)
        #expect(try await b.store.count("change WHERE state <> 3") == 0)
        #expect(!b.store.blobs.contains(content.hash!))
        #expect(try await b.engine.serveWants() == nil)
        #expect(b.store.blobs.contains(content.hash!))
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
        front.before { request, key in
            guard request == .get,
                let hash = hashes.first(where: { self.key($0) == key })
            else { return }
            order.change { $0.append(hash) }
            if hash != hashes[0] { return }
            // It doesn't even wait for the request that is made now.
            try await store.want(hashes[5])
            while order.value.count == 1 { try await Task.sleep(for: .milliseconds(1)) }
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
        #expect(error.contains(key(hash)) && error.hasSuffix("(blob-damaged)"))
        #expect(await bucket.requestCounts[.get] == 2)
        #expect(!store.blobs.contains(hash))
        // Nothing is left of the attempts.
        let files = FileManager.default.enumerator(atPath: store.blobs.root.path)
        #expect(files?.allObjects.contains { "\($0)".contains(".tmp-") } == false)
    }

    func unusable(_ store: LogStore) async throws -> [String] {
        try await store.notices().filter { $0.hasPrefix("file unusable: ") }
    }

    /// One notice says it of all files. One that the user has dismissed comes back for another file,
    /// and not because the same one fails again.
    @Test func noticesFilesThatAreOfNoUse() async throws {
        let store = try makeStore(), start = ContinuousClock.now, seconds = Shared(0)
        let contents = (1...3).map { Data(repeating: $0, count: 2_000) }
        let hashes = contents.map(ContentHash.init(of:))
        for hash in hashes { try await bucket.put(key(hash), .data(Data("junk".utf8))) }
        let transfers = transfers(store, bucket) { start + .seconds(seconds.value) }
        /// A client wants them, and the notice names this many files and this one first.
        func expect(
            _ count: String?, _ first: ContentHash? = nil, after wanted: [ContentHash],
            sourceLocation: SourceLocation = #_sourceLocation
        ) async throws {
            try await store.want(Set(wanted))
            _ = try await transfers.serveWants()
            let notices = try await unusable(store)
            #expect(notices.count == (count == nil ? 0 : 1), "\(notices)", sourceLocation: sourceLocation)
            guard let count, let first, let notice = notices.first else { return }
            #expect(
                notice.contains("copy of \(count) that") && notice.contains(key(first))
                    && notice.hasSuffix("(blob-damaged)"), "\(notice)", sourceLocation: sourceLocation)
        }
        let sorted = hashes.prefix(2).sorted()
        try await expect("2 files", sorted[0], after: sorted)
        _ = try await upload(contents[0])
        try await expect("a file", hashes[1], after: [hashes[0]])

        _ = try await store.dismissNotices()
        seconds.change { $0 = 600 }
        try await expect(nil, after: [])
        #expect(try await store.want(for: hashes[1])?.attempts == 2)
        try await expect(nil, after: [hashes[1]])
        try await expect(nil, after: [ContentHash(of: Data("nowhere".utf8))])

        try await expect("2 files", hashes.suffix(2).min(), after: [hashes[2]])
        _ = try await store.dismissNotices()
        _ = try await upload(contents[1])
        try await expect(nil, after: [hashes[1]])
        try await bucket.put(key(hashes[1]), .data(Data("junk".utf8)))
        try FileManager.default.removeItem(at: store.blobs.url(for: hashes[1]))
        try await expect("2 files", hashes.suffix(2).min(), after: [hashes[1]])
        // What the notice advises. Then it is missing, which another notice says.
        try await bucket.delete(key(hashes[1]))
        try await expect("a file", hashes[2], after: [hashes[1]])
        try await bucket.delete(key(hashes[2]))
        try await expect(nil, after: [hashes[2]])
        #expect(try await store.syncText("unusable_files") == nil)
    }

    /// Only what somebody still wants is noticed.
    @Test func noticesNoFileThatIsNoLongerKept() async throws {
        let store = try makeStore(), front = HookedStore(bucket)
        let hashes = try await pin(Self.small(3), in: store)
        for hash in hashes { try await bucket.put(key(hash), .data(Data("junk".utf8))) }
        _ = try await transfers(store, front).serveWants()
        #expect(try await unusable(store).map { $0.contains("3 files") } == [true])
        try await store.want(hashes[1])
        try await store.keepAllFiles(false)
        #expect(try await unusable(store).map { $0.contains("a file") && $0.contains(key(hashes[1])) } == [true])

        // Also if a download is under way.
        let other = try await pin([Data(repeating: 9, count: 2_000)], in: store)[0]
        try await bucket.put(key(other), .data(Data("junk".utf8)))
        try await store.run("DELETE FROM blob_want WHERE pinned = 4")
        front.before { _, _ in try await store.keepAllFiles(false) }
        _ = try await transfers(store, front).serveWants()
        #expect(try await unusable(store) == [])
    }

    /// A whole copy takes its place.
    @Test(arguments: [2_000, 9_000_000]) func replacesAFileThatCannotBeRead(size: Int) async throws {
        let store = try makeStore()
        let content = Self.large.prefix(size), hash = try await upload(content)
        _ = try store.blobs.store(content)
        #expect(chmod(store.blobs.url(for: hash).path, 0) == 0)
        try await store.want(hash)
        #expect(try await transfers(store, bucket).serveWants() == nil)
        #expect(try store.blobs.read(hash) == content)
        #expect(try await store.want(for: hash) == nil)
        #expect(try await store.notices() == [])
    }

    /// It may be the only copy, so it stays until a whole one is here. The file that isn't in the
    /// bucket can be one that wasn't uploaded yet.
    @Test(arguments: [
        "The bucket doesn't have the data.", "can't be used", "Check that its folder can be written.",
    ]) func keepsAFileThatCannotBeRead(problem: String) async throws {
        let store = try makeStore(), start = ContinuousClock.now
        let content = Data(repeating: 1, count: 2_000), hash = ContentHash(of: content)
        _ = try store.blobs.store(content)
        let url = store.blobs.url(for: hash), folder = url.deletingLastPathComponent().path
        func number() throws -> UInt64? {
            try FileManager.default.attributesOfItem(atPath: url.path)[.systemFileNumber] as? UInt64
        }
        let before = try number()
        #expect(chmod(url.path, 0) == 0)
        switch problem {
        case "can't be used": try await bucket.put(key(hash), .data(Data("junk".utf8)))
        case "The bucket doesn't have the data.": break
        default:
            _ = try await upload(content)
            #expect(chmod(folder, 0o500) == 0)
        }
        defer { chmod(folder, 0o755) }
        try await store.want(hash)
        let transfers = transfers(store, bucket) { start }
        #expect(try await transfers.serveWants() == start + .seconds(30))
        let notices = try await store.notices(), gets = await bucket.requestCounts[.get]
        #expect(
            notices.count == 1 && notices[0].hasPrefix("file unusable: ")
                && notices[0].contains(problem) && notices[0].contains("\(url.path), can't be read: ")
                && notices[0].contains("Don't delete the file: it may be the only copy.")
                && notices[0].hasSuffix("changes that aren't sent yet sync without it (unreadable-blob)"),
            "\(notices)")
        // It isn't tried again at once.
        #expect(try await transfers.serveWants() == start + .seconds(30))
        #expect(await bucket.requestCounts[.get] == gets)
        if problem.contains("folder") { #expect(gets == nil) }
        #expect(temporaryFiles(of: store) == [])
        #expect(try number() == before)
        #expect(chmod(url.path, 0o644) == 0)
        #expect(try store.blobs.read(hash) == content)
        // Once it can be read, nothing is missing.
        try await store.want(hash)
        #expect(chmod(folder, 0o755) == 0)
        #expect(try await transfers.serveWants() == nil)
        #expect(try await store.notices() == [])
    }

    /// Otherwise each try would download it whole for nothing.
    @Test func asksForNoFileThatCannotBeStored() async throws {
        let store = try makeStore()
        let hash = try await upload(Data(repeating: 1, count: 2_000))
        let folder = store.blobs.url(for: hash).deletingLastPathComponent().path
        try FileManager.default.createDirectory(atPath: folder, withIntermediateDirectories: true)
        #expect(chmod(folder, 0o500) == 0)
        defer { chmod(folder, 0o755) }
        for _ in 1...2 {
            try await store.want(hash)
            #expect(try await transfers(store, bucket).serveWants() != nil)
        }
        #expect(await bucket.requestCounts[.get] == nil)
        #expect(try await store.want(for: hash)?.error?.contains("errno 13") == true)
        #expect(chmod(folder, 0o755) == 0)
        try await store.want(hash)
        #expect(try await transfers(store, bucket).serveWants() == nil)
    }

    /// Whole objects with the right key, in one request and in parts, but of other content.
    @Test(arguments: [2_000, 9_000_000]) func contentOfAnotherName(size: Int) async throws {
        let store = try makeStore()
        let hash = ContentHash(of: Data(repeating: 1, count: size))
        let object = try sealWithoutCheck(
            Self.large.prefix(size), as: .blob(testKeys().blobTag(hash)), keys: testKeys())
        try await bucket.put(key(hash), .data(object))
        try await store.want(hash)
        #expect(try await transfers(store, bucket).serveWants() != nil)
        #expect(
            try await store.want(for: hash)?.error?.contains(
                "can't be used: its content belongs under another name.") == true)
        #expect(!store.blobs.contains(hash))
        #expect(temporaryFiles(of: store) == [])
    }

    /// Of a large object that was sealed for another name, only the first part is fetched.
    @Test func movedObjectIsNotReadToItsEnd() async throws {
        let store = try makeStore()
        let hash = ContentHash(of: Data(repeating: 1, count: Self.large.count))
        let object = try #require(await bucket.object(key(try await upload(Self.large))))
        #expect(object.count > 2 * RemoteGraph.partSize)
        try await bucket.put(key(hash), .data(object))
        try await store.want(hash)
        #expect(try await transfers(store, bucket).serveWants() != nil)
        #expect(try await store.want(for: hash)?.error?.contains("chunk 0") == true)
        // Twice, as it may have been damaged on the way: the request that tells the size, and
        // the first part.
        #expect(await bucket.requestCounts[.get] == 4)
        #expect(!store.blobs.contains(hash))
        #expect(temporaryFiles(of: store) == [])
    }

    /// A graph's folder can be copied to another prefix as it is.
    @Test(arguments: [Data(repeating: 3, count: 2_000), large])
    func copiedToAnotherPrefix(content: Data) async throws {
        let store = try makeStore()
        let hash = try await upload(content)
        let copy = RemoteGraph(store: bucket, prefix: "copy", keys: testKeys())
        let object = try #require(await bucket.object(key(hash)))
        try await bucket.delete(key(hash))
        try await bucket.put(copy.key(.blob(testKeys().blobTag(hash))), .data(object))
        try await store.want(hash)
        let transfers = BlobTransfers(remote: copy, store: store, cache: cache)
        #expect(try await transfers.serveWants() == nil)
        #expect(try store.blobs.read(hash) == content)
    }

    /// Somebody is to be told of a failure, and not of a stop.
    @Test func stoppedDownload() async throws {
        let store = try makeStore()
        let hash = try await upload(Data(repeating: 1, count: 2_000))
        try await store.want(hash)
        await bucket.inject(.init(.get, error: CancellationError()))
        let transfers = BlobTransfers(remote: remote, store: store, cache: cache)
        await #expect(throws: CancellationError.self) { try await transfers.serveWants() }
        #expect(try await store.want(for: hash)?.error == nil)
        #expect(try await store.want(for: hash)?.attempts == 0)
        #expect(try await transfers.serveWants() == nil)
    }

    /// An object that changes again and again ends the attempt.
    @Test func replacedDuringEveryDownload() async throws {
        let store = try makeStore()
        // One request brings a small file, whatever is written meanwhile.
        let content = Self.large
        let hash = try await upload(content)
        let replacing = ReplacingStore(base: bucket) {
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
        // Three times, the first request told the version, and that was gone at the next one.
        #expect(await bucket.requestCounts[.get] == 6)
    }

    /// It goes on with the new envelope.
    @Test func replacedDuringADownload() async throws {
        let store = try makeStore()
        let hash = try await upload(Self.large)
        let front = HookedStore(bucket), requests = Shared(0)
        front.before { _, _ in
            // The second part.
            guard requests.change({ $0 += 1; return $0 }) == 3 else { return }
            _ = try await self.upload(Self.large)
        }
        try await store.want(hash)
        #expect(try await transfers(store, front).serveWants() == nil)
        #expect(try store.blobs.read(hash) == Self.large)
        #expect(temporaryFiles(of: store) == [])
        #expect(requests.value == 7)
    }

    /// Damage from transit goes with a second download, which goes on before the damaged chunk.
    @Test(arguments: [(2_000, 1), (9_000_000, 2), (9_000_000, 3), (9_000_000, 4)])
    func damagedOnce(size: Int, read: Int) async throws {
        let store = try makeStore(), content = Self.large.prefix(size), isSmall = size == 2_000
        let hash = try await upload(content)
        // The whole object, or one of its parts. The end of one is opened with the next.
        let front = DamagingStore(bucket, at: read)
        try await store.want(hash)
        #expect(try await transfers(store, front).serveWants() == nil)
        #expect(try store.blobs.read(hash) == content)
        #expect(temporaryFiles(of: store) == [])
        // The size, the parts up to the failure, the size, the first chunk, and the rest in one
        // part or two.
        #expect(await bucket.requestCounts[.get] == (isSmall ? 2 : 7))
    }

    // MARK: Downloads that go on

    static let firstChunk = Int64(EnvelopeOpener.firstChunkEnd)
    /// The length of the envelope of `large`, which comes in three parts.
    static let sealedLarge = Int64(EnvelopeHeader.objectLength(forContentOf: large.count))

    /// The part of a large file that is here, from an engine that was stopped after some requests.
    func interrupted(
        _ store: LogStore, _ content: Data = large, isOfClient: Bool, after parts: Int = 2
    ) async throws -> (hash: ContentHash, file: URL) {
        let hash = try await pin([content], in: store)[0]
        if isOfClient { try await store.want(hash) }
        let front = PartsStore(base: bucket, stop: (parts, CancellationError()))
        await #expect(throws: CancellationError.self) {
            try await transfers(store, front).serveWants()
        }
        #expect(front.parts.value.count == parts)
        #expect(try await store.want(for: hash)?.error == nil)
        let name = try #require(temporaryFiles(of: store).first)
        #expect(temporaryFiles(of: store).count == 1)
        return (hash, store.blobs.root.appending(path: name))
    }

    /// A new engine fetches the rest, and nothing is left beside the file.
    /// - Returns: what it asked for.
    func finish(
        _ store: LogStore, _ hash: ContentHash, _ content: Data = large,
        sourceLocation: SourceLocation = #_sourceLocation
    ) async throws -> [Range<Int64>] {
        let front = PartsStore(base: bucket)
        #expect(
            try await transfers(store, front).serveWants() == nil, sourceLocation: sourceLocation)
        #expect(try store.blobs.read(hash) == content, sourceLocation: sourceLocation)
        #expect(temporaryFiles(of: store) == [], sourceLocation: sourceLocation)
        #expect(try await store.wants() == [], sourceLocation: sourceLocation)
        // The graphs of all tests stay until the end, and the disk of a whole suite is small.
        try FileManager.default.removeItem(at: store.blobs.url(for: hash))
        return front.parts.value
    }

    /// What a download from the start asks for.
    static var wholeParts: [Range<Int64>] {
        let size = RemoteGraph.partSize
        return [0..<size, size..<2 * size, 2 * size..<sealedLarge]
    }

    /// Only the first chunk, and the one that the end of the last part cut, come twice.
    @Test(arguments: [false, true]) func nextEngineGoesOn(isOfClient: Bool) async throws {
        let store = try makeStore()
        let (hash, _) = try await interrupted(store, isOfClient: isOfClient)
        let parts = try await finish(store, hash)
        #expect(parts.count == 2 && parts[0] == 0..<Self.firstChunk)
        let start = 2 * RemoteGraph.partSize
        #expect(parts[1].lowerBound <= start && parts[1].lowerBound > start - 65_552)
        #expect(parts[1].upperBound == Self.sealedLarge)
    }

    /// The padding of a file of several GB fills many parts, and they come only once too.
    @Test func goesOnWithinThePadding() async throws {
        let store = try makeStore(), content = Self.large.prefix(8_300_000)
        let (hash, _) = try await interrupted(store, content, isOfClient: false)
        // The content ends in the chunk before.
        #expect(try await finish(store, hash, content).last?.lowerBound == 53 + 127 * 65_552)
    }

    /// Each of them gets one part further.
    @Test func manyStops() async throws {
        let store = try makeStore()
        let (hash, _) = try await interrupted(store, isOfClient: false, after: 1)
        let front = PartsStore(base: bucket, stop: (2, CancellationError()))
        await #expect(throws: CancellationError.self) {
            try await transfers(store, front).serveWants()
        }
        #expect(temporaryFiles(of: store).count == 1)
        let parts = try await finish(store, hash)
        #expect(front.bytes + parts.reduce(0) { $0 + Int64($1.count) } + RemoteGraph.partSize
            < Self.sealedLarge + 2 * Self.firstChunk + 2 * 65_552)
    }

    /// The same engine goes on too, once the connection is back.
    @Test(arguments: [false, true]) func goesOnAfterALostConnection(isOfClient: Bool) async throws {
        let store = try makeStore()
        let hash = try await pin([Self.large], in: store)[0]
        if isOfClient { try await store.want(hash) }
        let front = HookedStore(bucket), requests = Shared(0), isLost = Shared(true)
        front.before { _, _ in
            if requests.change({ $0 += 1; return $0 }) > 3, isLost.value {
                throw InMemoryObjectStore.Fault(.get).error
            }
        }
        let clock = TimeBox()
        let transfers = transfers(store, front) { clock.now }
        _ = try await transfers.serveWants()
        #expect(temporaryFiles(of: store).count == 1)
        requests.change { $0 = 0 }
        isLost.change { $0 = false }
        clock.advance(by: .seconds(60))
        await transfers.goOn()
        #expect(try await transfers.serveWants() == nil)
        #expect(try store.blobs.read(hash) == Self.large)
        #expect(temporaryFiles(of: store) == [])
        // The size, the first chunk, and the last part.
        #expect(requests.value == 3)
    }

    /// The program was killed while it wrote, or the power failed: the end of the file is missing,
    /// or doesn't hold what came. Only what is wrong comes again, or everything, once.
    @Test(arguments: [false, true]) func tornFile(isOfClient: Bool) async throws {
        for length in [0, 1, 65_527, 65_528, 5_000_000] {
            let store = try makeStore()
            let (hash, file) = try await interrupted(store, isOfClient: isOfClient)
            #expect(truncate(file.path, off_t(length)) == 0)
            let parts = try await finish(store, hash)
            let chunks = Int64((length + 8) / 65_536)
            #expect(parts[0] == (length == 0 ? 0..<RemoteGraph.partSize : 0..<Self.firstChunk))
            if length > 0 { #expect(parts[1].lowerBound == 53 + max(1, chunks) * 65_552) }
            #expect(parts.last?.upperBound == Self.sealedLarge)
        }
        for place in [0, 100_000, 8_000_000] {
            let store = try makeStore()
            let (hash, file) = try await interrupted(store, isOfClient: isOfClient)
            let handle = try FileHandle(forWritingTo: file)
            try handle.seek(toOffset: UInt64(place))
            try handle.write(contentsOf: Data(count: 300_000))
            try handle.close()
            // What is wrong is found out at the end, and only once.
            let parts = try await finish(store, hash)
            #expect(Array(parts.suffix(3)) == Self.wholeParts && parts.count == 5)
            #expect(try await store.want(for: hash)?.error == nil)
        }
    }

    /// A wrong file here doesn't count as a wrong object.
    @Test func tornFileAndJunk() async throws {
        let store = try makeStore()
        let (hash, file) = try await interrupted(store, isOfClient: true)
        try Data(count: 5_000_000).write(to: file)
        let other = try sealWithoutCheck(
            Data(count: Self.large.count), as: .blob(testKeys().blobTag(hash)), keys: testKeys())
        // The same version, by its tag.
        let front = HookedStore(bucket), requests = Shared(0)
        front.before { _, _ in requests.change { $0 += 1 } }
        let junk = JunkStore(base: front, object: other)
        #expect(try await transfers(store, junk).serveWants() != nil)
        #expect(try await store.want(for: hash)?.error?.contains("(blob-damaged)") == true)
        #expect(temporaryFiles(of: store) == [])
        // The size each time, then the first chunk and the rest in two parts, and then all three.
        #expect(requests.value == 4 + 4)
    }

    /// A chunk in the bucket is damaged, in the middle of a part. Both tries are made in one
    /// visit, and the second one doesn't fetch what was here before. Otherwise a file that takes
    /// several visits could be downloaded for ever, without a word.
    @Test(arguments: [false, true], [0, 1, 2])
    func damagedBehindWhatIsHere(isOfClient: Bool, partsHere: Int) async throws {
        let store = try makeStore(), size = RemoteGraph.partSize
        let hash: ContentHash
        if partsHere == 0 {
            hash = try await pin([Self.large], in: store)[0]
            if isOfClient { try await store.want(hash) }
        } else {
            hash = try await interrupted(store, isOfClient: isOfClient, after: partsHere).hash
        }
        var object = try #require(await bucket.object(key(hash)))
        object[max(1, partsHere) * Int(size) + 400_000] ^= 1
        // The same version, by its tag.
        let front = PartsStore(base: JunkStore(base: bucket, object: object))
        #expect(try await transfers(store, front).serveWants() != nil)
        #expect(try await store.want(for: hash)?.error?.contains("(blob-damaged)") == true)
        #expect(try await store.want(for: hash)?.attempts == 1)
        #expect(try await unusable(store).count == 1)
        #expect(temporaryFiles(of: store) == [])
        // Before the chunk that the end of a part cuts.
        let start = { 53 + (($0 * size - 53) / 65_552) * 65_552 }
        let rest = start(Int64(max(1, partsHere)))
        let goingOn = [0..<Self.firstChunk, rest..<min(rest + size, Self.sealedLarge)]
        #expect(front.parts.value
            == (partsHere == 0 ? Array(Self.wholeParts.prefix(2)) : goingOn) + goingOn)
    }

    /// All of the content is right, and only the last chunk, which has none of it, is wrong.
    @Test func wrongPaddingOfALargeObject() async throws {
        let store = try makeStore()
        let hash = try await pin([Self.large], in: store)[0]
        let object = try sealWithoutCheck(
            Self.large, as: .blob(testKeys().blobTag(hash)), keys: testKeys(), lastByte: 1)
        #expect(object.count == Self.sealedLarge)
        try await bucket.put(key(hash), .data(object))
        #expect(try await transfers(store, bucket).serveWants() != nil)
        let error = try #require(try await store.want(for: hash)?.error)
        #expect(error.contains(JunkObject.paddingNotZero.reason), "\(error)")
        #expect(!store.blobs.contains(hash))
        #expect(temporaryFiles(of: store) == [])
    }

    /// What is here goes on in the new envelope, whenever the object is replaced.
    @Test(arguments: [false, true], [false, true])
    func replacedMeanwhile(isOfClient: Bool, afterTheSize: Bool) async throws {
        let store = try makeStore()
        let (hash, _) = try await interrupted(store, isOfClient: isOfClient)
        let front = HookedStore(bucket), requests = Shared(0)
        front.before { _, _ in
            if requests.change({ $0 += 1; return $0 }) == (afterTheSize ? 2 : 1) {
                _ = try await self.upload(Self.large)
            }
        }
        let parts = PartsStore(base: front)
        #expect(try await transfers(store, parts).serveWants() == nil)
        #expect(try store.blobs.read(hash) == Self.large)
        let first = 0..<Self.firstChunk
        #expect(parts.parts.value.dropLast() == (afterTheSize ? [first, first] : [first]))
        #expect(parts.parts.value.last == 53 + 127 * 65_552..<Self.sealedLarge)
        #expect(temporaryFiles(of: store) == [])
    }

    /// The object opens, and has other content. No visit is long enough for all of it, so only the
    /// name of the file here can tell that it was wrong before.
    @Test(arguments: [false, true]) func otherContentOverVisits(isOfClient: Bool) async throws {
        let store = try makeStore()
        let hash = try await pin([Self.large], in: store)[0]
        if isOfClient { try await store.want(hash) }
        let other = try sealWithoutCheck(
            Data(count: Self.large.count), as: .blob(testKeys().blobTag(hash)), keys: testKeys())
        var visits = 0
        while try await store.want(for: hash)?.error == nil, visits < 10 {
            visits += 1
            let front = PartsStore(
                base: JunkStore(base: bucket, object: other), stop: (2, CancellationError()))
            _ = try? await transfers(store, front).serveWants()
        }
        #expect(visits == 4)
        #expect(try await store.want(for: hash)?.error?.contains("(blob-damaged)") == true)
        #expect(try await store.want(for: hash)?.attempts == 1)
        #expect(try await unusable(store).count == 1)
        #expect(temporaryFiles(of: store) == [])
        // The object is mended.
        _ = try await finish(store, hash)
    }

    /// The descriptor of the file here becomes one that can only write.
    static func forbidReads(of store: LogStore) throws {
        let prefix = store.directory.lastPathComponent + "/blobs/.tmp-download-"
        for descriptor in 0..<getdtablesize() {
            var path = [CChar](repeating: 0, count: Int(MAXPATHLEN))
            guard fcntl(descriptor, F_GETPATH, &path) == 0 else { continue }
            let name = path.withUnsafeBufferPointer { String(cString: $0.baseAddress!) }
            let directory = store.directory.deletingLastPathComponent().lastPathComponent
            guard name.contains("\(directory)/\(prefix)") else { continue }
            let other = open(name, O_WRONLY)
            #expect(other >= 0 && dup2(other, descriptor) == descriptor)
            close(other)
        }
    }

    /// However much is here, a visit that gets a part brings the download further: nothing of the
    /// file is read before it is whole.
    @Test func readsNothingBeforeTheEnd() async throws {
        let store = try makeStore(), content = Self.large + Self.large
        let hash = try await pin([content], in: store)[0]
        var sizes: [Int] = []
        for visit in 0..<4 {
            let front = PartsStore(
                base: bucket, stop: (visit == 0 ? 1 : 2, CancellationError()),
                before: { try Self.forbidReads(of: store) })
            await #expect(throws: CancellationError.self) {
                try await transfers(store, front).serveWants()
            }
            sizes.append(try #require(store.blobs.keptDownload(of: hash)).length)
        }
        #expect(sizes == (1...4).map { $0 * 63 * 65_536 - 8 })
        // And then it is: what was written wrongly here is found.
        let front = PartsStore(base: bucket, before: { try Self.forbidReads(of: store) })
        #expect(try await transfers(store, front).serveWants() != nil)
        #expect(!store.blobs.contains(hash))
    }

    /// The engine's lock prevents two at once. If it fails, neither writes to the other's file.
    @Test func secondEngine() async throws {
        let store = try makeStore()
        let hash = try await pin([Self.large], in: store)[0]
        let front = PartsStore(base: bucket), isFirst = Shared(true)
        let first = PartsStore(base: bucket, before: {
            guard isFirst.change({ defer { $0 = false }; return $0 }) else { return }
            let next = try await self.transfers(store, front).serveWants()
            #expect(next != nil)
            #expect(front.parts.value == [] && !store.blobs.contains(hash))
            #expect(self.temporaryFiles(of: store).count == 1)
        })
        #expect(try await transfers(store, first).serveWants() == nil)
        #expect(first.parts.value == Self.wholeParts)
        #expect(try store.blobs.read(hash) == Self.large)
        #expect(temporaryFiles(of: store) == [])
    }

    /// Another file is where the one was that this engine wrote and checked.
    @Test func anotherFileInItsPlace() async throws {
        let store = try makeStore()
        let hash = try await pin([Self.large], in: store)[0]
        let front = PartsStore(base: bucket, before: {
            for name in self.temporaryFiles(of: store) {
                try Data("other".utf8).write(
                    to: store.blobs.root.appending(path: name), options: .atomic)
            }
        })
        #expect(try await transfers(store, front).serveWants() != nil)
        #expect(front.parts.value == Self.wholeParts)
        #expect(!store.blobs.contains(hash))
        _ = try await finish(store, hash)
    }

    /// A bucket that ignores the range, and then has other content.
    @Test(arguments: [false, true], [false, true])
    func wholeObjectForTheFirstPart(goesOn: Bool, isRight: Bool) async throws {
        let store = try makeStore()
        let hash = goesOn
            ? try await interrupted(store, isOfClient: false).hash
            : try await pin([Self.large], in: store)[0]
        let whole = try sealWithoutCheck(
            isRight ? Self.large : Data(count: Self.large.count),
            as: .blob(testKeys().blobTag(hash)), keys: testKeys())
        _ = try? await transfers(store, WholeStore(base: bucket, object: whole)).serveWants()
        if store.blobs.contains(hash) { #expect(try store.blobs.isIntact(hash)) }
        _ = try await transfers(store, bucket).serveWants()
        #expect(try store.blobs.read(hash) == Self.large)
        #expect(temporaryFiles(of: store) == [])
    }

    /// The bucket lacks it now, so the part is of no use.
    @Test func goneFromTheBucketMeanwhile() async throws {
        let store = try makeStore()
        let (hash, _) = try await interrupted(store, isOfClient: false)
        try await bucket.delete(key(hash))
        #expect(try await transfers(store, bucket).serveWants() != nil)
        #expect(temporaryFiles(of: store) == [])
    }

    /// Nobody wants it any more, or the file has come in another way, or the device is retired.
    @Test(arguments: [
        "DELETE FROM blob_want", "UPDATE blob_want SET present_at = 1",
        """
        INSERT INTO device (device, count, read_to, retired_ms)
        SELECT value, 0, 0, 1 FROM meta WHERE key = 'device_id'
        """,
    ])
    func freesWhatNobodyWants(change: String) async throws {
        let store = try makeStore()
        _ = try await interrupted(store, isOfClient: false)
        try await store.freeDownloads()
        #expect(temporaryFiles(of: store).count == 1)
        try await store.run(change)
        try await store.freeDownloads()
        #expect(temporaryFiles(of: store) == [])
    }

    /// Perhaps no engine comes any more.
    @Test func freesDownloadsOfTheOldBucket() async throws {
        let store = try makeStore()
        _ = try await interrupted(store, isOfClient: true)
        let state = try await store.syncState()
        try await store.go(
            to: SyncRemote(endpoint: "https://new.example", bucket: "new", prefix: ""),
            of: state.graph, key: nil, from: state.place, as: state.device)
        #expect(temporaryFiles(of: store) == [])
    }

    /// With less free than is left alone, only a client's goes on.
    @Test(arguments: [false, true]) func freesPartsOnAFullDisk(isOfClient: Bool) async throws {
        let free = Shared(LogStore.spaceLeftFree + 20_000_000)
        let store = try makeStore(free: free)
        let (hash, _) = try await interrupted(store, isOfClient: isOfClient)
        free.change { $0 = LogStore.spaceLeftFree - 1 }
        if isOfClient {
            #expect(try await finish(store, hash).count == 2)
        } else {
            let front = PartsStore(base: bucket), gets = await bucket.requestCounts[.get]
            #expect(try await transfers(store, front).serveWants() == nil)
            #expect(await bucket.requestCounts[.get] == gets)
            #expect(temporaryFiles(of: store) == [])
            #expect(!store.blobs.contains(hash))
        }
    }

    /// The rests of two fit alone, and not together.
    @Test func roomForTwoRests() async throws {
        let free = Shared(LogStore.spaceLeftFree + 30_000_000)
        let store = try makeStore(free: free)
        let hashes = try await pin([Self.large, [1] + Self.large.dropFirst()], in: store)
        let cut = PartsStore(base: bucket, end: 2 * RemoteGraph.partSize)
        _ = try await transfers(store, cut).serveWants()
        #expect(temporaryFiles(of: store).count == 2)
        free.change { $0 = LogStore.spaceLeftFree + 1_000_000 }
        // The first one goes on only when the other has been looked at.
        let front = PartsStore(base: bucket, before: {
            for _ in 1...2_000 where temporaryFiles(of: store).count == 2 {
                try await Task.sleep(for: .milliseconds(1))
            }
        })
        let transfers = transfers(store, front)
        #expect(try await transfers.serveWants() != nil)
        #expect(hashes.filter(store.blobs.contains).count == 1)
        #expect(front.parts.value.count == 2)
        #expect(temporaryFiles(of: store) == [])
        #expect(await transfers.problem is LacksSpace)
    }

    /// A file is where its folder should be, since its download began.
    @Test func freesWhatCannotBeStored() async throws {
        let store = try makeStore()
        let hash = try await pin([Self.large], in: store)[0]
        let folder = store.blobs.url(for: hash).deletingLastPathComponent()
        let front = PartsStore(base: bucket, before: { try Data().write(to: folder) })
        #expect(try await transfers(store, front).serveWants() != nil)
        #expect(front.parts.value == Self.wholeParts)
        #expect(temporaryFiles(of: store) == [])
    }

    /// What is here already needs no more room. If the rest doesn't fit, it is freed.
    @Test(arguments: [false, true]) func roomForTheRest(fits: Bool) async throws {
        let free = Shared(LogStore.spaceLeftFree + 20_000_000)
        let store = try makeStore(free: free)
        let (hash, _) = try await interrupted(store, isOfClient: false)
        free.change { $0 = LogStore.spaceLeftFree + (fits ? 1_000_000 : 500_000) }
        if fits {
            #expect(try await finish(store, hash).count == 2)
        } else {
            let front = PartsStore(base: bucket), transfers = transfers(store, front)
            #expect(try await transfers.serveWants() != nil)
            #expect(front.parts.value == [])
            #expect(await transfers.problem is LacksSpace)
            #expect(temporaryFiles(of: store) == [])
        }
    }

    // MARK: Many files

    func transfers(
        _ store: LogStore, _ front: any ObjectStore, requestsInFlight: Int = 16,
        now: @escaping @Sendable () -> ContinuousClock.Instant = { .now }
    ) -> BlobTransfers {
        BlobTransfers(
            remote: RemoteGraph(
                store: front, prefix: "", keys: testKeys(),
                retries: RetryPolicy(attempts: 3) { _ in }),
            store: store, cache: cache, requestsInFlight: requestsInFlight, now: now)
    }

    func temporaryFiles(of store: LogStore) -> [String] {
        ((try? FileManager.default.contentsOfDirectory(atPath: store.blobs.root.path)) ?? [])
            .filter { $0.hasPrefix(".tmp-") }
    }

    /// Files in the bucket, pinned here, in the order in which they are fetched.
    func pin(_ contents: [Data], in store: LogStore) async throws -> [ContentHash] {
        var hashes: [ContentHash] = []
        for content in contents { hashes.append(try await upload(content)) }
        hashes.sort { $0.hex < $1.hex }
        for hash in hashes {
            try await store.run(
                """
                INSERT INTO blob_want (hash, wanted_at, pinned, attempts)
                VALUES (x'\(hash.hex)', 1, 2, 0)
                """)
        }
        return hashes
    }

    static func small(_ count: Int) -> [Data] {
        (0..<count).map { Data("a small file \($0)".utf8) }
    }

    /// All of them are stored, with never more requests at once than there may be, and by
    /// fewer transactions than files.
    @Test func fetchesSeveralAtOnce() async throws {
        let store = try makeStore()
        let hashes = try await pin(Self.small(100), in: store)
        let front = HookedStore(bucket), inFlight = Shared((now: 0, most: 0))
        front.before { _, _ in
            inFlight.change { $0.now += 1; $0.most = max($0.most, $0.now) }
            // The first ones wait for each other.
            while inFlight.value.most < 16 { try await Task.sleep(for: .milliseconds(1)) }
        }
        front.after { _, _ in inFlight.change { $0.now -= 1 } }
        let transactions = await store.transactions
        #expect(try await transfers(store, front).serveWants() == nil)
        #expect(try hashes.allSatisfy { try store.blobs.isIntact($0) })
        #expect(try await store.wants() == [])
        #expect(inFlight.value.most == 16)
        #expect(await store.transactions - transactions < 100)
        #expect(temporaryFiles(of: store) == [])
    }

    /// The parts of two large files go on while all small ones pass, and other large files wait,
    /// even if they are more than there may be requests.
    @Test(arguments: [false, true]) func smallOnesPassLargeOnes(isOfClient: Bool) async throws {
        let store = try makeStore()
        let larges = (0..<20).map { Data([$0]) + Self.large.prefix(1_500_000) }
        let hashes = try await pin(larges + Self.small(40), in: store)
        if isOfClient { try await store.want(Set(hashes)) }
        let keys = Set(larges.map { key(ContentHash(of: $0)) })
        let front = HookedStore(bucket)
        let asked = Shared<Set<String>>([]), begun = Shared<Set<String>>([])
        front.before { _, key in
            // The first request only tells the size.
            guard keys.contains(key), !asked.change({ $0.insert(key).inserted }) else { return }
            begun.change { _ = $0.insert(key) }
            while try await store.wants().count > larges.count {
                try #require(begun.value.count <= 2)
                try #require(temporaryFiles(of: store).count <= 2 + 16 + BlobTransfers.mostWaiting)
                try await Task.sleep(for: .milliseconds(1))
            }
        }
        #expect(try await transfers(store, front).serveWants() == nil)
        #expect(begun.value == keys)
        #expect(try hashes.allSatisfy { try store.blobs.isIntact($0) })
    }

    /// A client gets what is under way already, without a request twice, and before all others.
    @Test func clientTakesOver() async throws {
        let store = try makeStore()
        let hashes = try await pin([Self.large] + Self.small(5), in: store)
        let large = ContentHash(of: Self.large), rest = hashes.filter { $0 != large }
        let front = HookedStore(bucket), order = Shared<[ContentHash]>([])
        front.before { _, key in
            let hash = hashes.first { self.key($0) == key }!
            order.change { $0.append(hash) }
            // Before the first part.
            if order.value.count(where: { $0 == large }) == 2 { try await store.want(large) }
        }
        #expect(try await transfers(store, front, requestsInFlight: 1).serveWants() == nil)
        #expect(try hashes.allSatisfy { try store.blobs.isIntact($0) })
        // Each small one once, and the large one for its size and three parts.
        #expect(rest.allSatisfy { hash in order.value.count { $0 == hash } == 1 })
        #expect(order.value.count { $0 == large } == 4)
        #expect(try await store.want(for: large)?.reasons == .pinnedByAll)
    }

    /// A lost connection ends the pass. It says nothing about a file, and the next discovery
    /// goes on.
    @Test func lostConnection() async throws {
        let store = try makeStore()
        let hashes = try await pin(Self.small(100), in: store)
        let front = HookedStore(bucket), requests = Shared(0), isLost = Shared(true)
        front.before { _, _ in
            requests.change { $0 += 1 }
            if isLost.value { throw InMemoryObjectStore.Fault(.get).error }
        }
        let transfers = transfers(store, front, requestsInFlight: 4)
        #expect(try await transfers.serveWants() == nil)
        // Three attempts for each of 20, and of those that were under way then.
        #expect(60...72 ~= requests.value)
        #expect(try await store.wants().allSatisfy { $0.error == nil && $0.attempts == 0 })
        let before = requests.value
        #expect(try await transfers.serveWants() == nil)
        #expect(requests.value == before)

        isLost.change { $0 = false }
        await transfers.goOn()
        #expect(try await transfers.serveWants() == nil)
        #expect(hashes.allSatisfy(store.blobs.contains))
        #expect(requests.value == before + 100)
        #expect(temporaryFiles(of: store) == [])
    }

    /// Who waits is told at once, and gets the file soon after the connection is back, also
    /// while pinned files wait for the next discovery.
    @Test func lostConnectionOfAClient() async throws {
        let store = try makeStore(), clock = TimeBox()
        _ = try await pin(Self.small(30), in: store)
        let hash = try await upload(Data("wanted".utf8))
        let front = HookedStore(bucket), requests = Shared(0), isLost = Shared(true)
        front.before { _, key in
            if key == self.key(hash) { requests.change { $0 += 1 } }
            if isLost.value { throw InMemoryObjectStore.Fault(.get).error }
        }
        let transfers = transfers(store, front, requestsInFlight: 1) { clock.now }
        #expect(try await transfers.serveWants() == nil)
        try await store.want(hash)
        for (count, seconds) in [(1, 5), (2, 10), (3, 20)] {
            #expect(try await transfers.serveWants() == clock.now + .seconds(seconds))
            #expect(requests.value == count)
            let want = try await store.want(for: hash)
            #expect(want?.error?.contains("Could not reach object storage") == true)
            #expect(want?.attempts == 0)
            // Not before that.
            #expect(try await transfers.serveWants() == clock.now + .seconds(seconds))
            #expect(requests.value == count)
            clock.advance(by: .seconds(seconds))
        }
        isLost.change { $0 = false }
        #expect(try await transfers.serveWants() == nil)
        #expect(requests.value == 4)
        #expect(store.blobs.contains(hash))
        // It shows that the bucket can be reached again.
        #expect(try await store.wants() == [])
    }

    /// A client can be gone for long, so its file is asked for less and less often, but at once if
    /// the bucket has answered, or a client asks again.
    @Test func offlineForHours() async throws {
        let store = try makeStore(), clock = TimeBox()
        let hash = try await upload(Data("wanted".utf8)), large = try await upload(Self.large)
        let front = HookedStore(bucket), order = Shared<[ContentHash]>([]), isLost = Shared(true)
        front.before { _, key in
            let hash = key == self.key(large) ? large : hash
            order.change { $0.append(hash) }
            if isLost.value { throw InMemoryObjectStore.Fault(.get).error }
        }
        let transfers = transfers(store, front) { clock.now }
        func waitOffline() async throws {
            isLost.change { $0 = true }
            order.change { $0 = [] }
            try await store.want(hash)
            #expect(try await transfers.serveWants() == clock.now + .seconds(5))
            let end = clock.now + .seconds(36_000)
            while let next = try await transfers.serveWants(), next < end {
                clock.advance(by: next - clock.now)
            }
            // After 5, 10, 20 and 40 seconds, and then each minute.
            #expect(600...605 ~= order.value.count, "\(order.value.count)")
            #expect(try await store.want(for: hash)?.attempts == 0)
            isLost.change { $0 = false }
            order.change { $0 = [] }
            #expect(try await transfers.serveWants() == clock.now + .seconds(60))
            #expect(order.value == [])
        }
        try await waitOffline()
        try await waitOffline()
        await transfers.goOn()
        #expect(try await transfers.serveWants() == nil)
        #expect(store.blobs.contains(hash))

        try FileManager.default.removeItem(at: store.blobs.url(for: hash))
        try await waitOffline()
        // The answer to the first request for another file is enough.
        front.after { _, key in
            let end = ContinuousClock.now + .seconds(5)
            while key == self.key(large), order.value.count(where: { $0 == large }) == 2,
                !order.value.contains(hash), .now < end
            { try await Task.sleep(for: .milliseconds(1)) }
        }
        try await store.want(large)
        #expect(try await transfers.serveWants() == nil)
        #expect(order.value.count { $0 == hash } == 1)
        #expect(order.value.prefix(3).contains(hash))
        #expect(store.blobs.contains(hash))
    }

    /// Another error is an answer, so it counts, and nothing that others get ends its backoff.
    @Test(.timeLimit(.minutes(5))) func lostAndThenRefused() async throws {
        let store = try makeStore(), clock = TimeBox()
        let hash = try await upload(Data("wanted".utf8))
        let front = HookedStore(bucket)
        front.before { _, _ in throw InMemoryObjectStore.Fault(.get).error }
        try await store.want(hash)
        let transfers = transfers(store, front) { clock.now }
        #expect(try await transfers.serveWants() == clock.now + .seconds(5))
        front.before { _, _ in
            throw ObjectStoreError.http(status: 403, code: nil, message: nil, request: "test")
        }
        clock.advance(by: .seconds(5))
        for _ in 0..<2 {
            #expect(try await transfers.serveWants() == clock.now + .seconds(30))
            #expect(try await store.want(for: hash)?.attempts == 1)
            await transfers.goOn()
        }
    }

    /// Why a pinned file didn't come is no longer said once the bucket turns out to lack it, as
    /// its want says that.
    @Test func lostAndThenMissing() async throws {
        let store = try makeStore()
        let hash = try await pin(Self.small(1), in: store)[0]
        try await bucket.delete(key(hash))
        let front = HookedStore(bucket)
        front.before { _, _ in throw InMemoryObjectStore.Fault(.get).error }
        let transfers = transfers(store, front)
        #expect(try await transfers.serveWants() == nil)
        #expect(await transfers.problem != nil)
        front.before(nil)
        await transfers.goOn()
        #expect(try await transfers.serveWants() != nil)
        #expect(try await store.want(for: hash)?.error?.contains("blob-not-in-remote") == true)
        #expect(await transfers.problem == nil)
    }

    /// If so many files of clients fail that no pinned one is tried, what an engine before this
    /// one said of those stands.
    @Test func onlyClientsWereTried() async throws {
        let store = try makeStore()
        _ = try await pin(Self.small(1), in: store)
        try await store.want(Set((0..<20).map { ContentHash(of: Data("wanted \($0)".utf8)) }))
        let front = HookedStore(bucket)
        front.before { _, _ in throw InMemoryObjectStore.Fault(.get).error }
        let transfers = BlobTransfers(
            remote: RemoteGraph(
                store: front, prefix: "", keys: testKeys(), retries: RetryPolicy(attempts: 1) { _ in }),
            store: store, cache: cache, problem: ObjectStoreError.unsuitable("before"))
        _ = try await transfers.serveWants()
        #expect(await transfers.problem as? ObjectStoreError == .unsuitable("before"))
        #expect(await bucket.requestCounts[.get] == nil)
        front.before(nil)
        await transfers.goOn()
        _ = try await transfers.serveWants()
        #expect(await transfers.problem == nil)
    }

    /// Discovery works, and each file fails so slowly that one succeeds before 20 files have
    /// failed, so that the pass goes on. Its end isn't awaited to say why no file comes.
    @Test(.timeLimit(.minutes(5))) func saysWhyDuringALongPass() async throws {
        let store = try makeStore(), clock = TimeBox()
        _ = try await pin(Self.small(100), in: store)
        let front = HookedStore(bucket), requests = Shared(0), silent = Shared(0)
        let transfers = transfers(store, front) { clock.now }
        front.before { _, _ in
            // Three requests for a file.
            if requests.change({ $0 += 1; return $0 }) % 48 == 0 { await transfers.goOn() }
            if await transfers.problem == nil { silent.change { $0 += 1 } }
            throw InMemoryObjectStore.Fault(.get).error
        }
        _ = try await transfers.serveWants()
        // Each file twice, as the bucket has answered in between.
        #expect(requests.value == 600)
        #expect(silent.value < 100, "\(silent.value)")
    }

    /// Two files don't come, and nobody wants one of them any more. The other still doesn't come,
    /// whether it waits for an answer of the bucket or for the end of its backoff.
    @Test(arguments: [false, true], [0, 1]) func oneOfTwoIsNoLongerWanted(
        counts: Bool, unwanted: Int
    ) async throws {
        let store = try makeStore(), clock = TimeBox()
        let hashes = try await pin(Self.small(2), in: store)
        let front = HookedStore(bucket)
        front.before { _, _ in throw InMemoryObjectStore.Fault(.get).error }
        let transfers = transfers(store, front, requestsInFlight: 1) { clock.now }
        _ = try await transfers.serveWants()
        if counts {
            await transfers.goOn()
            _ = try await transfers.serveWants()
        }
        for (hash, isSaid) in [(hashes[unwanted], true), (hashes[1 - unwanted], false)] {
            #expect(await transfers.problem != nil)
            try await store.run("DELETE FROM blob_want WHERE hash = x'\(hash.hex)'")
            _ = try await transfers.serveWants()
            #expect(await (transfers.problem != nil) == isSaid)
        }
    }

    /// A client's file is tried again when it is due, also while another request takes long.
    @Test(.timeLimit(.minutes(5))) func dueWhileAnotherIsUnderWay() async throws {
        let store = try makeStore(), clock = TimeBox()
        _ = try await pin(Self.small(1), in: store)
        let hash = try await upload(Data("wanted".utf8))
        let front = HookedStore(bucket), times = Shared<[ContinuousClock.Instant]>([])
        front.before { _, key in
            if key == self.key(hash) {
                if times.change({ $0.append(clock.now); return $0.count }) == 1 {
                    throw InMemoryObjectStore.Fault(.get).error
                }
            } else {
                try await store.want(hash)
                let end = ContinuousClock.now + .seconds(10)
                while times.value.count < 2, .now < end {
                    try await Task.sleep(for: .milliseconds(1))
                }
                #expect(times.value.count == 2)
            }
        }
        let transfers = BlobTransfers(
            remote: RemoteGraph(
                store: front, prefix: "", keys: testKeys(),
                retries: RetryPolicy(attempts: 1) { _ in }),
            store: store, cache: cache, requestsInFlight: 1, now: { clock.now },
            sleep: { clock.advance(by: $0) })
        #expect(try await transfers.serveWants() == nil)
        #expect(times.value.count == 2)
        #expect(times.value.last! - times.value[0] == .seconds(5))
        #expect(try await store.wants() == [])
    }

    /// A client's file that is pinned too, and is in the list of those to fetch already, isn't
    /// asked for again right after it failed.
    @Test func clientFileThatIsPinned() async throws {
        let store = try makeStore(), clock = TimeBox()
        let hashes = try await pin(Self.small(5), in: store)
        let front = HookedStore(bucket), requests = Shared(0)
        front.before { _, key in
            if key == self.key(hashes[0]) { try await store.want(hashes[3]) }
            guard key == self.key(hashes[3]) else { return }
            requests.change { $0 += 1 }
            throw ObjectStoreError.http(status: 403, code: nil, message: nil, request: "test")
        }
        let transfers = transfers(store, front, requestsInFlight: 1) { clock.now }
        #expect(try await transfers.serveWants() == clock.now + .seconds(30))
        #expect(requests.value == 1)
        #expect(try await store.want(for: hashes[3])?.attempts == 1)
    }

    /// The connection is lost while many requests are under way. That says nothing about any
    /// of the files, and once it is back all of them come.
    @Test func lostWhileManyAreUnderWay() async throws {
        let store = try makeStore()
        let hashes = try await pin(Self.small(100), in: store)
        let front = HookedStore(bucket), requests = Shared(0)
        front.before { _, _ in
            // 16 files with three requests each.
            if 30..<78 ~= requests.change({ $0 += 1; return $0 }) {
                throw InMemoryObjectStore.Fault(.get).error
            }
        }
        #expect(try await transfers(store, front).serveWants() == nil)
        #expect(try await store.wants() == [])
        for hash in hashes { #expect(try await store.want(for: hash)?.attempts == 0) }
    }

    /// If others come, the connection is there, so a file that never does has a backoff.
    @Test func neverComesAmongOthers() async throws {
        let store = try makeStore(), clock = TimeBox()
        let bad = try await pin(Self.small(41), in: store)[7]
        let front = HookedStore(bucket), requests = Shared(0)
        front.before { _, key in
            guard key == self.key(bad) else { return }
            requests.change { $0 += 1 }
            throw InMemoryObjectStore.Fault(.get).error
        }
        let transfers = transfers(store, front) { clock.now }
        #expect(try await transfers.serveWants() == clock.now + .seconds(30))
        #expect(try await store.wants().map(\.hash) == [bad])
        let want = try await store.want(for: bad)
        #expect(want?.attempts == 1)
        #expect(want?.error?.contains("Could not reach object storage") == true)
        // Twice, with three requests each time.
        #expect(requests.value == 6)
        await transfers.goOn()
        #expect(try await transfers.serveWants() == clock.now + .seconds(30))
        #expect(requests.value == 6)
    }

    /// Nothing else is wanted, and discovery works: a file whose third part never comes is asked
    /// for less and less often, and the first two are fetched only once.
    @Test func neverComesAlone() async throws {
        let store = try makeStore(), clock = TimeBox()
        let hash = try await pin([Self.large], in: store)[0]
        // Since a download began, and in all. Of a later one, the first chunk counts as a part.
        let front = HookedStore(bucket), answers = Shared(0), parts = Shared(0), lost = Shared(0)
        front.before { _, _ in
            if answers.value < (parts.value < 2 ? 3 : 2) { return }
            if lost.change({ $0 += 1; return $0 }) % 3 == 0 { answers.change { $0 = 0 } }
            throw InMemoryObjectStore.Fault(.get).error
        }
        front.after { _, _ in
            // The first request only tells the size.
            if answers.change({ $0 += 1; return $0 }) > 1 { parts.change { $0 += 1 } }
        }
        let transfers = transfers(store, front) { clock.now }
        #expect(try await transfers.serveWants() == nil)
        // It isn't known yet whether the connection was lost.
        #expect(try await store.want(for: hash)?.error == nil)
        #expect(await transfers.problem != nil)
        await transfers.goOn()
        #expect(try await transfers.serveWants() == clock.now + .seconds(30))
        #expect(try await store.want(for: hash)?.attempts == 1)
        #expect(parts.value == 3)
        // Nine hours in which each discovery comes after 5 minutes.
        for _ in 0..<108 {
            clock.advance(by: .seconds(300))
            await transfers.goOn()
            _ = try await transfers.serveWants()
        }
        // After 1, 2, 3, 4, 8, 16 and 32 minutes, or at the discovery after that, and then hourly.
        #expect(parts.value <= 1 + 18)
        #expect(lost.value == (parts.value - 1) * 3)
        #expect(temporaryFiles(of: store).count == 1)
    }

    /// A file that alone doesn't come is asked for less and less often, also for a client.
    @Test func neverComesForAClient() async throws {
        let store = try makeStore(), clock = TimeBox()
        let hash = try await upload(Data("wanted".utf8))
        let front = HookedStore(bucket), requests = Shared(0)
        front.before { _, _ in
            requests.change { $0 += 1 }
            throw InMemoryObjectStore.Fault(.get).error
        }
        try await store.want(hash)
        let transfers = transfers(store, front) { clock.now }
        for _ in 0..<24 {
            await transfers.goOn()
            let nextDiscovery = clock.now + .seconds(300)
            while let next = try await transfers.serveWants(), next < nextDiscovery {
                try #require(next > clock.now)
                clock.advance(by: next - clock.now)
            }
            clock.advance(by: nextDiscovery - clock.now)
        }
        // 8 until a discovery shows that the connection is there, and then ever fewer.
        #expect(20...40 ~= requests.value, "\(requests.value)")
        #expect(try await store.want(for: hash)?.error != nil)
    }

    /// While a client's file is under way, no request for a pinned one begins, though there
    /// may be more requests.
    @Test(arguments: [false, true]) func pinnedOnesPauseForAClient(ofAnotherProgram: Bool) async throws {
        let store = try makeStore()
        let client = ofAnotherProgram ? try LogStore(at: store.directory, options: .test()) : store
        _ = try await pin(Self.small(40), in: store)
        let hash = try await upload(Data("wanted".utf8))
        let front = HookedStore(bucket), begun = Shared(0), isAsked = Shared(false)
        front.before { _, key in
            guard key == self.key(hash) else {
                if begun.change({ $0 += 1; return $0 }) == 1 { try await client.want(hash) }
                while !isAsked.value { try await Task.sleep(for: .milliseconds(1)) }
                return
            }
            let before = begun.value
            isAsked.change { $0 = true }
            // Those that are under way end now.
            try await Task.sleep(for: .milliseconds(100))
            #expect(begun.value == before)
        }
        #expect(try await transfers(store, front, requestsInFlight: 4).serveWants() == nil)
        #expect(isAsked.value && begun.value == 40)
    }

    /// It was waiting for its turn as a pinned one.
    @Test(.timeLimit(.minutes(5))) func countsAFileOnceThatAClientWantsToo() async throws {
        let store = try makeStore()
        let hashes = try await pin(Self.small(3), in: store)
        let front = HookedStore(bucket), begun = Shared<[String]>([]), isHeld = Shared(true)
        front.before { _, key in
            begun.change { $0.append(key) }
            while isHeld.value { try await Task.sleep(for: .milliseconds(1)) }
        }
        let transfers = transfers(store, front, requestsInFlight: 1)
        let task = Task { try await transfers.serveWants() }
        while begun.value.isEmpty { try await Task.sleep(for: .milliseconds(1)) }
        #expect(await transfers.activity?.all == 3)
        let wanted = try #require(hashes.first { key($0) != begun.value[0] })
        try await store.want(wanted)
        while begun.value.count < 2 { try await Task.sleep(for: .milliseconds(1)) }
        #expect(await transfers.activity?.all == 3)
        isHeld.change { $0 = false }
        #expect(try await task.value == nil)
    }

    /// With each file that ends, those that clients ask for are taken out of all that wait.
    @Test func takesOutAFileWithoutLookingAtTheOthers() {
        struct File: Hashable {
            let number: Int
            let comparisons: Shared<Int>

            static func == (a: Self, b: Self) -> Bool {
                a.comparisons.change { $0 += 1 }
                return a.number == b.number
            }
            func hash(into hasher: inout Hasher) { hasher.combine(number) }
        }
        let comparisons = Shared(0), all = 10_000
        var waiting = WaitingFiles((1...all).map { File(number: $0, comparisons: comparisons) })
        var came: [Int] = []
        while let file = waiting.popFirst() {
            came.append(file.number)
            waiting.remove(File(number: all + 1, comparisons: comparisons))
            if file.number == 1 { waiting.remove(File(number: 3, comparisons: comparisons)) }
            #expect(waiting.count == all - came.count - 1)
        }
        #expect(came == (1...all).filter { $0 != 3 })
        #expect(comparisons.value < 10 * all, "\(comparisons.value)")
    }

    /// An answer that was lost.
    @Test func countsAnewWhatIsSentAgain() async throws {
        let front = HookedStore(bucket), sent = Shared<[Int64]>([]), isLost = Shared(true)
        front.sending { _, onProgress in onProgress(5) }
        front.after { _, _ in
            guard isLost.change({ defer { $0 = false }; return $0 }) else { return }
            throw ObjectStoreError.transport(code: -1005, description: "lost", request: "PUT")
        }
        let remote = RemoteGraph(
            store: front, prefix: "", keys: testKeys(), retries: RetryPolicy(attempts: 2) { _ in })
        try await remote.put(.data(Data(count: 5)), as: .directory) { count in
            sent.change { $0.append(count) }
        }
        #expect(sent.value == [5, 0, 5])
    }

    /// Each file that is stored could be one that a client asked for meanwhile.
    @Test func readsAllWantsOnlyIfAClientMayHaveAsked() async throws {
        func steps(for files: Int) async throws -> Int {
            let store = try makeStore()
            _ = try await pin(Self.small(files), in: store)
            let before = await store.stepsRun()
            #expect(try await transfers(store, bucket, requestsInFlight: 1).serveWants() == nil)
            return await store.stepsRun() - before
        }
        let (few, many) = (try await steps(for: 100), try await steps(for: 400))
        #expect(many < 5 * few, "\(few), \(many)")
    }

    /// Only the memory of the engine holds the times of the next tries.
    @Test func triesPinnedOnesAtOnceAfterARestart() async throws {
        let store = try makeStore(), start = ContinuousClock.now, isDown = Shared(true)
        let hash = try #require(try await pin(Self.small(1), in: store).first)
        let front = HookedStore(bucket)
        front.before { _, _ in
            guard isDown.value else { return }
            throw ObjectStoreError.http(status: 503, code: "SlowDown", message: "", request: "GET")
        }
        let first = transfers(store, front, now: { start })
        #expect(try await first.serveWants() == start + .seconds(30))
        isDown.change { $0 = false }
        #expect(try await first.serveWants() == start + .seconds(30))
        #expect(!store.blobs.contains(hash))
        #expect(try await transfers(store, front, now: { start }).serveWants() == nil)
        #expect(store.blobs.contains(hash))
    }

    /// Pinning reads no file, so a damaged one counts as there.
    @Test func pinningChecksNoContent() async throws {
        let store = try makeStore()
        let content = try store.content(Data(repeating: 1, count: 2_000))
        let hash = try #require(content.hash)
        try await store.write { try $0.setData(content, of: try $0.createNode()) }
        let file = store.blobs.url(for: hash)
        try FileManager.default.removeItem(at: file)
        try Data("damaged".utf8).write(to: file)
        try await store.keepAllFiles(true)
        _ = try await store.pinArrivals(since: PinnedFiles())
        #expect(try await store.want(for: hash)?.reasons == .pinnedByAll)
        #expect(try await store.wants() == [])
        #expect(throws: (any Error).self) { try store.blobs.read(hash) }
    }

    /// The time that is shown with why pinned files don't come.
    @Test func whenPinnedOnesAreTriedAgain() async throws {
        let store = try makeStore(), start = ContinuousClock.now
        _ = try await pin(Self.small(1), in: store)
        let front = HookedStore(bucket)
        front.before { _, _ in
            throw ObjectStoreError.http(status: 503, code: "SlowDown", message: "", request: "GET")
        }
        let transfers = transfers(store, front, now: { start })
        #expect(try await transfers.serveWants() == start + .seconds(30))
        #expect(await transfers.problem != nil)
        #expect(await transfers.nextRetry == start + .seconds(30))
    }

    /// If the disk is slow, only so many files wait there for being stored.
    @Test func fewWaitForASlowDisk() async throws {
        let store = try makeStore()
        let hashes = try await pin(Self.small(250), in: store)
        let front = HookedStore(bucket), requests = Shared(0), hasBegun = Shared(false)
        // Opening a pipe takes until somebody writes to it, so the flush of this folder waits.
        let folder = store.blobs.url(for: hashes[0]).deletingLastPathComponent().path
        front.before { _, key in
            requests.change { $0 += 1 }
            if key == self.key(hashes[0]) {
                #expect(mkfifo(folder, 0o600) == 0)
                hasBegun.change { $0 = true }
                return
            }
            while !hasBegun.value { try await Task.sleep(for: .milliseconds(1)) }
            try await Task.sleep(for: .milliseconds(20))
        }
        let transfers = transfers(store, front)
        let serving = Task { try await transfers.serveWants() }
        var last = -1
        while requests.value != last || last < BlobTransfers.mostWaiting {
            last = requests.value
            try await Task.sleep(for: .milliseconds(200))
        }
        // Those that wait, those under way when that was full, and the group that is stored.
        #expect(last <= BlobTransfers.mostWaiting + 2 * 16)
        let end = open(folder, O_WRONLY)
        unlink(folder)
        close(end)
        // Its folder couldn't be made.
        #expect(try await serving.value != nil)
        let left = try await store.wants().map(\.hash)
        #expect(left.first == hashes[0] && left.allSatisfy { $0.hex.prefix(2) == hashes[0].hex.prefix(2) })
    }

    /// A full disk isn't tried with every file, and each that was tried has its own backoff.
    @Test func fullDisk() async throws {
        let store = try makeStore(), clock = TimeBox()
        let hashes = try await pin(Self.small(50), in: store)
        let transfers = transfers(store, bucket, requestsInFlight: 1) { clock.now }
        _ = try store.blobs.store(Data("a file".utf8))
        // No file can be made there.
        #expect(chmod(store.blobs.root.path, 0o500) == 0)
        #expect(try await transfers.serveWants() == nil)
        #expect(chmod(store.blobs.root.path, 0o755) == 0)
        // What can't be stored isn't downloaded.
        #expect(await bucket.requestCounts[.get] == nil)
        for (i, hash) in hashes.enumerated() {
            let want = try await store.want(for: hash)
            #expect(want?.attempts == (i < 20 ? 1 : 0))
            #expect((want?.error != nil) == (i < 20))
        }
        // The others come first now, and those when their time is over.
        await transfers.goOn()
        #expect(try await transfers.serveWants() == clock.now + .seconds(30))
        #expect(hashes.map(store.blobs.contains) == hashes.indices.map { $0 >= 20 })
        clock.advance(by: .seconds(30))
        #expect(try await transfers.serveWants() == nil)
        #expect(try await store.wants() == [])
    }

    func makeStore(free: Shared<Int64>) throws -> LogStore {
        var options = LogStore.Options.test()
        options.availableSpace = { _ in free.value }
        return try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph, options: options)
    }

    /// No request is made for a file that nobody waits for, until there is space.
    @Test func keepsSpaceFree() async throws {
        let free = Shared(LogStore.spaceLeftFree - 1)
        let store = try makeStore(free: free)
        let hashes = try await pin(Self.small(30), in: store)
        let opened = try await upload(Self.large)
        try await store.want(opened)
        let transfers = transfers(store, bucket)
        #expect(try await transfers.serveWants() == nil)
        #expect(store.blobs.contains(opened))
        #expect(!hashes.contains(where: store.blobs.contains))
        #expect(await bucket.requestCounts[.get] == 4)
        #expect(await transfers.problem.map { "\($0)" } == """
            Not all files are downloaded, since the disk has only 1 GB free, and 1 GB of it is left \
            alone. Free some space, and the download goes on by itself, or turn off ge sync all-files. \
            Files that you open are downloaded all the same (not-enough-space)
            """)
        #expect(try await store.wants().allSatisfy { $0.attempts == 0 && $0.error == nil })

        free.change { $0 = LogStore.spaceLeftFree }
        #expect(try await transfers.serveWants() == nil)
        #expect(hashes.allSatisfy(store.blobs.contains))
        #expect(await transfers.problem == nil)
    }

    /// The others still come. A part of it is downloaded only if all of it fits.
    @Test func fileThatDoesNotFit() async throws {
        let free = Shared(LogStore.spaceLeftFree + 5_000_000), start = ContinuousClock.now
        let store = try makeStore(free: free)
        let hashes = try await pin(Self.small(3) + [Self.large], in: store)
        let large = ContentHash(of: Self.large)
        let transfers = transfers(store, bucket, now: { start })
        #expect(try await transfers.serveWants() == start + .seconds(30))
        #expect(hashes.filter { !store.blobs.contains($0) } == [large])
        #expect(await bucket.requestCounts[.get] == 4)
        let problem = try #require(await transfers.problem as? LacksSpace)
        #expect("\(problem)".hasPrefix("A file of 9"), "\(problem)")
        #expect(LacksSpace.isOne("\(problem)"))
        #expect(try await store.want(for: large)?.error == "\(problem)")

        free.change { $0 += 5_000_000 }
        #expect(try await transfers.serveWants() == nil)
        #expect(store.blobs.contains(large))
        #expect(await transfers.problem == nil)
    }

    /// Something else fills the disk meanwhile.
    @Test func spaceThatGoesDuringADownload() async throws {
        let free = Shared(LogStore.spaceLeftFree + 20_000_000)
        let store = try makeStore(free: free)
        let hash = try await pin([Self.large], in: store)[0]
        let front = HookedStore(bucket), requests = Shared(0)
        front.before { _, _ in
            requests.change { $0 += 1 }
            if requests.value == 2 { free.change { $0 = LogStore.spaceLeftFree } }
        }
        let transfers = transfers(store, front)
        #expect(try await transfers.serveWants() != nil)
        #expect(requests.value == 2)
        #expect(!store.blobs.contains(hash) && temporaryFiles(of: store).isEmpty)
        #expect(await transfers.problem is LacksSpace)
    }

    /// Files that the bucket lacks say nothing about the others.
    @Test func manyMissing() async throws {
        let store = try makeStore()
        let hashes = try await pin(Self.small(60), in: store)
        for hash in hashes.prefix(50) { try await bucket.delete(key(hash)) }
        #expect(try await transfers(store, bucket).serveWants() != nil)
        #expect(hashes.map(store.blobs.contains) == hashes.indices.map { $0 >= 50 })
        for hash in hashes.prefix(50) {
            #expect(try await store.want(for: hash)?.error?.contains("blob-not-in-remote") == true)
        }
        #expect(try await store.missingFiles() == Set(hashes.prefix(50)))
    }

    /// Only the part of a large file stays, and nobody is told of an error.
    @Test func cancelledInTheMiddle() async throws {
        let store = try makeStore()
        let hashes = try await pin([Self.large] + Self.small(60), in: store)
        let front = HookedStore(bucket), requests = Shared(0)
        front.before { _, _ in
            if requests.change({ $0 += 1; return $0 }) > 40 {
                try await Task.sleep(for: .seconds(1_000))
            }
        }
        let transfers = transfers(store, front)
        let serving = Task { try await transfers.serveWants() }
        while requests.value < 50 { try await Task.sleep(for: .milliseconds(1)) }
        serving.cancel()
        await #expect(throws: CancellationError.self) { try await serving.value }
        let part = ".tmp-download-\(ContentHash(of: Self.large).hex)"
        #expect(temporaryFiles(of: store).allSatisfy { $0 == part })
        for hash in hashes {
            let want = try await store.want(for: hash)
            #expect(want?.error == nil && want?.attempts == 0)
        }
        // What isn't marked is still wanted, and what is marked is here.
        let wanted = Set(try await store.wants().map(\.hash))
        #expect(!wanted.isEmpty)
        #expect(try hashes.allSatisfy { try wanted.contains($0) || store.blobs.isIntact($0) })
        front.before(nil)
        #expect(try await transfers.serveWants() == nil)
        #expect(try await store.wants() == [])
        #expect(temporaryFiles(of: store) == [])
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

    /// A power loss could take the name of a file that the database calls here.
    @Test func flushesTheNameOfADownload() async throws {
        let store = try makeStore()
        let hash = try await upload(Data(repeating: 1, count: 2_000))
        let folder = store.blobs.url(for: hash).deletingLastPathComponent()
        try FileManager.default.createDirectory(at: folder, withIntermediateDirectories: true)
        try await store.want(hash)
        let transfers = transfers(store, bucket)
        // Files can be made in it, and it can't be opened for a flush.
        #expect(chmod(folder.path, 0o300) == 0)
        defer { chmod(folder.path, 0o755) }
        #expect(try await transfers.serveWants() != nil)
        #expect(await bucket.requestCounts[.get] == 1)
        #expect(try await store.want(for: hash)?.error != nil)
        #expect(chmod(folder.path, 0o755) == 0)
        try await store.want(hash)
        #expect(try await transfers.serveWants() == nil)
        #expect(try await store.want(for: hash) == nil)
    }

    /// Another graph has taken the place of this one. A file that comes is in that one then, so
    /// this one must go on wanting it.
    @Test func graphMovedBeforeADownload() async throws {
        let store = try makeStore(), other = try makeStore().directory
        let content = Data(repeating: 1, count: 2_000)
        let hash = try await upload(content)
        try await store.want(hash)
        let place = store.directory, away = temporaryGraphDirectory("away")
        try FileManager.default.createDirectory(
            at: away.deletingLastPathComponent(), withIntermediateDirectories: true)
        try FileManager.default.moveItem(at: place, to: away)
        try FileManager.default.moveItem(at: other, to: place)
        await #expect {
            try await transfers(store, bucket).serveWants()
        } throws: { "\($0)".contains("(graph-moved)") }
        #expect(store.blobs.contains(hash))
        #expect(try await store.want(for: hash)?.reasons == .client)

        try FileManager.default.moveItem(at: place, to: other)
        try FileManager.default.moveItem(at: away, to: place)
        #expect(!store.blobs.contains(hash))
        #expect(try await transfers(store, bucket).serveWants() == nil)
        #expect(try store.blobs.read(hash) == content)
    }

    /// Pinning all files sets `present_at` for a file that is here only once its name is
    /// durable, and once the folder can be opened again it ends up present without a download.
    @Test(arguments: [false, true])
    func pinArrivalsFlushesAFileThatIsThere(atRoot: Bool) async throws {
        let store = try makeStore()
        let content = Data(repeating: 1, count: 2_000)
        let stored = try store.content(content)
        let hash = try #require(stored.hash)
        try await store.write { try $0.setData(stored, of: try $0.createNode()) }
        try await store.keepAllFiles(true)
        let path = atRoot
            ? store.blobs.root.path
            : store.blobs.url(for: hash).deletingLastPathComponent().path
        #expect(chmod(path, 0o300) == 0)
        defer { chmod(path, 0o755) }
        _ = try await store.pinArrivals(since: PinnedFiles())
        #expect(try await store.wants().map(\.hash) == [hash])
        // Such a file waits for Wi-Fi, unless a client wants it too.
        #expect(try await store.want(for: hash)?.reasons == .pinnedByAll)
        #expect(chmod(path, 0o755) == 0)
        let transfers = BlobTransfers(remote: remote, store: store, cache: cache)
        #expect(try await transfers.serveWants() == nil)
        #expect(try await store.wants() == [])
        #expect(try await store.want(for: hash)?.reasons == .pinnedByAll)
        #expect(await bucket.requestCounts[.get] == nil)
    }

    @Test func inlineContentIsNotPinned() async throws {
        let store = try makeStore()
        let content = try store.content(Data(repeating: 1, count: 2_000))
        try await store.write {
            try $0.setData(content, of: try $0.createNode())
            try $0.setData(.inline(Data("text".utf8)), of: try $0.createNode())
        }
        try await store.keepAllFiles(true)
        _ = try await store.pinArrivals(since: PinnedFiles())
        #expect(try await store.count("blob_want") == 1)
        #expect(try await store.want(for: content.hash!)?.reasons == .pinnedByAll)
    }

    /// A second pass with nothing new flushes nothing, also on a new engine starting over.
    @Test func pinArrivalsFlushesNothingWhenNothingIsNew() async throws {
        let store = try makeStore()
        let first = try store.content(Data(repeating: 1, count: 2_000))
        try await store.write { try $0.setData(first, of: try $0.createNode()) }
        try await store.keepAllFiles(true)
        let pinned = try await store.pinArrivals(since: PinnedFiles())
        #expect(await store.pinFlushes == 1)
        #expect(try await store.wants() == [])
        _ = try await store.pinArrivals(since: pinned)
        _ = try await store.pinArrivals(since: PinnedFiles())
        #expect(await store.pinFlushes == 1)
        let second = try store.content(Data(repeating: 2, count: 2_000))
        try await store.write { try $0.setData(second, of: try $0.createNode()) }
        _ = try await store.pinArrivals(since: PinnedFiles())
        #expect(await store.pinFlushes == 2)
        _ = try await store.pinArrivals(since: PinnedFiles())
        #expect(await store.pinFlushes == 2)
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

/// Notes the parts that are asked for, and stops the engine, or loses the connection, at the one
/// after some of them.
private struct PartsStore: PassingObjectStore {
    let base: any ObjectStore
    let parts = Shared<[Range<Int64>]>([])
    var stop: (after: Int, error: any Error)?
    /// What is behind this never comes.
    var end = Int64.max
    var before: @Sendable () async throws -> Void = {}

    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        try await before()
        if range.upperBound > end { throw InMemoryObjectStore.Fault(.get).error }
        if let stop, parts.value.count >= stop.after { throw stop.error }
        parts.change { $0.append(range) }
        return try await base.get(key, range: range, of: etag)
    }

    var bytes: Int64 { parts.value.reduce(0) { $0 + Int64($1.count) } }
}

/// Damages what the read with this number brings, from 1.
private struct DamagingStore: PassingObjectStore {
    let base: any ObjectStore
    let number: Int
    private let reads = Shared(0)

    init(_ base: any ObjectStore, at number: Int) {
        (self.base, self.number) = (base, number)
    }

    private func received(_ data: Data) -> Data {
        guard reads.change({ $0 += 1; return $0 }) == number else { return data }
        return data.dropLast() + [data.last! ^ 1]
    }

    func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult {
        let result = try await base.get(key, unless: known, limit: limit)
        guard case .object(var object) = result else {
            reads.change { $0 += 1 }
            return result
        }
        object.data = received(object.data)
        return .object(object)
    }
    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        let result = try await base.get(key, range: range, of: etag)
        guard case .bytes(let bytes) = result else { return result }
        return .bytes(received(bytes))
    }
}

/// Gives the bytes of another object as parts of the one that is there.
private struct JunkStore: PassingObjectStore {
    let base: any ObjectStore
    let object: Data

    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        guard case .bytes = try await base.get(key, range: range, of: etag) else { return .changed }
        return .bytes(object.subdata(in: Int(range.lowerBound)..<Int(range.upperBound)))
    }
}

/// Answers the first read of a part with a whole object.
private struct WholeStore: PassingObjectStore {
    let base: any ObjectStore
    let object: Data
    private let isFirst = Shared(true)

    init(base: any ObjectStore, object: Data) { (self.base, self.object) = (base, object) }

    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        if isFirst.change({ defer { $0 = false }; return $0 }) { return .bytes(object) }
        return try await base.get(key, range: range, of: etag)
    }
}

/// Runs `before` before each read of a part.
private struct ReplacingStore: PassingObjectStore {
    let base: any ObjectStore
    let before: @Sendable () async throws -> Void

    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        try await before()
        return try await base.get(key, range: range, of: etag)
    }
}

extension LogStore {
    func run(_ sql: String) throws { try db.execute(sql) }
}
