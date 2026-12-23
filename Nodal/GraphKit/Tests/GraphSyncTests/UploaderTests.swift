import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// Passes requests on until the engine is to crash, at the request with this
/// number, before or after it takes effect. From then on every request fails.
final class CrashingObjectStore: ObjectStore {
    struct Crash: Error {}

    let store: any ObjectStore
    private let crashAt: Int
    private let afterwards: Bool
    private let count = Mutex(0)

    init(_ store: any ObjectStore, at crashAt: Int, afterwards: Bool) {
        (self.store, self.crashAt, self.afterwards) = (store, crashAt, afterwards)
    }

    private func request<T>(_ body: () async throws -> T) async throws -> T {
        let number = count.withLock { count in
            defer { count += 1 }
            return count
        }
        guard number < crashAt || (number == crashAt && afterwards) else { throw Crash() }
        let result = try await body()
        if number == crashAt { throw Crash() }
        return result
    }

    func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition
    ) async throws -> WriteResult {
        try await request { try await store.put(key, content, if: condition) }
    }
    func get(_ key: String, unless known: ETag?) async throws -> ReadResult {
        try await request { try await store.get(key, unless: known) }
    }
    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        try await request { try await store.get(key, range: range, of: etag) }
    }
    func head(_ key: String) async throws -> ObjectInfo? {
        try await request { try await store.head(key) }
    }
    func delete(_ key: String) async throws {
        try await request { try await store.delete(key) }
    }
    func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage {
        try await request {
            try await store.list(
                prefix: prefix, delimiter: delimiter, startAfter: startAfter,
                continuationToken: continuationToken, maxKeys: maxKeys)
        }
    }
}

extension LogStore {
    func run(_ sql: String) throws { try db.execute(sql) }

    fileprivate func count(_ from: String) throws -> Int64 {
        try db.row("SELECT count(*) FROM \(from)")!.int(0)
    }
}

extension Data {
    fileprivate var hexDigits: String { map { String(format: "%02x", $0) }.joined() }
}

@Suite struct UploaderTests {
    let bucket = InMemoryObjectStore()
    let cache = temporaryGraphDirectory("cache")

    init() throws {
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
    }

    func remote(_ store: (any ObjectStore)? = nil) -> RemoteGraph {
        RemoteGraph(
            store: store ?? bucket, prefix: "", keys: testKeys(),
            retries: RetryPolicy(attempts: 3) { _ in })
    }

    func makeStore() throws -> LogStore {
        try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph,
            options: options)
    }

    var options: LogStore.Options {
        LogStore.Options(
            now: { 1_760_000_000_000 }, machineID: { Data(repeating: 7, count: 16) })
    }

    func uploader(_ store: LogStore, _ remote: RemoteGraph? = nil) -> Uploader {
        Uploader(
            remote: remote ?? self.remote(), store: store,
            options: .init(name: "Mac", program: "test", cache: cache))
    }

    func write(_ store: LogStore, _ count: Int) async throws {
        for _ in 0..<count { try await store.write { _ = try $0.createNode() } }
    }

    /// One start of an engine: the check, an upload and a discovery.
    func sync(
        _ store: LogStore, _ objects: (any ObjectStore)? = nil,
        waiting: [DeviceID: Uploader.Waiting] = [:]
    ) async throws {
        let remote = remote(objects)
        let uploader = uploader(store, remote)
        #expect(try await uploader.check() == .ready)
        #expect(try await uploader.sendWaitingChanges() == waiting)
        try await store.recordCut()
        #expect(try await uploader.upload() == .done)
        let report = try await Discovery(
            remote: remote, store: store, options: .init(cache: cache)
        ).run(ownStatus: uploader.statusETag) { reading in
            Issue.record("the own status changed: \(reading)")
        }
        #expect(report == .init())
    }

    func status(_ device: DeviceID) async throws -> DeviceStatus? {
        guard case .found(let version) = try await remote().status(of: device),
            case .valid(let status) = version.content
        else { return nil }
        return status
    }

    @Test func uploadsAndAnnounces() async throws {
        let (a, b) = (try makeStore(), try makeStore())
        try await write(a, 20)
        try await write(b, 3)
        for store in [a, b, a] { try await sync(store) }
        #expect(try await a.nodes().count == 24)
        #expect(try await a.nodes() == b.nodes())
        let device = try await a.deviceID()
        #expect(try await status(device)?.head == 20)
        // Lined up with a compactor's blocks.
        #expect(try await remote().segments(of: device, above: 0).segments.map(\.seqs)
            == [1...16, 17...20])
        #expect(try await b.count("op") == 23)

        // Nothing changes when nothing is new.
        let log = await bucket.writeLog.count
        let puts = await bucket.requestCounts[.put]
        for store in [a, b] { try await sync(store) }
        for store in [a, b] { try await sync(store) }
        #expect(await bucket.writeLog.count == log)
        // Each told the others once what it has applied.
        #expect(await bucket.requestCounts[.put]! <= puts! + 2)
    }

    /// The engine crashes at each request, before or after it takes effect, and
    /// starts again.
    @Test(arguments: [true, false], [true, false])
    func recoversFromCrashes(afterwards: Bool, waits: Bool) async throws {
        var number = 0
        var hasCrashed = true
        while hasCrashed {
            hasCrashed = false
            let bucket = InMemoryObjectStore()
            let (a, b) = (try makeStore(), try makeStore())
            try await write(a, 18)
            let big = try a.content(Data(repeating: 1, count: 3_000))
            try await a.write { try $0.setData(big, of: try $0.createNode(), replacingTags: []) }
            let old = try await a.deviceID()
            if waits { try await a.leaveIdentity(old) }
            do {
                try await sync(a, CrashingObjectStore(bucket, at: number, afterwards: afterwards))
            } catch is CrashingObjectStore.Crash {
                hasCrashed = true
            }
            // More is written before the engine starts again.
            try await write(a, 1)
            for store in [a, b, a] { try await sync(store, bucket) }
            #expect(try await a.nodes().count == 21, "crash at request \(number)")
            #expect(try await a.nodes() == b.nodes(), "crash at request \(number)")
            #expect(try await a.ownHistory().announced == (waits ? 1 : 20))
            if waits {
                guard case .found(let version) = try await remote(bucket).status(of: old),
                    case .valid(let status) = version.content
                else {
                    Issue.record("no status")
                    return
                }
                #expect(status.head == 19)
                #expect(try await a.count("op") == 20)
            }
            #expect(try await a.waitingIDs() == [:], "crash at request \(number)")
            let blobs = await bucket.keys.filter { $0.contains("/blobs/") }
            #expect(blobs.count == 1)
            number += 1
        }
        #expect(number > 10)
    }

    /// Requests fail with an unclear outcome, and the engine goes on.
    @Test func retriesUnclearWrites() async throws {
        let store = try makeStore()
        try await write(store, 3)
        let uploader = uploader(store)
        #expect(try await uploader.check() == .ready)
        try await store.recordCut()
        await bucket.inject(.init(.put, afterApplying: true))
        await bucket.inject(.init(.put, afterApplying: true))
        #expect(try await uploader.upload() == .done)
        #expect(try await status(store.deviceID())?.head == 3)
        #expect(try await store.ownHistory().announced == 3)
    }

    @Test func keepsTheEndOfTheCut() async throws {
        let store = try makeStore()
        try await write(store, 2)
        let uploader = uploader(store)
        _ = try await uploader.check()
        try await store.recordCut()
        try await write(store, 1)
        #expect(try await uploader.upload() == .done)
        #expect(try await store.ownHistory().announced == 2)
    }

    @Test(arguments: [true, false]) func repairsTheBucket(holdsChanges: Bool) async throws {
        let store = try makeStore()
        try await write(store, 3)
        try await sync(store)
        let device = try await store.deviceID()
        for segment in try await remote().segments(of: device, above: 0).segments {
            try await bucket.delete(remote().key(segment.name))
        }
        if !holdsChanges {
            // As on a device that started from a snapshot and has yet to fetch
            // the changes before it.
            try await store.run("DELETE FROM op")
        }
        try await write(store, 1)
        try await sync(store, waiting: holdsChanges ? [:] : [device: .behindGap([1...3])])
        let other = try makeStore()
        if holdsChanges {
            #expect(try await store.deviceID() == device)
            #expect(try await store.notices().contains { $0.hasPrefix("remote repaired: ") })
            try await sync(other)
            #expect(try await other.nodes() == store.nodes())
        } else {
            // It goes on under a new id, and what waits needs a restore.
            #expect(try await store.deviceID() != device)
            #expect(try await store.waitingIDs() == [device: 4])
            #expect(try await store.notices().contains { $0.hasPrefix("changes lost: ") })
            #expect(try await status(device)?.head == 3)
        }
    }

    /// The status announces changes that no segment holds, and the database
    /// hasn't recorded the announcement.
    @Test func uploadsWhatTheHeadCovers() async throws {
        let store = try makeStore()
        try await write(store, 2)
        let device = try await store.deviceID()
        _ = try await remote().write(
            DeviceStatus(
                graph: testGraph, device: device, head: 2, vector: [device: 2], name: "Mac",
                program: "test"),
            over: nil)
        #expect(try await uploader(store).check() == .ready)
        #expect(try await store.deviceID() == device)
        #expect(try await store.ownHistory().announced == 2)
        #expect(try await remote().segments(of: device, above: 0).segments.map(\.seqs) == [1...2])
        let other = try makeStore()
        try await sync(other)
        #expect(try await other.nodes() == store.nodes())
    }

    /// A malformed own change stops the uploads after those before it.
    @Test func stopsAtAMalformedChange() async throws {
        let store = try makeStore()
        try await write(store, 3)
        let bytes = try #require(await store.operation(
            OperationID(device: store.deviceID(), seq: 2)))
        try await store.run("UPDATE op SET bytes = x'00', length = 1 WHERE seq = 2")
        let first = uploader(store)
        #expect(try await first.check() == .ready)
        try await store.recordCut()
        #expect(try await first.upload() == .blocked)
        #expect(try await first.upload() == .blocked)
        #expect(try await store.ownHistory().announced == 1)
        #expect(try await status(store.deviceID())?.head == 1)
        #expect(try await store.notices().filter { $0.hasPrefix("upload blocked: ") }.count == 1)
        // An update finds it well-formed.
        try await store.run(
            "UPDATE op SET bytes = x'\(bytes.hexDigits)', length = \(bytes.count) WHERE seq = 2")
        #expect(try await first.upload() == .done)
        #expect(try await status(store.deviceID())?.head == 3)
        #expect(try await store.notices() == [])
    }

    @Test func blobsThatCannotBeUploaded() async throws {
        let store = try makeStore()
        let contents = try [1, 2].map { try store.content(Data(repeating: $0, count: 2_000)) }
        for content in contents {
            try await store.write {
                try $0.setData(content, of: try $0.createNode(), replacingTags: [])
            }
        }
        // The first is lost, and the second can't be read.
        let files = contents.map { store.blobs.url(for: $0.hash!) }
        try FileManager.default.removeItem(at: files[0])
        try FileManager.default.setAttributes([.posixPermissions: 0], ofItemAtPath: files[1].path)
        let uploader = uploader(store)
        #expect(try await uploader.check() == .ready)
        try await store.recordCut()
        #expect(try await uploader.upload() == .blocked)
        #expect(try await store.notices().contains { $0.contains(files[1].path) })
        try FileManager.default.setAttributes(
            [.posixPermissions: 0o644], ofItemAtPath: files[1].path)
        #expect(try await uploader.upload() == .done)
        #expect(try await store.notices().map { $0.prefix(23) } == ["data lost before upload"])
        #expect(try await status(store.deviceID())?.head == 2)
    }

    /// What the engine can't write itself is no reason to delete a blob.
    @Test func missingCacheFolder() async throws {
        let store = try makeStore()
        let content = try store.content(Data(repeating: 1, count: 2_000))
        try await store.write { try $0.setData(content, of: try $0.createNode(), replacingTags: []) }
        let uploader = uploader(store)
        #expect(try await uploader.check() == .ready)
        try await store.recordCut()
        try FileManager.default.removeItem(at: cache)
        for _ in 1...2 {
            await #expect(throws: GraphStoreError.self) { try await uploader.upload() }
        }
        #expect(try await store.notices() == [])
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
        #expect(try await uploader.upload() == .done)
        #expect(try await status(store.deviceID())?.head == 1)
    }

    /// A copy that the marker missed uploads first.
    @Test func copiesPart() async throws {
        let original = try makeStore()
        try await write(original, 2)
        try await sync(original)
        try await original.run("PRAGMA wal_checkpoint(TRUNCATE)")
        let directory = temporaryGraphDirectory()
        try FileManager.default.createDirectory(
            at: directory.deletingLastPathComponent(), withIntermediateDirectories: true)
        try FileManager.default.copyItem(at: original.directory, to: directory)
        let copy = try LogStore(at: directory, options: options)
        let marker = try await copy.currentCopyMarker()
        try await copy.run("UPDATE meta SET value = x'\(marker.hexDigits)' WHERE key = 'copy_marker'")
        let old = try await original.deviceID()

        // Both are running when they write.
        let (first, second) = (uploader(original), uploader(copy))
        #expect(try await first.check() == .ready)
        #expect(try await second.check() == .ready)
        try await write(original, 1)
        try await write(copy, 1)
        for store in [original, copy] { try await store.recordCut() }
        #expect(try await first.upload() == .done)
        #expect(try await second.upload() == .done)
        #expect(try await original.deviceID() == old)
        #expect(try await copy.deviceID() != old)
        #expect(try await status(old)?.head == 3)
        #expect(try await copy.waitingIDs() == [old: 3])
    }

    // MARK: Changes that wait under an earlier id

    /// A database with `announced` changes in the bucket and `pending` more,
    /// which took a new id.
    func makeWaiting(
        announced: Int, pending: Int
    ) async throws -> (store: LogStore, old: DeviceID) {
        let store = try makeStore()
        try await write(store, announced)
        try await sync(store)
        try await write(store, pending)
        let old = try await store.deviceID()
        try await store.leaveIdentity(old)
        return (store, old)
    }

    @Test func sendsWhatWaits() async throws {
        let (store, old) = try await makeWaiting(announced: 2, pending: 3)
        try await write(store, 1)
        try await sync(store)
        #expect(try await status(old)?.head == 5)
        #expect(try await status(old)?.program.hasPrefix("restored by Mac on ") == true)
        #expect(try await status(old)?.name == "Mac")
        #expect(try await store.waitingIDs() == [:])
        #expect(try await store.count("op") == 6)
        let other = try makeStore()
        try await sync(other)
        #expect(try await other.nodes() == store.nodes())
    }

    /// The original announced the same changes, so there is nothing to upload.
    @Test func sendsNothingThatIsThere() async throws {
        let (store, old) = try await makeWaiting(announced: 1, pending: 2)
        for seq in [UInt64(2), 3] {
            let bytes = try #require(await store.operation(OperationID(device: old, seq: seq)))
            try await put(old, seq, [bytes])
        }
        let keys = await bucket.keys.filter { $0.contains(old.hex) && $0.contains("/ops/") }
        try await sync(store)
        #expect(await bucket.keys.filter { $0.contains(old.hex) && $0.contains("/ops/") } == keys)
        #expect(try await status(old)?.head == 3)
    }

    func put(_ device: DeviceID, _ start: UInt64, _ operations: [Data]) async throws {
        let content = LogSegment.encode(
            graph: testGraph, device: device, start: start, operations: operations)
        var tagger = testKeys().segmentTagger
        tagger.update(content)
        let name = ObjectName.segment(
            device: device, seqs: start...(start + UInt64(operations.count) - 1),
            tag: tagger.tagPrefix)
        try await bucket.put(remote().key(name), .data(try testKeys().seal(content, as: name)))
    }

    /// Nothing is sent or hidden when the bucket has another change under the
    /// same name.
    @Test func stopsAtADifferentChange() async throws {
        let (store, old) = try await makeWaiting(announced: 1, pending: 2)
        let first = try #require(await store.operation(OperationID(device: old, seq: 2)))
        var other = try #require(LogOperation.decode(first).valid)
        other.timestamp.wall += 1
        try await put(old, 2, [other.encoded()])
        let uploader = uploader(store)
        #expect(try await uploader.check() == .ready)
        #expect(try await uploader.sendWaitingChanges() == [old: .differs(2)])
        #expect(try await uploader.sendWaitingChanges() == [old: .differs(2)])
        #expect(try await status(old)?.head == 1)
        #expect(try await store.waitingIDs() == [old: 3])
        #expect(try await store.notices().filter { $0.hasPrefix("copy diverged: ") }.count == 1)
    }

    @Test func waitsBehindAGap() async throws {
        let (store, old) = try await makeWaiting(announced: 2, pending: 1)
        try await store.run("DELETE FROM op WHERE seq <= 2")
        for segment in try await remote().segments(of: old, above: 0).segments {
            try await bucket.delete(remote().key(segment.name))
        }
        try await write(store, 1)
        try await sync(store, waiting: [old: .behindGap([1...2])])
        #expect(try await status(old)?.head == 2)
        #expect(try await store.notices().contains { $0.contains("lacks changes 1 to 2 of") })
        #expect(try await status(store.deviceID())?.head == 1)
        // The change is in the bucket, for a restore to announce.
        #expect(try await remote().segments(of: old, above: 0).segments.map(\.seqs) == [3...3])
    }

    @Test(arguments: [true, false]) func keepsARetirement(isMissing: Bool) async throws {
        let (store, old) = try await makeWaiting(announced: 1, pending: 1)
        let key = remote().key(.status(old))
        guard case .found(let version) = try await remote().status(of: old),
            case .valid(var content) = version.content
        else { return }
        content.retired = .init(wall: 5, by: old)
        _ = try await remote().write(content, over: version.etag)
        if isMissing {
            try await store.record(DeviceRecord(content, seen: .now))
            try await bucket.delete(key)
        }
        try await sync(store)
        #expect(try await status(old)?.head == 2)
        #expect(try await status(old)?.retired == .init(wall: 5, by: old))
        #expect(try await status(old)?.vector == [old: 1])
    }

    @Test func largeChangesGoAlone() async throws {
        let store = try makeStore()
        try await write(store, 1)
        try await store.write { change in
            for _ in 0..<3 {
                let data = DataContent.inline(Data(repeating: 9, count: 2 * 1_024 * 1_024))
                try change.setData(data, of: try change.createNode(), replacingTags: [])
            }
        }
        try await write(store, 1)
        try await sync(store)
        #expect(try await remote().segments(of: store.deviceID(), above: 0).segments.map(\.seqs)
            == [1...1, 2...2, 3...3])
        let other = try makeStore()
        try await sync(other)
        #expect(try await other.nodes() == store.nodes())
        #expect(try FileManager.default.contentsOfDirectory(atPath: cache.path).isEmpty)
    }

    @Test func segmentBoundaries() {
        func count(_ start: UInt64, _ available: Int, _ isHistory: Bool = true) -> Int {
            LogStore.segmentCount(from: start, available: available, isHistory: isHistory)
        }
        #expect(count(1, 1_000, false) == 16)
        #expect(count(10, 1_000, false) == 7)
        #expect(count(1, 1_000) == 256)
        #expect(count(257, 5_000) == 256)
        #expect(count(1, 5_000) == 4_096)
        #expect(count(17, 1_000) == 16)
        #expect(count(1, 255) == 16)
        #expect(count(3, 5) == 5)
    }
}
