import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

@Suite(.removingGraphs) struct UploaderTests {
    let bucket: InMemoryObjectStore
    /// What the engine sees of it.
    let front: HookedStore
    let clock = TimeBox()
    let cache = temporaryGraphDirectory("cache")

    init() throws {
        bucket = InMemoryObjectStore()
        front = HookedStore(bucket)
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
    }

    var remote: RemoteGraph {
        RemoteGraph(
            store: front, prefix: "", keys: testKeys(),
            retries: RetryPolicy(attempts: 3) { _ in })
    }

    func makeStore() throws -> LogStore {
        try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph,
            options: .test(now: { [clock] in clock.wall }))
    }

    func uploader(_ store: LogStore, to remote: RemoteGraph? = nil) -> Uploader {
        let remote = remote ?? self.remote
        let options = testOptions(clock, cache: cache)
        return Uploader(
            remote: remote, store: store,
            files: FileUploads(remote: remote, store: store, options: options),
            discovery: Discovery(remote: remote, store: store, options: options), options: options)
    }

    /// Uploads every change of the device, and gives the positions of the
    /// segments in its log.
    @discardableResult
    func upload(
        _ store: LogStore, to remote: RemoteGraph? = nil
    ) async throws -> [ClosedRange<UInt64>] {
        _ = try await uploader(store, to: remote).sendWithFiles()
        return try await positions(store)
    }

    func positions(_ store: LogStore) async throws -> [ClosedRange<UInt64>] {
        try await remote.segments(of: try await store.deviceID()).segments.map(\.positions)
    }

    func status(_ store: LogStore) async throws -> DeviceStatus? {
        guard case .found(let version) = try await remote.status(of: try await store.deviceID()),
            case .valid(let status) = version.content
        else { return nil }
        return status
    }

    func addNode(_ stores: LogStore...) async throws {
        for store in stores { try await store.write { _ = try $0.createNode() } }
    }

    /// Whether everything is sent, and the status says so.
    func isAnnounced(_ store: LogStore) async throws -> Bool {
        let device = try await store.deviceID()
        let row = try await store.devices().first { $0.device == device }
        let count = try await status(store)?.count
        return try await store.unsentChanges().count == 0 && row?.count == count
    }

    func notices(_ store: LogStore, _ kind: NoticeKind) async throws -> [String] {
        try await store.notices().filter { $0.hasPrefix(kind.rawValue + ": ") }
    }

    /// Reads every segment of the device from the bucket.
    func download(
        _ device: DeviceID, from remote: RemoteGraph? = nil, into store: LogStore
    ) async throws {
        let remote = remote ?? self.remote
        for segment in try await remote.segments(of: device).segments {
            guard case .opened(let content) = try await remote.fetch(segment, cache: cache) else {
                Issue.record("\(segment.name.path) was not opened")
                continue
            }
            let verdict = try await store.receive(
                segment: content.source(), of: device, positions: segment.positions,
                tag: segment.tag)
            #expect(verdict == .valid)
        }
    }

    /// The large change goes alone, through a file. The first two follow when
    /// their file is uploaded.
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
        #expect(try await upload(a) == [1...1, 2...2, 3...4])
        #expect(try await isAnnounced(a))
        #expect(try await status(a)?.lastIDs == [a.changeID(4)])
        #expect(try await a.readTo(a.deviceID()) == 4)
        #expect(await bucket.object(remote.key(.blob(testKeys().blobTag(blob.hash!)))) != nil)
        #expect(try FileManager.default.contentsOfDirectory(atPath: cache.path).isEmpty)

        try await download(try await a.deviceID(), into: b)
        #expect(try await a.nodes().count == 7)
        #expect(try await b.nodes() == a.nodes())

        // There is nothing left to do.
        let puts = await bucket.requestCounts[.put]
        try await upload(a)
        #expect(await bucket.requestCounts[.put] == puts)
    }

    /// Only a broken status can bring a log to the last position, 2^63 - 1.
    @Test func positionsUsedUp() async throws {
        let store = try makeStore()
        try await addNode(store)
        try await upload(store)
        var broken = try #require(try await status(store))
        broken.count = UInt64(Int64.max) - 1
        let key = remote.key(.status(broken.device))
        try await bucket.put(
            key, .data(remote.keys.seal(broken.encoded(), as: .status(broken.device))))
        // Each goes in a segment of its own, and the first would still fit.
        for _ in 0..<2 {
            try await store.write { change in
                let data = DataContent.inline(Data(repeating: 9, count: 3 * 1_024 * 1_024))
                try change.setData(data, of: try change.createNode())
            }
        }
        let before = await bucket.requestCounts[.put]
        await #expect(throws: LogStoreError.positionsUsedUp) { try await upload(store) }
        #expect(await bucket.requestCounts[.put] == before)
        #expect(try await store.unsentChanges().count == 2)
    }

    /// Two changes whose byte strings take exactly 4 MiB don't fit into one segment
    /// with its frame.
    @Test func framingCounts() async throws {
        let half = 2 * 1_024 * 1_024
        /// Returns the bytes that the two changes take in a segment.
        func write(_ second: Int, to store: LogStore) async throws -> Int {
            for size in [half, second] {
                let data = DataContent.inline(Data(count: size))
                try await store.write { try $0.setData(data, of: try $0.createNode()) }
            }
            // The length of each byte string takes 5 bytes.
            return Int(try await store.unsentChanges().size) + 2 * 5
        }
        let excess = try await write(half, to: try makeStore()) - 2 * half
        let store = try makeStore()
        #expect(try await write(half - excess, to: store) == 4_194_304)
        #expect(try await upload(store) == [1...1, 2...2])
    }

    /// The one before a change comes first, and a blob before the segment that
    /// names it, and the status after everything that it announces.
    @Test func order() async throws {
        let store = try makeStore()
        let blob = try store.content(Data(repeating: 1, count: 3_000))
        try await store.write { try $0.setData(blob, of: try $0.createNode()) }
        try await upload(store)
        let own = try await store.deviceID()
        #expect(await bucket.writeLog.map { String($0.dropFirst(33).prefix(9)) }
            == ["devices/v", "blobs/v1/", "ops/v1/" + own.hex.prefix(2), "devices/v"])
    }

    /// Each request of an upload fails in turn, before it takes effect and
    /// after, and the engine is stopped by it. Another one then goes on.
    @Test(arguments: [false, true]) func stopsAfterEachRequest(afterApplying: Bool) async throws {
        struct Stopped: Error {}
        var request = 0
        var isDone = false
        while !isDone {
            let test = try UploaderTests()
            let (a, b) = (try test.makeStore(), try test.makeStore())
            let blob = try a.content(Data(repeating: 1, count: 3_000))
            try await test.addNode(a)
            try await test.upload(a)
            try await a.write { try $0.setData(blob, of: try $0.createNode()) }
            try await test.addNode(a)
            let count = Shared(0)
            let stop = request
            let hook: HookedStore.Hook = { _, _ in
                if count.change({ $0 += 1; return $0 }) > stop { throw Stopped() }
            }
            if afterApplying { test.front.after(hook) } else { test.front.before(hook) }
            do {
                isDone = try await test.uploader(a).sendWithFiles().sent == 2
            } catch is Stopped {}
            test.front.before(nil)
            test.front.after(nil)
            // Whatever the bucket has now, nothing is taken for sent that the
            // status doesn't announce.
            let isSent = try await a.unsentChanges().count == 0
            let announced = try await test.status(a)?.count
            #expect(isSent == isDone)
            #expect(!isSent || announced == 3)
            try await test.upload(a)
            #expect(try await test.isAnnounced(a))
            try await test.download(try await a.deviceID(), into: b)
            #expect(try await b.nodes() == a.nodes())
            #expect(try await test.notices(a, .uploadBlocked) == [])
            request += 1
        }
        #expect(request >= 7)
    }

    /// The status is written, and the database doesn't learn it.
    @Test func crashBeforeTheChangesAreMarked() async throws {
        let store = try makeStore()
        try await addNode(store)
        try await upload(store)
        try await addNode(store)
        front.after { [self] request, key in
            guard request == .put, key == remote.key(.status(try await store.deviceID())) else {
                return
            }
            front.after(nil)
            throw CancellationError()
        }
        await #expect(throws: CancellationError.self) { try await upload(store) }
        #expect(try await status(store)?.count == 2)
        #expect(try await store.unsentChanges().count == 1)
        // It is sent once more, after the count that the status has.
        #expect(try await upload(store) == [1...1, 2...2, 3...3])
        #expect(try await isAnnounced(store))
    }

    /// The answer to the status write is lost, or it is refused with an error
    /// that says nothing.
    @Test(arguments: [false, true]) func unclearStatusWrite(afterApplying: Bool) async throws {
        let store = try makeStore()
        try await addNode(store)
        let uploader = uploader(store)
        _ = try await uploader.send()
        try await addNode(store)
        await bucket.inject(.init(
            .put, keyPrefix: remote.key(.status(try await store.deviceID())),
            afterApplying: afterApplying))
        #expect(try await uploader.send().sent == 1)
        #expect(try await isAnnounced(store))
        #expect(try await status(store)?.count == (afterApplying ? 3 : 2))
    }

    /// A database and its copy have one device id, and write to one log.
    @Test func copies() async throws {
        let a = try makeStore()
        try await addNode(a)
        let first = uploader(a)
        _ = try await first.send()
        let directory = temporaryGraphDirectory("copy")
        try FileManager.default.createDirectory(
            at: directory.deletingLastPathComponent(), withIntermediateDirectories: true)
        try FileManager.default.copyItem(at: a.directory, to: directory)
        let b = try LogStore(
            at: directory, options: .test(now: { [clock] in clock.wall }))
        let second = uploader(b)
        for _ in 0..<3 {
            try await addNode(a, b)
            _ = try await first.send()
            _ = try await second.send()
        }
        #expect(try await status(a)?.count == 7)
        #expect(try await isAnnounced(b))
        // Each names its own last change, and keeps the one that it lacks.
        #expect(try await status(b)?.lastIDs.count == 2)
        let c = try makeStore()
        try await download(try await a.deviceID(), into: c)
        #expect(try await c.nodes().count == 8)
    }

    /// Another device's retirement of this one isn't undone.
    @Test func retiredMeanwhile() async throws {
        let store = try makeStore()
        try await addNode(store)
        let uploader = uploader(store)
        _ = try await uploader.send()
        var retired = try #require(try await status(store))
        retired.retired = .init(wall: 1_760_000_000_000, by: testDevice(2))
        let key = remote.key(.status(retired.device))
        try await bucket.put(
            key, .data(testKeys().seal(retired.encoded(), as: .status(retired.device))))
        try await addNode(store)
        await #expect(throws: DeviceIsRetired.self) { try await uploader.send() }
        #expect(try await status(store) == retired)
        #expect(try await store.unsentChanges().count == 1)
        #expect(try await store.syncState().isRetired)
        let requests = await bucket.requestCounts
        #expect(try await uploader.send() == .init())
        try await uploader.updateStatus()
        #expect(await bucket.requestCounts == requests)

        // A new status in place of a lost one would undo it too.
        try await bucket.delete(key)
        let next = self.uploader(store)
        #expect(try await next.send() == .init())
        try await next.updateStatus(always: true)
        #expect(await bucket.object(key) == nil)
    }

    /// A newer program on this device wrote an element that this one doesn't know. It would be
    /// wrong beside what this one writes.
    @Test func writesOnlyTheElementsThatItKnows() async throws {
        let store = try makeStore()
        try await addNode(store)
        try await upload(store)
        let key = remote.key(.status(try await store.deviceID()))
        var newer = try #require(try await status(store))
        newer.laterElements = [.text("later")]
        try await bucket.put(
            key, .data(testKeys().seal(newer.encoded(), as: .status(newer.device))))
        #expect(try await status(store)?.laterElements == [.text("later")])
        try await addNode(store)
        try await upload(store)
        #expect(try await status(store)?.count == 2)
        #expect(try await status(store)?.laterElements == [])
    }

    /// The status is gone or junk: the count goes on after the log. One of a newer
    /// version is left alone.
    @Test func ownStatusThatCannotBeUsed() async throws {
        let store = try makeStore()
        try await addNode(store)
        try await upload(store)
        let device = try await store.deviceID()
        let key = remote.key(.status(device))
        try await bucket.delete(key)
        try await addNode(store)
        #expect(try await upload(store) == [1...1, 2...2])
        #expect(try await status(store)?.count == 2)
        try await bucket.put(key, .data(Data("nonsense".utf8)))
        try await addNode(store)
        #expect(try await upload(store) == [1...1, 2...2, 3...3])
        let other = GraphKeys(graph: testGraph, key: try .random())
        let ofOther = try #require(try await status(store)).encoded()
        try await bucket.put(key, .data(other.seal(ofOther, as: .status(device))))
        try await addNode(store)
        #expect(try await upload(store) == [1...1, 2...2, 3...3, 4...4])
        #expect(try await status(store)?.count == 4)
        let newer = try testKeys().seal(Data([0x82, 0x02, 0xff]), as: .status(device))
        try await bucket.put(key, .data(newer))
        try await addNode(store)
        await #expect(throws: NewerRemoteFormat.status(2)) { try await upload(store) }
        #expect(await bucket.object(key) == newer)
        #expect(try await store.unsentChanges().count == 1)
    }

    /// The bucket went back to before what this device sent last.
    @Test func ownCountThatFalls() async throws {
        let store = try makeStore()
        try await addNode(store)
        try await upload(store)
        let device = try await store.deviceID()
        let key = remote.key(.status(device))
        let old = try #require(await bucket.object(key))
        try await addNode(store)
        try await addNode(store)
        try await upload(store)
        #expect(try await store.readTo(device) == 3)
        try await bucket.put(key, .data(old))
        try await addNode(store)
        try await addNode(store)
        try await addNode(store)
        try await upload(store)
        #expect(try await status(store)?.count == 4)
        // The positions from 2 to 3 can hold what another database wrote.
        #expect(try await store.readTo(device) == 0)
    }

    /// A client asks for a repair while a segment is uploaded: the changes stay
    /// marked, no other segment follows, and nothing is announced.
    @Test func repairAskedForMeanwhile() async throws {
        let store = try makeStore()
        for number in 0..<2 {
            let data = DataContent.inline(Data(repeating: UInt8(number), count: 3 * 1_024 * 1_024))
            try await store.write { try $0.setData(data, of: try $0.createNode()) }
        }
        front.after { request, key in
            if request == .put, key.contains("/ops/") {
                try await store.run("INSERT OR REPLACE INTO sync_state VALUES ('repair', 1)")
            }
        }
        #expect(try await uploader(store).send() == .init())
        #expect(try await status(store) == nil)
        #expect(try await positions(store) == [1...1])
        #expect(try await store.unsentChanges().count == 2)
        try await uploader(store).updateStatus()
        #expect(try await status(store) == nil)
        front.after(nil)
        try await store.run(
            "INSERT OR REPLACE INTO sync_state VALUES ('repair', 2), ('repair_report', '{}')")
        try await upload(store)
        #expect(try await isAnnounced(store))
    }

    /// A long upload becomes visible bit by bit.
    @Test func announcesInBetween() async throws {
        let store = try makeStore()
        for number in 0..<20 {
            let data = DataContent.inline(Data(repeating: UInt8(number), count: 3 * 1_024 * 1_024))
            try await store.write { try $0.setData(data, of: try $0.createNode()) }
        }
        let puts = Shared(0)
        let key = remote.key(.status(try await store.deviceID()))
        front.after { if $0 == .put, $1 == key { puts.change { $0 += 1 } } }
        #expect(try await uploader(store).send().sent == 20)
        #expect(puts.value == 2)
        #expect(try await status(store)?.count == 20)
        #expect(try await status(store)?.lastIDs.count == 1)
    }

    // MARK: Changes that are held back

    /// Only the change that needs an unreadable file waits.
    @Test func unreadableFiles() async throws {
        let store = try makeStore()
        let contents = try [1, 2].map { try store.content(Data(repeating: $0, count: 2_000)) }
        for content in contents {
            try await store.write { try $0.setData(content, of: try $0.createNode()) }
        }
        let path = store.blobs.url(for: contents[0].hash!).path
        try FileManager.default.setAttributes([.posixPermissions: 0], ofItemAtPath: path)
        let uploader = uploader(store)
        #expect(try await uploader.sendWithFiles() == .init(sent: 1, waitingForFiles: 1))
        #expect(await bucket.object(remote.key(.blob(testKeys().blobTag(contents[1].hash!)))) != nil)
        let notice = try #require(try await notices(store, .uploadBlocked).first)
        for part in [try await store.changeID(1).hex, path, "errno 13", "tries it again by itself",
            "Don't delete the file: it may be the only copy.", "changes that aren't sent yet sync without it",
        ] {
            #expect(notice.contains(part))
        }
        // The status names only what is sent. The held change is known from it
        // as the one before.
        #expect(try await status(store)?.lastIDs == [store.changeID(2)])
        try FileManager.default.setAttributes([.posixPermissions: 0o644], ofItemAtPath: path)
        await uploader.files.retryNow()
        #expect(try await uploader.sendWithFiles() == .init(sent: 1))
        #expect(try await notices(store, .uploadBlocked) == [])
        #expect(try await isAnnounced(store))
    }

    /// What the engine can't write itself is no reason to delete a blob, and
    /// changes without one go on.
    @Test func missingCacheFolder() async throws {
        let store = try makeStore()
        let content = try store.content(Data(repeating: 1, count: 2_000))
        try await store.write { try $0.setData(content, of: try $0.createNode()) }
        try await addNode(store)
        try FileManager.default.removeItem(at: cache)
        let uploader = uploader(store)
        #expect(try await uploader.sendWithFiles() == .init(sent: 1, waitingForFiles: 1))
        #expect(try await notices(store, .uploadBlocked) == [])
        let error = try #require(await uploader.files.errors.first)
        #expect(!"\(error)".contains("delete"))
        #expect("\(error)".contains("errno 2"))
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
        try await upload(store)
        #expect(try await isAnnounced(store))
    }

    /// A damaged row and a change that this program refuses.
    @Test func changesThatCannotBeSent() async throws {
        let store = try makeStore()
        for _ in 0..<4 { try await addNode(store) }
        try await store.run("UPDATE change SET bytes = zeroblob(length) WHERE n = 1")
        try await store.run("UPDATE change SET length = 9223372036854775807 WHERE n = 3")
        #expect(try await uploader(store).send() == .init(sent: 2, heldBack: 2))
        #expect(try await notices(store, .uploadBlocked).count == 2)
        #expect(try await notices(store, .uploadBlocked)[0].contains("damaged-change"))
    }

    /// The store keeps 50 notices of all kinds, which these must not fill.
    @Test func manyChangesThatCannotBeSent() async throws {
        let store = try makeStore()
        for _ in 0..<23 { try await addNode(store) }
        try await store.run("UPDATE change SET bytes = zeroblob(length) WHERE n <= 22")
        #expect(try await uploader(store).send() == .init(sent: 1, heldBack: 22))
        let notices = try await notices(store, .uploadBlocked)
        #expect(notices.count == 21)
        #expect(notices.filter { $0.contains("2 more changes aren't syncing") }.count == 1)
        var ids: [String] = []
        for n in 1...22 as ClosedRange<Int64> { ids.append(try await store.changeID(n).hex) }
        let named = ids.filter { id in notices.contains { $0.contains("the change \(id) ") } }
        #expect(named.count == 20)
    }

    /// 30 seconds, doubling up to an hour.
    @Test func waitsOfARefusedChange() async throws {
        let store = try makeStore()
        try await addNode(store)
        front.before { request, key in
            if request == .put, key.contains("/ops/") { throw Self.tooLarge }
        }
        let uploader = uploader(store)
        var waits: [Duration] = []
        for _ in 0..<10 {
            #expect(try await uploader.send() == .init(heldBack: 1))
            let wait = try #require(await uploader.nextRetry) - clock.now
            waits.append(wait)
            clock.advance(by: wait)
        }
        #expect(waits == [30, 60, 120, 240, 480, 960, 1_920, 3_600, 3_600, 3_600].map {
            .seconds($0)
        })
    }

    /// The bucket refuses one blob and one large change, for good.
    @Test func refusedObjects() async throws {
        let refusals = Shared(0)
        let store = try makeStore()
        let content = try store.content(Data(repeating: 1, count: 2_000))
        try await store.write { try $0.setData(content, of: try $0.createNode()) }
        try await store.write { change in
            for _ in 0..<3 {
                let data = DataContent.inline(Data(repeating: 9, count: 2 * 1_024 * 1_024))
                try change.setData(data, of: try change.createNode())
            }
        }
        try await addNode(store)
        front.before { request, key in
            // The large change is the first segment, before the blob and after it.
            guard request == .put, !key.contains("/devices/") else { return }
            if key.contains("/blobs/") || [1, 3].contains(refusals.change { $0 += 1; return $0 }) {
                throw Self.tooLarge
            }
        }
        #expect(try await uploader(store).sendWithFiles()
            == .init(sent: 1, heldBack: 1, waitingForFiles: 1))
        #expect(try await notices(store, .uploadBlocked).count == 2)
        #expect(try await notices(store, .uploadBlocked).allSatisfy { $0.contains("EntityTooLarge") })
        front.before(nil)
        try await upload(store)
        #expect(try await isAnnounced(store))
    }

    static let tooLarge = ObjectStoreError.http(
        status: 413, code: "EntityTooLarge", message: nil, request: "PUT")

    /// One notice for all, also for changes of other devices, until the bucket
    /// has the files. It is made again after a restart.
    @Test func missingFiles() async throws {
        let store = try makeStore()
        let contents = try (1...3).map { try store.content(Data(repeating: $0, count: 2_000)) }
        var nodes: [NodeID] = []
        for (count, content) in zip(1..., contents) {
            nodes.append(try await store.write {
                let node = try $0.createNode()
                try $0.setData(content, of: node)
                return node
            })
            try FileManager.default.removeItem(at: store.blobs.url(for: content.hash!))
            #expect(try await uploader(store).sendWithFiles() == .init(sent: 1))
            let notices = try await notices(store, .fileMissing)
            #expect(notices.count == 1)
            #expect(notices[0].contains(count == 1 ? "a file" : "\(count) files"))
            for node in nodes { #expect(notices[0].contains("@\(node.text)")) }
            #expect(notices[0].contains("Running ge sync repair on the other devices brings back"))
        }
        #expect(try await store.missingFiles() == Set(contents.map { $0.hash! }))
        for (index, content) in contents.enumerated() {
            let name = ObjectName.blob(testKeys().blobTag(content.hash!))
            try await bucket.put(remote.key(name), .data(Data()))
            clock.advance(by: .seconds(86_400))
            #expect(try await Discovery(
                remote: remote, store: store, options: testOptions(clock)).run() == .init())
            #expect(try await store.missingFiles().count == 2 - index)
        }
        #expect(try await notices(store, .fileMissing) == [])
        #expect(try await store.syncText("missing_files") == nil)
    }

    /// The user puts a backup in the place of a graph that the engine still has open.
    @Test func filesOfAGraphThatWasMoved() async throws {
        let store = try makeStore()
        let uploader = uploader(store)
        try await addNode(store)
        #expect(try await uploader.sendWithFiles() == .init(sent: 1))
        let content = try store.content(Data(repeating: 1, count: 2_000))
        try await store.write { try $0.setData(content, of: try $0.createNode()) }
        let moved = store.directory.appendingPathExtension("old")
        let blob = remote.key(.blob(testKeys().blobTag(content.hash!)))
        for hasBackup in [false, true] {
            if hasBackup {
                _ = try LogStore.create(at: store.directory, options: .test())
            } else {
                try FileManager.default.moveItem(at: store.directory, to: moved)
            }
            // Each ends with an error, and the engine tries again.
            for _ in 1...3 { _ = try? await uploader.sendWithFiles() }
            #expect(try await positions(store) == [1...1])
        }
        let again = try LogStore(at: moved, options: .test(now: { [clock] in clock.wall }))
        #expect(try await self.uploader(again).sendWithFiles() == .init(sent: 1))
        #expect(try await bucket.head(blob) != nil)
        #expect(try await again.missingFiles() == [])
    }

    // MARK: The status

    /// A bucket from before this device was there was copied back. The others find a device by the
    /// directory, so the id goes there again before the status.
    @Test func statusIsGone() async throws {
        let store = try makeStore()
        let uploader = uploader(store)
        try await addNode(store)
        _ = try await uploader.sendWithFiles()
        let id = try await store.deviceID()
        try await bucket.delete(remote.key(.status(id)))
        try await bucket.put(remote.key(.directory), .data(testKeys().seal(
            DeviceDirectory(graph: testGraph, devices: [testDevice(1)]).encoded(), as: .directory)))
        try await addNode(store)
        _ = try await uploader.sendWithFiles()
        #expect(try await isAnnounced(store))
        guard case .found(let version) = try await remote.directory(),
            case .valid(let content) = version.content
        else {
            Issue.record("no directory")
            return
        }
        #expect(content.devices == [testDevice(1), id])
    }

    @Test func updatesTheStatus() async throws {
        let store = try makeStore()
        let name = Shared("Mac")
        var options = testOptions(clock, cache: cache)
        options.deviceName = { name.value }
        func puts() async -> Int { await bucket.requestCounts[.put] ?? 0 }
        func makeUploader(_ options: EngineOptions) -> Uploader {
            Uploader(
                remote: remote, store: store,
                files: FileUploads(remote: remote, store: store, options: options),
                discovery: Discovery(remote: remote, store: store, options: options),
                options: options)
        }
        var uploader = makeUploader(options)
        // The device's id goes into the directory first.
        try await uploader.updateStatus()
        #expect(await bucket.writeLog == [
            remote.key(.directory), remote.key(.status(try await store.deviceID())),
        ])
        #expect(try await status(store)?.lastIDs == [])

        // Nothing has changed, also after a restart.
        var before = await puts()
        try await uploader.updateStatus()
        uploader = makeUploader(options)
        try await uploader.updateStatus()
        #expect(await puts() == before)

        // A received change is announced after an hour.
        _ = try await store.receive(
            segment: ByteSource(LogSegment.encode(
                graph: testGraph, device: testDevice(1), positions: 1...1,
                operations: [try testOperation(1, 1)])),
            of: testDevice(1), positions: 1...1, tag: TagPrefix(uncheckedBytes: Data(count: 16)))
        clock.advance(by: .seconds(3_599))
        try await uploader.updateStatus()
        #expect(await puts() == before)
        clock.advance(by: .seconds(1))
        try await uploader.updateStatus()
        #expect(await puts() == before + 1)
        #expect(try await status(store)?.lastIDs == [store.changeID(1)])

        // A change that isn't sent is never named.
        before = await puts()
        try await addNode(store)
        clock.advance(by: .seconds(3_600))
        try await uploader.updateStatus()
        #expect(await puts() == before)

        // A new name at once.
        name.change { $0 = "Studio" }
        try await uploader.updateStatus()
        #expect(await puts() == before + 1)
        #expect(try await status(store)?.name == "Studio")
        #expect(try await store.devices().first { $0.name == "Studio" } != nil)

        // Also what changed while no engine ran, such as the program.
        options.program = "newer"
        uploader = makeUploader(options)
        try await uploader.updateStatus()
        #expect(await puts() == before + 2)
        #expect(try await status(store)?.program == "newer")
    }

    /// The ids of changes that this device lacks stay, and those that it has
    /// but others name go.
    @Test func lastIDs() async throws {
        let store = try makeStore()
        for _ in 0..<3 { try await addNode(store) }
        let unknown = ChangeID(uncheckedBytes: Data(repeating: 5, count: 16))
        let ids = try await [1, 2, 3].asyncMap { try await store.changeID($0) }
        #expect(try await store.lastIDs(keeping: []) == [])
        #expect(try await store.lastIDs(announcing: [1], keeping: [unknown]) == [ids[0], unknown])
        #expect(try await store.lastIDs(announcing: [1, 2, 3], keeping: [ids[0]]) == [ids[2]])
        // The one in the middle is held back.
        #expect(try await store.lastIDs(announcing: [1, 3], keeping: []) == [ids[0], ids[2]])
    }

    /// A status has room for so many. Those that this device lacks come first,
    /// since only they tell others of a loss.
    @Test func mostLastIDs() async throws {
        let store = try makeStore()
        for _ in 0..<3 { try await addNode(store) }
        // Without the one in the middle, both others are last ones.
        let newest = try await store.changeID(3)
        let unknown = (0...LogStore.mostLastIDs).map { number in
            ChangeID(uncheckedBytes: Data(repeating: 5, count: 12)
                + withUnsafeBytes(of: UInt32(number).bigEndian) { Data($0) })
        }
        let most = try await store.lastIDs(announcing: [1, 3], keeping: Set(unknown))
        #expect(most == Set(unknown.dropLast()))
        let room = Set(unknown.dropLast(2))
        #expect(try await store.lastIDs(announcing: [1, 3], keeping: room) == room.union([newest]))

        var status = testStatus(1)
        status.lastIDs = most
        #expect(try testKeys().seal(status.encoded(), as: .status(status.device)).count
            <= RemoteGraph.recordLimit)
    }

    /// A large change whose file can't be written keeps back only itself.
    @Test func largeChangeWithoutSpace() async throws {
        let store = try makeStore()
        try await store.write { change in
            for _ in 0..<3 {
                let data = DataContent.inline(Data(repeating: 9, count: 2 * 1_024 * 1_024))
                try change.setData(data, of: try change.createNode())
            }
        }
        try await store.write { _ = try $0.createNode() }
        let (segment, heldBack) = try await store.nextSegment(
            at: 1, file: cache.appending(path: "missing/file"))
        #expect(segment?.changes == [2])
        #expect(heldBack.count == 1)
        #expect(heldBack[0].reason.contains("errno 2"))
    }
}

extension FileUploads {
    /// Until nothing is due any more.
    func serve() async {
        while !Task.isCancelled, startDue().isBusy { await finishStarted() }
    }
}

extension Uploader {
    /// Sends what is ready, uploads the files, and sends what waited for them.
    func sendWithFiles() async throws -> Report {
        var report = try await send()
        await files.serve()
        let sent = report.sent
        report = try await send()
        report.sent += sent
        return report
    }
}

extension Array {
    func asyncMap<T>(_ body: (Element) async throws -> T) async rethrows -> [T] {
        var result: [T] = []
        for element in self { result.append(try await body(element)) }
        return result
    }
}
