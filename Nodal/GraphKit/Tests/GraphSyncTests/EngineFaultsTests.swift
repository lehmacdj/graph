import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// Orders of events that the engine once got wrong.
@Suite(.removingGraphs) struct EngineFaultsTests {
    let bucket = InMemoryObjectStore(pageSize: 3)
    let front: HookedStore
    let clock = TimeBox()

    init() { front = HookedStore(bucket) }

    var remote: RemoteGraph { RemoteGraph(store: bucket, prefix: "", keys: testKeys()) }
    static let junk = ObjectContent.data(Data("nonsense".utf8))
    static let day = Duration.seconds(86_400)

    func blobKey(_ content: DataContent) -> String {
        remote.key(.blob(testKeys().blobTag(content.hash!)))
    }
    func isThere(_ content: DataContent) async -> Bool {
        await bucket.object(blobKey(content)) != nil
    }
    func status(_ id: DeviceID) async throws -> (content: DeviceStatus, etag: ETag) {
        guard case .found(let version) = try await remote.status(of: id),
            case .valid(let status) = version.content
        else { throw Stopped() }
        return (status, version.etag)
    }
    func segmentKey(_ device: DeviceID, _ position: UInt64) -> String {
        remote.key(.segment(
            device: device, positions: position...position,
            tag: TagPrefix(uncheckedBytes: Data(count: 16))))
    }
    func retire(_ id: DeviceID) async throws {
        var (status, etag) = try await status(id)
        status.retired = .init(wall: clock.wall, by: testDevice(1))
        _ = try await remote.write(status, over: etag)
    }

    // MARK: Files that turn up later

    /// A file was missing here, and is here again before a change that names it
    /// is sent. It goes first.
    @Test(arguments: [false, true]) func missingFileReturns(together: Bool) async throws {
        let device = try await TestDevice(front, clock)
        let data = Data(repeating: 1, count: 3_000)
        let a = try device.store.content(data)
        let b = try device.store.content(Data(repeating: 2, count: 4_000))
        try await device.store.write {
            try $0.setData(a, of: try $0.createNode())
            try $0.setData(b, of: try $0.createNode())
        }
        try FileManager.default.removeItem(at: device.store.blobs.url(for: a.hash!))
        let slow = blobKey(b)
        front.before { request, key in
            if request == .put, key == slow { throw InMemoryObjectStore.Fault(.put).error }
        }
        _ = try await device.engine.completeCycle()
        let again = try device.store.content(data)
        try await device.store.write { try $0.setData(again, of: try $0.createNode()) }
        if together {
            front.before(nil)
            clock.advance(by: .seconds(30))
            _ = try await device.engine.serveFiles()
        }
        #expect(try await device.engine.completeCycle().sent == (together ? 2 : 1))
        #expect(await isThere(a))
        front.before(nil)
        _ = try await device.engine.completeCycle()
        #expect(try await device.store.unsentChanges().count == 0)
        #expect(try await device.store.notices() == [])
    }

    /// The change was sent without it. The next complete listing finds it here,
    /// unless it is damaged.
    @Test func missingFileReturnsAfterItsChange() async throws {
        let device = try await TestDevice(front, clock)
        let data = Data(repeating: 1, count: 3_000)
        let content = try device.store.content(data)
        try await device.store.write { try $0.setData(content, of: try $0.createNode()) }
        let file = device.store.blobs.url(for: content.hash!)
        try FileManager.default.removeItem(at: file)
        #expect(try await device.engine.completeCycle().sent == 1)
        for isGood in [false, true] {
            try (isGood ? data : Data(repeating: 2, count: 3_000)).write(to: file)
            clock.advance(by: Self.day)
            _ = try await device.engine.completeCycle()
            #expect(await isThere(content) == isGood)
            #expect(try await device.store.missingFiles().isEmpty == isGood)
            #expect(try await device.store.notices().isEmpty == isGood)
        }
    }

    // MARK: The backoff of a change

    /// A large change that the bucket refuses is tried again after 30 seconds and
    /// then after twice as long each time, whatever else happens.
    @Test(arguments: ["alone", "file", "edits"]) func refusedLargeChange(kind: String) async throws {
        let device = try await TestDevice(front, clock)
        _ = await device.engine.cycle(.now)
        try await addLargeChange(device, withFile: kind == "file")
        let start = clock.now
        let times = Shared<[Int64]>([])
        let cache = device.cache.path
        front.before { [clock] request, key in
            // Only a large segment goes through a sealed file.
            guard request == .put, key.contains("/ops/v1/"),
                try FileManager.default.contentsOfDirectory(atPath: cache)
                    .contains(where: { $0.hasPrefix("sealed-") })
            else { return }
            times.change { $0.append((clock.now - start).components.seconds) }
            throw UploaderTests.tooLarge
        }
        while clock.now - start < .seconds(3_600) {
            if kind == "edits", (clock.now - start).components.seconds % 60 == 0 {
                try await device.addNode()
            }
            _ = await device.engine.cycle()
            _ = try await device.engine.serveFiles()
            clock.advance(by: .seconds(1))
        }
        #expect((6...7).contains(times.value.count))
        #expect(times.value.count < 3 || (28...35).contains(times.value[1] - times.value[0]))
        #expect(zip(times.value.dropFirst(), times.value.dropFirst(2)).allSatisfy { $1 > $0 * 3 / 2 })
        #expect(try await device.store.unsentChanges().count == 1)
        #expect(try await device.store.notices().count == 1)
        // Whoever asks needn't wait.
        front.before(nil)
        #expect(try await device.engine.completeCycle().sent == 1)
        #expect(try await device.store.notices() == [])
    }

    enum Refusal: CaseIterable {
        /// Of each segment, for a reason that isn't about its changes. Of more than three, not all
        /// are tried.
        case ofOne, ofFive
        case tooLarge
        /// The segment is there, and the status that announces it isn't.
        case ofTheStatus
    }

    /// A person may have corrected the bucket just before. So what the bucket refused is tried when
    /// they ask, and a failure makes no wait longer. The look of a program makes nothing due.
    @Test(arguments: Refusal.allCases) func aPersonAsks(_ refusal: Refusal) async throws {
        let device = try await TestDevice(front, clock), store = device.store
        _ = try await device.engine.completeCycle()
        let count = refusal == .ofFive ? 5 : 1
        // Each has a segment of its own.
        for _ in 0..<count { try await addLargeChange(device, withFile: false) }
        let tries = Shared(0)
        front.before { request, key in
            let place = refusal == .ofTheStatus ? "/devices/" : "/ops/v1/"
            guard request == .put, key.contains(place) else { return }
            tries.change { $0 += 1 }
            if refusal == .tooLarge { throw UploaderTests.tooLarge }
            throw ObjectStoreError.http(
                status: 403, code: "AccessDenied", message: nil, request: "PUT")
        }
        let once = min(count, 3), end = clock.now + .seconds(30)
        _ = await device.engine.cycle(.now)
        #expect(tries.value == once)
        clock.advance(by: .seconds(10))
        #expect(try await store.requestLookInPassing(unlessWithin: .zero))
        #expect(await device.engine.cycle().hasDiscovered)
        #expect(tries.value == once)

        for number in 2...3 {
            try await store.requestLook()
            for _ in 1...3 { _ = await device.engine.cycle() }
            #expect(tries.value == number * once)
            clock.advance(by: .seconds(1))
        }
        clock.advance(by: end - clock.now - .seconds(1))
        _ = await device.engine.cycle()
        #expect(tries.value == 3 * once)
        clock.advance(by: .seconds(1))
        _ = await device.engine.cycle()
        #expect(tries.value == 4 * once)
        // It was the second failure that counts, so the next wait is twice as long.
        clock.advance(by: .seconds(59))
        if count == 1 {
            _ = await device.engine.cycle()
            #expect(tries.value == 4)
        }

        front.before(nil)
        try await store.requestLook()
        #expect(await device.engine.cycle().sent == count)
        #expect(try await store.unsentChanges().count == 0)
        // Nothing is left of that for the next change.
        try await device.addNode()
        #expect(await device.engine.cycle().sent == 0)
    }

    /// The same for the status of a device that has sent all its changes.
    @Test func aPersonAsksForTheStatus() async throws {
        let device = try await TestDevice(front, clock), store = device.store
        _ = try await device.engine.completeCycle()
        let name = ObjectName.status(try await store.deviceID())
        try await bucket.delete(remote.key(name))
        let tries = Shared(0)
        front.before { request, _ in
            guard request == .put else { return }
            tries.change { $0 += 1 }
            throw ObjectStoreError.http(
                status: 403, code: "AccessDenied", message: nil, request: "PUT")
        }
        _ = await device.engine.cycle(.now)
        #expect(tries.value == 1)
        #expect(try await store.unsentChanges().count == 0)
        let end = clock.now + .seconds(30)
        clock.advance(by: .seconds(10))
        #expect(try await store.requestLookInPassing(unlessWithin: .zero))
        #expect(await device.engine.cycle().hasDiscovered)
        #expect(tries.value == 1)

        try await store.requestLook()
        for _ in 1...3 { _ = await device.engine.cycle() }
        #expect(tries.value == 2)
        // The wait goes on as it was, also for a change that comes in it.
        try await device.addNode()
        clock.advance(by: end - clock.now - .seconds(1))
        _ = await device.engine.cycle()
        #expect(tries.value == 2)
        front.before(nil)
        clock.advance(by: SyncEngine.quietTime)
        #expect(await device.engine.cycle().sent == 1)
        // Nothing is left of that for the next change.
        try await device.addNode()
        #expect(await device.engine.cycle().sent == 0)
    }

    func addLargeChange(_ device: TestDevice, withFile: Bool) async throws {
        let file = try device.store.content(Data(repeating: 1, count: 3_000))
        try await device.store.write { change in
            for _ in 0..<3 {
                try change.setData(
                    .inline(Data(repeating: 9, count: 2 * 1_024 * 1_024)),
                    of: try change.createNode())
            }
            if withFile { try change.setData(file, of: try change.createNode()) }
        }
    }

    /// While more than 4 MiB wait for a file, or are held back, small edits still
    /// wait for each other.
    @Test(arguments: [false, true]) func quietTimeBesideALargeChange(isRefused: Bool) async throws {
        let device = try await TestDevice(front, clock)
        _ = await device.engine.cycle(.now)
        try await addLargeChange(device, withFile: !isRefused)
        if isRefused {
            front.before { request, key in
                if request == .put, key.contains("/ops/v1/") { throw UploaderTests.tooLarge }
            }
        }
        #expect(await device.engine.cycle().sent == 0)
        front.before(nil)
        for _ in 0..<3 {
            try await device.addNode()
            #expect(await device.engine.cycle().sent == 0)
        }
        clock.advance(by: .seconds(3))
        #expect(await device.engine.cycle().sent == 3)
    }

    /// A small file is done while a flush sends its first segment.
    @Test func fileThatIsDoneDuringAFlush() async throws {
        let device = try await TestDevice(front, clock)
        let content = try device.store.content(Data(repeating: 1, count: 3_000))
        try await device.store.write { try $0.setData(content, of: try $0.createNode()) }
        _ = await device.engine.cycle(.now)
        try await device.addNode()
        front.before { [front] request, key in
            guard request == .put, key.contains("/ops/v1/") else { return }
            front.before(nil)
            _ = try await device.engine.serveFiles()
        }
        #expect(await device.engine.cycle(.flush).sent == 2)
        #expect(try await device.store.unsentChanges().count == 0)
    }

    // MARK: A lost status

    /// Somebody without the key deletes the status, and plants a name with the
    /// last position that there is. It doesn't count, nor does a segment there that only a
    /// newer program can read.
    @Test(arguments: [false, true]) func plantedPosition(isNewer: Bool) async throws {
        let device = try await TestDevice(front, clock)
        try await device.addNode()
        _ = await device.engine.cycle(.now)
        let id = try await device.store.deviceID()
        let position = UInt64(Int64.max)
        if isNewer {
            let content = Data([0x81]) + CBOR.unsigned(2).encoded()
            var tagger = testKeys().segmentTagger
            tagger.update(content)
            let name = ObjectName.segment(
                device: id, positions: position...position, tag: tagger.tagPrefix)
            try await bucket.put(remote.key(name), .data(testKeys().seal(content, as: name)))
        } else {
            try await bucket.put(segmentKey(id, position), Self.junk)
        }
        try await bucket.delete(remote.key(.status(id)))
        try await device.addNode()
        for _ in 0..<2 {
            clock.advance(by: .seconds(300))
            _ = await device.engine.cycle(.now)
        }
        #expect(try await device.store.unsentChanges().count == 0)
        #expect(try await status(id).content.count == 2)
        #expect(try await device.store.readTo(id) == 2)
    }

    /// The bucket has lost a change, and then the status that names it.
    @Test(arguments: [false, true]) func knownLoss(isJunk: Bool) async throws {
        let device = try await TestDevice(front, clock)
        try await device.addNode()
        _ = await device.engine.cycle(.now)
        let old = try device.copy()
        try await device.addNode()
        _ = await device.engine.cycle(.now)
        let id = try await device.store.deviceID()
        try await bucket.delete(try #require(await bucket.keys.last { $0.contains("/ops/v1/") }))
        // The disk goes back to before that change.
        let restored = try await TestDevice(front, clock, at: old)
        let key = remote.key(.status(id))
        for step in 0..<3 {
            clock.advance(by: Self.day)
            _ = await restored.engine.cycle(.now)
            let notices = try await restored.store.notices()
            #expect(notices.contains { $0.contains("changes-missing") })
            #expect(try await status(id).content.lastIDs.count == 2)
            guard step == 0 else { continue }
            if isJunk {
                try await bucket.put(key, Self.junk)
            } else {
                try await bucket.delete(key)
            }
        }
    }

    /// Until the directory names all devices again, a new one can't find them without a listing.
    @Test func directoryIsGone() async throws {
        let first = try await TestDevice(front, clock), second = try await TestDevice(front, clock)
        for device in [first, second, first] {
            try await device.addNode()
            _ = await device.engine.cycle(.now)
        }
        try await bucket.delete(remote.key(.directory))
        #expect(await first.engine.cycle(.now).error == nil)
        guard case .found(let version) = try await remote.directory(),
            case .valid(let content) = version.content
        else { throw Stopped() }
        #expect(content.devices == [
            try await first.store.deviceID(), try await second.store.deviceID(),
        ])
    }

    // MARK: Notices that go

    /// A status that opens again, an invalid segment that is deleted, and names
    /// that nothing should have, of which each listing reports five.
    @Test func noticesGoWithTheirCause() async throws {
        let first = try await TestDevice(front, clock), second = try await TestDevice(front, clock)
        try await first.addNode()
        _ = await first.engine.cycle(.now)
        let id = try await first.store.deviceID()
        let good = try #require(await bucket.object(remote.key(.status(id))))
        try await bucket.put(remote.key(.status(id)), Self.junk)
        let kept = segmentKey(id, 8)
        let strange = (0..<8).map { "\(remote.root)ops/v1/\(id.hex)/strange \($0)" }
        let bad = [segmentKey(id, 7)] + strange
        for key in bad + [kept] { try await bucket.put(key, Self.junk) }
        func count(_ part: String) async throws -> Int {
            try await second.store.notices().filter { $0.contains(part) }.count
        }
        _ = await second.engine.cycle(.now)
        #expect(try await count("unknown-object-name") == 5)
        clock.advance(by: .seconds(300))
        _ = await second.engine.cycle(.now)
        #expect(try await count("invalid-device-status") == 1)
        #expect(try await count("(invalid-segment)") == 2)
        // As another version says it.
        try await second.store.addNotice(
            .invalidDeviceStatus, "the status of device \(id.hex) is bad (invalid-device-status)")

        try await bucket.put(remote.key(.status(id)), .data(good))
        for key in bad { try await bucket.delete(key) }
        clock.advance(by: .seconds(300))
        _ = await second.engine.cycle(.now)
        #expect(try await count("invalid-device-status") == 0)
        clock.advance(by: Self.day)
        _ = await second.engine.cycle(.now)
        let notices = try await second.store.notices()
        #expect(notices.count == 1)
        #expect(notices.first?.contains(kept) == true)
    }

    // MARK: What runs beside the cycle

    /// A cycle finds that the device is retired, or that the directory has another
    /// key, during the first of five downloads. The others don't come. With the
    /// right key, they go on.
    @Test(arguments: [false, true]) func downloadsEnd(isRetired: Bool) async throws {
        let other = try await TestDevice(bucket, clock)
        var files: [ContentHash] = []
        for number in 1...5 {
            let file = try other.store.content(Data(repeating: UInt8(number), count: 3_000))
            try await other.store.write { try $0.setData(file, of: try $0.createNode()) }
            files.append(file.hash!)
        }
        _ = try await other.engine.completeCycle()
        let device = try await TestDevice(front, clock)
        _ = await device.engine.cycle(.now)
        for file in files { try await device.store.want(file) }
        let id = try await device.store.deviceID()
        let directory = remote.key(.directory)
        let good = try #require(await bucket.object(directory))
        let bad = try GraphKeys(graph: testGraph, key: .random()).seal(
            DeviceDirectory(graph: testGraph, devices: []).encoded(), as: .directory)
        let gets = Shared(0)
        front.before { [self] request, key in
            guard request == .get, key.contains("/blobs/") else { return }
            guard gets.change({ $0 += 1; return $0 }) == 1 else { return }
            if isRetired {
                try await retire(id)
            } else {
                try await bucket.put(directory, .data(bad))
            }
            _ = await device.engine.cycle(.now)
        }
        #expect(try await device.engine.serveWants() == nil)
        #expect(gets.value == 1)
        try await bucket.put(directory, .data(good))
        _ = await device.engine.cycle(.now)
        _ = try await device.engine.serveWants()
        #expect(files.allSatisfy { device.store.blobs.contains($0) } == !isRetired)
    }

    /// An upload that began although the device was retired already ends with the
    /// next cycle.
    @Test(.timeLimit(.forHangs)) func uploadsEndAfterRetirement() async throws {
        let device = try await TestDevice(front, clock)
        let content = try device.store.content(Data(repeating: 1, count: 3_000))
        try await device.store.write { try $0.setData(content, of: try $0.createNode()) }
        _ = await device.engine.cycle(.now)
        let (started, signal) = AsyncStream.makeStream(of: Void.self)
        front.before { request, key in
            guard request == .put, key.contains("/blobs/") else { return }
            signal.yield()
            try await Task.sleep(for: .seconds(3_600))
        }
        let serving = Task { try await device.engine.serveFiles() }
        for await _ in started { break }
        var record = try #require(try await device.store.devices().first)
        record.retired = .init(wall: clock.wall, by: testDevice(1))
        try await device.store.record(record)
        #expect(await device.engine.cycle().state == .retired)
        await withTaskCancellationHandler { _ = await serving.result } onCancel: { serving.cancel() }
        #expect(!Task.isCancelled)
        #expect(await !isThere(content))
    }

    // MARK: Segments that fail

    /// The connection is lost for each of these segments, always. What is written later is sent
    /// soon all the same, and each of them is tried again at times of its own.
    @Test(arguments: [1, 4]) func segmentsThatAlwaysFail(count: Int) async throws {
        let device = try await TestDevice(front, clock)
        _ = await device.engine.cycle(.now)
        for number in 0..<count {
            // Two of them don't fit into one segment.
            let data = DataContent.inline(Data(repeating: UInt8(number), count: 2_100_000))
            try await device.store.write { try $0.setData(data, of: try $0.createNode()) }
        }
        let bad = try await device.store.unsentIDs()
        front.sizeLimit.change { $0 = 1_000_000 }
        func goOn() async throws {
            let next = try #require(await device.engine.cycle().next)
            clock.advance(by: max(.zero, next - clock.now))
        }
        for _ in 0..<4 { try await goOn() }
        #expect(try await device.store.syncText("last_error")?.contains("connection was lost") == true)
        #expect(try await !device.store.notices().contains { $0.contains("isn't syncing") })
        // Every one of them has been tried, and waits.
        #expect(front.refused.value >= count)

        try await device.addNode()
        let (start, tries) = (clock.now, front.refused.value)
        while try await device.store.unsentIDs() != bad, clock.now - start < .seconds(300) {
            try await goOn()
        }
        #expect(try await device.store.unsentIDs() == bad)
        #expect(clock.now - start <= .seconds(90))
        #expect(front.refused.value - tries <= 2 * count)

        front.sizeLimit.change { $0 = .max }
        for _ in 0..<2 { _ = await device.engine.cycle(.now) }
        #expect(try await device.store.syncText("last_error") == nil)
        #expect(try await device.store.unsentIDs() == [])
    }

    // MARK: After an update of the program

    /// A change that waited for an update needs space first. It applies once there is some.
    @Test func updateWithoutSpace() async throws {
        let device = try await TestDevice(front, clock)
        try await device.store.write {
            try $0.setData(.inline(Data(count: 512)), of: try $0.createNode())
        }
        let nodes = try await device.store.nodes()
        try await device.store.run(
            """
            UPDATE change SET state = 2, previous = NULL, device = NULL, hlc_wall = NULL,
              hlc_counter = NULL;
            DELETE FROM node; DELETE FROM node_time; DELETE FROM data;
            """)
        let space = Shared<Int64>(1_000)
        let updated = try await TestDevice(front, clock, at: try device.copy(), ofStore: {
            $0.itemCap = 200
            $0.availableSpace = { _ in space.value }
        })
        let first = await updated.engine.cycle()
        #expect(first.error?.contains("(not-enough-space)") == true)
        #expect(first.updatedDevices == [try await device.store.deviceID()])
        #expect(try await updated.store.nodes() != nodes)
        space.change { $0 = 1_000_000 }
        #expect(await updated.engine.cycle(.now).error == nil)
        #expect(try await updated.store.nodes() == nodes)
    }

    /// The engine of the old program lets go of a database that a newer one has changed.
    @Test(.timeLimit(.forHangs)) func newerDatabase() async throws {
        let device = try await TestDevice(front, clock)
        _ = await device.engine.cycle(.now)
        try await device.store.run("PRAGMA user_version = 1000")
        await device.engine.run()
        #expect("\(try #require(await device.engine.newerDatabase))".contains("(newer-database)"))
    }

    // MARK: Joining

    /// Something else is put into the directory while the bucket is asked.
    @Test func joinWhereFilesAppear() async throws {
        let keys = InMemoryGraphKeyStore(testKeys())
        let device = try await TestDevice(front, clock, keys: keys)
        _ = try await device.engine.completeCycle()
        let directory = temporaryGraphDirectory()
        let file = directory.appending(path: "keep.txt")
        front.before { _, _ in
            try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
            try Data("hello".utf8).write(to: file)
        }
        await #expect(throws: SyncSetupError.directoryNotEmpty(directory)) {
            _ = try await FirstSyncTests().setup(keys).join(
                testGraph, at: directory, in: front, options: .test())
        }
        #expect(try FileManager.default.contentsOfDirectory(atPath: directory.path) == ["keep.txt"])
    }
}
