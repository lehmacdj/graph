import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

@Suite(.removingGraphs, .timeLimit(.forHangs)) struct DiscoveryTests {
    let bucket: InMemoryObjectStore
    /// What the engine sees of it.
    let front: HookedStore
    let remote: RemoteGraph
    let store: LogStore
    let discovery: Discovery
    let clock: TimeBox

    init() throws {
        bucket = InMemoryObjectStore(pageSize: 2)
        front = HookedStore(bucket)
        remote = RemoteGraph(
            store: front, prefix: "", keys: testKeys(),
            retries: RetryPolicy(attempts: 2) { _ in })
        let box = TimeBox()
        clock = box
        store = try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph,
            options: .test(now: { box.wall }))
        discovery = Discovery(remote: remote, store: store, options: testOptions(box))
    }

    /// Writes the device's status, over the one that is there, and lists it.
    func announce(_ status: DeviceStatus) async throws {
        var base: ETag?
        if case .found(let version) = try await remote.status(of: status.device) {
            base = version.etag
        }
        _ = try await remote.addToDirectory([status.device])
        guard case .written = try await remote.write(status, over: base) else {
            Issue.record("the status was not written")
            return
        }
    }

    func put(_ content: Data, as name: ObjectName) async throws {
        try await bucket.put(remote.key(name), .data(testKeys().seal(content, as: name)))
    }

    func record(_ device: UInt8) async throws -> DeviceRecord? {
        try await store.devices().first { $0.device == testDevice(device) }
    }

    func notices(_ kind: NoticeKind) async throws -> [String] {
        try await store.notices().filter { $0.hasPrefix(kind.rawValue + ": ") }
    }

    func requests(
        since before: [InMemoryObjectStore.Request: Int]
    ) async -> [InMemoryObjectStore.Request: Int] {
        await bucket.requestCounts.merging(before) { $0 - $1 }.filter { $0.value > 0 }
    }

    /// Changes of a device that each add a node, and the nodes.
    func changes(_ device: UInt8, _ counters: ClosedRange<UInt32>) throws -> [Data] {
        try counters.map { try testOperation(device, $0) }
    }

    func readTo(_ device: UInt8) async throws -> UInt64? {
        try await store.readTo(testDevice(device))
    }

    func holds(_ operation: Data) async throws -> Bool {
        try await store.change(LogOperation.read(ByteSource(operation)).id!) != nil
    }

    @Test func recordsStatuses() async throws {
        try await announce(testStatus(1, count: 2))
        try await announce(testStatus(2, retired: .init(wall: 5, by: testDevice(1))))
        #expect(try await discovery.run() == .init())
        let first = try #require(try await record(1))
        #expect(first.count == 2)
        #expect(first.name == "Mac")
        #expect(first.program == "test")
        #expect(first.lastIDs == Array(testStatus(1).lastIDs))
        #expect(first.retired == nil)
        #expect(try await record(2)?.retired == .init(wall: 5, by: testDevice(1)))
        guard case .found(let object) = try await remote.status(of: testDevice(1)) else {
            throw Stopped()
        }
        #expect(
            first.seen == Int64((object.lastModified.timeIntervalSince1970 * 1_000).rounded()))
        // This device is listed too.
        let own = try await store.deviceID()
        guard case .found(let version) = try await remote.directory(),
            case .valid(let directory) = version.content
        else {
            Issue.record("no directory")
            return
        }
        #expect(directory.devices == [testDevice(1), testDevice(2), own])

        // The directory and two statuses, since the log of the retired device
        // has been read; nothing is listed or written.
        _ = try await discovery.run()
        let before = await bucket.requestCounts
        #expect(try await discovery.run() == .init())
        #expect(await requests(since: before) == [.get: 3])

        try await announce(testStatus(1, count: 4))
        #expect(try await discovery.run() == .init())
        #expect(try await record(1)?.count == 4)
    }

    @Test func junkStatuses() async throws {
        try await announce(testStatus(1, count: 2))
        _ = try await discovery.run()
        let short = CBOR.array([
            .unsigned(1), .bytes(testGraph.bytes), .bytes(testDevice(1).bytes),
        ])
        try await put(short.encoded(), as: .status(testDevice(1)))
        // As another version worded it, and about another device.
        let other = "the status of device \(testDevice(2).hex) is bad (invalid-device-status)"
        for text in [
            "the status of device \(testDevice(1).hex) in the remote can't be used (invalid-device-status)", other,
        ] { try await store.addNotice(.invalidDeviceStatus, text) }
        for _ in 0..<2 { #expect(try await discovery.run() == .init()) }
        let notices = try await notices(.invalidDeviceStatus)
        #expect(notices.count == 2)
        #expect(notices.contains { $0.hasSuffix(other) })
        #expect(notices.contains { $0.contains("\(testDevice(1).hex) in the bucket can't be used, so") })
        #expect(try await record(1)?.count == 2)
    }

    /// What it named before still shows that the bucket has lost a change.
    @Test(arguments: ["junk", "newer", "lost"])
    func lastIDsOutliveTheStatus(what: String) async throws {
        let all = try changes(1, 1...2)
        try await remote.putSegment(1, from: 1, Array(all[..<1]))
        var status = testStatus(1, count: 1)
        status.lastIDs = [try LogOperation.read(ByteSource(all[1])).id!]
        try await announce(status)
        _ = try await discovery.run()
        #expect(try await notices(.changesMissing).count == 1)
        switch what {
        case "junk":
            try await bucket.put(remote.key(.status(testDevice(1))), .data(Data([0xff])))
        case "newer":
            try await put(
                Data([0x82]) + CBOR.unsigned(2).encoded() + Data([0xff]),
                as: .status(testDevice(1)))
        default: try await bucket.delete(remote.key(.status(testDevice(1))))
        }
        for _ in 0..<2 {
            clock.advance(by: .seconds(86_400))
            _ = try await discovery.run()
            #expect(try await record(1).map { Set($0.lastIDs) } == status.lastIDs)
            #expect(try await notices(.changesMissing).count == 1)
        }
    }

    /// Even if nothing after the version can be read.
    @Test(arguments: [0, 2, UInt64.max]) func newerVersions(version: UInt64) async throws {
        try await announce(testStatus(1, count: 2))
        try await announce(testStatus(2, count: 3))
        let content = Data([0x82]) + CBOR.unsigned(version).encoded() + Data([0xff])
        try await put(content, as: .status(testDevice(1)))
        for _ in 0..<2 {
            #expect(try await discovery.run().needsUpgrade)
            #expect(try await notices(.upgradeNeeded).count == 1)
        }
        #expect(try await record(1) == nil)
        #expect(try await record(2)?.count == 3)

        try await put(content, as: .directory)
        let object = await bucket.object(remote.key(.directory))
        try await put(testStatus(2, count: 4).encoded(), as: .status(testDevice(2)))
        #expect(try await discovery.run().needsUpgrade)
        // The devices that are known are still read, and nothing is replaced.
        #expect(try await record(2)?.count == 4)
        #expect(await bucket.object(remote.key(.directory)) == object)
    }

    @Test func goesOnAfterFailures() async throws {
        try await announce(testStatus(1, count: 1))
        try await announce(testStatus(2, count: 1))
        await bucket.inject(.init(.get, keyPrefix: remote.key(.status(testDevice(1)))))
        #expect(try await Set(discovery.run().failures.keys)
            == [ObjectName.status(testDevice(1)).path])
        #expect(try await record(1) == nil)
        #expect(try await record(2) != nil)
        #expect(try await discovery.run() == .init())
        #expect(try await record(1) != nil)
    }

    // MARK: Logs

    /// A log is listed only when its status shows something new. Then everything in it
    /// is read, also what isn't announced yet.
    @Test func readsAllOfALogWithNews() async throws {
        _ = try await discovery.run()
        let all = try changes(1, 1...4)
        try await remote.putSegment(1, from: 1, Array(all[..<2]))
        try await remote.putSegment(1, from: 3, [all[2]])
        try await remote.putSegment(1, from: 4, [all[3]])
        try await announce(testStatus(1, count: 3))
        #expect(try await discovery.run() == .init())
        #expect(try await readTo(1) == 3)
        #expect(try await holds(all[2]))
        #expect(try await holds(all[3]))
        // What is read isn't kept in the list, which could be long.
        #expect(try await store.count("temp.listed") == 0)

        // A status with a new ETag and an old count costs its own request.
        try await announce(testStatus(1, count: 3))
        _ = try await discovery.run()
        try await announce(testStatus(1, count: 3))
        let before = await bucket.requestCounts
        _ = try await discovery.run()
        #expect(await requests(since: before) == [.get: 3])

        try await announce(testStatus(1, count: 4))
        let again = await bucket.requestCounts
        _ = try await discovery.run()
        #expect(try await readTo(1) == 4)
        #expect(await requests(since: again) == [.get: 3, .list: 1])
    }

    /// A later program has put an announced change into a segment that ends above the count
    /// that this device knows. The log isn't read to the count before that one is.
    @Test(arguments: [false, true]) func replacementAboveTheCount(fails: Bool) async throws {
        _ = try await discovery.run()
        let all = try changes(1, 1...2)
        let replacement = try await remote.putSegment(1, from: 1, all)
        try await announce(testStatus(1, count: 1))
        if fails {
            await bucket.inject(.init(.get, keyPrefix: remote.key(replacement)))
            #expect(try await discovery.run().failureCount == 1)
            #expect(try await readTo(1) == 0)
        }
        #expect(try await discovery.run() == .init())
        #expect(try await readTo(1) == 1)
        for change in all { #expect(try await holds(change)) }
    }

    /// A complete listing has found a segment where the log was read already, and it can't be
    /// fetched. The log isn't read further before that one is.
    @Test func unreadSegmentBelowReadTo() async throws {
        let all = try changes(1, 1...3)
        try await remote.putSegment(1, from: 1, [all[0]])
        try await announce(testStatus(1, count: 1))
        _ = try await discovery.run()
        #expect(try await readTo(1) == 1)

        let late = remote.key(try await remote.putSegment(1, from: 1, [all[1]]))
        clock.advance(by: .seconds(86_400))
        front.before { request, key in
            if request == .get, key == late { throw InMemoryObjectStore.Fault(.get).error }
        }
        #expect(try await discovery.run().isListingUnfinished)
        try await remote.putSegment(1, from: 2, [all[2]])
        try await announce(testStatus(1, count: 2))
        #expect(try await discovery.run().failureCount == 1)
        #expect(try await holds(all[2]))
        #expect(try await readTo(1) == 1)

        front.before(nil)
        #expect(try await discovery.run() == .init())
        #expect(try await holds(all[1]))
        #expect(try await readTo(1) == 2)
    }

    /// A copy of this device's database has written where this one had read its log already.
    /// After the status is lost, the whole log is read, before a new status covers it.
    @Test func ownLogIsReadFromTheStart() async throws {
        let own = try await store.deviceID()
        let all = try (1...2).map { try testOperation(of: own, $0) }
        try await remote.putSegment(of: own, from: 1, [all[0]])
        var status = testStatus(1, count: 1)
        status.device = own
        try await announce(status)
        _ = try await discovery.run()
        #expect(try await store.readTo(own) == 1)

        try await remote.putSegment(of: own, from: 1, [all[1]])
        #expect(try await discovery.readOwnLog() == 1)
        #expect(try await holds(all[1]))
    }

    /// A new device has listed everything. Before it lists one log, a later program replaces
    /// two segments by one that ends above the count. The join doesn't end without it.
    @Test func segmentsMergedDuringAJoin() async throws {
        let box = clock
        let store = try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph,
            remote: testRemote, isJoining: true, options: .test(now: { box.wall }))
        let discovery = Discovery(remote: remote, store: store, options: testOptions(box))
        let all = try changes(1, 1...3)
        var names: [ObjectName] = []
        for (index, change) in all.enumerated() {
            names.append(try await remote.putSegment(1, from: UInt64(index + 1), [change]))
        }
        var status = testStatus(1, count: 1)
        status.lastIDs = [try LogOperation.read(ByteSource(all[0])).id!]
        try await announce(status)
        let log = remote.root + "ops/v1/\(testDevice(1).hex)/"
        front.before { [front, bucket, remote, names] request, key in
            guard request == .list, key == log else { return }
            front.before(nil)
            try await remote.putSegment(1, from: 2, Array(all[1...]))
            for name in names[1...] { try await bucket.delete(remote.key(name)) }
        }
        #expect(try await discovery.run() == .init())
        #expect(try await store.syncState().maintenance == nil)
        #expect(try await store.readTo(testDevice(1)) == 1)
        #expect(try await store.changeIDs().count == 3)
    }

    /// A log whose count is lower than what was read is read again, and what
    /// was read already isn't fetched.
    @Test func countThatFalls() async throws {
        let all = try changes(1, 1...4)
        try await remote.putSegment(1, from: 1, [all[0]])
        let second = try await remote.putSegment(1, from: 2, [all[1]])
        try await announce(testStatus(1, count: 2))
        _ = try await discovery.run()
        #expect(try await readTo(1) == 2)

        // An older bucket was copied back, and another database of the device
        // went on from there.
        try await bucket.delete(remote.key(second))
        try await announce(testStatus(1, count: 1))
        _ = try await discovery.run()
        #expect(try await readTo(1) == 1)
        try await remote.putSegment(1, from: 2, [all[2]])
        try await announce(testStatus(1, count: 2))
        let before = await bucket.requestCounts
        _ = try await discovery.run()
        #expect(try await holds(all[2]))
        #expect(await requests(since: before) == [.get: 4, .list: 1])
        #expect(try await readTo(1) == 2)
    }

    /// The count fell and has risen again, but not to where it was.
    @Test func countThatFellAndRose() async throws {
        let all = try changes(1, 1...5)
        try await remote.putSegment(1, from: 1, Array(all[..<3]))
        try await announce(testStatus(1, count: 3))
        _ = try await discovery.run()
        // This starts at a position that was passed.
        try await remote.putSegment(1, from: 1, [all[3], all[4]])
        try await announce(testStatus(1, count: 2))
        _ = try await discovery.run()
        #expect(try await holds(all[4]))
        #expect(try await readTo(1) == 2)
    }

    /// One bad object doesn't stop the others, nor hold up what was read.
    @Test func segmentsThatCannotBeUsed() async throws {
        _ = try await discovery.run()
        let all = try changes(1, 1...3)
        let junk = try await remote.putSegment(1, from: 1, [all[0]])
        try await bucket.put(remote.key(junk), .data(Data("nonsense".utf8)))
        try await put(Data([0x82, 0x02]), asSegmentAt: 2)
        try await put(Data([0x81, 0x01]), asSegmentAt: 3)
        try await remote.putSegment(1, from: 4, [all[1]])
        try await announce(testStatus(1, count: 4))

        // Junk may be damage from transit, so it counts as a failure first.
        #expect(try await Array(discovery.run().failures.keys) == [junk.path])
        #expect(try await holds(all[1]))
        #expect(try await readTo(1) == 0)
        #expect(try await notices(.invalidSegment).count == 1)
        #expect(try await notices(.upgradeNeeded).count == 1)
        #expect(try await discovery.run() == .init())
        #expect(try await readTo(1) == 4)
        let notices = try await notices(.invalidSegment)
        #expect(notices.count == 2)
        #expect(notices[1].hasSuffix(
            "the object \(remote.key(junk)) can't be used: it is too short (8 bytes). If other devices "
                + "report it too, delete it in the bucket, then run ge sync repair on every device. If "
                + "only this one does, its downloads were probably damaged, and nothing should be deleted "
                + "(invalid-segment)"))
        // Each is fetched only once more, however often discovery runs.
        try await announce(testStatus(1, count: 5))
        let before = await bucket.requestCounts
        _ = try await discovery.run()
        #expect(await requests(since: before) == [.get: 3, .list: 1])
    }

    /// It could be of any size, so nothing of it is downloaded.
    @Test func segmentThatIsTooLarge() async throws {
        let all = try changes(1, 1...2)
        let segment = try await remote.putSegment(1, from: 1, [all[0]])
        try await remote.putSegment(1, from: 2, [all[1]])
        try await announce(testStatus(1, count: 2))
        // 4 GiB with the envelope and the padding.
        #expect(RemoteGraph.largestSegment == 4_363_141_173)
        front.sizes.change { $0[remote.key(segment)] = RemoteGraph.largestSegment + 1 }
        let asked = Shared<Set<String>>([])
        front.before { request, key in
            if request == .get { asked.change { _ = $0.insert(key) } }
        }
        #expect(try await discovery.run() == .init())
        #expect(!asked.value.contains(remote.key(segment)))
        #expect(try await holds(all[1]))
        #expect(try await readTo(1) == 2)
        #expect(try await notices(.invalidSegment).first?.contains("larger than a segment") == true)
    }

    /// A connection damaged two downloads of a good segment. The next complete
    /// listing has it fetched again, and the notice goes, also one from before a
    /// restart.
    @Test(arguments: [false, true]) func invalidSegmentIsTriedAgain(restart: Bool) async throws {
        let all = try changes(1, 1...1)
        let segment = try await remote.putSegment(1, from: 1, all)
        try await announce(testStatus(1, count: 1))
        await bucket.damageDownloads(of: remote.key(segment), count: 3)
        for _ in 0..<2 { _ = try await discovery.run() }
        let notice = try #require(try await notices(.invalidSegment).first)
        #expect(notice.contains("If only this one does"))
        clock.advance(by: .seconds(86_400))
        // Junk again: once is enough now, and the notice stays the only one.
        let gets = front.gets[remote.key(segment)]!
        for _ in 0..<2 { _ = try await discovery.run() }
        #expect(front.gets[remote.key(segment)] == gets + 1)
        #expect(try await notices(.invalidSegment) == [notice])

        try await store.addNotice(.invalidSegment, "another object")
        clock.advance(by: .seconds(86_400))
        if restart {
            try await store.run("DROP TABLE temp.listed")
            _ = try await Discovery(
                remote: remote, store: store, options: testOptions(clock)).run()
        } else {
            _ = try await discovery.run()
        }
        #expect(try await holds(all[0]))
        #expect(try await notices(.invalidSegment) == ["invalid segment: another object"])
    }

    /// Two damaged downloads make junk of a good status. A complete listing reads it again, and no
    /// discovery before it does.
    @Test func invalidStatusIsTriedAgain() async throws {
        try await announce(testStatus(1, count: 0))
        let key = remote.key(.status(testDevice(1)))
        await bucket.damageDownloads(of: key, count: 2)
        for _ in 0..<2 {
            _ = try await discovery.run()
            #expect(try await notices(.invalidDeviceStatus).count == 1)
            #expect(try await record(1) == nil)
        }
        clock.advance(by: .seconds(86_400))
        _ = try await discovery.run()
        #expect(try await notices(.invalidDeviceStatus) == [])
        #expect(try await record(1) != nil)
    }

    /// Only the table of what is listed does without a journal in a file.
    @Test func journals() async throws {
        let before = try await store.pragmas()
        #expect(before["main.journal_mode"] == .text("wal"))
        #expect(before["wal_autocheckpoint"] == .integer(1_000))
        try await store.prepareListings()
        #expect(try await store.pragmas() == before)
        #expect(try await store.pragma("temp.journal_mode") == .text("memory"))
    }

    /// Names that nothing should have are all reported in the end, and once.
    @Test func manyStrangeNames() async throws {
        // All in one page.
        let bucket = InMemoryObjectStore()
        for number in 0..<12 {
            try await bucket.put(remote.root + "ops/v1/x\(number)", .data(Data()))
        }
        let discovery = Discovery(
            remote: RemoteGraph(store: bucket, prefix: "", keys: testKeys()), store: store,
            options: testOptions(clock))
        var counts: [Int] = []
        for _ in 0..<4 {
            _ = try await discovery.run()
            counts.append(try await notices(.invalidSegment).count)
            clock.advance(by: .seconds(86_400))
        }
        #expect(counts == [5, 10, 12, 12])
    }

    /// Before a new device has read the history, it isn't in the directory.
    @Test func joiningDeviceIsNotListed() async throws {
        try await announce(testStatus(1))
        func listed() async throws -> Set<DeviceID> {
            guard case .found(let version) = try await remote.directory(),
                case .valid(let directory) = version.content
            else { throw Stopped() }
            return directory.devices
        }
        try await store.run("INSERT INTO meta VALUES ('maintenance', 'joining')")
        _ = try await discovery.run()
        #expect(try await record(1) != nil)
        #expect(try await listed() == [testDevice(1)])
        try await store.run("DELETE FROM meta WHERE key = 'maintenance'")
        _ = try await discovery.run()
        #expect(try await listed() == [testDevice(1), store.deviceID()])
    }

    func put(_ content: Data, asSegmentAt position: UInt64) async throws {
        var tagger = testKeys().segmentTagger
        tagger.update(content)
        try await put(content, as: .segment(
            device: testDevice(1), positions: position...position, tag: tagger.tagPrefix))
    }

    @Test func damageFromTransit() async throws {
        let all = try changes(1, 1...1)
        let segment = try await remote.putSegment(1, from: 1, all)
        try await announce(testStatus(1, count: 1))
        await bucket.damageDownloads(of: remote.key(segment))
        #expect(try await discovery.run().failureCount == 1)
        #expect(try await discovery.run() == .init())
        #expect(try await holds(all[0]))
        #expect(try await notices(.invalidSegment) == [])
    }

    /// It says nothing about the object, so one that is damaged on the way afterwards still has its
    /// second fetch.
    @Test func incompleteDownloadIsNoJunk() async throws {
        let all = try changes(1, 1...1)
        let segment = try await remote.putSegment(1, from: 1, all)
        try await announce(testStatus(1, count: 1))
        await bucket.inject(.init(
            .get, keyPrefix: remote.key(segment),
            error: ObjectStoreError.invalidResponse("10 bytes instead of 20 (test)")))
        #expect(try await discovery.run().failureCount == 1)
        await bucket.damageDownloads(of: remote.key(segment))
        #expect(try await discovery.run().failureCount == 1)
        #expect(try await notices(.invalidSegment) == [])
        #expect(try await discovery.run() == .init())
        #expect(try await holds(all[0]))
        #expect(try await notices(.invalidSegment) == [])
    }

    /// The segments that fail come last the next time, so that they never keep
    /// the others from being fetched.
    @Test func failuresDoNotBlock() async throws {
        let all = try changes(1, 1...60)
        var segments: [ObjectName] = []
        for (index, change) in all.enumerated() {
            segments.append(try await remote.putSegment(1, from: UInt64(index + 1), [change]))
        }
        try await announce(testStatus(1, count: 60))
        for segment in segments[..<40] {
            for _ in 0..<10 { await bucket.inject(.init(.get, keyPrefix: remote.key(segment))) }
        }
        // The first gives up after 20 failures, the second meets the other bad
        // ones, and then the good ones are first.
        for _ in 0..<3 {
            let report = try await discovery.run()
            #expect(report.failureCount >= 20)
            #expect(report.failures.count <= 5)
        }
        for change in all[40...] { #expect(try await holds(change)) }
        #expect(try await readTo(1) == 0)
        await bucket.clearFaults()
        #expect(try await discovery.run() == .init())
        #expect(try await readTo(1) == 60)
        for change in all { #expect(try await holds(change)) }
    }

    enum OtherSegments: CaseIterable { case kept, deleted, readBefore }

    /// A later program writes a segment with the changes of two others, and may delete
    /// those. All that are there are read, and each change counts once.
    @Test(arguments: OtherSegments.allCases)
    func segmentWithTheChangesOfOthers(_ case: OtherSegments) async throws {
        let all = try changes(1, 1...3)
        var others: [ObjectName] = []
        for index in 0..<2 {
            others.append(try await remote.putSegment(1, from: UInt64(index + 1), [all[index]]))
        }
        var status = testStatus(1, count: 2)
        status.lastIDs = [try LogOperation.read(ByteSource(all[1])).id!]
        try await announce(status)
        if `case` == .readBefore { #expect(try await discovery.run() == .init()) }

        let merged = try await remote.putSegment(1, from: 1, Array(all[..<2]))
        try await remote.putSegment(1, from: 3, [all[2]])
        (status.count, status.lastIDs) = (3, [try LogOperation.read(ByteSource(all[2])).id!])
        try await announce(status)
        func delete(_ names: [ObjectName]) async throws {
            for name in names { try await bucket.delete(remote.key(name)) }
        }
        if `case` != .kept { try await delete(others) }

        for round in 0..<3 {
            clock.advance(by: .seconds(86_400))
            #expect(try await discovery.run() == .init())
            #expect(try await readTo(1) == 3)
            for change in all { #expect(try await holds(change)) }
            #expect(try await store.count("change") == 3)
            #expect(try await store.missingChanges().isEmpty)
            #expect(try await store.notices() == [])
            #expect(front.gets[remote.key(merged)] == 1)
            for name in others {
                #expect(front.gets[remote.key(name)] == (`case` == .deleted ? nil : 1))
            }
            // Those that this device has read already may go too.
            if `case` == .kept, round == 0 { try await delete(others) }
        }
    }

    /// Another device has merged it into another segment, which a listing shows at once. Only if that
    /// doesn't help does the log have a pause.
    @Test func listsAtOnceWhatIsGone() async throws {
        _ = try await discovery.run()
        let all = try changes(1, 1...2)
        let first = try await remote.putSegment(1, from: 1, [all[0]])
        try await announce(testStatus(1, count: 1))
        let times = Shared<[Int64]>([])
        front.before { [bucket, remote, clock] request, key in
            if request == .get, key == remote.key(first), times.value.isEmpty {
                times.change { $0.append(clock.wall) }
                try await bucket.delete(key)
                try await remote.putSegment(1, from: 1, all)
            } else if request == .list, key.contains("/ops/v1/"), times.value.count == 1 {
                times.change { $0.append(clock.wall) }
            }
        }
        #expect(try await discovery.run() == .init())
        #expect(times.value.count == 2)
        #expect(times.value.first == times.value.last)
        for change in all { #expect(try await holds(change)) }
    }

    /// The bucket counts as out of reach after 20 failures in a row, and one answer begins that
    /// count again.
    @Test func answersBetweenFailures() async throws {
        let all = try changes(1, 1...40)
        for (index, change) in all.enumerated() {
            let segment = try await remote.putSegment(1, from: UInt64(index + 1), [change])
            guard (index + 1) % 20 != 0 else { continue }
            for _ in 0..<10 { await bucket.inject(.init(.get, keyPrefix: remote.key(segment))) }
        }
        try await announce(testStatus(1, count: 40))
        #expect(try await discovery.run().failureCount == 38)
        #expect(try await holds(all[19]))
        #expect(try await holds(all[39]))
    }

    /// The listing goes on showing what is gone, so the log is given up for now.
    @Test func segmentsThatStayGone() async throws {
        _ = try await discovery.run()
        let all = try changes(1, 1...1)
        let lost = try await remote.putSegment(1, from: 1, all)
        try await announce(testStatus(1, count: 1))
        try await remote.putSegment(2, from: 1, try changes(2, 1...1))
        try await announce(testStatus(2, count: 1))
        front.hide(remote.key(lost))
        let start = clock.wall
        #expect(try await discovery.run().failureCount == 1)
        #expect(clock.wall - start >= 28_000 && clock.wall - start <= 31_000)
        #expect(try await readTo(1) == 0)
        #expect(try await readTo(2) == 1)
        front.hide(nil)
        #expect(try await discovery.run() == .init())
        #expect(try await readTo(1) == 1)
    }

    /// Counts the segments that are fetched at once. They wait until there are
    /// as many as expected, and then a moment for others.
    func countFetches(until expected: Int) -> Shared<Int> {
        let current = Shared(0), most = Shared(0)
        front.before { request, key in
            guard request == .get, key.hasSuffix(".seg") else { return }
            let now = current.change { $0 += 1; return $0 }
            most.change { $0 = max($0, now) }
            while most.value < expected { try await Task.sleep(for: .milliseconds(1)) }
            try await Task.sleep(for: .milliseconds(10))
        }
        front.after { request, key in
            if request == .get, key.hasSuffix(".seg") { current.change { $0 -= 1 } }
        }
        return most
    }

    /// Many are fetched at once, but never more than the limits allow.
    @Test(arguments: [1, 4]) func fetchesConcurrently(limit: Int) async throws {
        for (index, change) in try changes(1, 1...20).enumerated() {
            try await remote.putSegment(1, from: UInt64(index + 1), [change])
        }
        let most = countFetches(until: limit)
        let discovery = Discovery(
            remote: remote, store: store, options: testOptions(clock, fetches: limit))
        #expect(try await discovery.run() == .init())
        #expect(most.value == limit)
        #expect(try await store.nodes().count == 2)
    }

    /// Large segments go one by one, however many may be in flight.
    @Test func memoryIsBounded() async throws {
        for number in UInt8(1)...10 {
            let data = Data(repeating: number, count: 4_000_000)
            try await remote.putSegment(1, from: UInt64(number), [
                try LogOperation(
                    device: testDevice(1), timestamp: HLC(wall: 1, counter: UInt32(number)),
                    program: "test", zone: 0,
                    actions: [.setData(
                        NodeID("nnnnnnnnnnn1")!,
                        .content(hash: ContentHash(of: data), size: 4_000_000, inline: data),
                        replaces: [])]
                ).encoded()
            ])
        }
        let most = countFetches(until: 4)
        let discovery = Discovery(
            remote: remote, store: store, options: testOptions(clock, fetches: 100))
        #expect(try await discovery.run() == .init())
        #expect(most.value == 4)
        #expect(try await store.dataVersions(of: NodeID("nnnnnnnnnnn1")!).count == 10)
    }

    /// Many are under way at once, or wait to be stored with others.
    @Test func nextSegmentWhileOthersAreFetched() async throws {
        try await store.prepareListings()
        let tag = TagPrefix(uncheckedBytes: Data(count: 16))
        try await store.add(
            (1...300).map {
                RemoteSegment(device: testDevice(1), positions: $0...$0, tag: tag, size: 1)
            }, listing: 1)
        var steps: Set<Int> = []
        for position in UInt64(1)...300 {
            let before = await store.stepsRun()
            #expect(try await store.nextListed(round: 1)?.positions == position...position)
            steps.insert(await store.stepsRun() - before)
        }
        #expect(steps.count == 1)
        #expect(try await store.nextListed(round: 1) == nil)
    }

    // MARK: The complete listing

    /// What a refused upload left, and a log without a status.
    @Test func segmentsThatNobodyAnnounced() async throws {
        let all = try changes(1, 1...3)
        try await remote.putSegment(1, from: 1, [all[0]])
        try await announce(testStatus(1, count: 1))
        #expect(try await discovery.run() == .init())
        try await remote.putSegment(1, from: 1, [all[1]])
        try await remote.putSegment(9, from: 1, [all[2]])
        #expect(try await discovery.run() == .init())
        #expect(try await !holds(all[1]))
        clock.advance(by: .seconds(86_399))
        _ = try await discovery.run()
        #expect(try await !holds(all[1]))

        clock.advance(by: .seconds(1))
        #expect(try await discovery.run() == .init())
        #expect(try await holds(all[1]))
        #expect(try await holds(all[2]))
        #expect(try await store.syncState().lastListing == clock.wall)
        let before = await bucket.requestCounts[.list]
        _ = try await discovery.run()
        #expect(await bucket.requestCounts[.list] == before)
    }

    /// A page of a device's log counts for a program that waits if no look before got as far. The log
    /// is listed again in each look as long as its segments can't be fetched.
    @Test func countsEachPageOfALogOnce() async throws {
        let counted = Shared(0), pages = Shared(0), failing = Shared<Int?>(nil)
        let remote = RemoteGraph(
            store: front, prefix: "", keys: testKeys(), retries: RetryPolicy(attempts: 1) { _ in },
            onProgress: { counted.change { $0 += 1 } })
        let log = "/ops/v1/\(testDevice(2).hex)/"
        for (number, operation) in try changes(2, 1...6).enumerated() {
            try await remote.putSegment(2, from: UInt64(number) + 1, [operation])
        }
        try await announce(testStatus(2, count: 6))
        let discovery = Discovery(remote: remote, store: store, options: testOptions(clock))
        front.before { request, key in
            if request == .get, key.contains(log) { throw InMemoryObjectStore.Fault(.get).error }
            guard request == .list, key.hasSuffix(log) else { return }
            if pages.change({ $0 += 1; return $0 }) == failing.value {
                throw InMemoryObjectStore.Fault(.list).error
            }
        }
        // All logs are listed in three pages too, but only in the first look.
        for (failure, all) in [(3, 2), (3, 2), (nil, 3), (nil, 3)] as [(Int?, Int)] {
            pages.change { $0 = 0 }
            failing.change { $0 = failure }
            _ = try await discovery.run()
            #expect(counted.value == 3 + all)
        }
    }

    /// Three segments of a device, which are listed in two pages: those of its log once
    /// a status announces them, or those of all logs in a complete listing.
    func putTwoPages(ofAll: Bool) async throws -> [Data] {
        if !ofAll { _ = try await discovery.run() }
        let all = try changes(1, 1...3)
        for (index, change) in all.enumerated() {
            try await remote.putSegment(1, from: UInt64(index + 1), [change])
        }
        if !ofAll { try await announce(testStatus(1, count: 3)) }
        return all
    }

    /// Does something before each request of these listings, given its number.
    /// - Returns: counts the requests.
    func beforePages(
        ofAll: Bool, _ body: @escaping @Sendable (Int) async throws -> Void
    ) -> Shared<Int> {
        let prefix = remote.root + "ops/v1/" + (ofAll ? "" : "\(testDevice(1).hex)/")
        let pages = Shared(0)
        front.before { request, key in
            guard request == .list, key == prefix else { return }
            try await body(pages.change { $0 += 1; return $0 })
        }
        return pages
    }

    /// The device can sleep during a listing. Then it lacks only what came meanwhile, which
    /// the next discovery reads.
    @Test(arguments: [false, true]) func listingThatTakesDays(ofAll: Bool) async throws {
        let all = try await putTwoPages(ofAll: ofAll)
        // Its log comes before the first page's end.
        let late = try changes(0, 1...1)[0]
        let pages = beforePages(ofAll: ofAll) { [clock, remote] page in
            clock.advance(by: .seconds(86_400))
            if page == 2 { try await remote.putSegment(0, from: 1, [late]) }
        }
        #expect(try await discovery.run() == .init())
        #expect(pages.value == 2)
        for change in all { #expect(try await holds(change)) }
        #expect(try await !holds(late))
        if ofAll {
            #expect(try await store.syncState().lastListing == clock.wall)
        } else {
            #expect(try await readTo(1) == 3)
        }

        try await announce(testStatus(0, count: 1))
        #expect(try await discovery.run() == .init())
        #expect(try await holds(late))
        #expect(try await readTo(0) == 1)
    }

    /// While the listing is past the log of a device, that uploads its last change and rejoins
    /// under a new id. The listing still shows the new log, which names that change. It is
    /// looked for once more, and doesn't count as missing.
    @Test func rejoinDuringASlowListing() async throws {
        // Two to a page.
        for device in [1, 2, 4] as [UInt8] {
            try await remote.putSegment(device, from: 1, try changes(device, 1...1))
        }
        let last = try changes(1, 2...2)[0]
        let first = try LogOperation(
            device: testDevice(3), previous: LogOperation.read(ByteSource(last)).id!,
            timestamp: HLC(wall: 1_760_000_000_000, counter: 3), program: "test", zone: 0,
            actions: [.addNode(NodeID("nnnnnnnnnnn1")!, created: nil)]
        ).encoded()
        let pages = beforePages(ofAll: true) { [clock, remote] page in
            clock.advance(by: .seconds(86_400))
            guard page == 2 else { return }
            try await remote.putSegment(1, from: 2, [last])
            try await remote.putSegment(3, from: 1, [first])
        }
        #expect(try await discovery.run() == .init())
        // Two of the first listing, and three of the second.
        #expect(pages.value == 5)
        #expect(try await holds(first))
        #expect(try await holds(last))
        #expect(try await store.notices() == [])
        #expect(try await store.syncText("missing_changes") == nil)
    }

    /// The numbers of the listings begin again, so what an earlier one showed would never go.
    @Test func listingsBeforeARejoin() async throws {
        let device = try await TestDevice(front, clock), store = device.store
        #expect(await device.engine.cycle(.now).error == nil)
        let all = try changes(1, 1...2)
        let name = try await remote.putSegment(1, from: 1, [all[0]])
        var status = testStatus(1, count: 1)
        status.lastIDs = [try LogOperation.read(ByteSource(all[0])).id!]
        try await announce(status)
        front.before { [key = remote.key(name)] request, asked in
            if request == .get, asked == key { throw InMemoryObjectStore.Fault(.get).error }
        }
        for _ in 1...5 { #expect(await device.engine.cycle(.now).error != nil) }
        front.before(nil)
        // A later program puts two into one.
        try await bucket.delete(remote.key(name))
        try await remote.putSegment(1, from: 1, all)
        status = testStatus(1, count: 2)
        status.lastIDs = [try LogOperation.read(ByteSource(all[1])).id!]
        try await announce(status)

        let id = try await store.deviceID()
        try await store.requestRejoin(of: id)
        #expect(await device.engine.cycle(.now).error == nil)
        #expect(try await store.deviceID() != id)
        #expect(try await store.changeIDs().count == 2)
        #expect(try await store.readTo(testDevice(1)) == 2)
        #expect(try await !store.isWaiting(for: testDevice(1)))
    }

    /// What a listing that fails halfway was for isn't recorded as done, the discovery goes on
    /// with the other logs, and the next one lists again.
    @Test(arguments: [false, true]) func listingThatFailsHalfway(ofAll: Bool) async throws {
        var all = try await putTwoPages(ofAll: ofAll)
        all += try changes(2, 1...1)
        try await remote.putSegment(2, from: 1, [all[3]])
        var status = testStatus(2, count: 1)
        status.lastIDs = [try LogOperation.read(ByteSource(all[3])).id!]
        try await announce(status)
        let listed = try await store.syncState().lastListing
        let isLost = Shared(true)
        _ = beforePages(ofAll: ofAll) { page in
            if page > 1, isLost.value { throw InMemoryObjectStore.Fault(.list).error }
        }
        let report = try await discovery.run()
        #expect(report.failureCount == 1)
        #expect(report.isListingUnfinished == ofAll)
        // The first page's segments are read all the same.
        for change in all[..<2] + all[3...] { #expect(try await holds(change)) }
        #expect(try await readTo(2) == 1)
        if !ofAll { #expect(try await readTo(1) == 0) }
        #expect(try await store.syncState().lastListing == listed)

        isLost.change { $0 = false }
        #expect(try await discovery.run() == .init())
        for change in all { #expect(try await holds(change)) }
        if !ofAll { #expect(try await readTo(1) == 3) }
        #expect(try await store.syncState().lastListing == (ofAll ? clock.wall : listed))
    }

    /// A new device has listed everything. While it lists one log, a later program replaces
    /// two segments by one that ends above what is announced. They stay queued, so the
    /// device finds the new one, and doesn't end its join without those changes.
    @Test func segmentsMergedDuringASlowListing() async throws {
        let box = clock
        let store = try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph,
            remote: testRemote, isJoining: true, options: .test(now: { box.wall }))
        let discovery = Discovery(remote: remote, store: store, options: testOptions(box))
        let all = try changes(1, 1...3)
        var names: [ObjectName] = []
        for (index, change) in all.enumerated() {
            names.append(try await remote.putSegment(1, from: UInt64(index + 1), [change]))
        }
        var status = testStatus(1, count: 1)
        status.lastIDs = [try LogOperation.read(ByteSource(all[0])).id!]
        try await announce(status)
        let log = remote.root + "ops/v1/\(testDevice(1).hex)/"
        let pages = Shared(0)
        front.before { [bucket, remote, names] request, key in
            guard request == .list, key == log, pages.change({ $0 += 1; return $0 }) == 2
            else { return }
            box.advance(by: .seconds(86_400))
            try await remote.putSegment(1, from: 2, Array(all[1...]))
            for name in names[1...] { try await bucket.delete(remote.key(name)) }
        }
        #expect(try await discovery.run() == .init())
        #expect(try await store.readTo(testDevice(1)) == 1)
        #expect(try await store.changeIDs().count == 3)
        #expect(try await store.syncState().maintenance == nil)
    }

    /// A listing that can't read everything goes on at the next discovery,
    /// without listing everything each time.
    @Test func unfinishedListing() async throws {
        let all = try changes(1, 1...2)
        let segment = try await remote.putSegment(1, from: 1, [all[0]])
        try await remote.putSegment(1, from: 2, [all[1]])
        for _ in 0..<2 { await bucket.inject(.init(.get, keyPrefix: remote.key(segment))) }
        #expect(try await discovery.run().isListingUnfinished)
        #expect(try await holds(all[1]))
        #expect(try await store.syncState().lastListing == nil)
        let before = await bucket.requestCounts
        #expect(try await discovery.run().isListingUnfinished)
        #expect(await requests(since: before)[.list] == nil)
        #expect(try await discovery.run() == .init())
        #expect(try await store.syncState().lastListing == clock.wall)
    }

    /// Any step of a listing fails, and nothing is recorded or reported wrongly.
    @Test(arguments: 0..<9) func listingThatFails(request: Int) async throws {
        let all = try changes(1, 1...3)
        for (index, change) in all.enumerated() {
            try await remote.putSegment(1, from: UInt64(index + 1), [change])
        }
        try await announce(testStatus(1, count: 3))
        let lists = Shared(0)
        front.before { kind, _ in
            guard kind == .list, lists.change({ $0 += 1; return $0 }) == request + 1 else { return }
            throw InMemoryObjectStore.Fault(.list).error
        }
        while try await discovery.run().isListingUnfinished {
            #expect(try await store.syncState().lastListing == nil)
        }
        #expect(try await store.syncState().lastListing != nil)
        for change in all { #expect(try await holds(change)) }
        // The status names a change that nobody has.
        #expect(try await notices(.changesMissing).count == 1)
    }

    /// The directory gets another key just before the listing adds to it.
    @Test func directoryOfAnotherKeyInAListing() async throws {
        _ = try await remote.addToDirectory([try await store.deviceID()])
        _ = try await remote.write(testStatus(2, count: 0), over: nil)
        let other = GraphKeys(graph: testGraph, key: try .random())
        let bytes = try other.seal(
            DeviceDirectory(graph: testGraph, devices: []).encoded(), as: .directory)
        let key = remote.key(.directory)
        front.before { [bucket] request, _ in
            if request == .list { try await bucket.put(key, .data(bytes)) }
        }
        await #expect(throws: WrongGraphKey.self) { try await discovery.run() }
        #expect(await bucket.object(key) == bytes)
        // It stopped at once.
        #expect(try await record(2) == nil)
    }

    /// A newer program's segment comes between the two listings. Then it can't be
    /// told what is missing.
    @Test func newerSegmentInTheSecondListing() async throws {
        let change = try changes(1, 1...1)[0]
        var status = testStatus(1, count: 0)
        status.lastIDs = [try LogOperation.read(ByteSource(change)).id!]
        try await announce(status)
        let content = Data([0x81]) + CBOR.unsigned(2).encoded()
        var tagger = testKeys().segmentTagger
        tagger.update(content)
        let name = ObjectName.segment(
            device: testDevice(1), positions: 1...1, tag: tagger.tagPrefix)
        let object = try testKeys().seal(content, as: name)
        let listings = Shared(0)
        front.before { [bucket, remote] request, key in
            guard request == .list, key == remote.root + "ops/v1/",
                listings.change({ $0 += 1; return $0 }) == 2
            else { return }
            try await bucket.put(remote.key(name), .data(object))
        }
        try await store.addNotice(
            .upgradeNeeded,
            "changes in the remote were written by a newer version, and wait for an update of this "
                + "program (upgrade-needed)")
        _ = try await discovery.run()
        #expect(listings.value >= 2)
        #expect(try await store.hasListed(.newer))
        #expect(try await notices(.changesMissing) == [])
        let notices = try await notices(.upgradeNeeded)
        #expect(notices.count == 1)
        #expect(notices.first?.contains("can't tell whether something is missing") == true)
    }

    static let newerSegment = Data([0x81]) + CBOR.unsigned(2).encoded()

    /// It holds up neither the log nor the listing. The program that can read it begins without
    /// what this one remembers, and has to fetch it again.
    @Test func newerSegmentIsFetchedAfterAnUpdate() async throws {
        try await put(Self.newerSegment, asSegmentAt: 1)
        try await announce(testStatus(1, count: 1))
        #expect(try await discovery.run() == .init())
        #expect(try await readTo(1) == 1)
        #expect(try await store.syncState().lastListing == clock.wall)
        func fetches() -> [Int] { front.gets.filter { $0.key.hasSuffix(".seg") }.map(\.value) }
        #expect(fetches() == [1])

        clock.advance(by: .seconds(86_400))
        #expect(try await discovery.run() == .init())
        #expect(fetches() == [1])
        try await store.run("DROP TABLE temp.listed")
        let updated = Discovery(remote: remote, store: store, options: testOptions(clock))
        // Its log has nothing new, so the next listing is what finds it.
        _ = try await updated.run()
        #expect(fetches() == [1])
        clock.advance(by: .seconds(86_400))
        #expect(try await updated.run() == .init())
        #expect(fetches() == [2])
    }

    /// One listing after the other finds one cause less.
    @Test func upgradeNoticeGoesWithItsLastCause() async throws {
        let newerStatus = Data([0x82]) + CBOR.unsigned(2).encoded() + Data([0xff])
        try await announce(testStatus(1))
        try await announce(testStatus(2))
        try await put(Self.newerSegment, asSegmentAt: 1)
        try await put(newerStatus, as: .status(testDevice(2)))
        try await bucket.put(remote.root + "ops/v2/a", .data(Data()))
        _ = try await discovery.run()
        #expect(try await notices(.upgradeNeeded).count == 3)
        #expect(try await notices(.upgradeNeeded).contains {
            $0.contains("Until this one is updated, it can't tell whether something is missing")
        })

        let segment = try #require(await bucket.keys.first { $0.hasSuffix(".seg") })
        let removals: [() async throws -> Void] = [
            { [bucket, remote] in try await bucket.delete(remote.root + "ops/v2/a") },
            { [bucket] in try await bucket.delete(segment) },
            { try await put(testStatus(2).encoded(), as: .status(testDevice(2))) },
        ]
        for (index, remove) in removals.enumerated() {
            try await remove()
            clock.advance(by: .seconds(86_400))
            _ = try await discovery.run()
            let isLast = index == removals.count - 1
            #expect(try await notices(.upgradeNeeded).isEmpty == isLast, "\(index)")
        }
    }

    @Test func completesTheDirectory() async throws {
        _ = try await remote.addToDirectory([testDevice(1)])
        _ = try await remote.write(testStatus(2, count: 0), over: nil)
        try await bucket.put(remote.root + "devices/v1/x", .data(Data()))
        try await bucket.put(remote.root + "ops/v1/x", .data(Data()))
        #expect(try await discovery.run() == .init())
        #expect(try await record(2) != nil)
        guard case .found(let version) = try await remote.directory(),
            case .valid(let directory) = version.content
        else {
            Issue.record("no directory")
            return
        }
        #expect(directory.devices.isSuperset(of: [testDevice(1), testDevice(2)]))
        // The strange names are reported once, and never fetched.
        #expect(try await notices(.invalidDeviceStatus).count == 1)
        #expect(try await notices(.invalidSegment).count == 1)
        try await store.setNotices(.invalidSegment, [])
        clock.advance(by: .seconds(86_400))
        _ = try await discovery.run()
        #expect(try await notices(.invalidSegment) == [])
        for name in ["ops/v1/x", "devices/v1/x"] {
            #expect(front.gets[remote.root + name] == nil)
        }
    }

    @Test(arguments: ["keys/v1/a", "ops/v2/a", "devices/v2/a", "snapshots/v9/a", "merged/v1/a",
        "blobs/v2/a"])
    func newerFormats(name: String) async throws {
        try await remote.putSegment(1, from: 1, try changes(1, 1...1))
        try await announce(testStatus(1, count: 1))
        try await bucket.put(remote.root + name, .data(Data()))
        let isNewer = !name.hasPrefix("snapshots") && !name.hasPrefix("merged")
        if isNewer {
            try await store.addNotice(
                .upgradeNeeded, "the remote holds data of a newer version of the program (upgrade-needed)")
        }
        #expect(try await discovery.run() == .init())
        #expect(try await notices(.upgradeNeeded).count == (isNewer ? 1 : 0))
        // Any change may be in a newer log, also the one that the status names.
        #expect(try await notices(.changesMissing).count == (name.hasPrefix("ops/") ? 0 : 1))
        try await bucket.delete(remote.root + name)
        clock.advance(by: .seconds(86_400))
        _ = try await discovery.run()
        #expect(try await notices(.upgradeNeeded) == [])
        #expect(try await notices(.changesMissing).count == 1)
    }

    // MARK: What the bucket lacks

    /// A change that this device read and the bucket lost, and one that only a
    /// status names.
    @Test func losses() async throws {
        let all = try changes(1, 1...3)
        let segment = try await remote.putSegment(1, from: 1, Array(all[..<2]))
        var status = testStatus(1, count: 2)
        status.lastIDs = [try LogOperation.read(ByteSource(all[1])).id!]
        try await announce(status)
        #expect(try await discovery.run() == .init())
        #expect(try await notices(.changesMissing) == [])

        try await bucket.delete(remote.key(segment))
        clock.advance(by: .seconds(86_400))
        #expect(try await discovery.run() == .init())
        #expect(try await notices(.changesMissing).count == 1)
        #expect(try await notices(.changesMissing)[0].contains("lacks 2 changes (Mac: 2)"))
        #expect(try await notices(.changesMissing)[0].contains("holds 2 of them"))
        #expect(try await notices(.changesMissing)[0].contains("ge sync repair"))
        #expect(try await store.syncText("missing_changes") == "[[1,2]]")
        for table in ["segment", "segment_change"] { #expect(try await store.count(table) == 0) }

        // Dismissed, it comes back only for something else.
        try await store.setNotices(.changesMissing, [])
        try await store.run(
            "INSERT INTO sync_state SELECT 'missing_dismissed', value FROM sync_state "
                + "WHERE key = 'missing_changes'")
        clock.advance(by: .seconds(86_400))
        _ = try await discovery.run()
        #expect(try await notices(.changesMissing) == [])
        #expect(try await store.syncText("missing_changes") == "[[1,2]]")
        status.lastIDs = [try LogOperation.read(ByteSource(all[2])).id!]
        try await announce(status)
        clock.advance(by: .seconds(86_400))
        _ = try await discovery.run()
        #expect(try await notices(.changesMissing)[0].contains("lacks 3 changes"))
        #expect(try await notices(.changesMissing)[0].contains("not sent yet"))
        #expect(try await notices(.changesMissing)[0].contains(
            "a device that holds a change back shows why"))
        #expect(try await store.syncText("missing_dismissed") == "[[1,2]]")

        // One of the dismissed ones is back. If it is lost again, that is something else.
        try await remote.putSegment(1, from: 1, Array(all[..<1]))
        clock.advance(by: .seconds(86_400))
        _ = try await discovery.run()
        #expect(try await notices(.changesMissing)[0].contains("lacks 2 changes"))
        #expect(try await store.syncText("missing_dismissed") == "[[1,1]]")

        // They are all back.
        try await remote.putSegment(1, from: 1, all)
        clock.advance(by: .seconds(86_400))
        _ = try await discovery.run()
        #expect(try await notices(.changesMissing) == [])
        #expect(try await store.syncText("missing_changes") == nil)
        #expect(try await store.syncText("missing_dismissed") == nil)
    }

    /// A device that names a change which isn't here can be ahead.
    @Test func behindOnlyIfAllItsLastIDsAreHeld() async throws {
        let all = try changes(2, 1...1) + changes(3, 1...1) + changes(4, 1...1)
        let ids = try all.map { try LogOperation.read(ByteSource($0)).id! }
        // This device holds the first two, and lacks the last.
        for (device, change) in zip([2, 3] as [UInt8], all) {
            try await remote.putSegment(device, from: 1, [change])
            try await announce(testStatus(device, count: 1))
        }
        var status = testStatus(1, count: 0)
        for (lastIDs, isBehind) in [
            ([ids[0]], true), ([ids[2]], false), ([ids[0], ids[2]], false),
            ([ids[0], ids[1]], false),
        ] {
            status.lastIDs = Set(lastIDs)
            try await announce(status)
            #expect(try await discovery.run() == .init())
            let devices = try await store.syncStatus().devices
            #expect(devices.first { $0.record.device == testDevice(1) }?.isBehind == isBehind)
        }
        // To find it out would read the whole log, and nobody is shown it of a retired one.
        status = testStatus(1, count: 0, retired: .init(wall: 5, by: testDevice(2)))
        status.lastIDs = [ids[0]]
        try await announce(status)
        _ = try await discovery.run()
        #expect(try await store.syncStatus().devices.allSatisfy { !$0.isBehind })
        status = testStatus(1, count: 0)
        // One that waits for an update of the program names no previous one here.
        status.lastIDs = [ids[0]]
        try await announce(status)
        try await store.run("UPDATE change SET state = 2 WHERE state <> 0 AND device = x'\(testDevice(2).hex)'")
        _ = try await discovery.run()
        #expect(try await store.syncStatus().devices.allSatisfy { !$0.isBehind || $0.record.device != testDevice(1) })
    }

    /// Changes that were reported as missing were only late.
    @Test(arguments: [false, true]) func lateChanges(isDismissed: Bool) async throws {
        let all = try changes(1, 1...2)
        var status = testStatus(1, count: 0)
        status.lastIDs = Set(try all.map { try LogOperation.read(ByteSource($0)).id! })
        try await announce(status)
        #expect(try await discovery.run() == .init())
        #expect(try await store.syncStatus().missing.count == 2)
        #expect(try await notices(.changesMissing)[0].contains(
            "lacks 2 changes (a device that isn't known: 2)"))
        if isDismissed { _ = try await store.dismissNotices() }

        try await remote.putSegment(1, from: 1, [all[0]])
        status.count = 1
        try await announce(status)
        #expect(try await discovery.run() == .init())
        #expect(try await store.syncStatus().missing.count == 1)
        let left = try await notices(.changesMissing)
        #expect(left.count == (isDismissed ? 0 : 1))
        #expect(left.allSatisfy { $0.contains("lacks 1 change (") })

        try await remote.putSegment(1, from: 2, [all[1]])
        status.count = 2
        try await announce(status)
        #expect(try await discovery.run() == .init())
        #expect(try await store.syncStatus().missing.isEmpty)
        #expect(try await notices(.changesMissing) == [])
        #expect(try await store.syncText("missing_changes") == nil)
    }

    /// The change is uploaded between the listing and the comparison.
    @Test func uploadInProgress() async throws {
        let all = try changes(1, 1...1)
        var status = testStatus(1, count: 0)
        status.lastIDs = [try LogOperation.read(ByteSource(all[0])).id!]
        try await announce(status)
        front.after { [self] request, key in
            guard request == .list, key == remote.root + "ops/v1/" else { return }
            front.after(nil)
            try await remote.putSegment(1, from: 1, all)
        }
        #expect(try await discovery.run() == .init())
        #expect(try await notices(.changesMissing) == [])
    }

    @Test func nothingIsReportedDuringARepair() async throws {
        try await announce(testStatus(1))
        try await store.run("INSERT INTO sync_state VALUES ('repair', 1)")
        #expect(try await discovery.run() == .init())
        #expect(try await notices(.changesMissing) == [])
        #expect(try await store.syncState().lastListing != nil)
    }

    /// An old copy of the bucket was copied back, and a device that was stolen can sync again.
    @Test func retirementThatIsLost() async throws {
        try await announce(testStatus(1, retired: .init(wall: 5, by: testDevice(2))))
        _ = try await discovery.run()
        #expect(try await notices(.retirementLost) == [])
        try await announce(testStatus(1))
        // The status of a retired device whose log was read is looked at with the next listing.
        clock.advance(by: .seconds(86_400))
        for _ in 0..<2 { _ = try await discovery.run() }
        #expect(try await record(1)?.retired == nil)
        let notices = try await notices(.retirementLost)
        #expect(notices.count == 1)
        #expect(notices.first?.contains("Retire the device again") == true)
    }

    @Test func nameOfALostStatus() async throws {
        try await announce(testStatus(1))
        _ = try await discovery.run()
        try await bucket.delete(remote.key(.status(testDevice(1))))
        clock.advance(by: .seconds(86_400))
        for _ in 0..<2 { _ = try await discovery.run() }
        #expect(try await record(1)?.name == "Mac")
    }

    /// Nothing is read any more, and the retirement stays.
    @Test func ownRetirement() async throws {
        let own = try await store.deviceID()
        var status = testStatus(1, retired: .init(wall: 1_760_000_000_000, by: testDevice(2)))
        status.device = own
        try await announce(status)
        try await store.write { _ = try $0.createNode() }
        _ = try await discovery.run()
        #expect(try await store.syncState().isRetired)
        #expect(try await !store.syncState().maySync)
        #expect(try await notices(.retired)[0].contains("; what wasn't sent is kept here"))
        status.retired = nil
        try await announce(status)
        _ = try await discovery.run()
        #expect(try await store.syncState().isRetired)
    }
}

extension LogStore {
    func readTo(_ device: DeviceID) throws -> UInt64? {
        try db.row("SELECT read_to FROM device WHERE device = ?", [device])?.uint(0)
    }

    func syncText(_ key: String) throws -> String? { try tables.syncState(key)?.text }

    func stepsRun() -> Int { db.stepsRun }

    fileprivate func pragma(_ name: String) throws -> SQLValue {
        try db.row("PRAGMA \(name)")!.values[0]
    }

    /// What decides how a commit reaches the disk.
    fileprivate func pragmas() throws -> [String: SQLValue] {
        var values: [String: SQLValue] = [:]
        for name in [
            "main.journal_mode", "main.synchronous", "fullfsync", "checkpoint_fullfsync",
            "wal_autocheckpoint", "main.journal_size_limit",
        ] { values[name] = try pragma(name) }
        return values
    }
}
