import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

let otherRemote = SyncRemote(endpoint: "https://other.example", bucket: "new", prefix: "")

extension LogStore {
    /// How many rows a table has, with a condition if need be.
    func count(_ from: String) throws -> Int64 {
        try db.row("SELECT count(*) FROM \(from)")!.int(0)
    }

    /// Whether the last transaction was flushed.
    func isFlushed() throws -> Bool {
        try db.row("PRAGMA synchronous")!.int(0) == 2 && db.row("PRAGMA fullfsync")!.int(0) == 1
    }

    /// The changes that another one names as the one before it.
    func previousIDs() throws -> Set<Data> {
        Set(try db.rows("SELECT id FROM change WHERE n IN (SELECT previous FROM change)")
            .map { $0.blob(0) })
    }
}

/// The repair of the bucket, and the check for a changed one
/// (docs/storage-sync/rebuilding-and-recovery.md).
@Suite(.removingGraphs) struct RepairTests {
    let bucket: InMemoryObjectStore
    let front: HookedStore
    let clock = TimeBox()

    init() { self.init(pageSize: 3) }

    init(pageSize: Int) {
        bucket = InMemoryObjectStore(pageSize: pageSize)
        front = HookedStore(bucket)
    }

    // MARK: Helpers

    func device(at directory: URL? = nil) async throws -> TestDevice {
        try await TestDevice(front, clock, at: directory)
    }

    /// The device after a change of its configuration entry.
    func moved(
        _ device: TestDevice, to bucket: any ObjectStore, _ remote: SyncRemote = otherRemote
    ) async throws -> TestDevice {
        try await TestDevice(bucket, clock, at: try device.copy(), remote: remote)
    }

    /// Runs the engine until no repair is asked for.
    func finish(_ device: TestDevice) async throws -> RepairReport {
        for _ in 0..<20 {
            _ = try await device.engine.completeCycle()
            if try await device.store.syncState().repair == nil {
                let report = try #require(try await device.store.repairReport())
                #expect(report.finished != nil)
                return report
            }
            clock.advance(by: .seconds(40))
        }
        Issue.record("the repair doesn't end")
        throw Stopped()
    }

    @discardableResult
    func repair(_ device: TestDevice, _ remote: SyncRemote = testRemote) async throws
        -> RepairReport
    {
        try await ask(device, remote)
        return try await finish(device)
    }

    /// Asks for the repair, after the step to that bucket if the graph is elsewhere.
    func ask(_ device: TestDevice, _ remote: SyncRemote) async throws {
        if try await device.store.syncState().remote == remote {
            try await device.store.requestRepair()
        } else {
            try await device.store.move(to: remote)
        }
    }

    /// Cycles of all until each has seen what the others sent, with a complete
    /// listing of each.
    func settle(_ devices: [TestDevice]) async throws {
        for _ in 0..<2 {
            clock.advance(by: .seconds(86_400))
            for device in devices {
                #expect(try await device.engine.completeCycle().error == nil)
            }
        }
    }

    @discardableResult
    func addFile(_ device: TestDevice, _ byte: UInt8, of node: NodeID? = nil) async throws
        -> ContentHash
    {
        let content = try device.store.content(Data(repeating: byte, count: 3_000))
        try await device.store.write {
            try $0.setData(content, of: try node ?? $0.createNode())
        }
        return content.hash!
    }

    func key(_ name: ObjectName) -> String { "\(testGraph.hex)/\(name.path)" }
    func blobKey(_ hash: ContentHash) -> String { key(.blob(testKeys().blobTag(hash))) }
    func file(_ hash: ContentHash, of device: TestDevice) -> URL {
        device.store.blobs.url(for: hash)
    }

    func files(_ store: LogStore) async throws -> Set<ContentHash> {
        var files: Set<ContentHash> = []
        var last: Int64? = 0
        while let from = last {
            let found = try await store.filesInLog(after: from, through: .max)
            files.formUnion(found.files.keys)
            last = found.next
        }
        return files
    }

    /// The devices are equal and have sent everything, and what any of them has
    /// is in the bucket: a new device gets it all.
    func expectWhole(
        _ devices: [TestDevice], _ bucket: InMemoryObjectStore? = nil,
        _ location: SourceLocation = #_sourceLocation
    ) async throws {
        let bucket = bucket ?? self.bucket
        let new = try await TestDevice(bucket, clock)
        #expect(await new.engine.cycle(.now).error == nil, sourceLocation: location)
        let contents = try await new.store.contents()
        for device in devices {
            #expect(try await device.store.contents() == contents, sourceLocation: location)
            #expect(try await device.store.unsentIDs() == [], sourceLocation: location)
            for hash in try await files(device.store) where device.store.blobs.contains(hash) {
                #expect(await bucket.object(blobKey(hash)) != nil, sourceLocation: location)
            }
        }
    }

    func expectNoNotices(
        _ devices: [TestDevice], _ location: SourceLocation = #_sourceLocation
    ) async throws {
        for device in devices {
            let notices = try await device.store.notices()
            #expect(notices == [], sourceLocation: location)
        }
    }

    /// Two devices that hold each other's changes, and one file each.
    func twoDevices() async throws -> [TestDevice] {
        let devices = [try await device(), try await device()]
        for (index, device) in devices.enumerated() {
            for _ in 0..<2 {
                try await device.addNode()
                _ = try await device.engine.completeCycle()
            }
            try await addFile(device, UInt8(index + 1))
            _ = try await device.engine.completeCycle()
        }
        try await settle(devices)
        try await expectNoNotices(devices)
        return devices
    }

    func empty(_ bucket: InMemoryObjectStore) async throws {
        for key in await bucket.keys { try await bucket.delete(key) }
    }

    // MARK: The request

    /// It names no bucket, so it can only be about the one where the graph is.
    @Test func request() async throws {
        let device = try await device()
        let commits = Shared(0)
        device.didCommit.change { $0 = { commits.change { $0 += 1 } } }
        try await device.store.requestRepair()
        #expect(commits.value == 1)
        let state = try await device.store.syncState()
        #expect(state.repair == .reading && state.isRepairNew)
        #expect(state.remote == testRemote)
        #expect(try await device.store.isFlushed())

        // Without the engine lock, and by another connection.
        try await device.store.beginRepair()
        let other = try LogStore(at: device.store.directory, options: .test())
        try await other.requestRepair()
        #expect(try await device.store.syncState().isRepairNew)
    }

    @Test func refusals() async throws {
        let local = try LogStore.create(
            at: temporaryGraphDirectory(), mode: .local, options: .test())
        await #expect { try await local.requestRepair() } throws: {
            "\($0)".contains("not-synced")
        }
        let retired = try await device()
        let own = try await retired.store.deviceID()
        try await retired.store.record(
            DeviceRecord(testStatusOf(own, retiredAt: clock.wall), seen: Date()))
        await #expect { try await retired.store.requestRepair() } throws: {
            "\($0)".contains("device-retired")
        }
        for store in [local, retired.store] {
            #expect(try await store.syncState().repair == nil)
        }
    }

    func testStatusOf(_ device: DeviceID, retiredAt wall: Int64) -> DeviceStatus {
        var status = DeviceStatus(
            graph: testGraph, device: device, count: 0, lastIDs: [], name: "Mac", program: "test")
        status.retired = .init(wall: wall, by: testDevice(1))
        return status
    }

    /// Strings that look the same are different names in object storage.
    @Test func remotesDifferByTheirBytes() {
        func remote(_ prefix: String) -> SyncRemote {
            SyncRemote(endpoint: "https://a.example", bucket: "b", prefix: prefix)
        }
        #expect(remote("\u{e9}") == remote("\u{e9}"))
        #expect(remote("\u{e9}") != remote("e\u{301}"))
        #expect(remote("a") != remote("A"))
    }

    // MARK: A changed bucket

    /// Every call of an engine that isn't of the recorded bucket.
    func expectNoRequests(
        _ device: TestDevice, _ bucket: InMemoryObjectStore, isRecorded: Bool = true
    ) async throws {
        let before = await bucket.requestCounts
        for occasion in [SyncEngine.Occasion.now, .due, .flush, .due] {
            let cycle = try await device.engine.completeCycle(occasion)
            #expect(cycle.state == .remoteChanged)
            #expect(cycle.sent == 0)
            #expect(cycle.next == nil)
            let error = try #require(cycle.error)
            for part in [
                "https://other.example", "(remote-changed)", "ge sync repair",
            ] {
                #expect(error.contains(part))
            }
            #expect(error.contains("ge sync add") == isRecorded)
            #expect(!error.contains("--merge"))
            #expect(try await device.store.syncText("last_error") == error)
            #expect(try await device.engine.serveWants() == nil)
            #expect(try await device.engine.serveFiles() == nil)
            clock.advance(by: .seconds(86_400))
        }
        #expect(await bucket.requestCounts == before)
    }

    @Test(arguments: [false, true]) func mistypedBucket(isRecorded: Bool) async throws {
        let a = try await device()
        try await addFile(a, 1)
        _ = try await a.engine.completeCycle()
        try await addFile(a, 2)
        try await a.store.want(ContentHash(of: Data("wanted".utf8)))
        if !isRecorded { try await a.store.run("DELETE FROM sync_state WHERE key = 'remote'") }
        let other = InMemoryObjectStore()
        let wrong = try await moved(a, to: other)
        try await expectNoRequests(wrong, other, isRecorded: isRecorded)
        #expect(await other.requestCounts == [:])
        #expect(try await wrong.store.unsentIDs().count == 1)

        // The corrected entry goes on where it was.
        if isRecorded {
            let corrected = try await moved(wrong, to: front, testRemote)
            #expect(try await corrected.engine.completeCycle().sent == 1)
            #expect(try await corrected.store.syncText("last_error") == nil)
            #expect(await corrected.engine.cycle().state == .syncing)
        }
        // Or the user means it.
        try await wrong.store.move(to: otherRemote)
        let report = try await finish(wrong)
        #expect(report.changes == 2)
        #expect(report.files == 2)
        #expect(try await wrong.store.syncState().remote == otherRemote)
        #expect(try await wrong.store.syncText("last_error") == nil)
        try await expectWhole([wrong], other)
    }

    /// A local graph has no bucket, and the entry may be there by mistake. Nobody asked to sync it.
    @Test func localGraphAtAnotherPlace() async throws {
        let store = try LogStore.create(
            at: temporaryGraphDirectory(), graph: targetGraph, options: .test())
        let other = InMemoryObjectStore()
        let device = try await TestDevice(
            other, clock, at: store.directory, graph: testGraph, remote: otherRemote)
        try await device.addNode()
        for _ in 0..<2 {
            let cycle = try await device.engine.completeCycle()
            #expect(cycle.state == .remoteChanged)
            #expect(try await store.syncText("last_error")?.contains("(remote-changed)") == true)
        }
        #expect(await other.requestCounts == [:])
        #expect(try await store.syncState().mode == .local)
    }

    /// Each part of a place counts.
    @Test func partsOfARemote() async throws {
        let a = try await device()
        try await a.addNode()
        for change: (inout SyncRemote) -> Void in [
            { $0.endpoint += "." }, { $0.bucket += "2" }, { $0.prefix = "p" },
        ] {
            var remote = testRemote
            change(&remote)
            let wrong = try await moved(a, to: front, remote)
            #expect(await wrong.engine.cycle(.now).state == .remoteChanged)
        }
        #expect(await bucket.requestCounts == [:])
    }

    /// What is about the old bucket goes, and the rest stays.
    @Test func forgetting() async throws {
        let devices = try await twoDevices()
        let store = devices[0].store
        let changes = try await store.changeIDs()
        let contents = try await store.contents()
        let own = try await store.deviceID()
        try await store.run(
            """
            INSERT INTO sync_state VALUES ('repair_unread', 1), ('missing_changes', '[[1,1]]'),
              ('missing_dismissed', '[[1,1]]'),
              ('missing_files', '["\(String(repeating: "a", count: 64))"]')
            """)
        for kind in [
            NoticeKind.changesMissing, .invalidSegment, .invalidDeviceStatus, .retirementLost,
            .repairAgain, .fileMissing, .invalidChange, .upgradeNeeded,
        ] { try await store.addNotice(kind, "test") }
        // Not from another place, and not that of another device.
        let before = try await store.syncState(), settings = try await store.settings()
        for (graph, remote, device) in [
            (targetGraph, testRemote, own), (testGraph, otherRemote, own),
            (testGraph, testRemote, testDevice(9)),
        ] {
            try await store.go(
                to: otherRemote, of: testGraph, key: nil, from: GraphPlace(graph, remote),
                as: device)
        }
        #expect(try await store.settings() == settings)
        #expect(try await store.unsentIDs() == [])

        try await store.run("INSERT INTO sync_state VALUES ('repair_report', '{\"changes\":1}')")
        let commits = Shared(0)
        devices[0].didCommit.change { $0 = { commits.change { $0 += 1 } } }
        try await store.move(to: otherRemote)
        #expect(commits.value == 1)
        #expect(try await store.isFlushed())
        #expect(try await store.unsentIDs() == changes)
        #expect(try await store.contents() == contents)
        #expect(try await store.count("segment") == 0)
        #expect(try await store.count("segment_change") == 0)
        #expect(try await store.count("device") == 0)
        let state = try await store.syncState()
        #expect(state.repair == .reading)
        #expect(state.remote == otherRemote)
        #expect(state.device == own)
        #expect(state.key == before.key)
        #expect(state.lastListing == nil)
        for key in ["repair_unread", "missing_changes", "missing_dismissed", "repair_report"] {
            #expect(try await store.syncText(key) == nil)
        }
        #expect(try await store.missingFiles().count == 1)
        #expect(try await store.notices().map { $0.prefix { $0 != ":" } }.sorted()
            == ["file missing", "invalid change", "upgrade needed"])
    }

    /// The device's own retirement is final wherever it syncs.
    @Test func forgettingKeepsTheRetirement() async throws {
        let device = try await device()
        let own = try await device.store.deviceID()
        try await device.store.record(
            DeviceRecord(testStatusOf(own, retiredAt: clock.wall), seen: Date()))
        try await device.store.move(to: otherRemote)
        #expect(try await device.store.syncState().isRetired)
        let row = try #require(try await device.store.devices().first)
        #expect(row.name == "")
        #expect(row.retired != nil)
    }

    /// Two devices move one after the other, the second with an edit that it
    /// hasn't sent, and nothing is written to the old bucket any more.
    @Test(arguments: [false, true]) func moves(isEditedMeanwhile: Bool) async throws {
        var devices = try await twoDevices()
        let old = await bucket.objects()
        let other = InMemoryObjectStore(pageSize: 3)
        for index in devices.indices {
            if isEditedMeanwhile { try await addFile(devices[index], 7 + UInt8(index)) }
            devices[index] = try await moved(devices[index], to: other)
            try await repair(devices[index], otherRemote)
        }
        #expect(await bucket.objects() == old)
        try await settle(devices)
        try await expectWhole(devices, other)
        try await expectNoNotices(devices)
        #expect(try await devices[0].store.nodes().count == (isEditedMeanwhile ? 9 : 7))
    }

    // MARK: What the bucket has lost

    /// It holds nothing, or what it held some time ago.
    @Test(arguments: [false, true], [false, true])
    func wholeBucket(isOlder: Bool, isNewEngine: Bool) async throws {
        var devices = try await twoDevices()
        let old = await bucket.objects()
        for device in devices {
            try await addFile(device, 9)
            try await device.addNode()
            _ = try await device.engine.completeCycle()
        }
        try await settle(devices)
        try await empty(bucket)
        if isOlder { for (key, data) in old { try await bucket.put(key, .data(data)) } }
        if isNewEngine {
            for index in devices.indices {
                devices[index] = try await device(at: try devices[index].copy())
            }
        }
        for device in devices { try await repair(device) }
        try await settle(devices)
        try await expectWhole(devices)
        try await expectNoNotices(devices)
    }

    /// Any single object. Every device says that a change is missing until it is
    /// back.
    @Test func singleObjects() async throws {
        let count = await { _ = try? await twoDevices(); return await bucket.keys.count }()
        for index in 0..<count {
            let test = RepairTests()
            let devices = try await test.twoDevices()
            let key = await test.bucket.keys[index]
            let isBlob = key.contains("/blobs/"), isSegment = key.contains("/ops/")
            try await test.bucket.delete(key)
            try await test.settle(devices)
            for device in devices {
                #expect(try await device.store.notices().count == (isSegment ? 1 : 0))
            }
            var reports: [RepairReport] = []
            for device in devices { reports.append(try await test.repair(device)) }
            #expect(reports.map(\.changes) == [isSegment ? 1 : 0, 0])
            #expect(reports.compactMap(\.files).reduce(0, +) == (isBlob ? 1 : 0))
            try await test.settle(devices)
            try await test.expectWhole(devices)
            try await expectNoNotices(devices)
            #expect(await test.bucket.keys.contains(key) == !isSegment)
        }
    }

    /// A segment arrived and its status didn't. It isn't sent once more.
    @Test func segmentThatNoStatusAnnounces() async throws {
        let device = try await device()
        _ = await device.engine.cycle(.now)
        try await device.addNode()
        front.before { request, key in
            if request == .put, key.contains("/status/") || key.contains("/devices/") {
                throw InMemoryObjectStore.Fault(.put).error
            }
        }
        #expect(await device.engine.cycle(.now).error != nil)
        front.before(nil)
        #expect(try await device.store.unsentIDs().count == 1)
        #expect(try await repair(device).changes == 0)
        #expect(await bucket.keys.count { $0.contains("/ops/") } == 1)
        try await settle([device])
        try await expectWhole([device])
    }

    /// Then it writes only its status, and looks for no file by itself.
    @Test func nothingIsMissing() async throws {
        let devices = try await twoDevices()
        for number in UInt8(10)..<17 { try await addFile(devices[0], number) }
        _ = try await devices[0].engine.completeCycle()
        let before = await bucket.objects()
        let own = key(.status(try await devices[0].store.deviceID()))
        let requests = Shared<[String]>([])
        front.before { request, key in requests.change { $0.append("\(request) \(key)") } }
        let report = try await repair(devices[0])
        front.before(nil)
        #expect(report == RepairReport(
            changes: 0, files: 0, missingFiles: 0, unsent: 0, finished: clock.wall,
            isBlocked: false,
            missingChanges: 0, writers: "", needsUpgrade: false, waiting: 0))
        #expect("\(report)".hasPrefix("The bucket lacked nothing that this device holds."))
        #expect("\(report)".hasSuffix("Each can only put back what it holds."))
        #expect(requests.value.filter { $0.hasPrefix("put") } == ["put \(own)"])
        #expect(!requests.value.contains { $0.hasPrefix("head") })
        // Nine files on pages of three.
        #expect(requests.value.filter { $0.hasPrefix("list") && $0.hasSuffix("/blobs/v1/") }.count
            <= 4)
        #expect(Set(await bucket.keys) == Set(before.keys))
    }

    /// The report and the notice name what nobody has.
    @Test func whatNobodyHas() async throws {
        let devices = try await twoDevices()
        let hash = try await addFile(devices[0], 5)
        try await devices[0].addNode()
        _ = try await devices[0].engine.completeCycle()
        try await settle(devices)
        let name = try await devices[0].store.deviceID()
        // Its last change and the file are gone everywhere, but its status names it.
        let old = try devices[1].copy()
        try await devices[0].addNode()
        _ = try await devices[0].engine.completeCycle()
        let last = try #require(await bucket.keys.last { $0.contains("/ops/v1/\(name.hex)/") })
        try await bucket.delete(last)
        try await bucket.delete(blobKey(hash))
        let other = try await device(at: old)
        let report = try await repair(other)
        #expect(report.missingChanges == 1)
        #expect(report.missingFiles == 1)
        #expect("\(report)".contains("Still missing: 1 change"))
        #expect(try await other.store.missingFiles() == [hash])
        try await settle([other])
        let notices = try await other.store.notices()
        #expect(notices.contains { $0.contains("(changes-missing)") })
        #expect(notices.contains { $0.hasPrefix("file missing") })
        // The device that has them brings them back.
        try await repair(devices[0])
        try await settle([other, devices[0]])
        #expect(try await other.store.notices() == [])
        try await expectWhole([other, devices[0]])
    }

    // MARK: Files

    /// Also those that only the log names, of whoever's change, but none that
    /// nothing names.
    @Test func whichFiles() async throws {
        let a = try await device(), b = try await device()
        try await a.addNode()
        let node = try #require(try await a.store.nodes().first { $0 != .origin })
        var named: [ContentHash] = []
        for byte in UInt8(1)...3 { named.append(try await addFile(a, byte, of: node)) }
        let unnamed = try #require(try a.store.content(Data(repeating: 9, count: 3_000)).hash)
        _ = try await a.engine.completeCycle()
        _ = try await b.engine.completeCycle()
        try await b.store.want(named[0])
        _ = try await b.engine.serveWants()
        #expect(b.store.blobs.contains(named[0]))
        for hash in named { try await bucket.delete(blobKey(hash)) }
        #expect(try await repair(b).files == 1)
        #expect(await bucket.object(blobKey(named[0])) != nil)
        #expect(try await repair(a).files == 2)
        for hash in named { #expect(await bucket.object(blobKey(hash)) != nil) }
        #expect(await bucket.object(blobKey(unnamed)) == nil)
        try await settle([b])
        #expect(try await b.store.notices() == [])
    }

    /// The report counts what somebody misses now, and `missingFiles` has the others too.
    @Test func missingFilesOfReplacedVersions() async throws {
        let device = try await device()
        try await device.addNode()
        let node = try #require(try await device.store.nodes().first { $0 != .origin })
        let replaced = try await addFile(device, 1, of: node)
        let current = try await addFile(device, 2, of: node)
        _ = try await device.engine.completeCycle()
        for hash in [replaced, current] {
            try await bucket.delete(blobKey(hash))
            try FileManager.default.removeItem(at: file(hash, of: device))
        }
        #expect(try await repair(device).missingFiles == 1)
        #expect(try await device.store.missingFiles() == [replaced, current])
    }

    /// Whoever reads a segment looks for its files. The bucket loses one after the repair has
    /// uploaded it, and refuses the segment.
    @Test func filesBeforeTheirSegments() async throws {
        let device = try await device()
        let hashes = [try await addFile(device, 1), try await addFile(device, 2)]
        _ = try await device.engine.completeCycle()
        try await empty(bucket)
        let files = hashes.map(blobKey), lacking = Shared<[Int]>([])
        front.before { [bucket] request, key in
            guard request == .put, key.contains("/ops/v1/") else { return }
            let objects = await bucket.keys
            let isFirst = lacking.change {
                $0.append(files.count { !objects.contains($0) })
                return $0.count == 1
            }
            guard isFirst else { return }
            try await bucket.delete(files[0])
            throw UploaderTests.tooLarge
        }
        try await repair(device)
        try await settle([device])
        front.before(nil)
        #expect(lacking.value.count > 1)
        #expect(lacking.value.allSatisfy { $0 == 0 })
        try await expectWhole([device])
    }

    /// Neither device nor bucket loses a file that no node has any more, and small data is in no
    /// file (blobs.md, Collection and eviction).
    @Test func keepsWhatNoNodeHas() async throws {
        let a = try await device(), b = try await device()
        for _ in 0..<2 { try await a.addNode() }
        let nodes = Array(try await a.store.nodes().filter { $0 != .origin })
        let hashes = [
            try await addFile(a, 1, of: nodes[0]), try await addFile(a, 2, of: nodes[0]),
            try await addFile(a, 3, of: nodes[1]),
        ]
        try await a.store.write { try $0.setData(.inline(Data("small".utf8)), of: $0.createNode()) }
        try await b.store.keepAllFiles(true)
        try await settle([a, b])
        #expect(try await b.engine.serveWants() == nil)
        try await b.store.write { _ = try $0.deleteNode(nodes[1]) }
        try await settle([a, b])
        for device in [a, b] {
            try await repair(device)
            #expect(try await device.engine.serveWants() == nil)
        }
        try await settle([a, b])
        for device in [a, b] {
            #expect(try await !device.store.nodes().contains(nodes[1]))
            #expect(hashes.allSatisfy(device.store.blobs.contains))
        }
        let files = await bucket.keys.filter { $0.contains("/blobs/") }
        #expect(Set(files) == Set(hashes.map(blobKey)))
    }

    /// A file is lost after the engine had found it in the bucket.
    @Test func fileThatWasThere() async throws {
        let device = try await device()
        let hash = try await addFile(device, 1)
        _ = await device.engine.cycle(.now)
        _ = try await device.engine.serveFiles()
        try await bucket.delete(blobKey(hash))
        #expect(try await repair(device).files == 1)
        try await expectWhole([device])
    }

    /// A file that is missing here turns up during the repair, at any request.
    @Test func fileThatComesBack() async throws {
        var step = 0
        var isDone = false
        while !isDone {
            let test = RepairTests()
            let device = try await test.device()
            let hash = try await test.addFile(device, 1)
            _ = try await device.engine.completeCycle()
            try await test.empty(test.bucket)
            let path = test.file(hash, of: device).path
            let data = try Data(contentsOf: URL(filePath: path))
            unlink(path)
            let requests = Shared(0)
            test.front.before { [step] _, _ in
                if requests.change({ $0 += 1; return $0 }) == step + 1 {
                    try data.write(to: URL(filePath: path))
                }
            }
            try await test.repair(device)
            test.front.before(nil)
            isDone = requests.value <= step
            _ = try await device.engine.completeCycle()
            let isThere = await test.bucket.object(test.blobKey(hash)) != nil
            #expect(isThere == !isDone)
            #expect(try await device.store.notices().isEmpty == isThere)
            step += 1
        }
        #expect(step > 8)
    }

    /// It holds up neither the repair nor other files, and goes later by itself.
    @Test(arguments: [false, true], [false, true])
    func unreadableFile(isChangeThere: Bool, isRestarted: Bool) async throws {
        var device = try await device()
        let bad = try await addFile(device, 1), good = try await addFile(device, 2)
        _ = try await device.engine.completeCycle()
        if isChangeThere {
            for hash in [bad, good] { try await bucket.delete(blobKey(hash)) }
        } else {
            try await empty(bucket)
        }
        if isRestarted {
            try await device.store.requestRepair()
            _ = await device.engine.cycle(.now)
            #expect(try await device.store.syncState().repair == .sending)
            device = try await self.device(at: try device.copy())
        }
        let path = file(bad, of: device).path
        try FileManager.default.setAttributes([.posixPermissions: 0], ofItemAtPath: path)
        let report = isRestarted ? try await finish(device) : try await repair(device)
        #expect(report.changes == (isChangeThere ? 0 : 2))
        #expect(report.files == 2)
        #expect(report.missingFiles == 1)
        #expect("\(report)".contains("upload-blocked"))
        #expect(await bucket.object(blobKey(good)) != nil)
        #expect(await bucket.object(blobKey(bad)) == nil)
        // An engine that starts later learns of the file only from this mark.
        #expect(try await device.store.unsentChanges().count == 1)
        let notice = try #require(try await device.store.notices().first)
        #expect(notice.contains("unreadable-blob"))
        #expect(notice.contains(bad.hex))
        try FileManager.default.setAttributes([.posixPermissions: 0o644], ofItemAtPath: path)
        try await settle([device])
        #expect(try await device.store.notices() == [])
        try await expectWhole([device])
    }

    /// Too large for the disk here, say. That can end by itself, so the repair waits for the file like
    /// for one that the bucket doesn't take, and the status says why.
    @Test func fileThatCannotBeSealed() async throws {
        let device = try await device(), cache = device.cache.path
        var hashes: [ContentHash] = []
        for byte in [1, 2] as [UInt8] {
            // Before one of this size is sealed, the bucket is asked for it.
            let content = try device.store.content(Data(repeating: byte, count: 1_100_000))
            try await device.store.write { try $0.setData(content, of: try $0.createNode()) }
            hashes.append(content.hash!)
        }
        let (bad, good) = (blobKey(hashes[0]), blobKey(hashes[1]))
        _ = try await device.engine.completeCycle()
        for key in [bad, good] { try await bucket.delete(key) }
        let tries = Shared(0)
        front.before { request, key in
            guard request == .head else { return }
            if key == bad { tries.change { $0 += 1 } }
            #expect(chmod(cache, key == bad ? 0o500 : 0o700) == 0)
        }
        try await device.store.requestRepair()
        for number in 1...3 {
            let error = try await device.engine.completeCycle().error
            #expect(error?.contains(file(hashes[0], of: device).path) == true)
            #expect(error?.hasSuffix("can't use \(cache): there is no permission for it (errno 13)") == true)
            #expect(try await device.store.syncState().lastError == error)
            #expect(try await device.store.syncState().repair == .sending)
            // Once more after the first failure, which is news.
            #expect(tries.value == number + 1)
            clock.advance(by: .seconds(3_600))
        }
        #expect(await bucket.object(good) != nil)
        front.before(nil)
        #expect(chmod(cache, 0o700) == 0)
        #expect(try await finish(device).unsent == 0)
        try await expectWhole([device])
    }

    /// It isn't uploaded, so the report doesn't count it as held.
    @Test func damagedFile() async throws {
        let device = try await device()
        let bad = try await addFile(device, 1), good = try await addFile(device, 2)
        _ = try await device.engine.completeCycle()
        for hash in [bad, good] { try await bucket.delete(blobKey(hash)) }
        try Data("damaged".utf8).write(to: file(bad, of: device))
        let report = try await repair(device)
        #expect(report.files == 1 && report.missingFiles == 1)
        #expect(await bucket.object(blobKey(good)) != nil)
        #expect(await bucket.object(blobKey(bad)) == nil)
        let notice = try #require(try await device.store.notices().first)
        #expect(notice.contains("this device has no intact copy of a file"))
        try await bucket.delete(blobKey(good))
        try Data("damaged".utf8).write(to: file(good, of: device))
        #expect("\(try await repair(device))".hasPrefix(
            "The bucket lacked nothing that this device holds."))
    }

    /// The user can dismiss the notice, and the report still says what wasn't sent. The
    /// file is of a version that isn't current any more.
    @Test func reportWithoutItsNotice() async throws {
        let device = try await device()
        let old = Data(repeating: 0x4a, count: 3_000)
        let content = try device.store.content(old)
        let node = try await device.store.write { try $0.createNode() }
        try await device.store.write { try $0.setData(content, of: node) }
        try await device.store.write { try $0.setData(.inline(Data([1])), of: node) }
        let path = file(content.hash!, of: device).path
        try FileManager.default.setAttributes([.posixPermissions: 0], ofItemAtPath: path)
        #expect(try await repair(device).unsent == 1)
        #expect(try await device.store.syncStatus().unsentWithFiles == 1)
        #expect(try await device.store.dismissNotices() == 1)
        let report = "\(try #require(try await device.store.repairReport()))"
        #expect(!report.contains("uploaded."))
        #expect(report.contains("What could be uploaded is there now."))
        #expect(report.contains("1 change still wasn't sent."))
        try FileManager.default.setAttributes([.posixPermissions: 0o644], ofItemAtPath: path)
        try await settle([device])
        #expect(try await device.store.syncStatus().unsentWithFiles == 0)
    }

    /// Each page of the listing of files takes more than half the time after which a program that
    /// waits for the repair gives up, and all of them take longer than that.
    @Test(.timeLimit(.forHangs)) func slowListingOfFiles() async throws {
        let device = try await device(), store = device.store
        for number in 0..<10 {
            let content = try store.content(Data("\(number) ".utf8) + Data(count: 1_500))
            try await store.write { try $0.setData(content, of: try $0.createNode()) }
        }
        #expect(try await device.engine.completeCycle().error == nil)
        let slow = SlowPages(store, clock)
        front.before { request, key in
            if request == .list, key.hasSuffix("/blobs/v1/") { try await slow.wait() }
        }
        try await store.requestRepair()
        async let isSeen = slow.seesTheEnd { $0.repair == nil }
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(try await isSeen)
        #expect(slow.pages == 4)
    }

    /// A page counts once it has got through, and no more if the listing begins again. So one that
    /// always fails at the same page doesn't keep a program waiting.
    @Test func countsEachPageOfFilesOnce() async throws {
        let device = try await device()
        for number in 0..<10 {
            let content = try device.store.content(Data("\(number) ".utf8) + Data(count: 1_500))
            try await device.store.write { try $0.setData(content, of: try $0.createNode()) }
        }
        #expect(try await device.engine.completeCycle().error == nil)
        let (counted, pages, failing) = (Shared(0), Shared(0), Shared<Int?>(3))
        let remote = RemoteGraph(
            store: front, prefix: "", keys: testKeys(), onProgress: { counted.change { $0 += 1 } })
        let repair = BucketRepair(
            remote: remote, store: device.store,
            files: FileUploads(
                remote: remote, store: device.store, options: testOptions(clock, cache: device.cache)),
            mostFiles: 1_000)
        front.before { request, key in
            guard request == .list, key.hasSuffix("/blobs/v1/") else { return }
            if pages.change({ $0 += 1; return $0 }) == failing.value {
                throw InMemoryObjectStore.Fault(.list).error
            }
        }
        for (failure, all) in [(3, 2), (3, 2), (4, 3), (nil, 4)] as [(Int?, Int)] {
            pages.change { $0 = 0 }
            failing.change { $0 = failure }
            do {
                try await repair.findFiles()
                #expect(failure == nil)
            } catch { #expect(failure != nil) }
            #expect(counted.value == all)
        }
        // Another repair lists them anew.
        try await repair.beginAgain()
        pages.change { $0 = 0 }
        try await repair.findFiles()
        #expect(counted.value == 8)
    }

    /// More than are known at a time.
    @Test func manyFiles() async throws {
        let test = RepairTests(pageSize: 1_000)
        let device = try await test.device()
        let count = 1_200
        for number in 0..<count {
            let content = try device.store.content(Data("\(number) ".utf8) + Data(count: 1_500))
            try await device.store.write { try $0.setData(content, of: try $0.createNode()) }
        }
        _ = try await device.engine.completeCycle()
        for key in await test.bucket.keys where key.contains("/blobs/") {
            try await test.bucket.delete(key)
        }
        let report = try await test.repair(device)
        #expect(report.files == count)
        #expect(report.changes == 0)
        #expect(await test.bucket.keys.count { $0.contains("/blobs/") } == count)
        #expect(await test.bucket.requestCounts[.head] ?? 0 <= count)
    }

    /// Then it goes on when some of them are done.
    @Test func knowsFewFilesAtATime() async throws {
        let device = try await device()
        let count = 1_100
        for number in 0..<count {
            let content = try device.store.content(Data("\(number) ".utf8) + Data(count: 1_500))
            try await device.store.write { try $0.setData(content, of: try $0.createNode()) }
        }
        let remote = RemoteGraph(store: front, prefix: "", keys: testKeys())
        let files = FileUploads(
            remote: remote, store: device.store, options: testOptions(clock, cache: device.cache))
        let repair = BucketRepair(
            remote: remote, store: device.store, files: files, mostFiles: 1_000)
        for _ in 0..<2 { try await repair.findFiles() }
        #expect(await files.countOfRepair == 1_000)
        #expect(await files.startDue().isBusy)
        await files.finishStarted()
        try await repair.findFiles()
        #expect(await files.countOfRepair == 1_000)
        #expect(await bucket.requestCounts[.head] == nil)
    }

    // MARK: Changes that need care

    /// Its bytes can't be sent, and the repair ends.
    @Test(arguments: [false, true]) func damagedChange(isThere: Bool) async throws {
        let device = try await device()
        let hash = try await addFile(device, 1)
        try await device.addNode()
        _ = try await device.engine.completeCycle()
        if isThere { try await bucket.delete(blobKey(hash)) } else { try await empty(bucket) }
        try await device.store.run("UPDATE change SET bytes = zeroblob(length) WHERE n = 1")
        let report = try await repair(device)
        #expect(report.isBlocked)
        #expect(try await device.store.notices().contains { $0.hasPrefix("upload blocked") })
        // The tables still know its file.
        #expect(await bucket.object(blobKey(hash)) != nil)
        #expect(try await device.store.unsentIDs().count == 1)
    }

    /// Junk, objects of a newer version and names of nothing are neither
    /// replaced nor deleted, and the repair ends.
    @Test func objectsThatCantBeUsed() async throws {
        let devices = try await twoDevices()
        let segment = try #require(await bucket.keys.first { $0.contains("/ops/") })
        let blob = try #require(await bucket.keys.first { $0.contains("/blobs/") })
        let junk = Data("nonsense".utf8)
        let root = "\(testGraph.hex)/"
        var planted = [segment, blob, root + "ops/v1/odd", root + "blobs/v1/odd", root + "x"]
        for key in planted { try await bucket.put(key, .data(junk)) }
        for device in devices {
            let fresh = try await self.device(at: try device.copy())
            // It had read the segment, so it doesn't fetch it again.
            let report = try await repair(fresh)
            #expect(report.changes == 0 && report.files == 0)
            #expect(!report.needsUpgrade)
        }
        let reader = try await device()
        try await repair(reader)
        #expect(try await reader.store.notices().contains { $0.contains(segment) })
        for key in planted { #expect(await bucket.object(key) == junk) }

        // The user deletes them, as the notice says.
        planted.append(root + "ops/v1/odd")
        for key in planted { try await bucket.delete(key) }
        for device in devices { try await repair(device) }
        try await settle(devices + [reader])
        try await expectWhole(devices + [reader])
        #expect(try await !reader.store.notices().contains { $0.contains("changes-missing") })
    }

    /// As if something between one device and the bucket damages what that device downloads. It can't
    /// tell, and what it says to do is right also then.
    @Test func fileWhoseDownloadsAreDamaged() async throws {
        let holder = try await device(), hash = try await addFile(holder, 1), key = blobKey(hash)
        _ = try await holder.engine.completeCycle()
        let sound = try #require(await bucket.object(key))
        var damaged = sound
        damaged[sound.count - 5] ^= 1
        let front = HookedStore(bucket)
        let reader = try await TestDevice(front, clock)
        _ = try await reader.engine.completeCycle()
        func answer(with object: Data) -> HookedStore.Hook {
            { [bucket] request, other in
                if request == .get, other == key { _ = try await bucket.put(key, .data(object)) }
            }
        }
        front.before(answer(with: damaged))
        front.after(answer(with: sound))
        try await reader.store.want(hash)
        _ = try await reader.engine.serveWants()
        #expect(front.gets[key] == 2)
        let error = try await reader.store.want(for: hash)?.error
        #expect(
            error == "The stored copy, \(key), can't be used: it was altered, belongs under another name, or "
                + "was encrypted with a wrong key (chunk 0). If the file still opens on another device, "
                + "delete the object in the bucket, then run `ge sync repair` on that device. Otherwise "
                + "delete nothing (blob-damaged)")
        #expect(await bucket.object(key) == sound)

        front.before(nil)
        front.after(nil)
        try await bucket.delete(key)
        #expect(try await repair(holder).files == 1)
        try await reader.store.want(hash)
        _ = try await reader.engine.serveWants()
        #expect(try reader.store.blobs.isIntact(hash))
    }

    /// Then nobody can tell whether something is missing, but what this device
    /// has goes out.
    @Test func newerFormat() async throws {
        let devices = try await twoDevices()
        let key = try #require(await bucket.keys.first { $0.contains("/ops/") })
        try await bucket.delete(key)
        let newer = "\(testGraph.hex)/ops/v2/something"
        try await bucket.put(newer, .data(Data([1])))
        let report = try await repair(devices[0])
        #expect(report.changes == 1)
        #expect(report.needsUpgrade)
        #expect("\(report)".contains("upgrade-needed"))
        #expect(await bucket.object(newer) == Data([1]))
    }

    /// A change of a newer version may need files that this one can't tell.
    @Test func changesThatWaitForAnUpdate() async throws {
        let device = try await device()
        let hash = try await addFile(device, 1)
        _ = try await device.engine.completeCycle()
        try await empty(bucket)
        try await device.store.run(
            """
            UPDATE change SET state = 2; DELETE FROM node; DELETE FROM node_time;
            DELETE FROM data;
            """)
        let report = try await repair(device)
        #expect(report.waiting == 1)
        #expect(report.changes == 1)
        #expect("\(report)".contains("1 change waits for an update"))
        #expect(try await device.store.unsentIDs() == [])
        #expect(try await device.store.count("sync_state WHERE key = 'repair_unread'") == 1)
        // The updated program begins with a new engine.
        let updated = try await self.device(at: try device.copy())
        _ = try await updated.engine.completeCycle()
        #expect(try await updated.store.notices().contains { $0.contains("(repair-again)") })
        #expect(try await updated.store.count("sync_state WHERE key = 'repair_unread'") == 0)
        #expect(try await repair(updated).waiting == 0)
        #expect(try await !updated.store.notices().contains { $0.contains("(repair-again)") })
        #expect(await bucket.object(blobKey(hash)) != nil)
    }

    /// It applies as nothing, but another program may find it valid.
    @Test func invalidChanges() async throws {
        let devices = try await twoDevices()
        let store = devices[0].store
        let change = UnreadableChangesTests().change(testDevice(7), [9: .unsigned(2)])
        let segment = LogSegment.encode(
            graph: testGraph, device: testDevice(7), positions: 1...1, operations: [change])
        #expect(try await store.receive(
            segment: ByteSource(segment), of: testDevice(7), positions: 1...1,
            tag: TagPrefix(uncheckedBytes: Data(count: 16))) == .valid)
        try await store.run("UPDATE change SET state = 4 WHERE device = x'\(testDevice(7).hex)'")
        let count = try await store.changeIDs().count
        #expect(try await store.count("change WHERE state = 4") == 1)
        try await empty(bucket)
        #expect(try await repair(devices[0]).changes == count)
        let new = try await device()
        _ = try await new.engine.completeCycle()
        #expect(try await new.store.changeIDs() == store.changeIDs())
    }

    /// Nobody is asked for another repair before it can tell the files of every change.
    @Test func someChangesStillWait() async throws {
        let device = try await device()
        try await addFile(device, 1)
        let newer = UnreadableChangesTests().change(testDevice(7), [0: .unsigned(2)])
        let segment = LogSegment.encode(
            graph: testGraph, device: testDevice(7), positions: 1...1, operations: [newer])
        #expect(try await device.store.receive(
            segment: ByteSource(segment), of: testDevice(7), positions: 1...1,
            tag: TagPrefix(uncheckedBytes: Data(count: 16))) == .valid)
        _ = try await device.engine.completeCycle()
        try await device.store.run(
            """
            UPDATE change SET state = 2; DELETE FROM node; DELETE FROM node_time;
            DELETE FROM data;
            """)
        #expect(try await repair(device).waiting == 2)

        // An update knows one of the two, and a later one both.
        let updated = try await self.device(at: try device.copy())
        _ = try await updated.engine.completeCycle()
        #expect(try await updated.store.count("change WHERE state = 2") == 1)
        #expect(try await !updated.store.notices().contains { $0.contains("(repair-again)") })
        #expect(try await updated.store.count("sync_state WHERE key = 'repair_unread'") == 1)
        try await updated.store.run("UPDATE change SET state = 3 WHERE state = 2")
        let last = try await self.device(at: try updated.copy())
        _ = try await last.engine.completeCycle()
        #expect(try await last.store.notices().contains { $0.contains("(repair-again)") })
        #expect(try await last.store.count("sync_state WHERE key = 'repair_unread'") == 0)
    }

    /// The report says so from the end of the first stage on, also of a change that comes later.
    @Test(arguments: [false, true]) func waitingChangesInTheReport(comesLater: Bool) async throws {
        let store = try await device().store
        try await store.write { _ = try $0.createNode() }
        func wait() async throws { try await store.run("UPDATE change SET state = 2") }
        if !comesLater { try await wait() }
        try await store.requestRepair()
        try await store.beginRepair()
        #expect(try await store.markWhatTheBucketLacks(isAllKnown: true, needsUpgrade: false))
        #expect(try await store.repairReport()?.waiting == (comesLater ? 0 : 1))
        if comesLater { try await wait() }
        #expect(try await store.finishRepair(found: [], missing: [], blocked: [], readAll: false))
        #expect(try await store.repairReport()?.waiting == 1)
    }

    // MARK: Beside other work

    /// Edits at every request are sent too, and none makes the repair begin
    /// again.
    @Test func editsDuringTheRepair() async throws {
        let devices = try await twoDevices()
        try await empty(bucket)
        let edits = Shared(0)
        front.before { request, _ in
            guard edits.change({ $0 += 1; return $0 }) < 40 else { return }
            if edits.value % 3 == 0 {
                try await self.addFile(devices[0], UInt8(50 + edits.value))
            } else {
                try await devices[0].addNode()
            }
        }
        try await repair(devices[0])
        #expect(edits.value >= 20)
        front.before(nil)
        try await repair(devices[1])
        try await settle(devices)
        try await expectWhole(devices)
        try await expectNoNotices(devices)
    }

    /// Edits that never stop don't hold up its end.
    @Test func endsWhileEditsGoOn() async throws {
        let device = try await device()
        try await addFile(device, 1)
        _ = try await device.engine.completeCycle()
        try await empty(bucket)
        front.before { _, _ in try await device.addNode() }
        try await device.store.requestRepair()
        _ = try await device.engine.completeCycle()
        #expect(try await device.store.repairReport()?.files == 1)
        #expect(try await device.store.syncState().repair == nil)
        #expect(try await device.store.unsentIDs() != [])
    }

    /// A change was refused, and a copy of the database has sent it since.
    @Test func forgetsFailures() async throws {
        let device = try await device()
        _ = await device.engine.cycle(.now)
        try await device.store.write {
            for _ in 0..<2 {
                try $0.setData(.inline(Data(count: 3 * 1_024 * 1_024)), of: try $0.createNode())
            }
        }
        front.before { request, key in
            if request == .put, key.contains("/ops/") { throw UploaderTests.tooLarge }
        }
        _ = await device.engine.cycle(.now)
        #expect(try await device.store.notices().count == 1)
        front.before(nil)
        let copy = try await self.device(at: try device.copy())
        #expect(try await copy.engine.completeCycle().sent == 1)
        try await repair(device)
        try await device.addNode()
        #expect(try await device.engine.completeCycle().sent == 1)
        try await expectNoNotices([device])
    }

    /// Nothing is sent before the marks are set.
    @Test func sendsNothingBeforeItKnows() async throws {
        let devices = try await twoDevices()
        try await empty(bucket)
        try await addFile(devices[0], 9)
        try await devices[0].store.requestRepair()
        let store = devices[0].store
        front.before { request, key in
            guard request == .put, !key.hasSuffix("/directory") else { return }
            let stage = try await store.syncState().repair
            #expect(stage == .sending)
        }
        _ = try await devices[0].engine.completeCycle(.flush)
        _ = try await finish(devices[0])
        front.before(nil)
    }

    /// It doesn't wait for the next discovery, also not for a second one.
    @Test func requestIsNoticedAtOnce() async throws {
        let device = try await device()
        try await addFile(device, 1)
        _ = try await device.engine.completeCycle()
        for _ in 0..<2 {
            try await empty(bucket)
            try await device.store.requestRepair()
            #expect(await device.engine.cycle().hasDiscovered)
            #expect(try await device.store.syncState().repair == .sending)
        }
    }

    /// A new request at any time makes the engine begin again, and is never
    /// lost: what the bucket loses before it is brought back.
    @Test func requestDuringTheRepair() async throws {
        var step = 0
        var isDone = false
        while !isDone {
            let test = RepairTests()
            let devices = try await test.twoDevices()
            try await test.empty(test.bucket)
            let events = Shared(0)
            let store = devices[0].store
            test.front.after { [step, bucket = test.bucket] _, _ in
                guard events.change({ $0 += 1; return $0 }) == step + 1 else { return }
                for key in await bucket.keys { try await bucket.delete(key) }
                try await store.requestRepair()
            }
            try await test.repair(devices[0])
            isDone = events.value <= step
            test.front.after(nil)
            #expect(try await store.syncState().repair == nil)
            _ = try await devices[0].engine.completeCycle()
            try await test.expectWhole([devices[0]])
            step += 1
        }
        #expect(step > 20)
    }

    /// An engine whose connection another one used before. That one was still
    /// waiting for a segment that is gone now, and knew which files were there.
    @Test func secondEngineOfOneStore() async throws {
        let devices = try await twoDevices()
        let reader = try await device()
        let store = reader.store
        try await addFile(reader, 9)
        let segment = try #require(await bucket.keys.first { $0.contains("/ops/") })
        front.before { request, key in
            if request == .get, key == segment { throw InMemoryObjectStore.Fault(.get).error }
        }
        for _ in 0..<5 { _ = await reader.engine.cycle(.now) }
        #expect(try await store.hasListed(.waiting))
        front.before(nil)
        try await empty(bucket)
        try await store.requestRepair()
        let second = SyncEngine(
            store: store,
            lock: try #require(await EngineLock.tryAcquire(graph: try reader.copy())),
            bucket: front, graph: testGraph, remote: testRemote,
            keys: InMemoryGraphKeyStore(testKeys()),
            options: testOptions(clock, cache: reader.cache))
        #expect(try await second.completeCycle().error == nil)
        #expect(try await store.syncState().repair == nil)
        for device in devices { try await repair(device) }
        clock.advance(by: .seconds(86_400))
        _ = try await second.completeCycle()
        try await settle(devices)
        try await expectWhole(devices + [reader])
    }

    /// The loop itself, on the real clock, ends a repair without help.
    @Test(.timeLimit(.forHangs)) func runs() async throws {
        let a = try await TestDevice(front, clock, fetches: 4) {
            $0.now = { .now }
            $0.sleep = { try await Task.sleep(for: $0) }
        }
        for byte in UInt8(1)...5 { try await addFile(a, byte) }
        _ = try await a.engine.completeCycle()
        try await empty(bucket)
        let changes = await a.store.changes()
        let running = Task { await a.engine.run() }
        try await a.store.requestRepair()
        for await _ in changes where try await a.store.syncState().repair == nil { break }
        #expect(try await a.store.syncState().repair == nil)
        await a.engine.stop()
        await running.value
        try await expectWhole([a])
    }

    /// Who waits for a file learns at once why it doesn't come, whatever began the cycle.
    @Test(arguments: [SyncEngine.Occasion.now, .due])
    func wantWhileTheBucketIsAnother(occasion: SyncEngine.Occasion) async throws {
        let a = try await device()
        try await addFile(a, 1)
        _ = try await a.engine.completeCycle()
        let wrong = try await moved(a, to: InMemoryObjectStore())
        #expect(await wrong.engine.cycle(occasion).state == .remoteChanged)
        let wanted = ContentHash(of: Data("wanted".utf8))
        try await wrong.store.want(wanted)
        _ = await wrong.engine.cycle()
        _ = try await wrong.engine.serveWants()
        #expect(try await wrong.store.want(for: wanted)?.error?.contains("(remote-changed)") == true)
    }

    // MARK: Interruptions

    /// Stops after every single request and transaction of a repair. Then the
    /// engine goes on by itself, or the user asks again. With a move, a device
    /// that is in the new bucket already hears of no loss that isn't one.
    @Test(arguments: [false, true], [false, true])
    func stopsAnywhere(isMove: Bool, asksAgain: Bool) async throws {
        var step = 0
        var isDone = false
        while !isDone {
            let test = RepairTests()
            var devices = try await test.twoDevices()
            let other = InMemoryObjectStore(pageSize: 3)
            let front = isMove ? HookedStore(other) : test.front
            let remote = isMove ? otherRemote : testRemote
            var observer: TestDevice?
            if isMove {
                for index in devices.indices {
                    devices[index] = try await test.moved(devices[index], to: front)
                }
                observer = try await TestDevice(other, test.clock, remote: remote)
                try await observer!.addNode()
                _ = try await observer!.engine.completeCycle()
            } else {
                for (index, key) in await test.bucket.keys.enumerated() where index % 3 != 1 {
                    try await test.bucket.delete(key)
                }
            }
            let a = devices[0]
            try await test.ask(a, remote)
            let events = Shared(0)
            let last = step
            let event: @Sendable () throws -> Void = {
                if events.change({ $0 += 1; return $0 }) > last { throw Stopped() }
            }
            front.before { _, _ in try event() }
            front.after { _, _ in try event() }
            a.didCommit.change { $0 = event }
            for _ in 0..<3 { _ = try? await a.engine.completeCycle() }
            isDone = events.value <= step
            front.before(nil)
            front.after(nil)
            if let observer {
                test.clock.advance(by: .seconds(86_400))
                _ = await observer.engine.cycle(.now)
                #expect(try await observer.store.notices() == [])
            }

            devices[0] = try await TestDevice(front, test.clock, at: try a.copy(), remote: remote)
            if asksAgain { try await test.ask(devices[0], remote) }
            if try await devices[0].store.syncState().repair != nil {
                _ = try await test.finish(devices[0])
            }
            #expect(try await devices[0].store.syncState().remote == remote)
            try await test.repair(devices[1], remote)
            let all = devices + [observer].compactMap(\.self)
            try await test.settle(all)
            try await test.expectWhole(all, isMove ? other : test.bucket)
            try await expectNoNotices(all)
            step += 1
        }
        #expect(step > 60)
    }

    // MARK: The report

    /// A device that holds what the bucket lacks, while a change and a file are
    /// gone for good.
    func deviceToReport() async throws -> TestDevice {
        let devices = try await twoDevices()
        let gone = try await addFile(devices[0], 5)
        try await devices[0].addNode()
        _ = try await devices[0].engine.completeCycle()
        try await settle(devices)
        let reader = try devices[1].copy()
        try await devices[0].addNode()
        _ = try await devices[0].engine.completeCycle()
        let writer = try await devices[0].store.deviceID()
        for key in await bucket.keys where key.contains("/ops/") || key.contains("/blobs/") {
            try await bucket.delete(key)
        }
        #expect(await bucket.keys.contains(key(.status(writer))))
        let device = try await device(at: reader)
        #expect(!device.store.blobs.contains(gone))
        for byte in UInt8(20)..<23 { try await addFile(device, byte) }
        return device
    }

    /// Stops after every request and transaction. A flush comes first then. The
    /// numbers are those of a repair that nothing stopped.
    @Test func reportAfterStops() async throws {
        let calm = RepairTests()
        let expected = try await calm.repair(try await calm.deviceToReport())
        #expect(expected.files == 4)
        #expect(expected.missingChanges == 1)
        #expect(expected.missingFiles == 2)
        var step = 0
        var isDone = false
        while !isDone {
            let test = RepairTests()
            let device = try await test.deviceToReport()
            try await device.store.requestRepair()
            let events = Shared(0)
            let event: @Sendable () throws -> Void = { [step] in
                if events.change({ $0 += 1; return $0 }) > step { throw Stopped() }
            }
            test.front.before { _, _ in try event() }
            test.front.after { _, _ in try event() }
            device.didCommit.change { $0 = event }
            _ = try? await device.engine.completeCycle()
            isDone = events.value <= step
            test.front.before(nil)
            test.front.after(nil)

            let again = try await test.device(at: try device.copy())
            func check(_ location: SourceLocation = #_sourceLocation) async throws {
                let report = try await again.store.repairReport()
                let stage = try await again.store.syncState().repair
                guard let report, stage != .reading else {
                    #expect(report?.changes == nil, sourceLocation: location)
                    return #expect(stage == .reading, sourceLocation: location)
                }
                #expect(report.changes == expected.changes, sourceLocation: location)
                #expect(report.files ?? 4 == 4, sourceLocation: location)
                #expect((report.finished == nil) == (stage != nil), sourceLocation: location)
                #expect(
                    (report.missingFiles == nil) == (stage != nil), sourceLocation: location)
            }
            try await check()
            _ = await again.engine.cycle(.flush)
            try await check()
            if try await again.store.syncState().repair != nil { _ = try await test.finish(again) }
            var report = try #require(try await again.store.repairReport())
            report.finished = expected.finished
            // The devices have other ids each time.
            report.writers = expected.writers
            #expect(report == expected)
            step += 1
        }
        #expect(step > 40)
    }

    /// Without the bucket, uploads of files wait, so that they are counted.
    @Test(arguments: [false, true])
    func reportAfterAFailedListing(isEndless: Bool) async throws {
        let device = try await device()
        for byte in UInt8(1)...3 { try await addFile(device, byte) }
        let front = front
        front.before { request, key in
            guard request == .list else { return }
            let isOfFiles = key.hasSuffix("/blobs/v1/")
            front.repeatsPages.change { $0 = isOfFiles && isEndless }
            if isOfFiles, !isEndless { throw InMemoryObjectStore.Fault(.list).error }
        }
        try await device.store.requestRepair()
        for occasion in [SyncEngine.Occasion.now, .flush, .now] {
            _ = try await device.engine.completeCycle(occasion)
        }
        #expect(await bucket.keys.allSatisfy { !$0.contains("/blobs/") })
        #expect(try await device.store.repairReport()?.files == nil)
        front.before(nil)
        front.repeatsPages.change { $0 = false }
        #expect(try await finish(device).files == 3)
        try await expectWhole([device])
    }

    /// Of an earlier repair, whether it has ended or not.
    @Test func requestDropsTheReport() async throws {
        let device = try await device()
        try await addFile(device, 1)
        #expect(try await device.store.repairReport() == nil)
        #expect(try await repair(device).changes == 1)
        // A program without the engine reads it, and asks again.
        let program = try LogStore(at: device.store.directory, options: .test())
        #expect(try await program.repairReport() == device.store.repairReport())
        #expect(try await "\(#require(program.repairReport()))"
            .hasPrefix("The bucket lacked 1 change and 1 file that this device holds. They are"))
        try await program.requestRepair()
        #expect(try await device.store.repairReport() == nil)

        try await empty(bucket)
        _ = await device.engine.cycle(.now)
        #expect(try await device.store.syncState().repair == .sending)
        #expect(try await "\(#require(program.repairReport()))".contains("still running"))
        try await program.requestRepair()
        #expect(try await program.repairReport() == nil)
        // The files of the second repair count anew.
        try await addFile(device, 2)
        let report = try await finish(device)
        #expect(report.files == 2)
    }

    /// A damaged value is like none, and the next number that comes replaces it.
    @Test(arguments: [
        "'nonsense'", "'[1]'", "'{\"changes\":\"x\"}'", "'{\"files\":1e99}'", "x'00ff'", "5",
        "NULL",
    ]) func damagedReport(value: String) async throws {
        let device = try await device()
        try await addFile(device, 1)
        func damage() async throws {
            try await device.store.run(
                "INSERT OR REPLACE INTO sync_state VALUES ('repair_report', \(value))")
            #expect(try await device.store.repairReport() == nil)
        }
        try await damage()
        try await device.store.requestRepair()
        try await damage()
        _ = await device.engine.cycle(.now)
        #expect(try await device.store.repairReport()?.files == 1)
        try await damage()
        let report = try await finish(device)
        #expect(report.missingFiles == 0)
        #expect(report.changes == nil)
        #expect("\(report)".hasSuffix("Each can only put back what it holds."))
        try await damage()
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(try await repair(device).changes == 0)
        try await expectWhole([device])
    }

    // MARK: At random

    /// Edits, cycles, failures, stops, copies, restored disks and repairs, while
    /// the bucket is emptied, goes back or loses any of its objects. One repair on
    /// each device then brings back all that some device has.
    @Test(arguments: 0..<SyncEngineTests.seeds) func anyLoss(seed: Int) async throws {
        var random = SplitMix(state: UInt64(seed) &* 0x9e37_79b9 &+ 5)
        func chance(_ percent: Int) -> Bool { Int.random(in: 0..<100, using: &random) < percent }
        let faults = Shared((percent: 0, random: SplitMix(state: UInt64(seed) &+ 99)))
        let hook: HookedStore.Hook = { _, _ in
            if faults.change({ Int.random(in: 0..<100, using: &$0.random) < $0.percent }) {
                throw InMemoryObjectStore.Fault(.get).error
            }
        }
        front.before(hook)
        front.after(hook)
        let editor = SyncEngineTests()
        let fetches = chance(50) ? 1 : 8
        func device(at directory: URL? = nil) async throws -> TestDevice {
            try await TestDevice(front, clock, at: directory, fetches: fetches)
        }
        var devices: [TestDevice] = []
        for _ in 0..<3 { devices.append(try await device()) }
        var old: [URL] = []
        var oldBuckets: [[String: Data]] = []
        for _ in 0..<60 {
            let index = Int.random(in: 0..<devices.count, using: &random)
            let some = devices[index]
            switch Int.random(in: 0..<100, using: &random) {
            case ..<35: try await editor.edit(some.store, &random)
            case ..<70:
                faults.change { [percent = chance(50) ? 0 : 10] in $0.percent = percent }
                if chance(25) {
                    let left = Shared(Int.random(in: 0..<20, using: &random))
                    some.didCommit.change {
                        $0 = { if left.change({ $0 -= 1; return $0 }) < 0 { throw Stopped() } }
                    }
                    _ = try? await some.engine.completeCycle()
                    devices[index] = try await device(at: try some.copy())
                } else {
                    let occasions: [SyncEngine.Occasion] = [.now, .due, .flush]
                    _ = await some.engine.cycle(occasions.randomElement(using: &random)!)
                    if chance(50) { _ = try await some.engine.serveFiles() }
                }
                faults.change { $0.percent = 0 }
            case ..<76:
                clock.advance(by: .seconds([1, 40, 86_400].randomElement(using: &random)!))
            case ..<84: try await some.store.requestRepair()
            case ..<87: old.append(try some.copy())
            case ..<89:
                if !old.isEmpty { devices[index] = try await device(at: old.removeFirst()) }
            case ..<91:
                if devices.count < 5 { devices.append(try await device(at: try some.copy())) }
            case ..<93: oldBuckets.append(await bucket.objects())
            case ..<95:
                guard let objects = oldBuckets.randomElement(using: &random) else { break }
                try await empty(bucket)
                for (key, data) in objects { try await bucket.put(key, .data(data)) }
            case ..<96: try await empty(bucket)
            default:
                let percent = Int.random(in: 5...80, using: &random)
                for key in await bucket.keys where chance(percent) { try await bucket.delete(key) }
            }
        }
        var written: Set<Data> = []
        var held: Set<ContentHash> = []
        for device in devices {
            written.formUnion(try await device.store.changeIDs())
            for hash in try await files(device.store) where device.store.blobs.contains(hash) {
                held.insert(hash)
            }
        }
        for device in devices { try await repair(device) }
        try await settle(devices)
        try await expectWhole(devices)
        for hash in held { #expect(await bucket.object(blobKey(hash)) != nil) }
        // Only a status may have named a change that is gone, and be gone too.
        var named: Set<Data> = []
        let remote = RemoteGraph(store: bucket, prefix: "", keys: testKeys())
        for device in try await remote.devicesWithStatus().0 {
            if case .found(let version) = try await remote.status(of: device),
                case .valid(let status) = version.content
            { named.formUnion(status.lastIDs.map { $0.bytes }) }
        }
        for device in devices {
            named.formUnion(try await device.store.previousIDs())
        }
        for device in devices {
            #expect(try await device.store.changeIDs().isSuperset(of: written))
            // What is still missing is on no device, and is said.
            let missing = try await device.store.missingIDs()
            #expect(missing.isDisjoint(with: written))
            let gone = try await files(device.store).subtracting(held)
            let notices = try await device.store.notices()
            let isSaid = notices.contains { $0.contains("(changes-missing)") }
            #expect(isSaid || named.isDisjoint(with: missing))
            #expect(!isSaid || !missing.isEmpty)
            #expect(!notices.contains { $0.hasPrefix("file missing") } || !gone.isEmpty)
            #expect(notices.allSatisfy {
                $0.contains("(changes-missing)") || $0.hasPrefix("file missing")
            })
        }
    }
}
