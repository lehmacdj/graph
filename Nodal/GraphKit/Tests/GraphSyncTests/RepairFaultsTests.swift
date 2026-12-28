import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// The repair when requests, failures and other devices come at a bad moment.
@Suite struct RepairFaultsTests {
    let base = RepairTests()
    var bucket: InMemoryObjectStore { base.bucket }
    var front: HookedStore { base.front }
    var clock: TimeBox { base.clock }

    static let lost = ObjectStoreError.transport(
        code: -1005, description: "connection lost", request: "PUT")

    /// Goes on as `run` does: only by what is due, at the time that the engine
    /// names.
    func secondsUntilRepaired(_ device: TestDevice) async throws -> Int64 {
        let start = clock.wall
        for _ in 0..<200 {
            var next = await device.engine.cycle(.due).next
            if try await device.store.syncState().repair == nil { break }
            if let files = try await device.engine.serveFiles() {
                next = next.map { min($0, files) } ?? files
            }
            let now = clock.now
            clock.advance(by: max(.seconds(1), (next ?? now) - now))
        }
        #expect(try await device.store.syncState().repair == nil)
        return (clock.wall - start) / 1_000
    }

    /// The bucket loses a segment after the last listing of the first stage, and
    /// the user asks again before the marks are set.
    @Test func requestDuringTheFirstStage() async throws {
        let device = try await base.device()
        try await device.addNode()
        _ = try await device.engine.completeCycle()
        let store = device.store
        let segment = try #require(await bucket.keys.first { $0.contains("/ops/v1/") })
        let listings = Shared(0)
        front.after { [bucket] request, key in
            guard request == .list, key.hasSuffix("/ops/v1/"),
                listings.change({ $0 += 1; return $0 }) == 2
            else { return }
            #expect(try await store.syncState().repair == .reading)
            try await bucket.delete(segment)
            try await store.requestRepair(of: testRemote)
        }
        try await base.repair(device)
        front.after(nil)
        #expect(listings.value >= 2)
        try await base.expectWhole([device])
    }

    /// It may hold any of the changes. Marks that were set without it would send again what is
    /// there, and hide a loss: what only it names wouldn't count as missing.
    @Test func segmentThatCannotBeFetched() async throws {
        let device = try await base.device(), other = try await base.device()
        for one in [device, other] {
            try await one.addNode()
            _ = try await one.engine.completeCycle()
        }
        func segment(of one: TestDevice) async throws -> String {
            let log = "/ops/v1/\(try await one.store.deviceID().hex)/"
            return try #require(await bucket.keys.first { $0.contains(log) })
        }
        let unread = try await segment(of: other)
        try await bucket.delete(try await segment(of: device))
        try await device.addNode()
        let unsent = try await device.store.unsentIDs()
        let writes = Shared(0)
        front.before { request, key in
            if request == .put { writes.change { $0 += 1 } }
            if request == .get, key == unread { throw InMemoryObjectStore.Fault(.get).error }
        }
        try await device.store.requestRepair(of: testRemote)
        for _ in 0..<3 {
            let cycle = try await device.engine.completeCycle()
            #expect(cycle.error?.contains("Couldn't read ops/v1/") == true)
            #expect(try await device.store.syncState().repair == .reading)
            #expect(try await device.store.unsentIDs() == unsent)
            clock.advance(by: .seconds(86_400))
        }
        #expect(writes.value == 0)
        front.before(nil)
        #expect(try await base.finish(device).changes == 2)
        try await base.settle([device, other])
        try await base.expectWhole([device, other])
    }

    /// The user has moved the directory away and has joined again. What only the damaged graph
    /// has would be lost if one change that can't be read held up the others.
    @Test func damagedGraphBringsItsEdits() async throws {
        let device = try await base.device(), other = try await base.device()
        for _ in 0..<2 {
            try await device.addNode()
            _ = try await device.engine.completeCycle()
        }
        try await device.addNode()
        let file = try await base.addFile(device, 1)
        let unsent = try await device.store.unsentIDs()
        #expect(unsent.count == 2)
        try await device.store.run("UPDATE change SET bytes = zeroblob(length) WHERE n = 1")
        await #expect { try await device.store.rebuildFromLog() } throws: {
            "\($0)".contains("(damaged-change)")
        }

        let old = try await base.device(at: try device.copy()), new = try await base.device()
        _ = try await new.engine.completeCycle()
        #expect(try await new.store.changeIDs().isDisjoint(with: unsent))
        try await base.repair(old)
        try await base.settle([other, new])
        #expect(try await new.store.contents() == other.store.contents())
        #expect(try await new.store.changeIDs() == old.store.changeIDs())
        #expect(await bucket.object(base.blobKey(file)) != nil)
        try await base.expectNoNotices([other, new])
    }

    /// Without the notice, nobody would look for the device that can't send the change. A
    /// repair can't bring it, so it must not end the notice either.
    @Test func changeThatIsHeldBack() async throws {
        let device = try await base.device(), other = try await base.device()
        let path = base.file(try await base.addFile(device, 1), of: device).path
        #expect(chmod(path, 0) == 0)
        try await device.addNode()
        _ = try await device.engine.completeCycle()
        let heldBack = try await device.store.unsentIDs()
        #expect(heldBack.count == 1)
        func expectNotice(_ location: SourceLocation = #_sourceLocation) async throws {
            clock.advance(by: .seconds(86_400))
            _ = try await other.engine.completeCycle()
            #expect(try await other.store.missingIDs() == heldBack, sourceLocation: location)
            let notices = try await other.store.notices()
            #expect(notices.count == 1, sourceLocation: location)
            #expect(
                notices.first?.contains("not sent yet") == true
                    && notices.first?.contains("(changes-missing)") == true,
                sourceLocation: location)
        }
        try await expectNotice()
        try await base.repair(other)
        // Right after it too.
        #expect(try await other.store.notices().contains { $0.contains("(changes-missing)") })
        try await expectNotice()
        try await base.repair(device)
        #expect(try await device.store.unsentIDs() == heldBack)
        try await expectNotice()

        #expect(chmod(path, 0o644) == 0)
        clock.advance(by: .seconds(3_600))
        for one in [device, other] { _ = try await one.engine.completeCycle() }
        try await base.expectNoNotices([device, other])
        try await base.expectWhole([device, other])
    }

    /// The device whose engine asks what the configuration names now.
    func device(
        at directory: URL? = nil, configured: Shared<SyncRemote?>
    ) async throws -> TestDevice {
        try await TestDevice(front, clock, at: directory) {
            $0.configuredRemote = { configured.value }
        }
    }

    /// The user changes the entry and asks for a repair of the new bucket while the
    /// engine of the old entry still runs, also while that one repairs its own.
    @Test(arguments: [nil, RepairStage.reading, .sending], [false, true])
    func oldEngineLeavesTheRequest(during stage: RepairStage?, isKnown: Bool) async throws {
        let configured = Shared<SyncRemote?>(testRemote)
        let device = try await device(configured: configured)
        try await device.addNode()
        try await base.addFile(device, 1)
        _ = try await device.engine.completeCycle()
        let store = device.store
        let isAsked = Shared(false)
        @Sendable func ask() async throws {
            configured.change { $0 = isKnown ? otherRemote : nil }
            isAsked.change { $0 = true }
            try await store.requestRepair(of: otherRemote)
        }
        if let stage {
            try await base.empty(bucket)
            try await store.requestRepair(of: testRemote)
            front.after { _, _ in
                if !isAsked.value, try await store.syncState().repair == stage { try await ask() }
            }
            _ = try await device.engine.completeCycle()
            front.after(nil)
        } else {
            try await ask()
        }
        #expect(isAsked.value)
        _ = try await device.engine.completeCycle()
        let before = await bucket.requestCounts
        for occasion in [SyncEngine.Occasion.now, .due, .flush] {
            let cycle = try await device.engine.completeCycle(occasion)
            #expect(cycle.state == .outOfDate)
            #expect(cycle.next == nil && cycle.error == nil)
        }
        #expect(await bucket.requestCounts == before)
        #expect(try await store.syncState().repairRemote == otherRemote)
        // The service starts the engine of the new entry.
        let other = InMemoryObjectStore()
        let moved = try await base.moved(device, to: other)
        _ = try await base.finish(moved)
        #expect(try await moved.store.syncState().remote == otherRemote)
        try await base.expectWhole([moved], other)
    }

    /// The entry is changed back before another engine takes over, so the old one
    /// serves the request after all.
    @Test func oldEngineLooksAgain() async throws {
        let configured = Shared<SyncRemote?>(otherRemote)
        let device = try await device(configured: configured)
        try await device.addNode()
        try await device.store.requestRepair(of: otherRemote)
        for _ in 0..<2 {
            #expect(try await device.engine.completeCycle(.due).state == .outOfDate)
            #expect(try await device.engine.serveWants() == nil)
        }
        #expect(await bucket.requestCounts == [:])
        #expect(try await device.store.repairReport() == nil)
        configured.change { $0 = testRemote }
        #expect(await device.engine.cycle(.due).state == .syncing)
        _ = try await base.finish(device)
        try await base.expectWhole([device])
    }

    /// Without the report there is a new request, so none of the writes of the
    /// repair before it counts, and none brings the report back.
    @Test(arguments: [RepairStage.reading, .sending])
    func writesAfterARequest(stage: RepairStage) async throws {
        let device = try await base.device()
        try await base.addFile(device, 1)
        _ = try await device.engine.completeCycle()
        let store = device.store
        try await store.requestRepair(of: testRemote)
        try await store.beginRepair(of: testRemote)
        // A request that names another bucket was never looked at.
        try await store.requestRepair(of: otherRemote)
        try await store.beginRepair(of: testRemote)
        #expect(try await store.syncState().isRepairNew)
        try await store.run("UPDATE sync_state SET value = \(stage.rawValue) WHERE key = 'repair'")
        #expect(try await !store.markWhatTheBucketLacks(isAllKnown: true, needsUpgrade: false))
        try await store.recordRepair(files: 3)
        #expect(try await !store.finishRepair(found: [], missing: [], blocked: [], readAll: true))
        #expect(try await store.count("sync_state WHERE key = 'repair_report'") == 0)
        #expect(try await store.syncState().repair == .reading)
        _ = try await base.repair(device)
        try await base.expectWhole([device])
    }

    /// The report is there before the first request of the first stage, and is
    /// empty.
    @Test func reportBeforeTheListing() async throws {
        let device = try await base.device()
        try await device.addNode()
        _ = try await device.engine.completeCycle()
        let store = device.store
        let requests = Shared(0)
        front.before { _, _ in
            if try await store.syncState().repair != .reading { return }
            requests.change { $0 += 1 }
            #expect(try await store.syncText("repair_report") == "{}")
        }
        try await base.repair(device)
        front.before(nil)
        #expect(requests.value > 2)
    }

    /// The entry was corrected after the request.
    @Test func correctedEntry() async throws {
        let device = try await device(configured: Shared(testRemote))
        try await device.addNode()
        _ = try await device.engine.completeCycle()
        try await base.empty(bucket)
        #expect(try await base.repair(device, otherRemote).changes == 1)
        #expect(try await device.store.syncState().repairRemote == nil)
        try await base.expectWhole([device])
    }

    /// Files can't be listed at first, and the changes go meanwhile.
    @Test func countsAfterAFailedListing() async throws {
        let device = try await base.device()
        try await base.addFile(device, 1)
        try await device.addNode()
        _ = try await device.engine.completeCycle()
        try await base.empty(bucket)
        let failures = Shared(0)
        front.before { request, key in
            if request == .list, key.hasSuffix("/blobs/v1/"),
                failures.change({ $0 += 1; return $0 }) == 1
            { throw Self.lost }
        }
        let report = try await base.repair(device)
        #expect(failures.value > 1)
        #expect(report.changes == 2)
        #expect(report.files == 1)
        #expect(!"\(report)".contains("lacked nothing"))
    }

    /// A file that the user adds while the repair goes on wasn't lacking.
    @Test func countsOnlyWhatWasLacking() async throws {
        let device = try await base.device()
        let hash = try await base.addFile(device, 1)
        _ = try await device.engine.completeCycle()
        try await bucket.delete(base.blobKey(hash))
        try await device.store.requestRepair(of: testRemote)
        _ = await device.engine.cycle(.now)
        #expect(try await device.store.syncState().repair == .sending)
        try await base.addFile(device, 2)
        #expect(try await base.finish(device).files == 1)
    }

    /// The engine starts again in the second stage.
    @Test func newerFormatAfterARestart() async throws {
        let device = try await base.device()
        let hash = try await base.addFile(device, 1)
        _ = try await device.engine.completeCycle()
        try await bucket.delete(base.blobKey(hash))
        try await bucket.put("\(testGraph.hex)/ops/v2/something", .data(Data([1])))
        try await device.store.requestRepair(of: testRemote)
        _ = await device.engine.cycle(.now)
        #expect(try await device.store.syncState().repair == .sending)
        let second = try await base.device(at: try device.copy())
        let report = try await base.finish(second)
        #expect(report.needsUpgrade)
        #expect("\(report)".contains("upgrade-needed"))
    }

    /// A file that was missing here and there is added again, and uploaded before
    /// the repair ends.
    @Test func missingFileThatWasUploaded() async throws {
        let device = try await base.device()
        let gone = try await base.addFile(device, 1), slow = try await base.addFile(device, 2)
        _ = try await device.engine.completeCycle()
        for hash in [gone, slow] { try await bucket.delete(base.blobKey(hash)) }
        unlink(base.file(gone, of: device).path)
        let slowKey = base.blobKey(slow)
        front.before { request, key in
            if request == .put, key == slowKey { throw Self.lost }
        }
        try await device.store.requestRepair(of: testRemote)
        _ = try await device.engine.completeCycle()
        #expect(try await device.store.syncState().repair == .sending)
        try await base.addFile(device, 1)
        _ = try await device.engine.completeCycle()
        #expect(await bucket.object(base.blobKey(gone)) != nil)
        #expect(try await device.store.syncState().repair == .sending)
        front.before(nil)
        #expect(try await base.finish(device).missingFiles == 0)
        #expect(try await device.store.notices() == [])
    }

    /// One change was held back for so long that its next try is far away.
    @Test func endsSoonDespiteAnOldFailure() async throws {
        let device = try await base.device()
        try await device.addNode()
        _ = try await device.engine.completeCycle()
        try await device.addNode()
        try await device.store.run(
            "UPDATE change SET bytes = zeroblob(length) WHERE not_sent = 1")
        // The tries come after 30 seconds, 90, 210 and so on up to 3,810, and then
        // once an hour.
        let start = clock.wall
        while clock.wall - start < 4_000_000 {
            let next = await device.engine.cycle(.due).next
            clock.advance(by: max(.seconds(1), (next ?? clock.now) - clock.now))
        }
        #expect(try await device.store.notices().contains { $0.hasPrefix("upload blocked") })
        _ = await device.engine.cycle(.due)
        try await device.store.requestRepair(of: testRemote)
        let seconds = try await secondsUntilRepaired(device)
        #expect(seconds <= 120)
    }

    /// The bucket refused a file for a while, and works again.
    @Test func endsSoonAfterFailuresOfAFile() async throws {
        let device = try await base.device()
        try await device.addNode()
        _ = try await device.engine.completeCycle()
        front.before { request, key in
            if request == .put, key.contains("/blobs/") { throw Self.lost }
        }
        try await base.addFile(device, 1)
        let start = clock.wall
        while clock.wall - start < 4_000_000 {
            _ = await device.engine.cycle(.due)
            _ = try await device.engine.serveFiles()
            clock.advance(by: .seconds(30))
        }
        front.before(nil)
        try await device.store.requestRepair(of: testRemote)
        let seconds = try await secondsUntilRepaired(device)
        #expect(seconds <= 120)
    }

    /// The connection is lost once, while a change goes that has a segment of its
    /// own. Everything else that is lost this way holds up the end.
    @Test func largeChangeAndALostConnection() async throws {
        let device = try await base.device()
        try await device.store.write {
            for _ in 0..<2 {
                try $0.setData(.inline(Data(count: 3 * 1_024 * 1_024)), of: try $0.createNode())
            }
        }
        #expect(try await device.engine.completeCycle().sent == 1)
        try await base.empty(bucket)
        let puts = Shared(0)
        front.before { request, key in
            if request == .put, key.contains("/ops/"),
                puts.change({ $0 += 1; return $0 }) <= 2
            { throw Self.lost }
        }
        let report = try await base.repair(device)
        front.before(nil)
        #expect(!report.isBlocked)
        #expect(try await device.store.unsentIDs() == [])
    }

    /// As long as the connection is lost, the repair goes on, and so does the rest.
    @Test func largeChangeWithoutAConnection() async throws {
        let device = try await base.device()
        try await device.store.write {
            for _ in 0..<2 {
                try $0.setData(.inline(Data(count: 3 * 1_024 * 1_024)), of: try $0.createNode())
            }
        }
        try await device.addNode()
        _ = try await device.engine.completeCycle()
        try await base.empty(bucket)
        // The large one is tried twice, then the other goes.
        let puts = Shared(0)
        front.before { request, key in
            if request == .put, key.contains("/ops/"), puts.change({ $0 += 1; return $0 }) != 3 {
                throw Self.lost
            }
        }
        try await device.store.requestRepair(of: testRemote)
        for _ in 0..<5 {
            _ = try await device.engine.completeCycle()
            clock.advance(by: .seconds(4_000))
        }
        #expect(try await device.store.syncState().repair == .sending)
        #expect(try await device.store.unsentIDs().count == 1)
        front.before(nil)
        #expect(try await !base.finish(device).isBlocked)
        try await base.expectWhole([device])
    }

    /// Another device uploads during each listing, as one does whose own repair
    /// sends a long log. The first stage doesn't wait until that has ended.
    @Test func endsWhileAnotherDeviceSends() async throws {
        let test = RepairTests(pageSize: 1_000)
        let devices = try await test.twoDevices()
        let writer = try await TestDevice(test.bucket, test.clock, at: try devices[0].copy())
        try await devices[1].store.requestRepair(of: testRemote)
        let store = devices[1].store
        let listings = Shared(0)
        test.front.after { request, key in
            guard request == .list, key.hasSuffix("/ops/v1/"),
                try await store.syncState().repair == .reading,
                listings.change({ $0 += 1; return $0 }) <= 60
            else { return }
            try await writer.addNode()
            _ = try await writer.engine.completeCycle()
        }
        _ = try await test.finish(devices[1])
        test.front.after(nil)
        #expect(listings.value == 2)
    }

    /// Segments that are gone after a listing. Then it doesn't go by that one.
    @Test func listsAgainAfterALoss() async throws {
        let test = RepairTests(pageSize: 1_000)
        let devices = try await test.twoDevices()
        let segments = await test.bucket.keys.filter { $0.contains("/ops/v1/") }
        try await devices[1].store.requestRepair(of: testRemote)
        let listings = Shared(0)
        test.front.after { [bucket = test.bucket] request, key in
            guard request == .list, key.hasSuffix("/ops/v1/") else { return }
            let count = listings.change { $0 += 1; return $0 }
            if count <= 3 { try await bucket.delete(segments[count]) }
        }
        #expect(try await test.finish(devices[1]).changes == 3)
        test.front.after(nil)
        #expect(listings.value == 5)
        try await test.settle(devices)
        try await test.expectWhole(devices)
    }

    /// Something fails right after the transaction that ends the repair, and the
    /// engine goes on. (The hook stands for any error there, such as one of a read
    /// of the database.)
    @Test func failureAfterTheEnd() async throws {
        let device = try await base.device()
        try await device.addNode()
        _ = try await device.engine.completeCycle()
        try await device.store.requestRepair(of: testRemote)
        let store = device.store
        let isThrown = Shared(false)
        let directory = store.directory
        device.didCommit.change {
            $0 = {
                if isThrown.value { return }
                let db = try SQLiteConnection(
                    path: directory.appending(path: LogStore.databaseFileName).path, create: false)
                if try db.row("SELECT 1 FROM sync_state WHERE key = 'repair'") == nil {
                    isThrown.change { $0 = true }
                    throw Stopped()
                }
            }
        }
        for _ in 0..<5 where !isThrown.value {
            _ = try await device.engine.completeCycle()
            clock.advance(by: .seconds(40))
        }
        #expect(isThrown.value)
        for _ in 0..<3 { _ = await device.engine.cycle(.now) }
        let own = base.key(.status(try await store.deviceID()))
        let writes = Shared(0)
        front.before { request, key in
            if request == .put, key == own { writes.change { $0 += 1 } }
        }
        for _ in 0..<5 {
            clock.advance(by: .seconds(1))
            _ = await device.engine.cycle(.due)
        }
        #expect(writes.value == 0)
        #expect(try await store.repairReport()?.finished != nil)
        #expect(try await store.hasListedBlob(testKeys().blobTag(ContentHash(of: Data()))) == nil)
    }
}
