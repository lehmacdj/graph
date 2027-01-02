import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// The look at the old bucket before a graph leaves it, and moving a graph
/// (docs/storage-sync/rebuilding-and-recovery.md, Moving a graph).
@Suite(.removingGraphs) struct LeavingTests {
    var world = World()

    /// Two devices of one graph in the old bucket.
    func pair() async throws -> (a: Machine, b: Machine) {
        let a = try await world.synced(testGraph, oldOptions)
        let b = try await world.joined(testGraph, oldOptions)
        try await a.cycle()
        return (a, b)
    }

    func objects(_ part: String) async -> [String] {
        await world.old.bucket.keys.filter { $0.contains(part) }
    }

    /// Puts a segment there of a device that nobody else knows.
    /// - Parameter version: nil for one that can't be opened.
    func plant(
        _ version: UInt8?, of writer: DeviceID = testDevice(1), positions: ClosedRange<UInt64> = 1...1
    ) async throws {
        guard let version else {
            let name = ObjectName.segment(
                device: writer, positions: positions, tag: TagPrefix(uncheckedBytes: Data(count: 16)))
            return try await put(Data("nonsense".utf8), name)
        }
        let change = CBOR.map([
            0: .unsigned(9), 1: .bytes(writer.bytes), 5: .array([]),
            7: .bytes(Data(repeating: 3, count: 8)),
        ]).encoded()
        var segment = LogSegment.encode(
            graph: testGraph, device: writer, positions: positions, operations: [change])
        if version != 1 { segment[1] = version }
        var tagger = testKeys().segmentTagger
        tagger.update(segment)
        let name = ObjectName.segment(device: writer, positions: positions, tag: tagger.tagPrefix)
        try await put(try testKeys().seal(segment, as: name), name)
    }

    func put(_ object: Data, _ name: ObjectName) async throws {
        try await world.old.bucket.put("\(testGraph.hex)/\(name.path)", .data(object))
    }

    /// Cycles until the repair that a look asked for has ended.
    func finishRepair(_ machine: Machine) async throws {
        for _ in 0..<10 where try await machine.store.syncState().repair != nil {
            try await machine.cycle()
            world.clock.advance(by: .seconds(40))
        }
        #expect(try await machine.store.syncState().repair == nil)
    }

    /// Goes on with a look, without another repair.
    func end(_ look: LastLook, _ machine: Machine) async throws -> LeavingReport {
        for _ in 0..<20 {
            if case .ended(let report) = try await look.advance() { return report }
            _ = try await machine.device()?.engine.serveWants()
        }
        throw Stopped()
    }

    // MARK: The look

    /// It sends what this device has, reads what others have sent, and gets every
    /// file, also those of replaced versions.
    @Test func bringsEverything() async throws {
        let (a, b) = try await pair()
        try await a.addFile(3)
        try await a.cycle()
        try await b.addNode()
        #expect(try await b.heldFiles() == [])
        let report = try await b.look()
        #expect(report.isComplete)
        #expect(report.otherDevices.count == 1)
        for part in ["everything", testRemote.bucket, "other devices (\(report.otherDevices[0]))"] {
            #expect("\(report)".contains(part))
        }
        #expect(try await b.heldFiles() == a.files())
        #expect(try await a.files().count == 3)
        #expect(try await b.store.changeIDs().isSuperset(of: a.store.changeIDs()))
        #expect(try await b.store.unsentIDs() == [])
        #expect(try await b.store.wants() == [])
        // Nothing has to be fetched the next time.
        let gets = world.old.gets.filter { $0.key.contains("/blobs/") }
        #expect(try await b.look() == report)
        #expect(world.old.gets.filter { $0.key.contains("/blobs/") } == gets)
        try await retire(a)
        #expect(try await b.look().otherDevices == [])
        // A local graph has nothing to leave.
        let local = try await world.local()
        await #expect(throws: LogStoreError.notSynced) { try await LastLook.begin(local.store, configured: nil) }
    }

    /// Everything that may be lost is said, and nothing else.
    @Test(arguments: [
        "missing change", "junk segment", "newer format", "newer segment", "waiting change",
        "damaged change", "missing file", "damaged file here", "damaged file there",
        "unreadable file",
    ]) func losses(kind: String) async throws {
        let (a, b) = try await pair()
        let files = try await a.files().sorted()
        func file(_ hash: ContentHash) -> URL { a.store.blobs.url(for: hash) }
        func blob(_ hash: ContentHash) -> String {
            "\(testGraph.hex)/\(ObjectName.blob(testKeys().blobTag(hash)).path)"
        }
        var expected = LeavingReport()
        var part = ""
        switch kind {
        case "missing change":
            // B wrote two, and only the second is left anywhere.
            try await b.addNode()
            try await b.cycle()
            let own = try await b.store.deviceID()
            for key in await objects("/ops/") where key.contains(own.hex) {
                try await world.old.bucket.delete(key)
            }
            try await b.addNode()
            try await b.cycle()
            (expected.missingChanges, part) = (1, "1 change")
        case "junk segment":
            try await plant(nil)
            (expected.unusable.invalid, part) = (["one"], "(invalid-segment)")
        case "newer format":
            try await world.old.bucket.put("\(testGraph.hex)/ops/v2/x", .data(Data([1])))
            (expected.unusable.newer, part) = (["one"], "newer version")
        case "newer segment":
            try await plant(2)
            (expected.unusable.newer, part) = (["one"], "newer version")
        case "waiting change":
            try await plant(1)
            (expected.hasWaitingChanges, part) = (true, "wait for an update")
        case "damaged change":
            try await a.store.run("UPDATE change SET bytes = zeroblob(length) WHERE n = 1")
            (expected.damagedChanges, part) = (1, "(damaged-change)")
        case "missing file":
            unlink(file(files[0]).path)
            try await world.old.bucket.delete(blob(files[0]))
            (expected.files, part) = ([files[0]: ""], "(blob-not-in-remote)")
        case "damaged file here":
            // The bucket has a good one.
            try Data([1]).write(to: file(files[0]))
        case "damaged file there":
            unlink(file(files[0]).path)
            try await world.old.bucket.put(blob(files[0]), .data(Data("nonsense".utf8)))
            (expected.files, part) = ([files[0]: ""], "(blob-damaged)")
        default:
            chmod(file(files[0]).path, 0)
            (expected.files, part) = ([files[0]: ""], "errno 13")
        }
        let report = try await a.look()
        chmod(file(files[0]).path, 0o644)
        #expect(report.unfinished == nil)
        #expect(report.missingChanges == expected.missingChanges)
        #expect(report.unreadableSegments == expected.unreadableSegments)
        #expect(report.needsUpgrade == expected.needsUpgrade)
        #expect(report.hasWaitingChanges == expected.hasWaitingChanges)
        #expect(report.damagedChanges == expected.damagedChanges)
        #expect(Set(report.files.keys) == Set(expected.files.keys))
        #expect(report.isComplete == (kind == "damaged file here"))
        #expect("\(report)".contains(part) || part.isEmpty, "\(report)")
        #expect(try await !a.store.hasChanged(since: report))
        if kind == "damaged file here" { #expect(try a.store.blobs.isIntact(files[0])) }
    }

    /// The user can go on without the bucket, and learns what is missing here.
    @Test(arguments: ["offline", "retired", "no entry", "other entry", "no remote", "no key"])
    func outOfReach(reason: String) async throws {
        let (a, original) = try await pair()
        var b = original
        try await b.addNode()
        var code = "NSURLErrorDomain"
        switch reason {
        case "offline":
            world.old.before { _, _ in throw InMemoryObjectStore.Fault(.list).error }
        case "retired":
            try await retire(b)
            try await b.cycle()
            code = "device-retired"
        case "no entry":
            b = try b.copied()
            code = "(not-configured)"
        case "other entry":
            b = try b.copied(ConfiguredGraph(testGraph, remote: newOptions))
            code = "remote-changed"
        case "no remote":
            try await b.store.run("DELETE FROM sync_state WHERE key = 'remote'")
            code = "no-remote"
        default:
            await world.keys.set(nil, graph: testGraph, id: testKeys().id)
            await b.stopEngine()
            code = "key-needed"
        }
        let report = try await b.look()
        #expect(report.unfinished?.contains(code) == true)
        #expect(!report.isComplete)
        // The ways out as the user can run them, and as the app has them.
        let ways = [
            "no entry": ("with `ge sync add \(b.store.directory.path)`, and", "“Enable sync”"),
            "other entry": (
                "with `ge sync add \(b.store.directory.path) --endpoint \(testRemote.endpoint) ",
                "“Change the storage”"),
        ]
        if let (command, name) = ways[reason] {
            let app = SyncAdvice.app.adapted("\(report)", of: b.store.directory)
            #expect("\(report)".contains(command), "\(report)")
            #expect(app.contains("first, cancel, sync the graph there with \(name) in the"), "\(app)")
        }
        #expect(Set(report.files.keys) == (try await a.files()))
        #expect("\(report)".contains("old-bucket-unread"))
        #expect("\(report)".contains("blob-missing"))
        #expect(report.otherDevices.count == 1)
        #expect(await world.new.bucket.requestCounts == [:])
    }

    /// The engine finds out while the user waits.
    @Test func retiredDuringTheLook() async throws {
        let (_, b) = try await pair()
        let look = try await LastLook.begin(b.store, configured: testPlace)
        #expect(try await look.advance() == .waiting(problem: nil))
        try await retire(b)
        try await b.cycle()
        guard case .ended(let report) = try await look.advance() else {
            Issue.record("It waits for an engine that has stopped")
            return
        }
        #expect(report.unfinished?.contains("device-retired") == true)
    }

    func retire(_ machine: Machine) async throws {
        let remote = RemoteGraph(store: world.old.bucket, prefix: "", keys: testKeys())
        let id = try await machine.store.deviceID()
        guard case .found(let version) = try await remote.status(of: id),
            case .valid(var status) = version.content
        else { throw Stopped() }
        status.retired = .init(wall: world.clock.wall, by: testDevice(1))
        _ = try await remote.write(status, over: version.etag)
    }

    /// While the look downloads files, a change arrives that names one which its
    /// device holds back. Nobody else has that one.
    @Test func changeNamedDuringTheLook() async throws {
        let (a, b) = try await pair()
        let look = try await LastLook.begin(b.store, configured: testPlace)
        try await finishRepair(b)
        let before = try await a.files()
        try await a.addFile(5)
        let file = try #require(try await a.files().subtracting(before).first)
        let path = a.store.blobs.url(for: file).path
        chmod(path, 0)
        defer { chmod(path, 0o644) }
        try await a.addNode()
        for machine in [a, b] { try await machine.cycle() }
        #expect(try await b.store.missingIDs().count == 1)
        let report = try await end(look, b)
        #expect(!report.isComplete, "\(report)")
        #expect(report.missingChanges == 1)
        #expect(try await !b.store.hasChanged(since: report))
        // Another one after the look.
        try await a.addFile(6)
        let other = try #require(try await a.files().subtracting(before.union([file])).first)
        let otherPath = a.store.blobs.url(for: other).path
        chmod(otherPath, 0)
        defer { chmod(otherPath, 0o644) }
        try await a.addNode()
        for machine in [a, b] { try await machine.cycle() }
        #expect(try await b.store.missingIDs().count == 2)
        #expect(try await b.store.hasChanged(since: report))
    }

    /// Files of changes that arrive while the look downloads others come along too,
    /// also if the change was named before and so has an old number.
    @Test(arguments: [false, true]) func fileThatIsNamedDuringTheLook(wasNamed: Bool) async throws {
        let (a, b) = try await pair()
        try await a.addFile(5)
        try await a.cycle()
        let key = try #require(await objects("/ops/").last)
        let segment = try #require(await world.old.bucket.object(key))
        if wasNamed { try await world.old.bucket.delete(key) }
        try await a.addNode()
        for machine in [a, b] { try await machine.cycle() }
        try await b.addNode()
        let look = try await LastLook.begin(b.store, configured: testPlace)
        try await finishRepair(b)
        #expect(try await look.advance() == .waiting(problem: nil))
        if wasNamed {
            try await world.old.bucket.put(key, .data(segment))
        } else {
            try await a.addFile(6)
            try await a.cycle()
        }
        world.clock.advance(by: .seconds(86_400))
        try await b.cycle()
        let report = try await end(look, b)
        #expect(report.isComplete, "\(report)")
        #expect(try await b.heldFiles() == a.files())
        #expect(try await !b.store.hasChanged(since: report))
    }

    /// The user has dismissed the notice, but what it said is still so.
    @Test(arguments: [true, false], [true, false])
    func dismissedNotice(isNewer: Bool, isDuringTheLook: Bool) async throws {
        let (a, _) = try await pair()
        try await plant(isNewer ? 2 : nil)
        if !isDuringTheLook { #expect(try await !a.look().isComplete) }
        let look = try await LastLook.begin(a.store, configured: testPlace)
        if isDuringTheLook { try await finishRepair(a) }
        for kind in [NoticeKind.upgradeNeeded, .invalidSegment] {
            try await a.store.setNotices(kind, [])
        }
        try await finishRepair(a)
        let report = try await end(look, a)
        #expect(report.needsUpgrade == isNewer)
        #expect(report.unreadableSegments == (isNewer ? 0 : 1))
        #expect(!report.isComplete, "\(report)")
    }

    /// Something that can't be used turns up while the user decides.
    @Test(arguments: ["junk segment", "newer segment", "newer format", "newer status"])
    func unusableAfterTheLook(kind: String) async throws {
        let (a, b) = try await pair()
        let plan = try await b.recovery.planMove(to: newOptions, in: world.new)
        let report = try await b.look()
        #expect(report.isComplete)
        switch kind {
        case "junk segment": try await plant(nil)
        case "newer segment": try await plant(2)
        case "newer format":
            try await world.old.bucket.put("\(testGraph.hex)/ops/v2/x", .data(Data([1])))
        default:
            let name = ObjectName.status(try await a.store.deviceID())
            try await put(try testKeys().seal(Data([0x82, 0x02, 0xff]), as: name), name)
        }
        if kind != "newer status" { world.clock.advance(by: .seconds(86_400)) }
        for _ in 0..<2 { try await b.cycle() }
        for kind in [NoticeKind.upgradeNeeded, .invalidSegment] {
            try await b.store.setNotices(kind, [])
        }
        await #expect(throws: LogStoreError.lookAgain) {
            try await b.recovery.carryOut(plan, after: report)
        }
        #expect(await b.entry == ConfiguredGraph(testGraph, remote: oldOptions))
        let again = try await b.look()
        #expect(!again.isComplete)
        try await b.recovery.carryOut(plan, after: again)
        // It was about the old bucket.
        _ = try await b.device()
        #expect(try await b.store.unusable() == UnusableObjects())
        try await b.cycle()
        #expect(try await b.hasLeft())
    }

    /// The same between two complete listings, in place of a segment that a status
    /// has announced.
    @Test(arguments: [false, true]) func unusableBetweenListings(isNewer: Bool) async throws {
        let (a, b) = try await pair()
        let report = try await b.look()
        let listing = try await b.store.syncState().lastListing
        try await a.addNode()
        try await a.cycle()
        let key = try #require(await objects("/ops/").last)
        guard
            case .segment(let device, let positions, _)? = ObjectName(
                path: String(key.dropFirst(testGraph.hex.count + 1)))
        else { throw Stopped() }
        #expect(try await device == a.store.deviceID())
        try await world.old.bucket.delete(key)
        try await plant(isNewer ? 2 : nil, of: device, positions: positions)
        // It is fetched twice before it counts as unreadable.
        for _ in 0..<3 {
            try await b.cycle()
            world.clock.advance(by: .seconds(40))
        }
        #expect(try await b.store.syncState().lastListing == listing)
        let unusable = try await b.store.unusable()
        #expect((isNewer ? unusable.newer : unusable.invalid).count == 1)
        #expect(try await b.store.hasChanged(since: report))
    }

    /// Only 1,000 are recorded, so there can be more.
    @Test(arguments: [(998, "999 objects in"), (999, "At least 1,000 objects in"),
        (1_000, "At least 1,000 objects in")])
    func manyUnusable(before: Int, text: String) async throws {
        let (a, _) = try await pair()
        try await a.store.setUnusable(
            UnusableObjects(invalid: Set((0..<before).map { "ops/v1/\($0)" })))
        try await a.store.addUnusable(
            RemoteSegment(
                device: testDevice(1), positions: 1...1, tag: TagPrefix(uncheckedBytes: Data(count: 16)),
                size: 1),
            isNewer: false)
        let report = try await LastLook.begin(a.store, configured: testPlace).giveUp("(test)")
        #expect(report.unreadableSegments == min(before + 1, 1_000))
        #expect("\(report)".split(separator: "\n").contains { $0.hasPrefix(text) }, "\(report)")
    }

    /// The engine tries again after a lost connection, and so the look goes on.
    @Test(arguments: [false, true]) func failedDownload(isLasting: Bool) async throws {
        let (a, b) = try await pair()
        let left = Shared(isLasting ? Int.max : 3)
        world.old.before { request, key in
            if request == .get, key.contains("/blobs/"), left.change({ $0 -= 1; return $0 }) >= 0 {
                throw InMemoryObjectStore.Fault(.get).error
            }
        }
        let report = try await b.look()
        if isLasting {
            #expect(report.unfinished?.contains("NSURLErrorDomain") == true)
            #expect(Set(report.files.keys) == (try await a.files()))
            #expect(report.files.values.allSatisfy { $0.contains("NSURLErrorDomain") })
        } else {
            #expect(report.isComplete, "\(report)")
            #expect(try await b.heldFiles() == a.files())
        }
    }

    /// A large file arrives in pieces, which the database doesn't show, while
    /// something else is wrong.
    @Test(.timeLimit(.forHangs)) func largeDownload() async throws {
        let (_, b) = try await pair()
        // It has the lock, and doesn't run.
        _ = try await b.device()
        try await b.store.setLastErrors(["something else (test)"])
        // The listing isn't progress any more then.
        world.clock.advance(by: .seconds(60))
        let piece = b.store.blobs.root.appending(path: ".tmp-test")
        try Data([1]).write(to: piece)
        try FileManager.default.setAttributes(
            [.modificationDate: Date.distantFuture], ofItemAtPath: piece.path)
        let look = try await LastLook.begin(b.store, configured: testPlace)
        let hasEnded = Shared(false)
        async let report = {
            let report = try await look.run(patience: .milliseconds(50))
            hasEnded.change { $0 = true }
            return report
        }()
        try await Task.sleep(for: .seconds(1))
        #expect(!hasEnded.value)
        unlink(piece.path)
        #expect(try await report.unfinished == "something else (test)")
    }

    // MARK: A first sync that hasn't ended

    /// A graph whose engine created the directory in the old bucket, without having
    /// got the answer.
    func createdWithoutAnswer() async throws -> Machine {
        let source = try await world.local()
        try await source.add(to: oldOptions)
        world.old.after { request, _ in
            if request == .put { throw InMemoryObjectStore.Fault(.put).error }
        }
        world.old.before { request, _ in
            if request == .get { throw InMemoryObjectStore.Fault(.get).error }
        }
        let cycle = try await source.cycle()
        #expect(cycle?.error?.contains("graph-already-exists") == false)
        world.old.after(nil)
        world.old.before(nil)
        #expect(try await source.store.syncState().isFirstSyncPending)
        #expect(await world.old.bucket.keys.count == 1)
        return source
    }

    /// Another device has joined meanwhile and written something. The look waits for
    /// the check, and brings it.
    @Test func unfinishedFirstSync() async throws {
        let source = try await createdWithoutAnswer()
        let other = try await world.joined(testGraph, oldOptions)
        try await other.addNode()
        try await other.cycle()
        #expect(try await other.store.unsentIDs() == [])
        let plan = try await source.recovery.planMove(to: newOptions, in: world.new)
        #expect(plan.needsLook)
        await #expect(throws: RecoveryError.notLooked) {
            try await source.recovery.carryOut(plan)
        }
        let report = try await source.look()
        #expect(report.isComplete, "\(report)")
        try await source.recovery.carryOut(plan, after: report)
        try await source.cycle()
        #expect(try await source.hasLeft())
        #expect(
            try await source.store.changeIDs().isSuperset(of: other.store.changeIDs()))
    }

    /// The bucket was mistyped, so the check can't end, and the user goes on.
    @Test func firstSyncThatCannotEnd() async throws {
        world.old.before { _, _ in throw InMemoryObjectStore.Fault(.list).error }
        let source = try await world.local()
        try await source.add(to: oldOptions)
        let changes = try await source.store.changeIDs()
        let report = try #require(try await source.leave(into: nil))
        #expect(report.unfinished?.contains("NSURLErrorDomain") == true)
        #expect(await world.old.bucket.keys == [])
        try await world.expectWhole(
            [source], in: testGraph, holding: changes, files: try await source.files())
    }

    /// What comes after the look counts only if it lacks something.
    @Test func changesAfterTheLook() async throws {
        let (a, b) = try await pair()
        let report = try await b.look()
        try await b.addFile(5)
        try await a.addNode()
        for machine in [a, b] { try await machine.cycle() }
        #expect(try await !b.store.hasChanged(since: report))
        let damaged = try b.copied()
        try await damaged.store.run(
            "UPDATE change SET bytes = zeroblob(length) WHERE n = (SELECT max(n) FROM change)")
        #expect(try await damaged.store.hasChanged(since: report))
        try await a.addFile(6)
        for machine in [a, b] { try await machine.cycle() }
        #expect(try await b.store.hasChanged(since: report))
        #expect(try await !b.store.hasChanged(since: b.look()))
    }

    /// A change that was missing arrives after the look, and names a file.
    @Test func lateChange() async throws {
        let (a, b) = try await pair()
        try await a.addFile(5)
        try await a.cycle()
        let key = try #require(await objects("/ops/").last)
        let segment = try #require(await world.old.bucket.object(key))
        try await world.old.bucket.delete(key)
        try await a.addNode()
        try await a.cycle()
        let report = try await b.look()
        #expect(report.missingChanges == 1)
        try await world.old.bucket.put(key, .data(segment))
        world.clock.advance(by: .seconds(86_400))
        try await b.cycle()
        #expect(try await b.store.missingIDs() == [])
        #expect(try await b.store.hasChanged(since: report))
    }

    /// The user agreed to leave another bucket than the one that the graph syncs with now.
    @Test func moveBetweenPlanAndStep() async throws {
        let (_, b) = try await pair()
        let plan = try await b.recovery.planMove(to: newOptions, in: world.new)
        let report = try await b.look()
        try await b.store.move(to: otherRemote)
        await #expect(throws: RecoveryError.placeChanged(b.store.directory)) {
            try await b.recovery.carryOut(plan, after: report)
        }
        #expect(await b.entry == ConfiguredGraph(testGraph, remote: oldOptions))
    }

    @Test func graphChangesDuringTheLook() async throws {
        let (_, b) = try await pair()
        let look = try await LastLook.begin(b.store, configured: testPlace)
        try await b.store.move(to: otherRemote)
        await #expect(throws: LogStoreError.lookAgain) { try await look.advance() }
    }

    /// With an engine that runs by itself, and without one.
    @Test(.timeLimit(.forHangs)) func runs() async throws {
        let (a, b) = try await pair()
        let device = try #require(try await b.device())
        let engine = Task { await device.engine.run() }
        // Beside many other tests, the engine can take long.
        #expect(try await LastLook.begin(b.store, configured: testPlace).run(patience: .seconds(280)).isComplete)
        #expect(try await b.heldFiles() == a.files())

        world.old.before { _, _ in throw InMemoryObjectStore.Fault(.list).error }
        let problems = Shared<[String?]>([])
        let changes = await b.store.changes()
        let look = try await LastLook.begin(b.store, configured: testPlace)
        for await _ in changes where try await b.store.syncState().lastError != nil { break }
        let offline = try await look.run(patience: .milliseconds(200)) { problem in
            problems.change { $0.append(problem) }
        }
        #expect(offline.unfinished?.contains("NSURLErrorDomain") == true)
        #expect(problems.value.last??.contains("NSURLErrorDomain") == true)
        world.old.before(nil)
        await device.engine.stop()
        await engine.value

        let alone = try b.copied()
        let report = try await LastLook.begin(alone.store, configured: testPlace).run()
        #expect(report.unfinished?.hasPrefix("Sync isn't running, ") == true)
        #expect(report.unfinished?.contains("sync-service-not-running") == true)
        // It can't tell why.
        #expect(report.unfinished?.contains("paused or not configured") == true)
        #expect(report.files.isEmpty)
    }

    // MARK: Moving

    /// One device after the other. Edits go on all the time.
    @Test func moves() async throws {
        let (a, b) = try await pair()
        try await b.addFile(7)
        try await b.cycle()
        let ids = [try await a.store.deviceID(), try await b.store.deviceID()]
        let report = try #require(try await a.leave(into: nil))
        #expect(report.isComplete)
        #expect(await a.entry == ConfiguredGraph(testGraph, remote: newOptions))
        let old = await world.old.bucket.objects()
        try await a.addNode()
        try await a.cycle()
        // The other one is late, and still writes to the old bucket.
        try await b.addFile(8)
        #expect(await world.old.bucket.objects() == old)
        try await b.cycle()
        try await b.leave(into: nil)
        try await b.addNode()
        #expect(try await [a.store.deviceID(), b.store.deviceID()] == ids)
        let changes = try await a.store.changeIDs().union(b.store.changeIDs())
        try await world.expectWhole(
            [a, b], in: testGraph, holding: changes,
            files: try await a.files().union(b.files()))
    }

    /// In the new bucket, a retired device or an id that was given up would show for ever, and
    /// someone could wait for its edits. Its changes come along.
    @Test func retiredDevicesStayBehind() async throws {
        let (a, b) = try await pair()
        let retired = try await world.joined(testGraph, oldOptions)
        for machine in [retired, b] {
            try await machine.addFile(7)
            try await machine.cycle()
        }
        let gone = [try await retired.id(), try await b.id()]
        try await world.settle([a, b])
        try await a.perform(.retire(gone[0]))
        try await b.perform(.rejoin)
        try await world.settle([a, b])
        let ids: Set = [try await a.id(), try await b.id()]
        #expect(ids.isDisjoint(with: gone))
        #expect(Set(try await a.store.devices().map(\.device)).isSuperset(of: gone))
        let changes = try await a.store.changeIDs().union(retired.store.changeIDs())
        let files = try await a.files().union(retired.files())

        for machine in [a, b] { try await machine.leave(into: nil) }
        try await world.settle([a, b])
        let remote = RemoteGraph(store: world.new.bucket, prefix: "", keys: testKeys())
        guard case .found(let version) = try await remote.directory(),
            case .valid(let directory) = version.content
        else { throw Stopped() }
        #expect(directory.devices == ids)
        for id in gone {
            #expect(try await remote.status(of: id) == .absent)
            for machine in [a, b] {
                #expect(try await machine.store.label(of: id) == String(id.hex.prefix(6)))
            }
        }
        for machine in [a, b] {
            #expect(Set(try await machine.store.devices().map(\.device)) == ids)
        }
        try await world.expectWhole([a, b], in: testGraph, holding: changes, files: files)
    }

    /// Nothing changes, neither here nor in a bucket.
    @Test func refusedMoves() async throws {
        let (a, b) = try await pair()
        func expectRefusal(
            _ machine: Machine, _ code: String, _ location: SourceLocation = #_sourceLocation,
            _ body: () async throws -> Void
        ) async throws {
            let settings = try await machine.store.settings()
            let entry = await machine.entry
            await #expect(sourceLocation: location) { try await body() } throws: {
                "\($0)".contains("(\(code)")
            }
            #expect(try await machine.store.settings() == settings, sourceLocation: location)
            #expect(await machine.entry == entry, sourceLocation: location)
        }
        func plan(_ machine: Machine, to remote: RemoteOptions = newOptions) async throws {
            _ = try await machine.recovery.planMove(to: remote, in: world.bucket(remote.remote))
        }
        try await expectRefusal(a, "already-that-graph") { try await plan(a, to: oldOptions) }
        let local = try await world.local()
        try await expectRefusal(local, "not-synced") { try await plan(local) }
        let paused = try b.copied(ConfiguredGraph(testGraph, remote: oldOptions, pausedSince: .distantPast))
        try await expectRefusal(paused, "graph-paused") { try await plan(paused) }
        let busy = try b.copied()
        try await busy.store.run("INSERT INTO meta VALUES ('maintenance', 'rebuilding')")
        try await expectRefusal(busy, "graph-in-maintenance") { try await plan(busy) }

        let ready = try await b.recovery.planMove(to: newOptions, in: world.new)
        try await expectRefusal(b, "old-bucket-unread") { try await b.recovery.carryOut(ready) }
        // Others write while the user decides.
        let report = try await b.look()
        try await a.addFile(9)
        for machine in [a, b] { try await machine.cycle() }
        try await expectRefusal(b, "look-again") {
            try await b.recovery.carryOut(ready, after: report)
        }
        try await retire(b)
        try await b.cycle()
        try await expectRefusal(b, "device-retired") { try await plan(b) }
        #expect(await world.new.bucket.keys == [])
        // The source goes on as before.
        try await a.addNode()
        #expect(try await a.cycle()?.sent == 1)
    }

    /// The engine couldn't list there. The user learns that before anything begins.
    @Test func targetThatCannotBeListed() async throws {
        let (_, b) = try await pair()
        let (settings, entry) = (try await b.store.settings(), await b.entry)
        world.new.before { request, _ in
            guard request == .list else { return }
            throw ObjectStoreError.http(
                status: 403, code: "AccessDenied", message: nil, request: "GET")
        }
        await #expect { try await b.leave(into: nil) } throws: { "\($0)".contains("AccessDenied") }
        #expect(try await b.store.settings() == settings)
        #expect(try await b.store.syncState().repair == nil)
        #expect(await b.entry == entry)
        #expect(await world.new.bucket.keys == [])
    }

    /// The request is refused. Then nothing has changed.
    @Test(arguments: ["retired", "maintenance"])
    func refusedRequest(reason: String) async throws {
        let (_, b) = try await pair()
        let plan = try await b.recovery.planMove(to: newOptions, in: world.new)
        let report = try await b.look()
        if reason == "retired" {
            try await retire(b)
            try await b.cycle()
        } else {
            try await b.store.run("INSERT INTO meta VALUES ('maintenance', 'rebuilding')")
        }
        await #expect(throws: (any Error).self) {
            try await b.recovery.carryOut(plan, after: report)
        }
        #expect(await b.entry == ConfiguredGraph(testGraph, remote: oldOptions))
    }

    /// The sync service hasn't run since the move. Nothing else begins, and nothing
    /// calls the move off.
    @Test func moveThatNoEngineHasBegun() async throws {
        let (a, _) = try await pair()
        try await a.ask(into: nil)
        let (settings, entry) = (try await a.store.settings(), await a.entry)
        for body in [
            { _ = try await a.recovery.planMove(to: oldOptions, in: a.world.old) },
            { _ = try await a.planMerge() },
        ] as [@Sendable () async throws -> Void] {
            await #expect { try await body() } throws: {
                "\($0)".contains("a move of this graph from") && "\($0)".contains("(move-pending)")
            }
        }
        #expect(try await a.store.settings() == settings)
        #expect(await a.entry == entry)
        #expect(try await a.cycle()?.state == .syncing)
        #expect(try await a.hasLeft())
        // Now it can go back.
        _ = try await a.recovery.planMove(to: oldOptions, in: world.old)
    }

    /// The request can't be written. Nothing has happened then, and the user begins again.
    @Test func entryStaysBehind() async throws {
        let (a, _) = try await pair()
        let plan = try await a.recovery.planMove(to: newOptions, in: world.new)
        let report = try await a.look()
        let settings = try await a.store.settings()
        await a.failWrites(to: newOptions)
        await #expect(throws: POSIXError.self) {
            try await a.recovery.carryOut(plan, after: report)
        }
        #expect(await a.entry == ConfiguredGraph(testGraph, remote: oldOptions))
        #expect(try await a.store.settings() == settings)
        #expect(try await a.cycle()?.state == .syncing)
        #expect(await world.new.bucket.keys == [])
        await a.failWrites(to: nil)
        try await a.leave(into: nil)
        try await a.cycle()
        #expect(try await a.hasLeft())
    }

    /// The mark can't be removed. The user has to learn that the graph doesn't sync, and
    /// whether it has moved.
    @Test(arguments: [false, true]) func resumeFails(isDone: Bool) async throws {
        let (_, b) = try await pair()
        let entry = StuckEntry()
        var recovery = GraphRecovery(b.store, entry: entry)
        recovery.patience = .milliseconds(50)
        let plan = try await recovery.planMove(to: newOptions, in: world.new)
        let report = try await b.look()
        // Otherwise it keeps the lock.
        if isDone { await b.stopEngine() }
        await #expect {
            try await recovery.carryOut(plan, after: report)
        } throws: { error in
            let text = "\(error)"
            return text.contains("ge sync resume") && text.contains("still doesn't sync")
                && text.contains("errno 28") && text.contains("sync-service-busy") != isDone
                && text.contains("The move is asked for") == isDone
        }
        #expect(await entry.read()?.remote == (isDone ? newOptions : oldOptions))
        #expect(await entry.read()?.recoveries.map(\.kind) == [.move])
        #expect(await entry.read()?.isPaused == false)
    }

    /// A stop after every request, transaction and write of the entry. The user
    /// resumes the graph, and moves it again if it is where it was.
    @Test func stopsAnywhere() async throws {
        var step = 0
        var isDone = false
        while !isDone {
            let test = LeavingTests()
            let world = test.world
            var (a, b) = try await test.pair()
            try await b.addFile(7)
            try await b.cycle()
            try await a.addNode()
            let stop = world.stop(after: step)
            _ = try? await a.leave(into: nil)
            for _ in 0..<2 { _ = try? await a.cycle() }
            isDone = stop.events.value <= step
            stop.isOn.change { $0 = false }

            a = try await a.restarted()
            try await a.recovery.resume()
            #expect(await a.entry?.isStopped == false)
            try await a.addFile(8)
            _ = try await a.device()
            #expect(await a.entry?.origin == nil)
            if await a.entry?.remote == oldOptions {
                #expect(await world.new.bucket.keys == [])
                try await a.leave(into: nil)
            }
            try await b.leave(into: nil)
            try await world.expectWhole(
                [a, b], in: testGraph,
                holding: try await a.store.changeIDs().union(b.store.changeIDs()),
                files: try await a.files().union(b.files()))
            step += World.stepsPerStop
        }
        #expect(step > 60, "\(step)")
    }
}

private struct DiskFull: Error, CustomStringConvertible {
    var description: String { "The disk is full (errno 28)" }
}

/// Can be stopped, and not resumed.
private actor StuckEntry: GraphEntry {
    private var entry = ConfiguredGraph(testGraph, remote: oldOptions)

    func read() -> ConfiguredGraph? { entry }

    func change<T: Sendable>(
        _ body: @Sendable (inout ConfiguredGraph?) async throws -> T
    ) async throws -> T {
        var new = Optional(entry)
        let result = try await body(&new)
        guard let new, new.isStopped else { throw DiskFull() }
        entry = new
        return result
    }

    func flush() {}
}

extension LogStore {
    fileprivate func unusable() throws -> UnusableObjects { try tables.unusableObjects() }

    fileprivate func setUnusable(_ objects: UnusableObjects) async throws {
        try await transaction(by: .engine) { try tables.setUnusableObjects(objects) }
    }
}
