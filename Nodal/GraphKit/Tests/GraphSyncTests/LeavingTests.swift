import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// The look at the old bucket before a graph leaves it, and moving a graph
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Moving a graph).
@Suite struct LeavingTests {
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
        await #expect(throws: LogStoreError.notSynced) { try await LastLook.begin(local.store) }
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
        /// A segment of a device that nobody else knows.
        func plant(_ version: UInt64) async throws {
            let writer = testDevice(1)
            let change = CBOR.map([
                0: .unsigned(9), 1: .bytes(writer.bytes), 5: .array([]),
                7: .bytes(Data(repeating: 3, count: 8)),
            ]).encoded()
            var segment = LogSegment.encode(
                graph: testGraph, device: writer, positions: 1...1, operations: [change])
            if version != 1 { segment[1] = UInt8(version) }
            var tagger = testKeys().segmentTagger
            tagger.update(segment)
            let name = ObjectName.segment(device: writer, positions: 1...1, tag: tagger.tagPrefix)
            try await world.old.bucket.put(
                "\(testGraph.hex)/\(name.path)", .data(try testKeys().seal(segment, as: name)))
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
            let name = ObjectName.segment(
                device: testDevice(1), positions: 1...1, tag: TagPrefix(uncheckedBytes: Data(count: 16)))
            try await world.old.bucket.put(
                "\(testGraph.hex)/\(name.path)", .data(Data("nonsense".utf8)))
            (expected.unreadableSegments, part) = (1, "(invalid-segment)")
        case "newer format":
            try await world.old.bucket.put("\(testGraph.hex)/ops/v2/x", .data(Data([1])))
            (expected.needsUpgrade, part) = (true, "newer version")
        case "newer segment":
            try await plant(2)
            (expected.needsUpgrade, part) = (true, "newer version")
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
    @Test(arguments: ["offline", "retired", "no engine", "other entry", "no remote", "no key"])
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
        case "no engine":
            b = try b.copied()
            code = "(test)"
        case "other entry":
            b = try b.copied(ConfiguredGraph(remote: newOptions))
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
        #expect(Set(report.files.keys) == (try await a.files()))
        #expect("\(report)".contains("old-bucket-unread"))
        #expect("\(report)".contains("blob-missing"))
        #expect(report.otherDevices.count == 1)
        #expect(await world.new.bucket.requestCounts == [:])
    }

    /// The engine finds out while the user waits.
    @Test func retiredDuringTheLook() async throws {
        let (_, b) = try await pair()
        let look = try await LastLook.begin(b.store)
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

    /// The user is asked once more if the graph became another one meanwhile.
    @Test func moveBetweenPlanAndStep() async throws {
        let (_, b) = try await pair()
        let plan = try await b.recovery.planMove(to: newOptions, in: world.new)
        let report = try await b.look()
        try await b.store.requestRepair(of: otherRemote)
        try await b.store.moveToRequestedRemote(otherRemote)
        await #expect(throws: LogStoreError.lookAgain) {
            try await b.recovery.carryOut(plan, after: report)
        }
        #expect(await b.entry == ConfiguredGraph(remote: oldOptions))
    }

    @Test func graphChangesDuringTheLook() async throws {
        let (_, b) = try await pair()
        let look = try await LastLook.begin(b.store)
        try await b.store.requestRepair(of: otherRemote)
        try await b.store.moveToRequestedRemote(otherRemote)
        await #expect(throws: LogStoreError.lookAgain) { try await look.advance() }
    }

    /// With an engine that runs by itself, and without one.
    @Test(.timeLimit(.minutes(5))) func runs() async throws {
        let (a, b) = try await pair()
        let device = try #require(try await b.device())
        let engine = Task { await device.engine.run() }
        #expect(try await LastLook.begin(b.store).run().isComplete)
        #expect(try await b.heldFiles() == a.files())

        world.old.before { _, _ in throw InMemoryObjectStore.Fault(.list).error }
        let problems = Shared<[String?]>([])
        let offline = try await LastLook.begin(b.store).run(patience: .milliseconds(200)) { problem in
            problems.change { $0.append(problem) }
        }
        #expect(offline.unfinished?.contains("NSURLErrorDomain") == true)
        #expect(problems.value.last??.contains("NSURLErrorDomain") == true)
        world.old.before(nil)
        await device.engine.stop()
        await engine.value

        let alone = try b.copied()
        let report = try await LastLook.begin(alone.store).run()
        #expect(report.unfinished?.contains("sync-service-not-running") == true)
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
        #expect(await a.entry == ConfiguredGraph(remote: newOptions))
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
        let paused = try b.copied(ConfiguredGraph(remote: oldOptions, pausedSince: .distantPast))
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
            #expect(await a.entry?.isPaused == false)
            try await a.addFile(8)
            if await a.entry?.remote == oldOptions {
                #expect(await world.new.bucket.keys == [])
                try await a.leave(into: nil)
            } else if try await !a.hasLeft(), try await a.store.syncState().repairRemote != otherRemote {
                #expect(try await a.cycle()?.state == .remoteChanged)
                #expect(await world.new.bucket.keys == [])
                try await a.store.requestRepair(of: otherRemote)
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
