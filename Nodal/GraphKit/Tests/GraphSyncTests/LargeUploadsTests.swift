import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// What the system would say of the device, now and after each change. Nothing until it is set.
final class TestConditions: Sendable {
    private struct State {
        var now: DeviceConditions?
        var followers: [AsyncStream<DeviceConditions>.Continuation] = []
    }
    private let state: Mutex<State>

    init(_ now: DeviceConditions? = nil) { state = Mutex(State(now: now)) }

    func set(_ now: DeviceConditions) {
        state.withLock {
            $0.now = now
            for follower in $0.followers { follower.yield(now) }
        }
    }

    func follow() -> AsyncStream<DeviceConditions> {
        let (stream, follower) = AsyncStream.makeStream(of: DeviceConditions.self)
        state.withLock {
            if let now = $0.now { follower.yield(now) }
            $0.followers.append(follower)
        }
        return stream
    }
}

/// Files above the limit wait for a connection that isn't metered
/// (docs/storage-sync/blobs.md, Blobs the remote lacks).
@Suite(.removingGraphs, .timeLimit(.forHangs)) struct LargeUploadsTests {
    let bucket = InMemoryObjectStore(), clock = TimeBox()
    let front: HookedStore
    /// Each request about a file, such as "head" and its key.
    let requests = Shared<[String]>([])
    let conditions = TestConditions(.init(isMetered: true))

    /// So that the files of all tests fit on a small disk. `waitsWithItsChange` has the real one.
    static let limit = 20_000

    init() {
        front = HookedStore(bucket)
        front.before { [requests] request, key in
            if key.contains("/blobs/v1/"), request != .list {
                requests.change { $0.append("\(request) \(key)") }
            }
        }
    }

    /// - Parameter limit: nil for the one that an engine has by itself.
    func device(
        limit: Int? = Self.limit, _ change: (inout EngineOptions) -> Void = { _ in }
    ) async throws -> TestDevice {
        try await TestDevice(front, clock, change: {
            $0.conditions = conditions.follow
            if let limit { $0.largestUnaskedUpload = Int64(limit) }
            $0.sleep = { try await Task.sleep(for: $0) }
            change(&$0)
        })
    }

    /// A change with a new node and a file as its data.
    @discardableResult
    func addFile(_ device: TestDevice, _ byte: UInt8, size: Int = Self.limit + 1) async throws
        -> ContentHash
    {
        let content = try device.store.content(Data(repeating: byte, count: size))
        try await device.store.write { try $0.setData(content, of: try $0.createNode()) }
        return content.hash!
    }

    func key(_ hash: ContentHash) -> String {
        RemoteGraph(store: bucket, prefix: "", keys: testKeys()).key(.blob(testKeys().blobTag(hash)))
    }

    func isThere(_ hash: ContentHash) async -> Bool { await bucket.object(key(hash)) != nil }

    func unsent(_ device: TestDevice) async throws -> Int {
        try await device.store.unsentChanges().count
    }

    // MARK: Waiting

    /// Only the change that names it waits with it, and that is neither an error nor a notice. The
    /// bucket is asked once whether it has the file, and the file isn't sealed.
    @Test func waitsWithItsChange() async throws {
        let limit = 20_000_000
        let device = try await device(limit: nil)
        try await device.addNode()
        let large = try await addFile(device, 1, size: limit + 1)
        let other = try await addFile(device, 2, size: limit)
        try await device.addNode()
        for _ in 0..<2 {
            #expect(try await device.engine.completeCycle().error == nil)
            #expect(try await unsent(device) == 1)
        }
        #expect(await !isThere(large))
        #expect(await isThere(other))
        #expect(requests.value.filter { $0.hasSuffix(key(large)) } == ["head \(key(large))"])
        #expect(try await device.store.notices() == [])
        #expect(try await device.store.syncState().lastErrors == [])

        conditions.set(.init(isMetered: false, savesPower: true))
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(await isThere(large))
        #expect(try await unsent(device) == 0)
    }

    /// Later edits of the same node go, and other devices get them.
    @Test func laterEditsOfTheNodeGo() async throws {
        let device = try await device()
        let film = try device.store.content(Data(repeating: 1, count: Self.limit + 1))
        let node = try await device.store.write { transaction in
            let node = try transaction.createNode()
            try transaction.setData(film, of: node)
            return node
        }
        let text = try device.store.content(Data("text".utf8))
        try await device.store.write { try $0.setData(text, of: node) }
        #expect(try await device.engine.completeCycle().sent == 1)
        #expect(try await unsent(device) == 1)
    }

    @Test func theBucketHasItAlready() async throws {
        let first = try await TestDevice(front, clock)
        let large = try await addFile(first, 1)
        _ = try await first.engine.completeCycle()
        #expect(await isThere(large))
        let device = try await device()
        try await addFile(device, 1)
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(try await unsent(device) == 0)
        #expect(requests.value.count { $0 == "put \(key(large))" } == 1)
    }

    /// An engine can end before the system has said how the device is connected, or without a
    /// connection that it knows of.
    @Test(arguments: [false, true]) func unknownConnection(isTold: Bool) async throws {
        let unknown = TestConditions(isTold ? .init(isMetered: nil) : nil)
        let device = try await device { $0.conditions = unknown.follow }
        let large = try await addFile(device, 1)
        try await device.addNode()
        let cycle = try await device.engine.completeCycle()
        #expect(cycle.sent == 1)
        #expect(cycle.errors == [])
        #expect(try await device.store.syncState().lastErrors == [])
        #expect(await !isThere(large))
    }

    /// The file is on its way when the Wi-Fi goes. The engine goes on by itself when there is some
    /// again, and its next discovery is far away.
    @Test func stopsAndGoesOnByItself() async throws {
        conditions.set(.init(isMetered: false))
        let device = try await device { $0.now = { .now } }, store = device.store
        #expect(try await device.engine.completeCycle().error == nil)
        let large = try await addFile(device, 1)
        let isFirst = Shared(true), wasCut = Shared(false)
        front.sending { [conditions] key, _ in
            guard key.contains("/blobs/"), isFirst.change({ defer { $0 = false }; return $0 })
            else { return }
            conditions.set(.init(isMetered: true))
            do {
                try await Task.sleep(for: .seconds(100_000))
            } catch {
                wasCut.change { $0 = true }
                throw error
            }
        }
        let engine = Task { await device.engine.run() }
        defer { engine.cancel() }
        try await eventually { try await store.activity().held != nil }
        try await eventually { wasCut.value }
        #expect(try await store.activity().held
            == .init(changes: 1, files: 1, size: Int64(Self.limit) + 1))
        let state = try await GraphSyncState(of: store, nil)
        #expect(state.line([]) == "1 change waits for Wi-Fi because of 1 large file (20 kB)")
        #expect(state.lastErrors == [] && state.notices == [])

        try await device.addNode()
        await device.engine.wake(.now)
        try await eventually { try await unsent(device) == 1 }
        #expect(await !isThere(large))

        conditions.set(.init(isMetered: false))
        try await eventually { await isThere(large) }
        await device.engine.wake(.now)
        try await eventually { try await unsent(device) == 0 }
        try await eventually { try await store.activity().held == nil }
        await device.engine.stop()
        await engine.value
    }

    /// Without a connection that can be metered, such as for a folder, nothing waits.
    @Test func aFolderAsTheBucket() async throws {
        let device = try await TestDevice(front, clock)
        let large = try await addFile(device, 1)
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(await isThere(large))
    }

    /// An import is one change, which waits as a whole. It is said too while nobody knows how the
    /// device is connected, since it waits then as well.
    @Test(arguments: [true, nil]) func anImportWaitsAsAWhole(isMetered: Bool?) async throws {
        let device = try await TestDevice(front, clock)
        var options = testOptions(clock, cache: device.cache)
        options.largestUnaskedUpload = Int64(Self.limit)
        let uploads = FileUploads(
            remote: RemoteGraph(store: front, prefix: "", keys: testKeys()), store: device.store,
            options: options, conditions: .init(isMetered: isMetered))
        let film = try device.store.content(Data(repeating: 1, count: Self.limit + 1))
        try await device.store.write { transaction in
            for _ in 1...3_000 { _ = try transaction.createNode() }
            try transaction.setData(film, of: try transaction.createNode())
        }
        let change = try await device.store.syncState().newestChange
        try await uploads.add(change, waitingFor: [film.hash!])
        await uploads.serve()
        let held = try #require(await uploads.activityOfHeld)
        #expect("\(held)" == "1 change waits for Wi-Fi because of 1 large file (20 kB)")
        #expect(held.line(device.store.directory).contains("An import is one change, so all of it waits."))
        #expect(await uploads.activity == nil)
        #expect(await uploads.errors.isEmpty)
        await uploads.conditionsChanged(.init(isMetered: false))
        #expect(await uploads.activityOfHeld == nil)
    }

    // MARK: Sending all the same

    /// It covers what is here at that moment, and ends with that.
    @Test func theUserLetsThemGo() async throws {
        let device = try await device()
        let now = try await addFile(device, 1)
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(await !isThere(now))
        try await device.store.sendAnywhere()
        let later = try await addFile(device, 2)
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(await isThere(now))
        #expect(await !isThere(later))
        #expect(try await unsent(device) == 1)
        #expect(try await device.store.sendingAnywhere() == nil)
    }

    /// The engine deletes only what it has read.
    @Test func allowedAgainMeanwhile() async throws {
        let device = try await device()
        try await device.addNode()
        try await device.store.sendAnywhere()
        let first = try #require(try await device.store.sendingAnywhere())
        try await device.addNode()
        try await device.store.sendAnywhere()
        try await device.store.endSendingAnywhere(first)
        #expect(try await device.store.sendingAnywhere() == first + 1)
    }

    /// It leaves what was allowed before, and what somebody else has allowed since.
    @Test func takesItBack() async throws {
        let device = try await device(), store = device.store
        try await device.addNode()
        try await store.sendAnywhere()
        let first = try #require(try await store.sendingAnywhere())
        try await device.addNode()
        let second = try await store.sendAnywhere()
        try await device.addNode()
        let third = try await store.sendAnywhere(after: second)
        try await store.takeBack(second)
        #expect(try await store.sendingAnywhere() == first + 2)
        try await store.takeBack(third)
        #expect(try await store.sendingAnywhere() == first)
    }

    /// Wi-Fi wouldn't help it, so it says why it isn't sent, and doesn't count as waiting for that. It
    /// isn't sent over mobile data again either, also if the user allows that anew.
    @Test func aFileThatIsTooLargeDoesntWait() async throws {
        let device = try await device(), store = device.store
        let film = try await addFile(device, 1), refuses = Shared(true)
        front.before { [requests, key = key(film)] request, name in
            guard name == key else { return }
            requests.change { $0.append("\(request)") }
            if request == .put, refuses.value {
                throw ObjectStoreError.http(status: 413, code: nil, message: "It is too large", request: "PUT x")
            }
        }
        for _ in 0..<3 {
            try await store.sendAnywhere()
            _ = try await device.engine.completeCycle()
            clock.advance(by: .seconds(4_000))
            #expect(try await store.sendingAnywhere() == nil)
            #expect(try await store.notices().contains { $0.contains("It is too large") })
        }
        #expect(requests.value.count { $0 == "put" } == 1)

        let other = try await addFile(device, 2)
        let engine = Task { await device.engine.run() }
        try await eventually { try await store.activity().held != nil }
        #expect(try await store.activity().held
            == .init(changes: 1, files: 1, size: Int64(Self.limit) + 1))
        await device.engine.stop()
        await engine.value

        refuses.change { $0 = false }
        conditions.set(.init(isMetered: false))
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(await isThere(film))
        #expect(await isThere(other))
        #expect(try await store.notices() == [])
    }

    /// A repair sends files that only changes name which the bucket has. It waits for them without an
    /// error, finds the small ones that come after them, and what the user allows lasts until it ends.
    @Test func repair() async throws {
        conditions.set(.init(isMetered: false))
        let device = try await device { $0.filesOfRepair = 1 }
        let large = [try await addFile(device, 1), try await addFile(device, 2)]
        let small = try await addFile(device, 3, size: 3_000)
        #expect(try await device.engine.completeCycle().error == nil)
        for hash in large + [small] { try await bucket.delete(key(hash)) }

        conditions.set(.init(isMetered: true))
        try await device.store.requestRepair()
        #expect(try await device.engine.completeCycle().errors == [])
        #expect(await isThere(small))
        for hash in large { #expect(await !isThere(hash)) }
        #expect(try await device.store.syncState().repair == .sending)

        try await device.store.sendAnywhere()
        #expect(try await device.engine.completeCycle().errors == [])
        for hash in large { #expect(await isThere(hash)) }
        #expect(try await device.store.syncState().repair == nil)
        #expect(try await device.store.sendingAnywhere() == nil)

        let nextWeek = try await addFile(device, 4)
        #expect(try await device.engine.completeCycle().errors == [])
        #expect(await !isThere(nextWeek))
    }

    /// What the user let go before doesn't let the files of a repair go, whether it is all sent by then
    /// or not. They can be far more.
    @Test(arguments: [false, true]) func aLaterRepairWaits(isAllSent: Bool) async throws {
        conditions.set(.init(isMetered: false))
        let device = try await device()
        let old = try await addFile(device, 1)
        #expect(try await device.engine.completeCycle().error == nil)
        try await bucket.delete(key(old))

        conditions.set(.init(isMetered: true))
        let film = try await addFile(device, 2)
        try await device.store.sendAnywhere()
        if isAllSent { #expect(try await device.engine.completeCycle().errors == []) }
        #expect(await isThere(film) == isAllSent)
        try await device.store.requestRepair()
        #expect(try await device.engine.completeCycle().errors == [])
        #expect(await !isThere(old))
        #expect(await isThere(film) == isAllSent)
        #expect(try await device.store.syncState().repair == .sending)

        try await device.store.sendAnywhere()
        #expect(try await device.engine.completeCycle().errors == [])
        for hash in [old, film] { #expect(await isThere(hash)) }
        #expect(try await device.store.sendingAnywhere() == nil)
    }

    /// Nobody knows yet what the bucket lacks when the user agrees. That covers what the repair finds,
    /// but no later change, although the repair waits for that one too.
    @Test func aRepairFindsFilesAfterwards() async throws {
        conditions.set(.init(isMetered: false))
        let device = try await device { $0.filesOfRepair = 1 }
        let old = [try await addFile(device, 1), try await addFile(device, 2)]
        #expect(try await device.engine.completeCycle().error == nil)
        for hash in old { try await bucket.delete(key(hash)) }

        conditions.set(.init(isMetered: true))
        try await device.store.requestRepair()
        try await device.store.sendAnywhere()
        let later = try await addFile(device, 3)
        #expect(try await device.engine.completeCycle().errors == [])
        for hash in old { #expect(await isThere(hash)) }
        #expect(await !isThere(later))
        #expect(try await unsent(device) == 1)

        conditions.set(.init(isMetered: false))
        #expect(try await device.engine.completeCycle().errors == [])
        #expect(await isThere(later))
        #expect(try await device.store.syncState().repair == nil)
        #expect(try await device.store.sendingAnywhere() == nil)
    }

    /// The engine begins the repair only after the request, and the bucket can't be listed at first.
    @Test func allowedBeforeTheRepairBegins() async throws {
        conditions.set(.init(isMetered: false))
        let device = try await device()
        let old = try await addFile(device, 1)
        #expect(try await device.engine.completeCycle().error == nil)
        try await bucket.delete(key(old))

        conditions.set(.init(isMetered: true))
        try await device.store.requestRepair()
        #expect(try await device.store.syncState().isRepairNew)
        try await device.store.sendAnywhere()
        for _ in 0..<50 { await bucket.inject(.init(.list)) }
        #expect(try await !device.engine.completeCycle().errors.isEmpty)
        let state = try await device.store.syncState()
        #expect(state.repair == .reading && !state.isRepairNew)
        #expect(try await device.store.sendingAnywhere() != nil)
        #expect(await !isThere(old))

        await bucket.clearFaults()
        clock.advance(by: .seconds(60))
        #expect(try await device.engine.completeCycle().errors == [])
        #expect(await isThere(old))
        #expect(try await device.store.syncState().repair == nil)
        #expect(try await device.store.sendingAnywhere() == nil)
    }

    /// Its changes have other numbers, so the permission could let go what nobody was asked about.
    @Test func aRebuiltGraphHasNoPermission() async throws {
        let device = try await device()
        try await addFile(device, 1)
        try await device.store.sendAnywhere()
        let target = device.cache.appending(path: "rebuilt", directoryHint: .isDirectory)
        _ = try await LogStore.rebuild(device.store.directory, into: target, options: .test())
        let rebuilt = try LogStore(at: target, options: .test())
        #expect(try await rebuilt.changeIDs().count == device.store.changeIDs().count)
        #expect(try await rebuilt.sendingAnywhere() == nil)
    }

    /// The changes keep their numbers, so it is for the same ones.
    @Test func aRebuildInPlaceKeepsThePermission() async throws {
        let device = try await device(), store = device.store
        try await addFile(device, 1)
        try await store.sendAnywhere()
        let permission = try #require(try await store.sendingAnywhere())
        try await device.addNode()
        let (unsent, newest) = (try await store.unsentIDs(), try await store.syncState().newestChange)
        try await store.rebuildFromLog()
        #expect(try await store.syncState().newestChange == newest)
        #expect(try await store.unsentIDs() == unsent)
        #expect(try await store.sendingAnywhere() == permission)
    }

    /// It was given for what was still to be sent to the old bucket.
    @Test func aMoveEndsThePermission() async throws {
        let device = try await device()
        try await device.addNode()
        try await device.store.sendAnywhere()
        try await device.store.move(to: otherRemote)
        #expect(try await device.store.sendingAnywhere() == nil)
    }

    @Test func aLocalGraphSendsNothing() async throws {
        let store = try LogStore.create(
            at: temporaryGraphDirectory(), graph: testGraph, options: .test())
        await #expect(throws: LogStoreError.self) { try await store.sendAnywhere() }
    }

    /// What the repair of a graph finds that has one film. Its change waits with it, or only the bucket
    /// has lost the film, and an earlier repair has found that.
    private func repairing(_ device: TestDevice, isSent: Bool) async throws -> ContentHash {
        conditions.set(.init(isMetered: !isSent))
        let film = try await addFile(device, 1)
        #expect(try await device.engine.completeCycle().error == nil)
        if isSent {
            try await bucket.delete(key(film))
            conditions.set(.init(isMetered: true))
            try await device.store.requestRepair()
            #expect(try await device.engine.completeCycle().errors == [])
        }
        #expect(try await unsent(device) == (isSent ? 0 : 1))
        #expect(await !isThere(film))
        return film
    }

    /// A repair first reads all that the bucket holds, which can take longer than anyone waits for it.
    /// At each of its requests it is known what waits.
    @Test(arguments: [false, true]) func aRepairKnowsAllTheTimeWhatWaits(isSent: Bool) async throws {
        let device = try await device()
        _ = try await repairing(device, isSent: isSent)
        let films = EngineActivity.Held(
            changes: isSent ? 0 : 1, files: 1, size: Int64(Self.limit) + 1)
        let (stages, known) = (Shared<[RepairStage?]>([]), Shared<[EngineActivity.Held?]>([]))
        front.before { [engine = device.engine, store = device.store] _, _ in
            let stage = try await store.syncState().repair
            var held = try await engine.whatIsHeld()
            held?.isRestOfRepair = false
            stages.change { $0.append(stage) }
            known.change { [held] in $0.append(held) }
        }
        try await device.store.requestRepair()
        #expect(try await device.engine.completeCycle().errors == [])
        #expect(stages.value.contains(.reading) && stages.value.contains(.sending))
        #expect(known.value.allSatisfy { $0 == films }, "\(known.value)")
        #expect(try await device.engine.whatIsHeld()?.isRestOfRepair == true)
    }

    /// Another device has sent the film while it waited here. The repair finds that out.
    @Test(arguments: [false, true]) func aRepairFindsAFilmThatHasCome(isSent: Bool) async throws {
        let device = try await device()
        let film = try await repairing(device, isSent: isSent)
        let other = try await self.device { $0.conditions = nil }
        #expect(try await addFile(other, 1) == film)
        #expect(try await other.engine.completeCycle().error == nil)
        #expect(await isThere(film))

        try await device.store.requestRepair()
        #expect(try await device.engine.completeCycle().errors == [])
        #expect(try await unsent(device) == 0)
        #expect(try await device.store.syncState().repair == nil)
        #expect(try await device.engine.whatIsHeld() == nil)
    }

    /// The user lets the film go while the repair lists the bucket's files. It can't go before the
    /// end of that, but waits for nothing else any more.
    @Test func allowedWhileTheRepairReads() async throws {
        let device = try await device { $0.now = { .now } }, store = device.store
        let film = try await addFile(device, 1)
        let engine = Task { await device.engine.run() }
        defer { engine.cancel() }
        try await eventually { try await store.activity().held != nil }
        let (isListing, isHeld) = (Shared(false), Shared(true))
        front.before { request, key in
            guard request == .list, key.contains("blobs/v1/"),
                try await store.syncState().repair == .sending
            else { return }
            isListing.change { $0 = true }
            while isHeld.value { try await Task.sleep(for: .milliseconds(1)) }
        }
        try await store.requestRepair()
        await device.engine.wake(.now)
        try await eventually { isListing.value }
        #expect(try await store.obstacleToSending(store.syncState())
            == EngineActivity.Held.advice(store.directory))
        #expect(try await GraphSyncState(of: store, nil).line([])
            == "1 change waits for Wi-Fi because of 1 large file (20 kB)")

        try await store.sendAnywhere()
        try await eventually { try await store.activity().held == nil }
        #expect(isHeld.value)
        #expect(await !isThere(film))
        isHeld.change { $0 = false }
        try await eventually { await isThere(film) }
        try await eventually { try await store.syncState().repair == nil }
        await device.engine.stop()
        await engine.value
    }

    // MARK: Who waits for it

    /// Whoever waits until something is sent learns at once what is in the way.
    @Test func whoeverWaitsLearnsWhy() async throws {
        let store = try await device().store
        #expect(try await store.obstacleToSending(store.syncState()) == nil)
        try await store.setActivity(.init(held: .init(changes: 1, files: 1, size: 20_000_001)))
        let advice = EngineActivity.Held.advice(store.directory)
        #expect(advice.contains("`ge sync now \(store.directory.path) --large-files`"))
        #expect(try await store.obstacleToSending(store.syncState()) == advice)
        // What has failed comes first.
        try await store.setLastErrors(["offline (x)"])
        #expect(try await store.obstacleToSending(store.syncState()) == "offline (x)")
    }

    /// Two devices of a graph in the old bucket, on mobile data. The second has a film that waits, and
    /// lacks a small and a large file that only the bucket has. In the new bucket is another graph.
    private func leaving() async throws -> (world: World, a: Machine, b: Machine) {
        conditions.set(.init(isMetered: false))
        var world = World()
        world.changeEngine = { [conditions] in
            $0.conditions = conditions.follow
            $0.largestUnaskedUpload = Int64(Self.limit)
            $0.now = { .now }
            $0.sleep = { try await Task.sleep(for: $0) }
        }
        _ = try await world.synced(targetGraph, newOptions, 50)
        let a = try await world.synced(testGraph, oldOptions)
        try await addFile(a, 5)
        try await a.cycle()
        let b = try await world.joined(testGraph, oldOptions)
        #expect(try await b.heldFiles().isEmpty)
        conditions.set(.init(isMetered: true))
        try await addFile(b, 7)
        // It goes up although the film waits.
        try await b.addFile(9)
        return (world, a, b)
    }

    private func addFile(_ machine: Machine, _ byte: UInt8) async throws {
        let content = try machine.store.content(Data(repeating: byte, count: Self.limit + 1))
        try await machine.store.write { try $0.setData(content, of: try $0.createNode()) }
    }

    /// The look at the old bucket while the engine runs by itself.
    private func look(
        _ machine: Machine, _ run: (LastLook) async throws -> LeavingReport
    ) async throws -> LeavingReport {
        let device = try #require(try await machine.device())
        let engine = Task { await device.engine.run() }
        defer { engine.cancel() }
        try await eventually { try await machine.store.activity().held != nil }
        let place = await machine.entry?.place
        let report = try await run(LastLook.begin(machine.store, configured: place))
        await device.engine.stop()
        await engine.value
        await machine.stopEngine()
        return report
    }

    /// A film that waits doesn't keep the look from getting what only the old bucket has, also a large
    /// file, which somebody asked for with the move. The report says what has no copy until then.
    @Test(arguments: [nil, targetGraph]) func aFilmKeepsNothingBehind(target: GraphID?) async throws {
        let (world, a, b) = try await leaving()
        let plan = try await b.plan(into: target)
        let report = try await look(b) { try await $0.run() }
        #expect(report.isComplete, "\(report)")
        #expect("\(report)".contains(
            "1 large file (20 kB) isn't in the old bucket and goes to the new one, at the latest once "
                + "this device is on Wi-Fi. Until then, this device may have the only copy "
                + "(waiting-for-wifi)."))
        #expect(!"\(report)".contains("(old-bucket-unread)"))
        let files = try await b.files()
        #expect(try await files.isStrictSuperset(of: a.files()))
        #expect(try await b.heldFiles() == files)
        #expect(await world.old.bucket.keys.count { $0.contains("/blobs/v1/") } == files.count - 1)

        try await b.recovery.carryOut(plan, after: report)
        let graph = target ?? testGraph
        #expect(try await b.cycle()?.errors == [])
        #expect(try await b.hasLeft(for: graph))
        #expect(try await b.store.syncState().repair == .sending)
        #expect(try await b.store.unsentChanges().count == 2)

        conditions.set(.init(isMetered: false))
        #expect(try await b.cycle()?.errors == [])
        #expect(try await b.store.syncState().repair == nil)
        #expect(try await b.store.unsentChanges().count == 0)
        let new = try await world.joined(graph, newOptions)
        #expect(try await new.look().isComplete)
        #expect(try await new.heldFiles().isSuperset(of: files))
    }

    /// The film is no excuse for what couldn't be read.
    @Test(arguments: ["offline", "files"]) func aFilmHidesNoFailure(kind: String) async throws {
        let (world, _, b) = try await leaving()
        let report = try await look(b) { look in
            world.old.before { request, key in
                if kind == "offline" || request == .get && key.contains("/blobs/") {
                    throw InMemoryObjectStore.Fault(.get).error
                }
            }
            var problem: String?
            try await eventually {
                guard case .waiting(let now?) = try await look.advance() else { return false }
                problem = now
                return now.contains("NSURLErrorDomain")
            }
            return try await look.giveUp(problem ?? "nothing (test)")
        }
        #expect(report.unfinished?.contains("NSURLErrorDomain") == true, "\(report)")
        #expect("\(report)".contains("(old-bucket-unread)"))
        #expect(report.files.count == 3)
    }

    /// Another device sees from the next change that one is missing. That is no loss, so it isn't said
    /// as one, and it ends when the file has gone up.
    @Test func otherDevicesKnowThatItComes() async throws {
        let device = try await device()
        try await device.addNode()
        try await addFile(device, 1)
        try await device.addNode()
        #expect(try await device.engine.completeCycle().error == nil)
        let other = try await TestDevice(front, clock)
        #expect(try await other.engine.completeCycle().error == nil)
        let notices = try await other.store.notices()
        #expect(notices.count == 1)
        #expect(notices.allSatisfy(LogStore.isAboutUnsent))
        let problems = try await GraphSyncState(of: other.store, nil)
            .problems(of: other.store.directory, advice: .app)
        #expect(problems.filter { $0.code == "sync-notice" }.map(\.kind) == [.waits])

        conditions.set(.init(isMetered: false))
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(try await other.engine.completeCycle().error == nil)
        #expect(try await other.store.notices() == [])
    }
}
