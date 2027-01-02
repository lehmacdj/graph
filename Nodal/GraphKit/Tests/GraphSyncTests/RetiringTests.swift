import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore
@testable import GraphSync

extension Machine {
    /// Asks for it, and lets the engine work until it is done, as `DeviceRequest.run` does.
    @discardableResult
    func perform(_ kind: DeviceRequest.Kind) async throws -> DeviceRequest.Outcome {
        try await finish(try await DeviceRequest.begin(kind, store, entry: self))
    }

    func finish(_ request: DeviceRequest) async throws -> DeviceRequest.Outcome {
        var problem: String?
        for _ in 0..<12 {
            switch try await request.advance() {
            case .ended(let outcome): return outcome
            case .waiting(let now): problem = now.problem
            }
            try await cycle()
            world.clock.advance(by: .seconds(40))
        }
        return try await request.giveUp(problem ?? "It took too long (test)")
    }

    nonisolated func id() async throws -> DeviceID { try await store.deviceID() }

    /// The same graph for a program whose first write waits for one of another program. That one
    /// runs the SQL, and `meanwhile` before it ends.
    nonisolated func overtaken(
        by sql: String = "", meanwhile: @escaping @Sendable () -> Void = {}
    ) async throws -> (store: LogStore, hasWaited: Shared<Bool>) {
        let holder = Mutex(try LogStore.openDatabase(in: store.directory, create: false))
        try holder.withLock { try $0.execute("BEGIN IMMEDIATE; \(sql)") }
        let hasWaited = Shared(false)
        var options = await store.options
        options.betweenTries = {
            if hasWaited.change({ let was = $0; $0 = true; return was }) { return }
            meanwhile()
            try holder.withLock { try $0.execute("COMMIT") }
        }
        return (try LogStore(at: store.directory, options: options), hasWaited)
    }

    /// For a hook that can't wait.
    nonisolated func idOnDisk() throws -> DeviceID {
        let db = try LogStore.openDatabase(in: store.directory, create: false)
        return DeviceID(uncheckedBytes: try db.row(
            "SELECT value FROM meta WHERE key = 'device_id'")!.blob(0))
    }
}

extension DeviceRequest.Outcome {
    /// In the bucket of these tests.
    static func retiredThis(
        unsent: Int, missing: Int = 0, files: Int = 0, isRepairing: Bool = false,
        isForced: Bool = false
    ) -> Self {
        .retiredThis(.init(
            unsent: unsent, missing: missing, files: files, isRepairing: isRepairing,
            check: isForced ? .forced : .listed, remote: testRemote))
    }
}

extension LogStore {
    func countOfSegments() throws -> Int {
        Int(try db.row("SELECT count(*) FROM main.segment")!.int(0))
    }

    /// Whether a request to retire a device or to rejoin waits for the engine.
    func isAsked() throws -> Bool {
        try !requestedRetirements().isEmpty || syncState().isRejoinRequested
    }
}

/// What the bucket says of devices, and whether a retired one ever comes back.
struct Statuses: Sendable {
    let world: World
    private let retired = Shared<Set<DeviceID>>([])
    /// How many live statuses were written under each id.
    let live = Shared<[DeviceID: Int]>([:])

    init(_ world: World) {
        self.world = world
        watch()
    }

    /// Looks at the status after each write, before the writer has the answer.
    func watch() {
        world.old.after { [self] request, key in
            if request == .put, key.contains("/devices/v1/"), !key.hasSuffix("/directory"),
                let id = DeviceID(hex: String(key.suffix(32))), let status = try await read(id)
            {
                if status.retired != nil {
                    retired.change { _ = $0.insert(id) }
                } else {
                    #expect(!retired.value.contains(id), "a retired id is live again")
                    live.change { $0[id, default: 0] += 1 }
                }
            }
            try await world.event.value()
        }
    }

    var remote: RemoteGraph {
        RemoteGraph(
            store: world.old.bucket, prefix: "", keys: testKeys(),
            retries: testOptions(world.clock).retries)
    }

    func key(_ id: DeviceID) -> String { remote.key(.status(id)) }

    func read(_ id: DeviceID) async throws -> DeviceStatus? {
        guard case .found(let version) = try await remote.status(of: id),
            case .valid(let status) = version.content
        else { return nil }
        return status
    }

    func write(_ status: DeviceStatus) async throws {
        guard case .found(let version) = try await remote.status(of: status.device) else {
            throw Stopped()
        }
        _ = try await remote.write(status, over: version.etag)
    }

    func directory() async throws -> Set<DeviceID> {
        guard case .found(let version) = try await remote.directory(),
            case .valid(let directory) = version.content
        else { return [] }
        return directory.devices
    }

    private func key(_ file: ContentHash) -> String { remote.key(.blob(testKeys().blobTag(file))) }

    func hasFile(_ file: ContentHash) async -> Bool {
        await world.old.bucket.object(key(file)) != nil
    }

    func loseFile(_ file: ContentHash) async throws {
        try await world.old.bucket.delete(key(file))
    }
}

/// Retiring, pausing and rejoining
/// (docs/storage-sync/retiring-pausing-and-rejoining.md).
@Suite(.removingGraphs) struct RetiringTests {
    let world: World
    let statuses: Statuses

    init() {
        world = World()
        statuses = Statuses(world)
    }

    /// Two devices of one graph. The second one has no files.
    func pair() async throws -> (a: Machine, b: Machine) {
        let a = try await world.synced(testGraph, oldOptions)
        let b = try await world.joined(testGraph, oldOptions)
        try await a.cycle()
        return (a, b)
    }

    func everything(_ machines: [Machine]) async throws -> (Set<Data>, Set<ContentHash>) {
        try await MergingTests().everything(machines)
    }

    /// Whoever is retired rejoins. Then all have everything, and so has a new device.
    func expectWhole(
        _ machines: [Machine], _ location: SourceLocation = #_sourceLocation
    ) async throws {
        let (changes, files) = try await everything(machines)
        for machine in machines where try await machine.cycle()?.state == .retired {
            try await machine.perform(.rejoin)
        }
        try await world.expectWhole(
            machines, in: testGraph, at: oldOptions, holding: changes, files: files, location)
    }

    func expectFailure(
        _ code: String, _ location: SourceLocation = #_sourceLocation,
        _ body: () async throws -> Void
    ) async {
        await #expect(sourceLocation: location) { try await body() } throws: {
            "\($0)".contains(code)
        }
    }

    /// Runs the body once, right before this object is written.
    func beforeWriting(
        _ key: String, _ body: @escaping @Sendable () async throws -> Void
    ) -> Shared<Bool> {
        let hasRun = Shared(false)
        world.old.before { request, asked in
            guard request == .put, asked == key,
                !hasRun.change({ let was = $0; $0 = true; return was })
            else { return }
            try await body()
        }
        return hasRun
    }

    static let forbidden = ObjectStoreError.http(
        status: 403, code: "AccessDenied", message: nil, request: "PUT")

    // MARK: Another device

    /// Only element 7 changes, also in a status with elements that nobody knows yet.
    @Test func retiresAnother() async throws {
        let (a, b) = try await pair()
        let id = try await b.id()
        try await b.addNode()
        try await b.cycle()
        await b.stopEngine()
        var before = try #require(try await statuses.read(id))
        before.laterElements = [.text("later"), .unsigned(3)]
        try await statuses.write(before)
        try await b.addFile(9)

        let outcome = try await a.perform(.retire(id))
        #expect(outcome.text(of: a.store.directory).contains("is retired"))
        let after = try #require(try await statuses.read(id))
        #expect(after.retired?.by == (try await a.id()))
        before.retired = after.retired
        #expect(after == before)
        #expect(try await statuses.directory() == [try await a.id(), id])
        #expect(try await a.store.retirement(of: id)
            == .init(isRequested: false, error: nil, isRetired: true))

        // The other one learns of it at its next start, and keeps its edit.
        let cycle = try #require(try await b.cycle())
        #expect(cycle.state == .retired)
        #expect(cycle.error?.contains("device-retired") == true)
        #expect(try await b.store.unsentIDs().count == 1)
        let notice = try #require(try await b.store.notices().first { $0.hasPrefix("retired: ") })
        let day = Date(timeIntervalSince1970: Double(try #require(after.retired).wall) / 1_000)
            .formatted(date: .abbreviated, time: .omitted)
        let label = try await b.store.label(of: try await a.id())
        #expect(
            notice == "retired: this device was retired from the graph on \(day) from \(label); "
                + "what wasn't sent is kept here until it rejoins (device-retired)")
        #expect(try await b.store.syncState().lastError?.contains("(device-retired)") == true)
        try await b.addNode()
        await expectFailure("(device-retired)") { try await b.perform(.retireThis(isForced: false)) }
        await expectFailure("(device-retired)") { try await b.perform(.retire(try await a.id())) }

        let new = try await b.perform(.rejoin)
        #expect(new == .rejoined(as: try await b.id()))
        #expect(try await b.id() != id)
        #expect(try await b.store.notices() == [])
        try await expectWhole([a, b])
        // The old id stays, retired.
        #expect(try await statuses.read(id) == after)
        #expect(try await statuses.directory().isSuperset(of: [id, try await b.id()]))
    }

    @Test(arguments: ["gone", "junk", "newer", "retired", "offline", "forbidden", "no key"])
    func statusesOfAnother(kind: String) async throws {
        let (a, b) = try await pair()
        let id = try await b.id()
        await b.stopEngine()
        let key = statuses.key(id)
        var code: String?
        switch kind {
        case "gone":
            try await world.old.bucket.delete(key)
            code = "(device-has-no-status)"
        case "junk":
            try await world.old.bucket.put(key, .data(Data("nonsense".utf8)))
            code = "(device-has-no-status)"
        case "newer":
            try await world.old.bucket.put(
                key, .data(try testKeys().seal(Data([0x82, 0x02, 0xff]), as: .status(id))))
            code = "(upgrade-needed)"
        case "retired":
            var status = try #require(try await statuses.read(id))
            status.retired = .init(wall: 5, by: testDevice(9))
            try await statuses.write(status)
        case "offline":
            world.old.before { _, _ in throw InMemoryObjectStore.Fault(.get).error }
            code = "(not-retired)"
        case "forbidden":
            _ = beforeWriting(key) { throw Self.forbidden }
            code = "AccessDenied"
        default:
            await world.keys.set(nil, graph: testGraph, id: testKeys().id)
            await a.stopEngine()
            code = "(key-needed)"
        }
        let object = await world.old.bucket.object(key)
        if let code {
            await expectFailure(code) { try await a.perform(.retire(id)) }
            // It isn't tried again.
            #expect(try await !a.store.isAsked())
        } else {
            try await a.perform(.retire(id))
            #expect(try await a.store.devices().first { $0.device == id }?.retired?.wall == 5)
        }
        #expect(await world.old.bucket.object(key) == object)
    }

    @Test func refusals() async throws {
        let (a, _) = try await pair()
        await expectFailure("(own-device)") { try await a.perform(.retire(try await a.id())) }
        await expectFailure("(device-has-no-status)") { try await a.perform(.retire(testDevice(7))) }
        let local = try await world.local()
        for kind in [DeviceRequest.Kind.retire(testDevice(7)), .retireThis(isForced: true), .rejoin] {
            await expectFailure("(not-synced)") { try await local.perform(kind) }
        }
        await expectFailure("(not-configured)") { try await local.recovery.pause() }
    }

    /// It may only have been switched off, or be paused. If it were retired for that, it would
    /// stop syncing, and its edits would stay behind until the user noticed.
    @Test func silentDevice() async throws {
        let (a, b) = try await pair()
        let id = try await b.id()
        await b.stopEngine()
        let status = await world.old.bucket.object(statuses.key(id))
        for _ in 0..<24 {
            world.clock.advance(by: .seconds(30 * 86_400))
            try await a.addNode()
            #expect(try await a.cycle()?.error == nil)
        }
        #expect(await world.old.bucket.object(statuses.key(id)) == status)
        #expect(try await a.store.retirement(of: id)
            == .init(isRequested: false, error: nil, isRetired: false))
        try await b.addNode()
        let cycle = try await b.cycle()
        #expect(cycle?.state == .syncing && cycle?.sent == 1)
        try await expectWhole([a, b])
    }

    /// One of the two writes of the status comes first, whichever that is.
    @Test(arguments: [false, true]) func whileTheTargetUploads(targetIsFirst: Bool) async throws {
        let (a, b) = try await pair()
        let id = try await b.id()
        try await b.addNode()
        try await b.cycle()
        try await b.addNode()
        let hasRun = beforeWriting(statuses.key(id)) {
            if targetIsFirst { try await b.cycle() } else { try await a.perform(.retire(id)) }
        }
        if targetIsFirst { try await a.perform(.retire(id)) } else { try await b.cycle() }
        world.old.before(nil)
        #expect(hasRun.value)
        let status = try #require(try await statuses.read(id))
        #expect(status.retired != nil)
        #expect(status.count == (targetIsFirst ? 2 : 1))
        #expect(try await b.store.unsentIDs().count == (targetIsFirst ? 0 : 1))
        if !targetIsFirst {
            // The change is there, and the next complete listing finds it.
            world.clock.advance(by: .seconds(86_400))
            try await a.cycle()
            #expect(try await a.store.changeIDs() == b.store.changeIDs())
        }
        try await expectWhole([a, b])
    }

    /// The live status that a device had prepared never replaces a retirement, whether
    /// its write was refused, or nobody knows what became of it.
    @Test(arguments: [false, true]) func preparedLiveStatus(isRefused: Bool) async throws {
        let (a, b) = try await pair()
        let id = try await b.id()
        try await b.addNode()
        let hasRun = beforeWriting(statuses.key(id)) {
            try await a.perform(.retire(id))
            if !isRefused { throw InMemoryObjectStore.Fault(.put).error }
        }
        #expect(try await b.cycle()?.state == .retired)
        world.old.before(nil)
        #expect(hasRun.value)
        #expect(try await statuses.read(id)?.retired != nil)
        #expect(try await b.store.unsentIDs().count == 1)
        try await expectWhole([a, b])
    }

    /// One repair is enough only as long as every loss comes from outside.
    @Test func deletesNothingInTheBucket() async throws {
        let (a, b) = try await pair()
        let bucket = world.old.bucket
        func expectNoDeletion(
            _ what: Comment, _ location: SourceLocation = #_sourceLocation
        ) async {
            #expect(await bucket.requestCounts[.delete] == nil, what, sourceLocation: location)
            #expect(
                await Set(bucket.keys) == Set(bucket.writeLog), what, sourceLocation: location)
        }
        let node = try await a.addFile(9)
        try await world.settle([a, b])
        try await a.store.write { _ = try $0.deleteNode(node) }
        try await world.settle([a, b])
        await expectNoDeletion("ordinary cycles")

        try await a.store.requestRepair()
        try await world.settle([a, b])
        #expect(try await a.store.repairReport()?.finished != nil)
        await expectNoDeletion("a repair")

        let id = try await b.id()
        try await a.perform(.retire(id))
        try await b.cycle()
        #expect(try await b.store.syncState().isRetired)
        try await b.perform(.rejoin)
        #expect(try await b.perform(.retireThis(isForced: false)) == .retiredThis(unsent: 0))
        await expectNoDeletion("retirements")
    }

    // MARK: Retired

    /// The database remembers it, also if the bucket has lost the status.
    @Test(arguments: [false, true]) func isFinal(hasRestarted: Bool) async throws {
        var (a, b) = try await pair()
        let id = try await a.id()
        try await b.perform(.retire(id))
        #expect(try await a.cycle()?.state == .retired)
        try await world.old.bucket.delete(statuses.key(id))
        if hasRestarted { a = try await a.restarted() }
        try await a.addNode()
        for _ in 0..<2 {
            world.clock.advance(by: .seconds(86_400))
            #expect(try await a.cycle()?.state == .retired)
        }
        #expect(await world.old.bucket.object(statuses.key(id)) == nil)
        try await expectWhole([a, b])
    }

    /// The bucket has the status, and the program stopped before it knew: the next start
    /// reads it.
    @Test func stopAfterTheStatus() async throws {
        let (a, b) = try await pair()
        let key = statuses.key(try await a.id())
        #expect(try await a.store.requestOwnRetirement(of: try await a.id(), isForced: true) == .isAsked)
        let copy = Shared<Machine?>(nil)
        world.old.after { request, asked in
            if copy.value != nil { throw Stopped() }
            guard request == .put, asked == key else { return }
            let now = try a.copied(ConfiguredGraph(testGraph, remote: oldOptions))
            copy.change { $0 = now }
            throw Stopped()
        }
        try await a.cycle()
        statuses.watch()
        let again = try #require(copy.value)
        #expect(try await statuses.read(try await a.id())?.retired != nil)
        #expect(try await !again.store.syncState().isRetired)
        #expect(try await again.cycle()?.state == .retired)
        #expect(try await !again.store.isAsked())
        try await expectWhole([again, b])
    }

    // MARK: This device

    /// What isn't sent goes first.
    @Test func retiresThis() async throws {
        let (a, b) = try await pair()
        try await a.addFile(9)
        let request = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        guard case .waiting(let waiting) = try await request.advance() else { throw Stopped() }
        #expect(!waiting.hasAsked)
        #expect("\(waiting)".contains("1 change is still to be sent"))
        #expect(try await a.finish(request) == .retiredThis(unsent: 0))
        #expect(try await a.store.unsentIDs() == [])
        #expect(try await statuses.read(try await a.id())?.retired?.by == (try await a.id()))
        for file in try await a.files() { #expect(await statuses.hasFile(file)) }
        try await b.cycle()
        #expect(try await a.store.changeIDs() == b.store.changeIDs())
        try await expectWhole([a, b])
    }

    /// With --force, what isn't sent stays, and stays marked. A rejoin sends it.
    @Test func forced() async throws {
        let (a, b) = try await pair()
        try await a.addFile(9)
        let unsent = try await a.store.unsentIDs()
        let outcome = try await a.perform(.retireThis(isForced: true))
        #expect(outcome == .retiredThis(unsent: 1, isForced: true))
        #expect(outcome.text(of: a.store.directory).contains("1 change is not sent, and lost if this device is erased"))
        #expect(outcome.text(of: a.store.directory).contains(
            "As far as this device knows, everything else was sent to \(testRemote); --force didn't "
                + "check that."))
        #expect(try await a.store.unsentIDs() == unsent)
        #expect(unsent.count == 1)
        try await b.cycle()
        #expect(try await b.store.changeIDs().isDisjoint(with: unsent))
        try await expectWhole([a, b])
    }

    /// It reads no further then, so nobody may take that for a complete look.
    @Test func aLookThatFindsOutIsNotComplete() async throws {
        let (a, b) = try await pair()
        try await b.cycle()
        let looked = try await b.store.syncState().lastLook
        try await a.perform(.retire(try await b.id()))
        world.clock.advance(by: .seconds(1))
        let request = try await b.store.requestLook()
        try await b.cycle()
        #expect(try await b.store.syncState().isRetired)
        #expect(try await b.store.lookAnswer(to: request)?.problem?.contains("(device-retired)") == true)
        #expect(try await b.store.syncState().lastLook == looked)
        // From now on it doesn't look at all.
        let next = try await b.store.requestLook()
        try await b.cycle()
        #expect(try await b.store.lookAnswer(to: next)?.problem?.contains("(device-retired)") == true)
    }

    /// Nobody waits for the forced request any longer, and now the user wants all sent.
    @Test func interruptedForce() async throws {
        let (a, b) = try await pair()
        try await a.addNode()
        _ = try await DeviceRequest.begin(.retireThis(isForced: true), a.store, entry: a)
        #expect(try await a.perform(.retireThis(isForced: false)) == .retiredThis(unsent: 0))
        try await expectWhole([a, b])
    }

    /// The bucket loses a change that this device has sent, and that no other device has.
    private func loseAChange(of machine: Machine) async throws {
        let bucket = world.old.bucket
        let before = Set(await bucket.keys)
        try await machine.addNode()
        try await machine.cycle()
        let segments = await bucket.keys.filter { $0.contains("/ops/v1/") && !before.contains($0) }
        #expect(segments.count == 1)
        for segment in segments { try await bucket.delete(segment) }
        #expect(try await machine.store.unsentIDs() == [])
        world.clock.advance(by: .seconds(86_400))
    }

    /// It is marked as sent, so only what the last complete listing showed says that it is missing.
    @Test(arguments: [false, true]) func bucketLacksAChange(isDismissed: Bool) async throws {
        let (a, b) = try await pair()
        try await loseAChange(of: a)
        try await a.cycle()
        #expect(try await a.store.missingChangesHeld() == 1)
        if isDismissed {
            #expect(try await a.store.dismissNotices() > 0)
            // That hides only the notice.
            #expect(try await GraphSyncState(of: a.store, a.entry).line([])
                == "The bucket lacks 1 change that this device holds")
        }
        await #expect {
            try await a.perform(.retireThis(isForced: false))
        } throws: {
            "\($0)".contains("the bucket lacks 1 change that this device holds")
                && "\($0)".contains("ge sync repair") && "\($0)".hasSuffix("(changes-missing)")
        }
        #expect(try await !a.store.isAsked())
        // The repair comes first, and what it puts back is no reason any more.
        try await a.store.requestRepair()
        #expect(try await a.perform(.retireThis(isForced: false)) == .retiredThis(unsent: 0))
        try await expectWhole([a, b])
    }

    /// The engine finds out while the command waits.
    @Test func bucketTurnsOutToLackAChange() async throws {
        let (a, b) = try await pair()
        try await loseAChange(of: a)
        try await a.addNode()
        await expectFailure("(changes-missing)") {
            try await a.perform(.retireThis(isForced: false))
        }
        #expect(try await !a.store.isAsked())
        try await a.store.requestRepair()
        try await expectWhole([a, b])
    }

    @Test func forcedWhileTheBucketLacksAChange() async throws {
        let (a, b) = try await pair()
        try await loseAChange(of: a)
        try await a.cycle()
        let outcome = try await a.perform(.retireThis(isForced: true))
        #expect(outcome == .retiredThis(unsent: 0, missing: 1, isForced: true))
        #expect(outcome.text(of: a.store.directory).contains("The bucket lacks 1 change that this device holds"))
        let word = shellQuoted(a.store.directory.path)
        let commands = ["rejoin", "repair"].map { "`ge sync \($0) \(word)`" }
        #expect(outcome.text(of: a.store.directory).contains(
            "run \(commands[0]), and then \(commands[1]). "))
        let notices = try await a.store.notices()
        #expect(notices.contains {
            $0.contains("; what wasn't sent is kept here until it rejoins. The bucket also "
                + "lacks 1 change that this device holds: after \(commands[0]), run \(commands[1])")
        }, "\(notices)")
        #expect(notices.contains {
            $0.contains("After \(commands[0]), run \(commands[1]) on this device")
        }, "\(notices)")
        #expect(outcome.text(of: a.store.directory).contains("everything else was sent to \(testRemote); --force didn't"))
        try await a.perform(.rejoin)
        #expect(try await a.store.notices().contains { $0.contains(". Run \(commands[1]) on this") })
        try await a.cycle()
        try await b.cycle()
        #expect(try await b.store.changeIDs() != a.store.changeIDs())
        try await a.store.requestRepair()
        try await expectWhole([a, b])
    }

    /// No repair can send it, so only `--force` retires the device, and says that it is left here.
    @Test func damagedChangeThatTheBucketLacks() async throws {
        let (a, _) = try await pair()
        try await loseAChange(of: a)
        let change = try await a.store.syncState().newestChange
        try await a.store.run("UPDATE change SET bytes = zeroblob(length) WHERE n = \(change)")
        try await a.cycle()
        await expectFailure("(changes-missing)") {
            try await a.perform(.retireThis(isForced: false))
        }
        try await a.store.requestRepair()
        await expectFailure("since 1 change is not uploaded yet: upload blocked") {
            try await a.perform(.retireThis(isForced: false))
        }
        #expect(try await !a.store.syncState().isRetired)
        let outcome = try await a.perform(.retireThis(isForced: true))
        #expect(outcome == .retiredThis(unsent: 1, isForced: true))
        #expect(outcome.text(of: a.store.directory).contains("1 change is not sent, and lost if"))
    }

    /// The transaction that asks looks again.
    @Test func bucketLacksAChangeJustBeforeTheRequest() async throws {
        let (a, b) = try await pair()
        let (store, hasWaited) = try await a.overtaken(
            by: "INSERT INTO sync_state VALUES ('missing_changes', '[[1,1]]')")
        await expectFailure("(changes-missing)") {
            _ = try await store.requestOwnRetirement(of: try await a.id(), isForced: false)
        }
        #expect(hasWaited.value)
        #expect(try await !a.store.isAsked())
        try await a.store.requestRepair()
        try await expectWhole([a, b])
    }

    /// Nothing had to come first when the command looked, and now something does, or the device has
    /// another id.
    @Test(arguments: ["edit", "repair", "rejoin"])
    func looksAgainAsItAsks(what: String) async throws {
        let (a, _) = try await pair()
        let id = try await a.id()
        #expect(
            try await a.store.requestOwnRetirement(of: id, isForced: false) == .awaitsListing)
        try await a.cycle()
        let sql = switch what {
        case "edit": "UPDATE change SET not_sent = 1 WHERE n = 1"
        case "repair": "INSERT INTO sync_state VALUES ('repair', 1)"
        default: "UPDATE meta SET value = randomblob(16) WHERE key = 'device_id'"
        }
        let (store, hasWaited) = try await a.overtaken(by: sql)
        func ask() async throws -> LogStore.OwnRetirement {
            try await store.requestOwnRetirement(of: id, isForced: false, awaitsListing: true)
        }
        if what == "rejoin" {
            await #expect(throws: LogStoreError.lookAgain) { _ = try await ask() }
        } else {
            #expect(try await ask() == .hasToWait)
        }
        #expect(hasWaited.value)
        #expect(try await !a.store.isAsked())
    }

    /// Neither the table nor its index says any more that the edit isn't sent.
    @Test func markDamagedSinceTheLastListing() async throws {
        let (a, b) = try await pair()
        try await a.cycle()
        try await a.addNode()
        try await a.store.setMark(0, "not_sent = 1")
        #expect(try await !a.store.syncState().isListingDue)
        await expectFailure("(changes-missing)") {
            try await a.perform(.retireThis(isForced: false))
        }
        #expect(try await !a.store.isAsked())
        try await a.store.requestRepair()
        #expect(try await a.perform(.retireThis(isForced: false)) == .retiredThis(unsent: 0))
        try await expectWhole([a, b])
    }

    /// The change is marked as sent, also under the new id. The device goes on saying what the
    /// bucket lacks, until a repair sends it.
    @Test func rejoiningSendsNothingThatWasLost() async throws {
        let (a, b) = try await pair()
        try await loseAChange(of: a)
        try await a.cycle()
        let changes = try await a.store.changeIDs()
        #expect(try await a.perform(.retireThis(isForced: true))
            == .retiredThis(unsent: 0, missing: 1, isForced: true))
        try await a.perform(.rejoin)
        for _ in 0..<2 {
            world.clock.advance(by: .seconds(86_400))
            for machine in [a, b] { #expect(try await machine.cycle()?.error == nil) }
            #expect(try await a.store.missingChangesHeld() == 1)
            #expect(try await !b.store.changeIDs().isSuperset(of: changes))
        }
        try await a.store.requestRepair()
        try await expectWhole([a, b])
    }

    /// The daily listing is due, and would show it.
    @Test func bucketLacksAChangeThatNoListingHasShown() async throws {
        let (a, b) = try await pair()
        try await loseAChange(of: a)
        #expect(try await a.store.syncState().isListingDue)
        #expect(try await a.store.missingChangesHeld() == 0)
        await expectFailure("(changes-missing)") {
            try await a.perform(.retireThis(isForced: false))
        }
        try await a.store.requestRepair()
        try await expectWhole([a, b])
    }

    /// No listing can tell then what the bucket lacks, so what is known stays until a repair, and
    /// nothing confirms that everything is sent.
    @Test func newerFormatInTheBucket() async throws {
        let (a, b) = try await pair()
        try await loseAChange(of: a)
        try await a.cycle()
        #expect(try await a.store.missingChangesHeld() == 1)
        let key = "\(testGraph.hex)/ops/v2/x"
        try await world.old.bucket.put(key, .data(Data([1])))
        world.clock.advance(by: .seconds(86_400))
        try await a.cycle()
        #expect(try await !a.store.syncState().isListingDue)
        #expect(try await a.store.missingChangesHeld() == 1)
        #expect(try await a.store.notices().contains { $0.contains("(changes-missing)") })
        await expectFailure("(changes-missing)") {
            try await a.perform(.retireThis(isForced: false))
        }

        try await a.store.requestRepair()
        await expectFailure("(upgrade-needed)") {
            try await a.perform(.retireThis(isForced: false))
        }
        #expect(try await a.store.missingChangesHeld() == 0)
        #expect(try await !a.store.notices().contains { $0.contains("(changes-missing)") })
        #expect(try await !a.store.isAsked())
        try await world.old.bucket.delete(key)
        #expect(try await a.perform(.retireThis(isForced: false)) == .retiredThis(unsent: 0))
        try await expectWhole([a, b])
    }

    /// The listing finds an edit that the index lacks. That is sent, and listed again.
    @Test func listingFindsAnUnsentEdit() async throws {
        let (a, b) = try await pair()
        try await a.cycle()
        let request = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        try await a.addNode()
        let edits = try await a.store.unsentIDs()
        try await a.store.hideUnsent()
        #expect(try await a.finish(request) == .retiredThis(unsent: 0))
        try await b.cycle()
        #expect(try await b.store.changeIDs().isSuperset(of: edits))
        try await expectWhole([a, b])
    }

    /// An engine that has just looked lists at once, and one that is offline goes on waiting.
    @Test func waitsForTheListing() async throws {
        let (a, b) = try await pair()
        try await a.cycle()
        let request = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        world.old.before { _, _ in throw URLError(.notConnectedToInternet) }
        for _ in 0..<2 {
            _ = try await a.device()?.engine.cycle(.due)
            guard case .waiting(let waiting) = try await request.advance() else { throw Stopped() }
            #expect(waiting.isListing && !waiting.hasAsked && waiting.problem != nil)
            #expect("\(waiting)".hasPrefix("Waiting for a listing of the whole bucket"))
        }
        await #expect { try await request.giveUp("no network (test)") } throws: {
            "\($0)".contains("it isn't known whether the bucket lacks anything")
                && "\($0)".hasSuffix("(changes-not-sent)")
        }
        #expect(try await !a.store.isAsked())
        #expect(try await !a.store.syncState().isRetired)
        world.old.before(nil)

        try await a.cycle()
        let again = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        _ = try await a.device()?.engine.cycle(.due)
        #expect(try await a.store.syncState().lastListing != nil)
        #expect(try await a.finish(again) == .retiredThis(unsent: 0))
        try await expectWhole([a, b])
    }

    /// What isn't sent waits for Wi-Fi, which whoever waits for it learns at once. Once the user lets it
    /// go, that is over, also if the engine hasn't said so yet. Without sending, nothing is in the way.
    @Test func saysThatLargeFilesWait() async throws {
        let (a, _) = try await pair()
        try await a.addFile(3)
        try await a.store.setActivity(
            .init(held: .init(changes: 1, files: 1, size: 340_000_000)))
        let request = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        guard case .waiting(let waiting) = try await request.advance() else { throw Stopped() }
        #expect(waiting.problem == EngineActivity.Held.advice(a.store.directory))
        #expect(waiting.needsWiFi)
        try await a.store.sendAnywhere()
        guard case .waiting(let sending) = try await request.advance() else { throw Stopped() }
        #expect(sending.problem == nil && !sending.needsWiFi)
        let forced = try await DeviceRequest.begin(.retireThis(isForced: true), a.store, entry: a)
        guard case .waiting(let other) = try await forced.advance() else { throw Stopped() }
        #expect(other.problem == nil)
    }

    /// The command is killed after the listing. The next one doesn't go by that.
    @Test func stopAfterTheListing() async throws {
        var (a, b) = try await pair()
        _ = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        try await a.cycle()
        #expect(try await a.store.syncState().lastListing != nil)
        a = try await a.restarted()
        #expect(try await !a.store.isAsked())
        try await a.addNode()
        try await a.store.setMark(0, "not_sent = 1")
        await expectFailure("(changes-missing)") {
            try await a.perform(.retireThis(isForced: false))
        }
        try await a.store.requestRepair()
        try await expectWhole([a, b])
    }

    /// The engine stops before the listing that is due, and the next one makes it.
    @Test func stopBeforeTheListing() async throws {
        let (a, b) = try await pair()
        try await a.cycle()
        let request = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        await a.stopEngine()
        guard case .waiting(let waiting) = try await request.advance() else { throw Stopped() }
        #expect(waiting.isListing)
        #expect(try await a.finish(request) == .retiredThis(unsent: 0))
        try await expectWhole([a, b])
    }

    /// Another device, or a second command, retires the device while the first waits for its
    /// listing. Only the first would have noticed that the bucket lacks an edit.
    @Test(arguments: [false, true]) func retiredBeforeTheListing(isByThis: Bool) async throws {
        let (a, b) = try await pair()
        try await a.cycle()
        let request = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        try await a.addNode()
        try await a.store.setMark(0, "not_sent = 1")
        if isByThis {
            let second = try await DeviceRequest.begin(.retireThis(isForced: true), a.store, entry: a)
            #expect(try await a.finish(second) == .retiredThis(unsent: 0, isForced: true))
        } else {
            try await b.perform(.retire(try await a.id()))
        }
        let outcome = try await a.finish(request)
        #expect(outcome == .retiredThis(.init(check: .byAnother, remote: testRemote)))
        let text = outcome.text(of: a.store.directory)
        #expect(text.contains("so it isn't known whether the bucket lacks anything"), "\(text)")
        #expect(text.contains("As far as this device knows, everything was sent to "), "\(text)")
        try await a.perform(.rejoin)
        try await a.store.requestRepair()
        try await expectWhole([a, b])
    }

    /// A command is stopped for days between the listing and its next look.
    @Test func listingFromLongAgo() async throws {
        let (a, b) = try await pair()
        try await a.cycle()
        let request = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        try await a.cycle()
        #expect(try await a.store.syncState().lastListing != nil)
        try await a.addNode()
        try await a.store.setMark(0, "not_sent = 1")
        world.clock.advance(by: .seconds(3 * 86_400))
        await expectFailure("(changes-missing)") { _ = try await a.finish(request) }
        try await a.store.requestRepair()
        try await expectWhole([a, b])
    }

    /// The listing goes on for longer than the command waits without news, and the command that
    /// asked for it is gone. The next one goes on with the same listing.
    @Test(.timeLimit(.forHangs)) func slowListing() async throws {
        let (a, b) = try await pair()
        for _ in 0..<4 {
            try await a.addNode()
            try await a.cycle()
        }
        _ = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        let pages = Shared(0), goesOn = Shared(false)
        world.old.before { request, key in
            guard request == .list, key.hasSuffix("/ops/v1/") else { return }
            if pages.change({ $0 += 1; return $0 }) == 2 {
                while !goesOn.value { try await Task.sleep(for: .milliseconds(10)) }
            }
        }
        world.clock.holdWall()
        let last = try await a.store.uploadProgress()
        let engine = try #require(try await a.device()).engine
        let running = Task { await engine.run() }
        while try await a.store.uploadProgress() == last {
            try await Task.sleep(for: .milliseconds(10))
        }
        let request = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        let alarms = Alarms { goesOn.change { $0 = true } }
        var end: Result<DeviceRequest.Outcome, any Error>
        do {
            end = .success(
                try await request.run(patience: .milliseconds(500), sleep: alarms.sleep))
        } catch {
            end = .failure(error)
        }
        goesOn.change { $0 = true }
        #expect(try end.get() == .retiredThis(unsent: 0))
        #expect(alarms.haveGoneOff)
        let segments = await world.old.bucket.keys.filter { $0.contains("/ops/v1/") }.count
        #expect(segments > 3 && pages.value == (segments + 2) / 3)
        world.old.before(nil)
        running.cancel()
        await running.value
        try await expectWhole([a, b])
    }

    /// A program that waits gives up on listings that always fail at one page.
    @Test func listingsThatFailAtOnePage() async throws {
        let (a, _) = try await pair()
        for _ in 0..<4 {
            try await a.addNode()
            try await a.cycle()
        }
        _ = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        let pages = Shared(0)
        world.old.before { request, key in
            guard request == .list, key.hasSuffix("/ops/v1/") else { return }
            if pages.change({ $0 += 1; return $0 }) % 2 == 0 {
                throw InMemoryObjectStore.Fault(.list).error
            }
        }
        let last = try await a.store.uploadProgress()
        world.clock.advance(by: .seconds(40))
        let engine = try #require(try await a.device()).engine
        _ = await engine.cycle(.due)
        while try await a.store.uploadProgress() == last { await Task.yield() }
        let progress = try await a.store.uploadProgress()
        world.clock.advance(by: .seconds(40))
        _ = await engine.cycle(.due)
        #expect(pages.value == 4)
        try await Task.sleep(for: .milliseconds(100))
        #expect(try await a.store.uploadProgress() == progress)
        world.old.before(nil)
    }

    /// Listings have failed until the engine looks only every five minutes. One that is asked for
    /// begins at once, and if that fails too, the next one soon.
    @Test func listingAfterFailedOnes() async throws {
        let (a, b) = try await pair()
        try await a.cycle()
        world.clock.advance(by: .seconds(86_400))
        let isLost = Shared(true)
        world.old.before { request, key in
            if request == .list, key.hasSuffix("/ops/v1/"), isLost.value {
                throw InMemoryObjectStore.Fault(.list).error
            }
        }
        await a.stopEngine()
        let engine = try #require(try await a.device()).engine
        for _ in 0..<7 {
            _ = await engine.cycle(.due)
            world.clock.advance(by: .seconds(300))
        }
        _ = await engine.cycle(.due)
        _ = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        _ = await engine.cycle(.due)
        isLost.change { $0 = false }
        let request = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        world.clock.advance(by: .seconds(30))
        _ = await engine.cycle(.due)
        #expect(try await a.store.syncState().lastListing != nil)
        #expect(try await a.finish(request) == .retiredThis(unsent: 0))
        try await expectWhole([a, b])
    }

    /// Another program writes between the last upload and the retirement.
    @Test func editMeanwhile() async throws {
        let (a, b) = try await pair()
        let hasRun = beforeWriting(statuses.key(try await a.id())) { try await a.addNode() }
        #expect(try await a.perform(.retireThis(isForced: false)) == .retiredThis(unsent: 1))
        world.old.before(nil)
        #expect(hasRun.value)
        try await expectWhole([a, b])
    }

    /// The bucket has the change and lacks its file, and the repair is about to send it.
    @Test(arguments: [false, true]) func duringTheRepair(isForced: Bool) async throws {
        let (a, b) = try await pair()
        let id = try await a.id()
        let file = try await a.files().sorted()[0]
        try await statuses.loseFile(file)
        try await a.store.requestRepair()
        // Until it is known what the bucket lacks, both wait.
        world.old.before { request, key in
            if request == .list, key.hasSuffix("/ops/v1/") {
                throw InMemoryObjectStore.Fault(.list).error
            }
        }
        let request = try await DeviceRequest.begin(
            .retireThis(isForced: isForced), a.store, entry: a)
        for _ in 0..<2 {
            _ = try await a.device()?.engine.cycle(.now)
            guard case .waiting(let waiting) = try await request.advance() else { throw Stopped() }
            #expect(!waiting.hasAsked)
            #expect(
                "\(waiting)".contains(isForced ? "knows what is missing" : "can take long. --force"))
        }
        world.old.before(nil)
        // This doesn't upload files.
        _ = try await a.device()?.engine.cycle(.now)
        #expect(try await a.store.syncState().repair == .sending)
        #expect(try await a.store.unsentIDs() == [])
        if !isForced {
            // However often the bucket is listed meanwhile, it still lacks the file.
            world.old.before { request, key in
                if request == .put, key.contains("/blobs/") {
                    throw InMemoryObjectStore.Fault(.put).error
                }
            }
            for _ in 0..<3 {
                try await a.cycle()
                guard case .waiting(let waiting) = try await request.advance() else {
                    throw Stopped()
                }
                #expect(!waiting.hasAsked)
            }
            await expectFailure("since the repair of the bucket hasn't ended") {
                _ = try await request.giveUp("Test")
            }
            world.old.before(nil)
        }
        #expect(try await statuses.read(id)?.retired == nil)
        let hasFile = Shared<Bool?>(nil)
        let (key, statuses) = (statuses.key(id), statuses)
        world.old.before { request, asked in
            guard request == .put, asked == key, try await a.store.syncState().isRetiring else {
                return
            }
            let isThere = await statuses.hasFile(file)
            hasFile.change { $0 = isThere }
        }
        #expect(try await a.finish(request) == .retiredThis(
            unsent: 0, isRepairing: isForced, isForced: isForced))
        world.old.before(nil)
        #expect(hasFile.value == !isForced)
        #expect(await statuses.hasFile(file) == !isForced)
        #expect(try await a.store.syncState().repair == (isForced ? .sending : nil))
        // The repair goes on after the rejoin.
        try await expectWhole([a, b])
        #expect(await statuses.hasFile(file))
    }

    /// A repair that is asked for after the request comes first again.
    @Test func repairAfterTheRequest() async throws {
        let (a, b) = try await pair()
        let request = try await DeviceRequest.begin(.retireThis(isForced: true), a.store, entry: a)
        #expect(try await a.store.syncState().isRetiring)
        try await a.store.requestRepair()
        await expectFailure("(repair-requested)") { _ = try await a.finish(request) }
        #expect(try await !a.store.syncState().isRetired)
        try await a.perform(.retireThis(isForced: false))
        try await expectWhole([a, b])
    }

    enum Failure: CaseIterable { case forbidden, noAnswer, forbiddenLater, forbiddenAgain }

    /// Only what is known is said.
    @Test(arguments: Failure.allCases) func failedStatus(kind: Failure) async throws {
        let (a, b) = try await pair()
        let id = try await a.id()
        let key = statuses.key(id)
        let hasFailed = Shared(false)
        world.old.before { request, asked in
            if hasFailed.value, kind != .forbiddenAgain || request == .put {
                throw kind == .noAnswer ? InMemoryObjectStore.Fault(.get).error : Self.forbidden
            }
            guard kind != .noAnswer, request == .put, asked == key else { return }
            hasFailed.change { $0 = true }
            throw kind == .forbidden ? Self.forbidden : InMemoryObjectStore.Fault(.put).error
        }
        world.old.after { request, asked in
            guard request == .put, asked == key else { return }
            hasFailed.change { $0 = true }
            throw InMemoryObjectStore.Fault(.put).error
        }
        await expectFailure(
            kind == .forbidden
                ? shellCommand("ge sync pause", shellQuoted(a.store.directory.path))
                    + ". Or retire this device from another one (not-retired)"
                : "Couldn't confirm whether this device was retired. Check its status after "
                    + "reconnecting"
        ) { try await a.perform(.retireThis(isForced: true)) }
        world.old.before(nil)
        statuses.watch()
        #expect(try await !a.store.isAsked())
        #expect(try await a.store.syncState().retiring == (
            kind == .forbidden || kind == .forbiddenAgain ? nil : id))
        world.clock.advance(by: .seconds(3_600))
        #expect(try await a.cycle()?.state == (kind == .noAnswer ? .retired : .syncing))
        #expect((try await statuses.read(id)?.retired != nil) == (kind == .noAnswer))
        try await a.addNode()
        try await expectWhole([a, b])
    }

    /// A refused write can be one that took effect, and then nobody can say.
    @Test(arguments: [false, true]) func refusedWrite(isOwn: Bool) async throws {
        let (a, b) = try await pair()
        let id = try await (isOwn ? a : b).id()
        let key = statuses.key(id)
        let isLost = Shared(false)
        world.old.before { request, asked in
            if isLost.value, request == .get, asked == key { throw Self.forbidden }
        }
        world.old.after { request, asked in
            guard request == .put, asked == key else { return }
            isLost.change { $0 = true }
            throw InMemoryObjectStore.Fault(.put).error
        }
        await expectFailure("(retirement-unconfirmed)") {
            try await a.perform(isOwn ? .retireThis(isForced: true) : .retire(id))
        }
        world.old.before(nil)
        statuses.watch()
        #expect(try await statuses.read(id)?.retired != nil)
        try await expectWhole([a, b])
    }

    /// The retirement doesn't wait for an upload that has begun.
    @Test func endsTheUpload() async throws {
        let (a, b) = try await pair()
        try await a.addNode()
        let isAsked = Shared(false)
        world.old.before { [store = a.store] request, key in
            guard request == .put, key.contains("/ops/v1/") else { return }
            let now = try await store.requestOwnRetirement(of: store.deviceID(), isForced: true)
            isAsked.change { $0 = now == .isAsked }
        }
        try await a.cycle()
        world.old.before(nil)
        #expect(isAsked.value)
        #expect(try await a.store.unsentIDs().count == 1)
        #expect(try await a.cycle()?.state == .retired)
        #expect(try await a.store.unsentIDs().count == 1)
        try await expectWhole([a, b])
    }

    /// Another device does it just before.
    @Test func retiredByBoth() async throws {
        let (a, b) = try await pair()
        let id = try await a.id()
        let key = statuses.key(id), writes = Shared(0)
        world.old.before { request, asked in
            guard request == .put, asked == key,
                writes.change({ $0 += 1; return $0 }) == 1
            else { return }
            try await b.perform(.retire(id))
        }
        try await a.perform(.retireThis(isForced: false))
        world.old.before(nil)
        // It looks at the status after the refusal instead of writing again.
        #expect(writes.value == 2)
        #expect(try await statuses.read(id)?.retired?.by == (try await b.id()))
        try await expectWhole([a, b])
    }

    /// The user has just added the key, and the engine hasn't looked for it again.
    @Test func withANewKey() async throws {
        var (a, b) = try await pair()
        a = try await a.restarted()
        await world.keys.set(nil, graph: testGraph, id: testKeys().id)
        #expect(try await a.cycle()?.error?.contains("(key-needed)") == true)
        await world.keys.add(testKeys())
        let id = try await b.id()
        try await a.store.requestRetirement(of: id)
        _ = try await a.device()?.engine.cycle()
        #expect(try await statuses.read(id)?.retired != nil)
        try await expectWhole([a, b])
    }

    /// While the engine reads the status, the command takes the request back, or the user
    /// asks for a repair.
    @Test(arguments: [false, true]) func droppedMeanwhile(isRepair: Bool) async throws {
        var (a, b) = try await pair()
        a = try await a.restarted()
        let key = statuses.key(try await a.id())
        #expect(try await a.store.requestOwnRetirement(of: try await a.id(), isForced: true) == .isAsked)
        world.old.after { [store = a.store] request, asked in
            guard request == .get, asked == key else { return }
            if isRepair {
                try await store.requestRepair()
            } else {
                try await store.dropRequests()
            }
        }
        _ = try await a.device()?.engine.cycle(.now)
        statuses.watch()
        #expect(try await statuses.read(try await a.id())?.retired == nil)
        try await expectWhole([a, b])
    }

    /// A device that has just retired itself can't retire others.
    @Test func otherRequestsOfARetiredDevice() async throws {
        let (a, b) = try await pair()
        // The engine takes them by their ids.
        try await a.store.run(
            """
            INSERT INTO device (device, count, read_to, retire_requested_ms)
            VALUES (X'\(String(repeating: "ff", count: 16))', 0, 0, \(world.clock.wall))
            """)
        try await a.perform(.retireThis(isForced: true))
        #expect(try await !a.store.isAsked())
        let last = DeviceID(uncheckedBytes: Data(repeating: 0xff, count: 16))
        #expect(try await a.store.retirement(of: last)?.error?.contains("(device-retired)") == true)
        try await a.store.run("DELETE FROM device WHERE retire_error IS NOT NULL")
        try await expectWhole([a, b])
    }

    /// The device isn't retired, and the user learns why.
    @Test func changeThatCannotBeSent() async throws {
        let (a, _) = try await pair()
        let known = try await a.files()
        try await a.addFile(9)
        let file = try #require(try await a.files().subtracting(known).first)
        let path = a.store.blobs.url(for: file).path
        chmod(path, 0)
        let request = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        await expectFailure("since 1 change is not uploaded yet: upload blocked") {
            _ = try await a.finish(request)
        }
        #expect(try await !a.store.syncState().isRetired)
        #expect(try await a.perform(.retireThis(isForced: true)) == .retiredThis(unsent: 1, isForced: true))
        chmod(path, 0o644)
    }

    // MARK: Rejoining

    /// A change came while the program was too old for it. It is here already, so the graph would
    /// lack it for no reason if a retired device didn't apply it after the update.
    @Test func appliesAfterAnUpdate() async throws {
        let (a, b) = try await pair()
        try await a.addNode()
        for machine in [a, b] { try await machine.cycle() }
        let contents = try await b.store.contents()
        let change = try await b.store.syncState().newestChange
        try await b.store.run(
            """
            DELETE FROM node_time WHERE n IN (SELECT n FROM node WHERE change = \(change));
            DELETE FROM node WHERE change = \(change);
            UPDATE change SET state = 2, device = NULL, hlc_wall = NULL, hlc_counter = NULL
            WHERE n = \(change)
            """)
        try await b.perform(.retireThis(isForced: false))
        #expect(try await b.store.count("change WHERE state = 2") == 1)

        let updated = try await b.restarted()
        world.old.before { request, _ in throw InMemoryObjectStore.Fault(request).error }
        let cycle = try #require(try await updated.cycle())
        #expect(cycle.state == .retired)
        #expect(cycle.updatedDevices == [try await a.id()])
        #expect(try await updated.store.contents() == contents)
        world.old.before(nil)
        _ = try await updated.store.dismissNotices()
        try await expectWhole([a, updated])
    }

    /// A device that isn't retired, such as a copy that is to be told from its original.
    @Test func rejoinsAlive() async throws {
        let (a, b) = try await pair()
        let id = try await a.id()
        try await a.addFile(9)
        // This would mean the old id, which a copy may use.
        #expect(try await a.store.requestOwnRetirement(of: try await a.id(), isForced: true) == .isAsked)
        try await a.perform(.rejoin)
        #expect(try await statuses.read(id)?.retired == nil)
        try await expectWhole([a, b])
        #expect(try await a.store.label(of: id) == "Mac (\(id.hex.prefix(6)))")
        // The user retires the old id by hand.
        try await a.perform(.retire(id))
        #expect(try await a.cycle()?.state == .syncing)
        try await expectWhole([a, b])
    }

    /// The entry names another bucket. As a new device, the graph would sync no more than before, so
    /// it is refused at once, and no engine carries out a request that is there.
    @Test(arguments: [false, true]) func rejoinsOnlyInItsPlace(isRetired: Bool) async throws {
        let (a, _) = try await pair()
        if isRetired { try await a.perform(.retireThis(isForced: false)) }
        let id = try await a.id()
        await a.set(ConfiguredGraph(testGraph, remote: newOptions))
        await expectFailure("(remote-changed)") { try await a.perform(.rejoin) }
        #expect(try await !a.store.isAsked())
        try await a.store.requestRejoin(of: id)
        #expect(try await a.cycle()?.state == .remoteChanged)
        #expect(try await a.id() == id)
        #expect(await world.new.bucket.requestCounts == [:])
    }

    /// Nothing that the engine knew of the old id is used for the new one, also while it
    /// can't look into the bucket at first.
    @Test func beginsAnew() async throws {
        let (a, b) = try await pair()
        let old = try await a.id()
        try await a.addNode()
        let directory = statuses.remote.key(.directory), failures = Shared(0)
        let isListed = Shared<Bool?>(nil)
        world.old.before { [statuses] request, key in
            // One look is before the new id, and one after it.
            if request == .get, key == directory, failures.change({ $0 += 1; return $0 }) <= 2 {
                throw Self.forbidden
            }
            if request == .put, key.contains("/devices/v1/"), key != directory {
                let ids = try await statuses.directory()
                isListed.change { $0 = ids.contains { $0 != old && key == statuses.key($0) } }
            }
        }
        try await a.perform(.rejoin)
        world.old.before(nil)
        #expect(isListed.value == true)
        let new = try await a.id()
        let segments = await world.old.bucket.keys.filter {
            $0.contains("/ops/v1/") && $0.contains(new.hex)
        }
        #expect(segments.count == 1, "\(segments)")
        #expect(try await statuses.read(new)?.count == 1)
        try await expectWhole([a, b])
    }

    /// The request goes with the old id, so a stop gives no second new one.
    @Test func oneIDForARequest() async throws {
        let (a, b) = try await pair()
        let old = try await a.id()
        try await b.perform(.retire(old))
        try await a.cycle()
        try await a.store.requestRejoin(of: old)
        let copy = Shared<Machine?>(nil)
        world.commit.change {
            $0 = {
                if copy.value != nil { throw Stopped() }
                let now = try a.copied(ConfiguredGraph(testGraph, remote: oldOptions))
                if try now.idOnDisk() == old { return }
                copy.change { $0 = now }
                throw Stopped()
            }
        }
        try await a.cycle()
        world.commit.change { $0 = {} }
        let again = try #require(copy.value)
        let new = try await again.id()
        #expect(try await !again.store.isAsked())
        for _ in 0..<2 { try await again.cycle() }
        #expect(try await again.id() == new)
        #expect(try await statuses.directory() == [old, new, try await b.id()])
        try await expectWhole([again, b])
        // It is on stable storage before anything is written under the new id.
        try await again.store.requestRejoin(of: new)
        #expect(try await again.store.becomeNewDevice(isStopped: { false }))
        #expect(try await again.store.isFlushed())
    }

    /// Of two copies with one id, both stop, and each can rejoin with an id of its own.
    @Test func copies() async throws {
        let (a, b) = try await pair()
        let copy = try a.copied(ConfiguredGraph(testGraph, remote: oldOptions))
        try await copy.addFile(9)
        try await a.addNode()
        try await a.perform(.retireThis(isForced: false))
        #expect(try await copy.cycle()?.state == .retired)
        #expect(try await copy.store.unsentIDs().count == 1)
        try await a.perform(.rejoin)
        try await copy.perform(.rejoin)
        #expect(try await a.id() != copy.id())
        try await expectWhole([a, b, copy])
    }

    /// The device has created the directory without having learned so. It finds that out
    /// before it takes another id.
    @Test func rejoinsDuringTheFirstSync() async throws {
        var a = try await world.local()
        try await a.add(to: oldOptions, canLook: false)
        let id = try await a.id()
        let key = statuses.remote.key(.directory)
        let isLost = Shared(false)
        world.old.after { request, asked in
            if request == .put, asked == key { isLost.change { $0 = true } }
            if isLost.value { throw InMemoryObjectStore.Fault(.put).error }
        }
        try await a.cycle()
        #expect(try await a.store.syncState().isFirstSyncPending)
        #expect(try await statuses.directory() == [id])
        let request = try await DeviceRequest.begin(.rejoin, a.store, entry: a)
        try await a.cycle()
        #expect(try await a.id() == id)
        guard case .waiting(let waiting) = try await request.advance() else { throw Stopped() }
        #expect(waiting.isFirstSyncPending)
        statuses.watch()
        a = try await a.restarted()
        world.clock.advance(by: .seconds(300))
        try await a.store.renewRequest(of: nil)
        for _ in 0..<2 { #expect(try await a.cycle()?.error == nil) }
        #expect(try await a.id() != id)
        #expect(try await statuses.directory() == [id, try await a.id()])
        try await expectWhole([a])
    }

    /// The same for a retirement with --force. No status goes up before the device knows that the
    /// place is its own, or another copy of the graph could take it for a device that syncs there.
    @Test func retiresDuringTheFirstSync() async throws {
        var a = try await world.local()
        try await a.add(to: oldOptions, canLook: false)
        let id = try await a.id()
        let key = statuses.remote.key(.directory)
        let isLost = Shared(false)
        world.old.after { request, asked in
            if request == .put, asked == key { isLost.change { $0 = true } }
            if isLost.value { throw InMemoryObjectStore.Fault(.put).error }
        }
        let request = try await DeviceRequest.begin(
            .retireThis(isForced: true), a.store, entry: a)
        try await a.cycle()
        guard case .waiting(let waiting) = try await request.advance() else { throw Stopped() }
        #expect(waiting.isFirstSyncPending && !waiting.hasAsked)
        #expect(try await statuses.directory() == [id])
        #expect(try await statuses.read(id) == nil)

        statuses.watch()
        a = try await a.restarted()
        world.clock.advance(by: .seconds(300))
        let wasPending = Shared<Bool?>(nil)
        let status = statuses.key(id)
        world.old.before { [store = a.store] request, asked in
            guard request == .put, asked == status else { return }
            let isPending = try await store.syncState().isFirstSyncPending
            wasPending.change { $0 = $0 == true || isPending }
        }
        try await a.perform(.retireThis(isForced: true))
        world.old.before(nil)
        #expect(wasPending.value == false)
        #expect(try await statuses.read(id)?.retired != nil)
        try await expectWhole([a])
    }

    /// The first-sync check stops the device, and the requests go.
    @Test(arguments: [DeviceRequest.Kind.rejoin, .retireThis(isForced: true)], [false, true])
    func refusedFirstSync(kind: DeviceRequest.Kind, isKnown: Bool) async throws {
        let original = try await world.local()
        let copy = try original.copied()
        try await original.add(to: oldOptions)
        try await original.cycle()
        try await copy.add(to: oldOptions, canLook: false)
        if isKnown { try await copy.cycle() }
        let id = try await copy.id()
        let request = try await DeviceRequest.begin(kind, copy.store, entry: copy)
        try await copy.cycle()
        #expect(try await !copy.store.isAsked())
        await #expect { _ = try await request.advance() } throws: {
            "\($0)".contains("ge sync join --merge") && "\($0)".contains("(graph-already-exists)")
        }
        #expect(try await copy.id() == id)
        #expect(try await statuses.directory() == [try await original.id()])
        // The merge is the way on.
        try await copy.recovery.carryOut(
            try await copy.planMerge(into: testGraph, at: oldOptions))
        try await expectWhole([original, copy])
    }

    /// The new id couldn't be added to such a list.
    @Test(arguments: [false, true]) func newerDirectory(isRetired: Bool) async throws {
        let (a, b) = try await pair()
        let id = try await a.id()
        if isRetired {
            try await b.perform(.retire(id))
            try await a.cycle()
        }
        let key = statuses.remote.key(.directory)
        let old = try #require(await world.old.bucket.object(key))
        try await world.old.bucket.put(
            key, .data(try testKeys().seal(Data([0x82, 0x02, 0xff]), as: .directory)))
        await expectFailure("(upgrade-needed)") { try await a.perform(.rejoin) }
        #expect(try await a.store.syncState().lastError?.contains("(upgrade-needed)") == true)
        #expect(try await a.id() == id)
        #expect(try await !a.store.isAsked())
        try await world.old.bucket.put(key, .data(old))
        try await a.perform(.rejoin)
        #expect(try await a.id() != id)
        if isRetired { try await expectWhole([a, b]) }
    }

    /// A merge gives a new id already, so a request from before gives no second one, and
    /// retires nobody in the target.
    @Test(arguments: [false, true]) func mergeDropsRequests(isRetired: Bool) async throws {
        let target = try await world.synced(targetGraph, newOptions, 50)
        let (a, b) = try await pair()
        if isRetired {
            try await b.perform(.retire(try await a.id()))
            try await a.cycle()
        }
        try await a.store.requestRejoin(of: try await a.id())
        if !isRetired {
            try await a.store.requestRetirement(of: try await b.id())
            #expect(try await a.store.requestOwnRetirement(of: try await a.id(), isForced: true) == .isAsked)
        }
        // This step alone.
        await a.set(ConfiguredGraph(targetGraph, remote: newOptions))
        try await a.store.merge(into: targetGraph, at: otherRemote)
        #expect(try await !a.store.isAsked())
        let id = try await a.id()
        for _ in 0..<2 { #expect(try await a.cycle()?.state == .syncing) }
        #expect(try await a.id() == id)
        let (changes, files) = try await everything([target, a])
        try await world.expectWhole([target, a], holding: changes, files: files)
    }

    // MARK: While it is joining

    /// It writes no live status, goes on refusing edits, and after a rejoin reads on from
    /// what it has.
    @Test func whileJoining() async throws {
        let a = try await world.synced(testGraph, oldOptions)
        for _ in 0..<4 {
            try await a.addNode()
            try await a.cycle()
        }
        let store = try await world.setup(oldOptions).join(
            testGraph, at: temporaryGraphDirectory(), in: world.old, options: world.options)
        let b = try Machine(world, store.directory, ConfiguredGraph(testGraph, remote: oldOptions))
        /// Segments can't be fetched after so many, nor can anything be written.
        func fail(after count: Int, canWrite: Bool) {
            let fetched = Shared(0)
            world.old.before { request, key in
                let isSegment = request == .get && key.contains("/ops/v1/")
                if isSegment && fetched.change({ $0 += 1; return $0 }) > count
                    || request == .put && !canWrite
                {
                    throw InMemoryObjectStore.Fault(request).error
                }
            }
        }
        func fetched() -> Int {
            world.old.gets.filter { $0.key.contains("/ops/v1/") }.values.reduce(0, +)
        }
        fail(after: 2, canWrite: true)
        try await b.cycle()
        let (id, first) = (try await b.id(), try await a.id())
        let read = try #require(try await b.store.historyProgress()).read
        #expect(read == 2)
        #expect(try await statuses.directory() == [first])
        // Another device can't retire it.
        await expectFailure("(device-has-no-status)") { try await a.perform(.retire(id)) }

        // An attempt that fails leaves nothing of the id in the bucket, also later.
        fail(after: 0, canWrite: false)
        await expectFailure("(not-retired)") { try await b.perform(.retireThis(isForced: false)) }
        fail(after: 0, canWrite: true)
        try await b.cycle()
        #expect(try await statuses.directory() == [first])
        #expect(try await statuses.read(id) == nil)

        let outcome = try await b.perform(.retireThis(isForced: false))
        #expect(outcome.text(of: b.store.directory) == "This device is retired, and no longer syncs. "
            + "It was still joining, so it had nothing to send")
        #expect(statuses.live.value[id] == nil)
        #expect(try await statuses.directory() == [first, id])
        #expect(try await b.store.maintenance() == .joining)
        await expectFailure("graph-in-maintenance") { try await b.addNode() }
        world.old.before(nil)
        #expect(try await b.cycle()?.state == .retired)

        let before = fetched()
        try await b.perform(.rejoin)
        try await b.cycle()
        #expect(try await b.store.maintenance() == nil)
        // Only what it lacked.
        #expect(try await fetched() - before == b.store.countOfSegments() - read)
        try await b.addNode()
        try await expectWhole([a, b])
    }

    // MARK: With a merge or a move

    func kind(_ name: String, _ other: Machine) async throws -> DeviceRequest.Kind {
        switch name {
        case "another": .retire(try await other.id())
        case "this": .retireThis(isForced: true)
        default: .rejoin
        }
    }

    /// The engine hasn't got to the request when the graph is merged. It goes, and
    /// nothing is carried out in the target.
    @Test(arguments: ["another", "this", "rejoin"])
    func openWhenTheGraphIsMerged(name: String) async throws {
        let target = try await world.synced(targetGraph, newOptions, 50)
        let (a, b) = try await pair()
        let ids = [try await a.id(), try await b.id()]
        let plan = try await a.planMerge()
        let report = try await a.look()
        let request = try await DeviceRequest.begin(try await kind(name, b), a.store, entry: a)
        #expect(try await a.store.isAsked())
        try await a.recovery.carryOut(plan, after: report)
        // The next engine first takes the graph there.
        _ = try await a.device()
        #expect(try await !a.store.isAsked())
        await expectFailure("(look-again)") { _ = try await request.advance() }
        let id = try await a.id()
        #expect(id != ids[0])
        for _ in 0..<2 { #expect(try await a.cycle()?.state == .syncing) }
        #expect(try await a.id() == id)
        for id in ids { #expect(try await statuses.read(id)?.retired == nil) }
        try await b.leave(into: targetGraph)
        let machines = [target, a, b]
        let (changes, files) = try await everything(machines)
        try await world.expectWhole(machines, holding: changes, files: files)
    }

    /// The engine carries it out between the look and the step.
    @Test(arguments: ["another", "this", "rejoin"], [false, true])
    func doneBeforeTheStep(name: String, isMerge: Bool) async throws {
        if isMerge { _ = try await world.synced(targetGraph, newOptions, 50) }
        let (a, b) = try await pair()
        let plan = try await a.plan(into: isMerge ? targetGraph : nil)
        let report = try await a.look()
        try await a.perform(try await kind(name, b))
        let id = try await a.id()
        let failure = name == "rejoin"
            ? "(look-again)" : name == "this" && !isMerge ? "(device-retired)" : nil
        if let failure {
            await expectFailure(failure) { try await a.recovery.carryOut(plan, after: report) }
            #expect(await a.entry == ConfiguredGraph(testGraph, remote: oldOptions))
            #expect(try await a.id() == id)
        } else {
            try await a.recovery.carryOut(plan, after: report)
            #expect(try await a.cycle()?.state == .syncing)
            #expect(try await a.hasLeft(for: isMerge ? targetGraph : testGraph))
            #expect(try await a.store.unsentIDs() == [])
        }
    }

    /// The look asks for a repair, which ends a request to retire this device. After a
    /// rejoin, the graph is another device, and the user begins again.
    @Test(arguments: ["another", "this", "rejoin"]) func openWhenTheLookBegins(
        name: String
    ) async throws {
        let (a, b) = try await pair()
        let other = try await b.id()
        let request = try await DeviceRequest.begin(try await kind(name, b), a.store, entry: a)
        if name == "rejoin" {
            await expectFailure("(look-again)") { _ = try await a.look() }
            #expect(try await a.look().isComplete)
            return
        }
        let report = try await a.look()
        #expect(report.isComplete, "\(report)")
        #expect(try await a.store.syncState().isRetired == false)
        if name == "this" {
            await expectFailure("(repair-requested)") { _ = try await request.advance() }
        } else {
            #expect(try await statuses.read(other)?.retired != nil)
            #expect(report.otherDevices == [])
        }
    }

    /// This device is retired while the look waits, on the user's own request.
    @Test func retiresItselfDuringTheLook() async throws {
        let (a, _) = try await pair()
        let look = try await LastLook.begin(a.store, configured: testPlace)
        for _ in 0..<5 where try await a.store.syncState().repair != nil { try await a.cycle() }
        try await a.perform(.retireThis(isForced: true))
        guard case .ended(let report) = try await look.advance() else { throw Stopped() }
        #expect(report.unfinished?.contains("(device-retired)") == true)
    }

    /// The engine would forget a request to retire a device with the old bucket, and
    /// would report a rejoin as something else.
    @Test(arguments: ["another", "this", "rejoin"]) func whileAMoveIsPending(
        name: String
    ) async throws {
        let (a, b) = try await pair()
        try await b.leave(into: nil)
        try await b.cycle()
        try await a.ask(into: nil)
        let kind = try await kind(name, b)
        let id = try await a.id()
        await expectFailure("(move-pending)") { try await a.perform(kind) }
        #expect(try await !a.store.isAsked())
        #expect(try await a.cycle()?.state == .syncing)
        #expect(try await a.id() == id)
        try await a.perform(kind)
    }

    /// A stop at any point while the graph leaves with a request open. Resuming ends
    /// what was begun, and nothing of the request is done in another bucket.
    @Test(arguments: ["another", "this", "rejoin"], [false, true])
    func stopsWhileLeaving(name: String, isMerge: Bool) async throws {
        var step = 0
        var isDone = false
        while !isDone {
            let test = RetiringTests()
            let world = test.world
            let graph = isMerge ? targetGraph : testGraph
            if isMerge { _ = try await world.synced(targetGraph, newOptions, 50) }
            var (a, b) = try await test.pair()
            let plan = try await a.plan(into: isMerge ? targetGraph : nil)
            let report = try await a.look()
            _ = try await DeviceRequest.begin(try await kind(name, b), a.store, entry: a)
            let ids = [try await a.id(), try await b.id()]
            let stop = world.stop(after: step)
            _ = try? await a.recovery.carryOut(plan, after: report)
            isDone = stop.events.value <= step
            stop.isOn.change { $0 = false }

            a = try await a.restarted()
            try await a.recovery.resume()
            _ = try await a.device()
            #expect(await a.entry?.origin == nil)
            #expect(await a.entry?.isStopped == false)
            let isMerged = try await a.store.graphID() == targetGraph
            if isMerged { #expect(try await !a.store.isAsked(), "step \(step)") }
            let id = try await a.id()
            #expect(try await a.cycle()?.state != .remoteChanged)
            if isMerged {
                #expect(try await a.id() == id)
                for id in ids { #expect(try await test.statuses.read(id)?.retired == nil) }
            }
            if await a.entry?.remote == newOptions {
                #expect(try await a.hasLeft(for: graph), "step \(step)")
                #expect(try await !a.store.isAsked(), "step \(step)")
                #expect(try await a.id() == id, "step \(step)")
            }
            step += World.stepsPerStop == 1 ? 1 : 3
        }
        #expect(step > 6, "\(step)")
    }

    /// What the app shows, through the life of a device.
    @Test func stateInShort() async throws {
        func state(_ machine: Machine) async throws -> GraphSyncState {
            try await GraphSyncState(of: machine.store, machine.entry)
        }
        let start = Date()
        let (a, b) = try await pair()
        let synced = try await state(a)
        #expect(synced.isSynced && synced.unsent == 0 && synced.lastError == nil)
        #expect(!synced.isRetired && synced.pausedSince == nil && synced.recoveries.isEmpty)
        // It is kept in milliseconds.
        #expect(try start.addingTimeInterval(-0.001)...Date() ~= #require(synced.lastSynced))

        try await a.addNode()
        try await a.store.setLastErrors(["It failed (test)"])
        let waiting = try await state(a)
        #expect(waiting.unsent == 1 && waiting.lastError == "It failed (test)")
        #expect(waiting.lastSynced == synced.lastSynced)
        try await a.recovery.pause()
        #expect(try await state(a).pausedSince == a.entry?.pausedSince)
        #expect(try await state(a).pausedSince != nil)

        _ = try await b.perform(.retireThis(isForced: false))
        #expect(try await state(b).isRetired)
    }

    // MARK: Pausing

    @Test func pauses() async throws {
        let (a, b) = try await pair()
        try await a.addNode()
        try await a.recovery.pause()
        let since = try #require(await a.entry?.pausedSince)
        #expect(abs(since.timeIntervalSinceNow) < 60)
        try await a.recovery.pause()
        #expect(await a.entry?.pausedSince == since)
        #expect(try await a.cycle() == nil)
        for kind in [
            DeviceRequest.Kind.retire(try await b.id()), .retireThis(isForced: true), .rejoin,
        ] {
            await #expect { try await a.perform(kind) } throws: {
                "\($0)".contains("ge sync resume") && "\($0)".contains("(graph-paused)")
            }
        }
        #expect(try await !a.store.isAsked())
        let id = try await a.id()
        try await a.recovery.resume()
        #expect(await a.entry == ConfiguredGraph(testGraph, remote: oldOptions))
        #expect(try await a.cycle()?.sent == 1)
        #expect(try await a.id() == id)
        try await expectWhole([a, b])
    }

    /// A pause before the engine got to the request. The command takes it back, unless
    /// the graph is resumed before the command looks.
    @Test(arguments: ["another", "this", "rejoin"], [false, true])
    func pausedMeanwhile(kind: String, isResumed: Bool) async throws {
        let (a, b) = try await pair()
        let (id, other) = (try await a.id(), try await b.id())
        let request = try await DeviceRequest.begin(
            kind == "another" ? .retire(other)
                : kind == "this" ? .retireThis(isForced: true) : .rejoin,
            a.store, entry: a)
        try await a.recovery.pause()
        if !isResumed {
            await expectFailure("(graph-paused)") { _ = try await request.advance() }
            #expect(try await !a.store.isAsked())
        }
        try await a.recovery.resume()
        if isResumed {
            _ = try await a.finish(request)
        } else {
            #expect(try await a.cycle()?.state == .syncing)
        }
        #expect(try await (a.id() != id) == (isResumed && kind == "rejoin"))
        #expect(
            try await (statuses.read(id)?.retired != nil) == (isResumed && kind == "this"))
        #expect(
            try await (statuses.read(other)?.retired != nil) == (isResumed && kind == "another"))
        try await expectWhole([a, b])
    }

    // MARK: With an engine that runs by itself

    @Test(.timeLimit(.forHangs)) func runs() async throws {
        let (a, b) = try await pair()
        // Without an engine, nothing stays asked.
        for kind in [
            DeviceRequest.Kind.retire(try await b.id()), .retireThis(isForced: false), .rejoin,
        ] {
            let alone = try a.copied(ConfiguredGraph(testGraph, remote: oldOptions))
            await expectFailure("(sync-service-not-running)") {
                _ = try await DeviceRequest.begin(kind, alone.store, entry: alone).run()
            }
            #expect(try await !alone.store.isAsked())
        }

        world.clock.holdWall()
        let device = try #require(try await a.device())
        let engine = Task { await device.engine.run() }
        let old = try await b.id()
        let retired = try await DeviceRequest.begin(.retire(old), a.store, entry: a).run()
        #expect(retired.text(of: a.store.directory).contains("is retired"))
        world.old.before { _, _ in throw InMemoryObjectStore.Fault(.put).error }
        try await a.addNode()
        await device.engine.wake(.now)
        let waits = Shared<[DeviceRequest.Waiting]>([])
        await expectFailure("(changes-not-sent)") {
            _ = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
                .run(patience: .milliseconds(200)) { now in waits.change { $0.append(now) } }
        }
        #expect(waits.value.last?.unsent == 1)
        world.old.before(nil)
        await device.engine.wake(.now)
        #expect(
            try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a).run()
                == .retiredThis(unsent: 0))
        // The engine of a retired device still watches for this.
        let changes = await a.store.changes()
        let new = try await DeviceRequest.begin(.rejoin, a.store, entry: a).run()
        #expect(new == .rejoined(as: try await a.id()))
        let id = try await a.id()
        for await _ in changes where try await statuses.read(id) != nil { break }
        await device.engine.stop()
        await engine.value
        try await expectWhole([a, b])
    }

    // MARK: Stops

    enum Step: CaseIterable, Sendable { case another, this, forced, rejoin, rejoinAlive }

    /// The machine loses its power after a request, a transaction or in between, and all
    /// that it has is what was on its disk then. The user finds out what became of the
    /// request, and asks again if need be.
    @Test(arguments: Step.allCases) func stopsAnywhere(kind: Step) async throws {
        var step = 0
        var isDone = false
        while !isDone {
            let test = RetiringTests()
            let (world, statuses) = (test.world, test.statuses)
            var (a, b) = try await test.pair()
            let old = try await a.id()
            try await b.addNode()
            try await b.cycle()
            let request: DeviceRequest.Kind
            switch kind {
            case .another: request = .retire(try await b.id())
            case .this: request = .retireThis(isForced: false)
            case .forced: request = .retireThis(isForced: true)
            case .rejoin, .rejoinAlive: request = .rejoin
            }
            if kind == .rejoin {
                try await b.perform(.retire(old))
                try await a.cycle()
            }
            try await a.addFile(9)

            let events = Shared(0), copy = Shared<Machine?>(nil), isOn = Shared(true)
            let (last, original) = (step, a)
            let stop: @Sendable () throws -> Void = {
                guard isOn.value else { return }
                if copy.value == nil, events.change({ $0 += 1; return $0 }) > last {
                    let now = try original.copied(ConfiguredGraph(testGraph, remote: oldOptions))
                    copy.change { $0 = now }
                }
                if copy.value != nil { throw Stopped() }
            }
            world.event.change { $0 = stop }
            world.commit.change { $0 = stop }
            _ = try? await a.perform(request)
            for _ in 0..<2 { _ = try? await a.cycle() }
            isOn.change { $0 = false }
            isDone = copy.value == nil
            a = copy.value ?? a

            world.clock.advance(by: .seconds(86_400))
            for _ in 0..<2 { try await a.cycle() }
            switch kind {
            case .another:
                if try await statuses.read(try await b.id())?.retired == nil {
                    try await a.perform(request)
                }
                #expect(try await b.cycle()?.state == .retired)
            case .this, .forced:
                if try await !a.store.syncState().isRetired { try await a.perform(request) }
                #expect(try await statuses.read(old)?.retired != nil)
                if kind == .this {
                    #expect(try await a.store.unsentIDs() == [])
                    for file in try await a.files() { #expect(await statuses.hasFile(file)) }
                }
            case .rejoin, .rejoinAlive:
                let count = try await statuses.directory().count
                #expect(count == (try await a.id() == old ? 2 : 3), "after \(step)")
                if try await a.id() == old { try await a.perform(request) }
                #expect(try await !a.store.syncState().isRetired)
            }
            try await test.expectWhole([a, b])
            for machine in [a, b] { #expect(try await machine.store.syncState().retiring == nil) }
            // It has few requests.
            step += kind == .forced ? 1 : World.stepsPerStop
        }
        #expect(step > (kind == .forced ? 4 : 13), "\(step)")
    }

    // MARK: At random

    /// Devices and copies of them are edited, retire themselves and each other, rejoin,
    /// repair, pause, and are stopped and restarted, while requests fail and answers are
    /// lost. No retired id becomes live again, a device that retires itself without
    /// force has sent everything, and in the end nothing is lost.
    @Test(arguments: 0..<SyncEngineTests.seeds) func anyRetirement(seed: Int) async throws {
        var random = SplitMix(state: UInt64(seed) &* 0x9e37_79b9 &+ 43)
        func chance(_ percent: Int) -> Bool { Int.random(in: 0..<100, using: &random) < percent }
        var machines = [try await world.synced(testGraph, oldOptions)]
        for _ in 0..<2 { machines.append(try await world.joined(testGraph, oldOptions)) }
        let faults = Shared((percent: 0, left: Int.max, random: SplitMix(state: UInt64(seed) &+ 7)))
        world.event.change {
            $0 = {
                try faults.change { faults -> Result<Void, any Error> in
                    faults.left -= 1
                    if faults.left < 0 { return .failure(Stopped()) }
                    guard Int.random(in: 0..<100, using: &faults.random) < faults.percent
                    else { return .success(()) }
                    return .failure(InMemoryObjectStore.Fault(.get).error)
                }.get()
            }
        }
        world.commit.change {
            $0 = {
                if faults.change({ $0.left -= 1; return $0.left }) < 0 { throw Stopped() }
            }
        }
        let editor = SyncEngineTests()
        for _ in 0..<50 {
            let index = Int.random(in: 0..<machines.count, using: &random)
            let machine = machines[index]
            let isStopped = chance(20)
            let left = isStopped ? Int.random(in: 0..<30, using: &random) : Int.max
            faults.change { [percent = chance(50) ? 0 : 12] in
                ($0.percent, $0.left) = (percent, left)
            }
            switch Int.random(in: 0..<100, using: &random) {
            case ..<30:
                faults.change { $0.left = .max }
                try await editor.edit(machine.store, &random)
            case ..<55: _ = try? await machine.cycle()
            case ..<62:
                world.clock.advance(by: .seconds([1, 40, 86_400].randomElement(using: &random)!))
            case ..<67: try? await machine.store.requestRepair()
            case ..<77:
                let other = try await machines.randomElement(using: &random)!.id()
                _ = try? await machine.perform(.retire(other))
            case ..<85:
                // Another device can have retired it without its changes.
                let status = try await statuses.read(try await machine.id())
                if let outcome = try? await machine.perform(.retireThis(isForced: false)),
                    status?.retired == nil
                {
                    #expect(outcome == .retiredThis(unsent: 0))
                    for file in try await machine.files() {
                        #expect(await statuses.hasFile(file))
                    }
                }
            case ..<88: _ = try? await machine.perform(.retireThis(isForced: true))
            case ..<94: _ = try? await machine.perform(.rejoin)
            case ..<97:
                // Whoever asked has gone. The engine still does it for a minute.
                try? await machine.store.requestRejoin(of: try await machine.id())
                _ = try? await machine.recovery.pause()
            default:
                guard machines.count < 5 else { break }
                machines.append(try machine.copied(ConfiguredGraph(testGraph, remote: oldOptions)))
            }
            faults.change { ($0.percent, $0.left) = (0, .max) }
            if isStopped { machines[index] = try await machine.restarted() }
            try await machines[index].recovery.resume()
        }
        for index in machines.indices { machines[index] = try await machines[index].restarted() }
        try await expectWhole(machines)
        for machine in machines { #expect(try await machine.store.syncState().retiring == nil) }
    }
}
