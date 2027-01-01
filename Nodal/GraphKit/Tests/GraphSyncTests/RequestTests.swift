import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// An entry that does something the first time it is read.
private actor SlowEntry: GraphEntry {
    private let entry: any GraphEntry
    private var onRead: (@Sendable () async throws -> Void)?

    init(_ entry: any GraphEntry, onRead: @escaping @Sendable () async throws -> Void) {
        (self.entry, self.onRead) = (entry, onRead)
    }

    func read() async throws -> ConfiguredGraph? {
        let body = onRead
        onRead = nil
        try await body?()
        return try await entry.read()
    }

    func change<T: Sendable>(
        _ body: @Sendable (inout ConfiguredGraph?) async throws -> T
    ) async throws -> T { try await entry.change(body) }
    func flush() async throws { try await entry.flush() }
}

/// Requests end with their command, and a retirement says what is only here
/// (docs/storage-sync/retiring-pausing-and-rejoining.md).
@Suite(.removingGraphs) struct RequestTests {
    let base = RetiringTests()
    var world: World { base.world }
    var statuses: Statuses { base.statuses }

    /// The device gets a new id after the command has read the old one. The new one stays.
    @Test(arguments: [false, true]) func retiresTheIDThatItSaw(isForced: Bool) async throws {
        let (a, b) = try await base.pair()
        let entry = SlowEntry(a) { try await a.perform(.rejoin) }
        await #expect(throws: LogStoreError.lookAgain) {
            _ = try await DeviceRequest.begin(
                .retireThis(isForced: isForced), a.store, entry: entry)
        }
        #expect(try await !a.store.isAsked())
        try await a.cycle()
        #expect(try await statuses.read(try await a.id())?.retired == nil)
        try await base.expectWhole([a, b])
    }

    /// The database shows the device as retired, and the bucket has lost its status. A
    /// second request fails, and the command has to say so instead of waiting for ever.
    @Test func failureForADeviceShownAsRetired() async throws {
        let (a, b) = try await base.pair()
        let id = try await b.id()
        try await a.perform(.retire(id))
        try await world.old.bucket.delete(statuses.key(id))
        let request = try await DeviceRequest.begin(.retire(id), a.store, entry: a)
        try await a.cycle()
        let now = try #require(try await a.store.retirement(of: id))
        #expect(!now.isRequested)
        #expect(now.error?.contains("(device-has-no-status)") == true)
        #expect(try await a.store.syncState().lastError == nil)
        await base.expectFailure("(device-has-no-status)") {
            for _ in 0..<5 { _ = try await request.advance() }
        }
    }

    /// The command has said that nothing was done since the graph is paused. The last
    /// cycle of the engine, which the pause ends, must not do it after all.
    @Test(arguments: ["another", "this", "rejoin"])
    func refusedByAPause(kind: String) async throws {
        let (a, b) = try await base.pair()
        let (own, other) = (try await a.id(), try await b.id())
        let device = try #require(try await a.device())
        let request = try await DeviceRequest.begin(
            kind == "another" ? .retire(other)
                : kind == "this" ? .retireThis(isForced: false) : .rejoin,
            a.store, entry: a)
        try await a.recovery.pause()
        await base.expectFailure("(graph-paused)") { _ = try await request.advance() }
        // The service stops the engine.
        await device.engine.stop()
        await device.engine.run()
        #expect(try await a.id() == own)
        #expect(try await statuses.read(own)?.retired == nil)
        #expect(try await statuses.read(other)?.retired == nil)
    }

    /// The graph is paused, or a recovery waits, and neither the service nor the command has
    /// seen that yet.
    @Test(arguments: Kind.allCases, [false, true])
    func stoppedBeforeTheEngineLooks(kind: Kind, isPaused: Bool) async throws {
        let (a, b) = try await base.pair()
        let ids = [try await a.id(), try await b.id()]
        let device = try #require(try await a.device())
        let request = try await DeviceRequest.begin(
            try await request(kind, b), a.store, entry: a)
        try await a.change {
            $0?.pausedSince = isPaused ? .now : nil
            $0?.recoveries = isPaused ? [] : [RecoveryMark(.rebuild)]
        }
        _ = await device.engine.cycle(.now)
        #expect(try await a.id() == ids[0])
        for id in ids { #expect(try await statuses.read(id)?.retired == nil) }
        await base.expectFailure(isPaused ? "(graph-paused)" : "(recovery-unfinished)") {
            _ = try await request.advance()
        }
        #expect(try await !a.store.isAsked())
    }

    /// As `droppedMeanwhile`, for another device: the user takes the request back while
    /// the engine reads the status.
    @Test func droppedMeanwhileForAnother() async throws {
        let (a, b) = try await base.pair()
        let id = try await b.id()
        let key = statuses.key(id)
        try await a.store.requestRetirement(of: id)
        world.old.after { [store = a.store] request, asked in
            guard request == .get, asked == key else { return }
            try await store.dropRequests()
        }
        _ = try await a.device()?.engine.cycle(.now)
        statuses.watch()
        #expect(try await statuses.read(id)?.retired == nil)
    }

    /// The same while the engine is busy with another request.
    @Test func droppedWhileAnotherIsRetired() async throws {
        let (a, b) = try await base.pair()
        let c = try await world.joined(testGraph, oldOptions)
        try await a.cycle()
        let ids = [try await b.id(), try await c.id()].sorted()
        for id in ids { try await a.store.requestRetirement(of: id) }
        let hasRun = base.beforeWriting(statuses.key(ids[0])) { [store = a.store] in
            try await store.endRetirement(of: ids[1], error: nil)
        }
        _ = try await a.device()?.engine.cycle(.now)
        world.old.before(nil)
        #expect(hasRun.value)
        #expect(try await statuses.read(ids[0])?.retired != nil)
        #expect(try await statuses.read(ids[1])?.retired == nil)
    }

    /// The first command was interrupted, and the engine carries its request out while the
    /// second one begins. What the second one reports has to be the device's id.
    @Test func rejoinAskedForTwice() async throws {
        let (a, _) = try await base.pair()
        try await a.store.requestRejoin(of: try await a.id())
        let entry = SlowEntry(a) { try await a.cycle() }
        let request = try await DeviceRequest.begin(.rejoin, a.store, entry: entry)
        let outcome = try await a.finish(request)
        for _ in 0..<2 { try await a.cycle() }
        #expect(outcome == .rejoined(as: try await a.id()))
        #expect(try await !a.store.isAsked())
    }

    /// Nobody has paused the graph, so the command must not say so.
    @Test func whyARequestWasDropped() async throws {
        let (a, _) = try await base.pair()
        let request = try await DeviceRequest.begin(.retireThis(isForced: true), a.store, entry: a)
        try await a.perform(.rejoin)
        await #expect { _ = try await request.advance() } throws: {
            !"\($0)".contains("was paused")
        }
    }

    /// The device is retired after the look at the old bucket. The move is refused, and
    /// the configuration stays as it was, so that a rejoin syncs again.
    @Test func retiredBeforeAMove() async throws {
        let (a, b) = try await base.pair()
        let plan = try await a.plan(into: nil)
        let report = try await a.look()
        try await b.perform(.retire(try await a.id()))
        #expect(try await a.cycle()?.state == .retired)
        await base.expectFailure("(device-retired)") {
            try await a.recovery.carryOut(plan, after: report)
        }
        #expect(await a.entry == ConfiguredGraph(testGraph, remote: oldOptions))
        try await a.perform(.rejoin)
        #expect(try await a.cycle()?.state == .syncing)
    }

    /// The engine has seen that a newer program changed the list, and is offline now.
    @Test func knownNewerDirectory() async throws {
        let (a, _) = try await base.pair()
        let id = try await a.id()
        try await world.old.bucket.put(
            statuses.remote.key(.directory),
            .data(try testKeys().seal(Data([0x82, 0x02, 0xff]), as: .directory)))
        try await a.cycle()
        #expect(try await a.store.notices().contains { $0.contains("(upgrade-needed)") })
        world.old.before { request, _ in throw InMemoryObjectStore.Fault(request).error }
        await base.expectFailure("(upgrade-needed)") { try await a.perform(.rejoin) }
        #expect(try await a.id() == id)
    }

    /// The bucket and this device had lost a file, and the notice says so. The user stores
    /// it again, which writes no change, since the node names it already. Without `retires`,
    /// the next discovery uploads it. A retirement without --force has to do that too.
    @Test(arguments: [false, true]) func fileThatTurnedUp(retires: Bool) async throws {
        let (a, _) = try await base.pair()
        let (file, node) = try await loseFile(of: a)
        try await a.addFile(101, of: node)
        #expect(try a.store.blobs.isIntact(file))
        #expect(try await a.store.unsentIDs() == [])
        if retires {
            #expect(try await a.perform(.retireThis(isForced: false)) == .retiredThis(unsent: 0))
        } else {
            // An ordinary discovery is enough.
            for _ in 0..<2 { try await a.cycle() }
        }
        #expect(try await a.store.missingFiles() == [])
        #expect(await statuses.hasFile(file))
    }

    /// The file is here again, but its folder can't be read. It may be the only copy, so the
    /// device isn't retired as if everything had been sent.
    @Test func fileInAnUnreadableFolder() async throws {
        let (a, _) = try await base.pair()
        let (file, node) = try await loseFile(of: a)
        try await a.addFile(101, of: node)
        let folder = a.store.blobs.url(for: file).deletingLastPathComponent().path
        chmod(folder, 0)
        defer { chmod(folder, 0o755) }
        #expect(try await a.store.returnedFiles() == [file])
        let request = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        for _ in 0..<3 {
            try await a.cycle()
            guard case .waiting(let now) = try await request.advance() else {
                Issue.record("The device was retired without its file")
                return
            }
            #expect(now.files == 1)
            #expect(now.problem?.contains("(errno 13)") == true)
        }
        chmod(folder, 0o755)
        #expect(try await a.finish(request) == .retiredThis(unsent: 0))
        #expect(await statuses.hasFile(file))
    }

    /// The bucket has lost a file that came from another device, which this one finds out
    /// when it wants the file. The user stores the same content again, and it has to be in
    /// the bucket before this device goes.
    @Test func wantedFileThatTurnedUp() async throws {
        let (a, b) = try await base.pair()
        let node = try await b.addFile(9)
        for machine in [b, a] { try await machine.cycle() }
        let file = try #require(try b.store.content(Data(repeating: 9, count: 3_000)).hash)
        #expect(!a.store.blobs.contains(file))
        try await statuses.loseFile(file)
        try await a.store.want(file)
        _ = try await a.device()?.engine.serveWants()
        #expect(try await a.store.missingFiles() == [file])
        #expect(try await a.store.notices().contains { $0.contains("(file-missing)") })

        try await a.addFile(9, of: node)
        #expect(try await a.store.unsentIDs() == [])
        #expect(try await a.perform(.retireThis(isForced: false)) == .retiredThis(unsent: 0))
        #expect(await statuses.hasFile(file))
        #expect(try await a.store.notices().allSatisfy { !$0.contains("(file-missing)") })
    }

    /// The bucket and this device lose a file, and a repair finds that out.
    private func loseFile(of a: Machine) async throws -> (ContentHash, NodeID) {
        let file = try #require(try a.store.content(Data(repeating: 101, count: 3_000)).hash)
        var found: NodeID?
        for node in try await a.store.nodes()
        where try await a.store.dataVersions(of: node).contains(where: { $0.content.hash == file }) {
            found = node
        }
        try FileManager.default.removeItem(at: a.store.blobs.url(for: file))
        try await statuses.loseFile(file)
        try await a.store.requestRepair()
        for _ in 0..<2 { try await a.cycle() }
        #expect(try await a.store.syncState().repair == nil)
        #expect(try await a.store.missingFiles() == [file])
        return (file, try #require(found))
    }

    // MARK: Expiry

    enum Kind: CaseIterable, Sendable { case another, this, rejoin }

    /// Asks for it as a program does that is killed right away.
    private func ask(_ kind: Kind, _ a: Machine, _ b: Machine) async throws {
        switch kind {
        case .another: try await a.store.requestRetirement(of: try await b.id())
        case .this: #expect(try await a.store.requestOwnRetirement(of: try await a.id(), isForced: true) == .isAsked)
        case .rejoin: try await a.store.requestRejoin(of: try await a.id())
        }
    }

    private func request(_ kind: Kind, _ b: Machine) async throws -> DeviceRequest.Kind {
        switch kind {
        case .another: .retire(try await b.id())
        // Without --force, nothing is asked before a listing.
        case .this: .retireThis(isForced: true)
        case .rejoin: .rejoin
        }
    }

    /// The device whose retirement is asked for, or nil for a rejoin.
    private func device(_ kind: Kind, _ a: Machine, _ b: Machine) async throws -> DeviceID? {
        switch kind {
        case .another: try await b.id()
        case .this: try await a.id()
        case .rejoin: nil
        }
    }

    /// The clock can be set, so a time in the future counts too.
    @Test(arguments: Kind.allCases, [-60_001, -60_000, 60_000, 60_001])
    func expiry(kind: Kind, age: Int64) async throws {
        let (a, b) = try await base.pair()
        let (own, device) = (try await a.id(), try await device(kind, a, b))
        try await ask(kind, a, b)
        world.clock.advance(by: .milliseconds(age))
        _ = try await a.device()?.engine.cycle(.now)
        #expect(try await !a.store.isAsked())
        let isDone = if let device {
            try await statuses.read(device)?.retired != nil
        } else {
            try await a.id() != own
        }
        #expect(isDone == (abs(age) <= 60_000))
        #expect(try await a.store.syncState().retiring == nil)
        try await base.expectWhole([a, b])
    }

    /// It is new enough when the engine begins, and not when the engine would write.
    @Test(arguments: Kind.allCases) func expiresAtWork(kind: Kind) async throws {
        var (a, b) = try await base.pair()
        a = try await a.restarted()
        let (own, device) = (try await a.id(), try await device(kind, a, b))
        let key = device.map(statuses.key) ?? statuses.remote.key(.directory)
        try await ask(kind, a, b)
        let hasRun = Shared(false)
        world.old.after { [clock = world.clock] request, asked in
            guard request == .get, asked == key, !hasRun.value else { return }
            hasRun.change { $0 = true }
            clock.advance(by: .seconds(61))
        }
        _ = try await a.device()?.engine.cycle(.now)
        statuses.watch()
        #expect(hasRun.value)
        #expect(try await !a.store.isAsked())
        #expect(try await a.id() == own)
        if let device { #expect(try await statuses.read(device)?.retired == nil) }
        #expect(try await a.store.syncState().retiring == nil)
        // The upload that an own request held up goes on.
        try await a.addNode()
        try await a.cycle()
        #expect(try await a.store.unsentIDs() == [])
        try await base.expectWhole([a, b])
    }

    enum News: CaseIterable, Sendable { case pause, sleep, takenBack }

    /// The engine has found the request, and its own write then waits for another program's.
    /// Meanwhile the graph is paused, the computer sleeps, or the command takes the request back.
    @Test(arguments: Kind.allCases, News.allCases)
    func looksAgainAsTheWriteBegins(kind: Kind, news: News) async throws {
        let (a, b) = try await base.pair()
        let (own, device) = (try await a.id(), try await device(kind, a, b))
        try await ask(kind, a, b)
        let isPaused = Shared(false)
        let (store, hasWaited) = try await a.overtaken(
            by: news != .takenBack ? "" : """
                UPDATE device SET retire_requested_ms = NULL;
                DELETE FROM sync_state WHERE key = 'rejoin_requested'
                """
        ) { [clock = world.clock] in
            if news == .pause { isPaused.change { $0 = true } }
            if news == .sleep { clock.advance(by: .seconds(61)) }
        }
        /// Whether the engine may write that the device is retired, or has given it a new id.
        func begin() async throws -> Bool {
            guard let device else {
                return try await store.becomeNewDevice(isStopped: { isPaused.value })
            }
            do {
                try await store.beginRetirement(of: device, isStopped: { isPaused.value })
                return true
            } catch is RequestIsGone { return false }
        }
        if news == .pause {
            await #expect(throws: GraphIsStopped.self) { _ = try await begin() }
        } else {
            #expect(try await !begin())
        }
        #expect(hasWaited.value)
        #expect(try await a.id() == own)
        #expect(try await a.store.syncState().retiring == nil)
        // The command that waits takes it back after a pause.
        #expect(try await a.store.isAsked() == (news == .pause))
    }

    /// The write fails, or only its answer is lost, and the computer sleeps before the
    /// next attempt. Then there is none, and the status says how the first one ended.
    @Test(arguments: [Kind.another, .this], [false, true])
    func sleepsBeforeTheNextAttempt(kind: Kind, isWritten: Bool) async throws {
        let (a, b) = try await base.pair()
        let device = try #require(try await device(kind, a, b))
        let key = statuses.key(device), writes = Shared(0)
        let fail: @Sendable (InMemoryObjectStore.Request, String) throws -> Void = {
            [clock = world.clock] request, asked in
            guard request == .put, asked == key else { return }
            writes.change { $0 += 1 }
            clock.advance(by: .seconds(61))
            throw InMemoryObjectStore.Fault(.put).error
        }
        if isWritten { world.old.after(fail) } else { world.old.before(fail) }
        try await ask(kind, a, b)
        _ = try await a.device()?.engine.cycle(.now)
        #expect(writes.value == 1)
        #expect(try await !a.store.isAsked())
        world.old.before(nil)
        statuses.watch()

        try await a.cycle()
        #expect(try await a.store.syncState().retiring == nil)
        #expect(try await a.store.retirement(of: device)?.isRetired == isWritten)
        #expect(try await (statuses.read(device)?.retired != nil) == isWritten)
        try await base.expectWhole([a, b])
    }

    /// The program that asked ends, and the engine is stopped before the write, or after
    /// it and before it knows. The next one finds out, and doesn't write again.
    @Test(arguments: [Kind.another, .this], [false, true])
    func stopsDuringTheWrite(kind: Kind, isWritten: Bool) async throws {
        let (a, b) = try await base.pair()
        let device = try #require(try await device(kind, a, b))
        let key = statuses.key(device)
        let copy = Shared<Machine?>(nil)
        let stop: @Sendable (InMemoryObjectStore.Request, String) throws -> Void = {
            request, asked in
            if copy.value != nil { throw Stopped() }
            guard request == .put, asked == key else { return }
            let now = try a.copied(ConfiguredGraph(testGraph, remote: oldOptions))
            copy.change { $0 = now }
            throw Stopped()
        }
        if isWritten { world.old.after(stop) } else { world.old.before(stop) }
        try await ask(kind, a, b)
        _ = try await a.device()?.engine.cycle(.now)
        world.old.before(nil)
        statuses.watch()

        let again = try #require(copy.value)
        #expect(try await again.store.syncState().retiring == device)
        // If somebody still waits and the bucket can't be reached, nobody can tell.
        let offline = try again.copied(ConfiguredGraph(testGraph, remote: oldOptions))
        world.old.before { request, _ in throw InMemoryObjectStore.Fault(request).error }
        _ = try await offline.device()?.engine.cycle(.now)
        world.old.before(nil)
        let error = try await offline.store.retirement(of: device)?.error
        #expect(error?.contains("(retirement-unconfirmed)") == true)

        world.clock.advance(by: .seconds(61))
        try await again.cycle()
        #expect(try await again.store.syncState().retiring == nil)
        #expect(try await !again.store.isAsked())
        #expect(try await again.store.retirement(of: device)?.isRetired == isWritten)
        #expect(try await (statuses.read(device)?.retired != nil) == isWritten)
        try await base.expectWhole([again, b])
    }

    /// While the engine writes, the command can't take its request back, and says so.
    @Test(arguments: [Kind.another, .this]) func endsDuringTheWrite(kind: Kind) async throws {
        let (a, b) = try await base.pair()
        let device = try #require(try await device(kind, a, b))
        let request = try await DeviceRequest.begin(
            try await request(kind, b), a.store, entry: a)
        let hasRun = base.beforeWriting(statuses.key(device)) { [base] in
            await base.expectFailure("(retirement-unconfirmed)") {
                _ = try await request.giveUp("Test")
            }
            // As if another command for the same device had ended.
            await base.expectFailure("(retirement-unconfirmed)") {
                _ = try await request.advance()
            }
        }
        try await a.cycle()
        world.old.before(nil)
        #expect(hasRun.value)
        #expect(try await statuses.read(device)?.retired != nil)
        #expect(try await a.store.syncState().retiring == nil)
        try await base.expectWhole([a, b])
    }

    /// An engine that is stopped carries out no request, also in its last cycle.
    @Test(arguments: Kind.allCases) func stopping(kind: Kind) async throws {
        let (a, b) = try await base.pair()
        let own = try await a.id()
        let engine = try #require(try await a.device()).engine
        try await ask(kind, a, b)
        await engine.stop()
        await engine.run()
        #expect(try await a.id() == own)
        #expect(try await a.store.isAsked())
        if let device = try await device(kind, a, b) {
            #expect(try await statuses.read(device)?.retired == nil)
        }
    }

    /// Another bucket says nothing of that write.
    @Test func moveDuringTheWrite() async throws {
        let (a, b) = try await base.pair()
        let id = try await b.id()
        try await ask(.another, a, b)
        try await a.store.beginRetirement(of: id, isStopped: { false })
        await a.stopEngine()
        try await a.store.move(to: otherRemote)
        #expect(try await a.store.syncState().retiring == nil)
        #expect(try await !a.store.isAsked())
    }

    /// The command goes on waiting, since it hasn't seen the short pause of a move. What
    /// was asked for in the old bucket isn't done in the new one.
    @Test(arguments: Kind.allCases) func waitsThroughAMove(kind: Kind) async throws {
        let (a, b) = try await base.pair()
        try await b.leave(into: nil)
        try await b.cycle()
        let ids = [try await a.id(), try await b.id()]
        let plan = try await a.plan(into: nil)
        let report = try await a.look()
        let request = try await DeviceRequest.begin(
            try await request(kind, b), a.store, entry: a)
        try await a.recovery.carryOut(plan, after: report)
        guard case .waiting = try await request.advance() else { throw Stopped() }
        #expect(try await a.cycle()?.state == .syncing)
        #expect(try await a.hasLeft())
        #expect(try await !a.store.isAsked())
        await #expect(throws: LogStoreError.lookAgain) { _ = try await request.advance() }
        try await a.cycle()
        #expect(try await a.id() == ids[0])
        for remote in [oldOptions, newOptions] {
            let place = RemoteGraph(
                store: world.bucket(remote.remote).bucket, prefix: "", keys: testKeys(),
                retries: testOptions(world.clock).retries)
            for id in ids {
                guard case .found(let version) = try await place.status(of: id),
                    case .valid(let status) = version.content
                else { throw Stopped() }
                #expect(status.retired == nil)
            }
        }
    }

    /// The graph is merged while a command waits for a rejoin, and another command asks
    /// for one of the merged graph. The first one leaves that alone, and takes the id that
    /// the merge has given for nothing of its own.
    @Test(arguments: [false, true]) func rejoinAcrossAMerge(givesUp: Bool) async throws {
        let (a, _) = try await base.pair()
        _ = try await world.synced(targetGraph, newOptions, 50)
        let plan = try await a.plan(into: targetGraph)
        let report = try await a.look()
        let first = try await DeviceRequest.begin(.rejoin, a.store, entry: a)
        try await a.recovery.carryOut(plan, after: report)
        _ = try await a.device()
        let merged = try await a.id()
        let second = try await DeviceRequest.begin(.rejoin, a.store, entry: a)
        await #expect(throws: LogStoreError.lookAgain) {
            _ = givesUp ? try await first.giveUp("(test)") : try await first.run()
        }
        #expect(try await a.store.syncState().isRejoinRequested)
        guard case .rejoined(let id) = try await a.finish(second) else { throw Stopped() }
        #expect(id != merged)
        #expect(try await a.id() == id)
    }

    /// The entry names another bucket. A retirement is refused at once, and no engine carries out a
    /// request that is there.
    @Test(arguments: [Kind.another, .this]) func retiresOnlyInItsPlace(kind: Kind) async throws {
        let (a, b) = try await base.pair()
        let device = try #require(try await device(kind, a, b))
        let asked = try await request(kind, b)
        await a.set(ConfiguredGraph(testGraph, remote: newOptions))
        await base.expectFailure("(remote-changed)") {
            _ = try await DeviceRequest.begin(asked, a.store, entry: a)
        }
        #expect(try await !a.store.isAsked())
        try await ask(kind, a, b)
        #expect(try await a.cycle()?.state == .remoteChanged)
        #expect(try await statuses.read(device)?.retired == nil)
        #expect(await world.new.bucket.requestCounts == [:])
    }

    // MARK: Waiting

    /// The engine has carried it out, and the command hasn't seen that yet when its time ends or
    /// the graph is paused. It must not say that nothing was done.
    @Test(arguments: Kind.allCases, [false, true])
    func doneBeforeItGivesUp(kind: Kind, isPaused: Bool) async throws {
        let (a, b) = try await base.pair()
        let request = try await DeviceRequest.begin(
            try await request(kind, b), a.store, entry: a)
        try await a.cycle()
        let outcome: DeviceRequest.Outcome
        if isPaused {
            try await a.recovery.pause()
            guard case .ended(let end) = try await request.advance() else { throw Stopped() }
            outcome = end
        } else {
            outcome = try await request.giveUp("Test")
        }
        switch kind {
        case .another:
            #expect(outcome == .retired(label: try await a.store.label(of: try await b.id())))
        case .this: #expect(outcome == .retiredThis(unsent: 0, isForced: true))
        case .rejoin: #expect(outcome == .rejoined(as: try await a.id()))
        }
    }

    /// The engine sleeps until it is told of a request, and the command until it is told of the
    /// answer.
    @Test(.timeLimit(.minutes(1)), arguments: Kind.allCases)
    func tellsWhoWaits(kind: Kind) async throws {
        let (a, b) = try await base.pair()
        let device = try await device(kind, a, b)
        var changes = await a.store.changes().makeAsyncIterator()
        try await ask(kind, a, b)
        await changes.next()
        if let device {
            try await a.store.endRetirement(of: device, error: "Test")
        } else {
            #expect(try await a.store.becomeNewDevice(isStopped: { false }))
        }
        await changes.next()
    }

    /// Renewing keeps a request, tells nobody, and brings none back.
    @Test(arguments: Kind.allCases) func renewal(kind: Kind) async throws {
        let (a, b) = try await base.pair()
        let own = try await a.id()
        let device = try await device(kind, a, b)
        let request = try await DeviceRequest.begin(
            try await request(kind, b), a.store, entry: a)
        let signals = Shared(0), changes = await a.store.changes()
        let watch = Task { for await _ in changes { signals.change { $0 += 1 } } }
        for _ in 0..<3 {
            world.clock.advance(by: .seconds(50))
            guard case .waiting = try await request.advance() else { throw Stopped() }
        }
        try await Task.sleep(for: .milliseconds(200))
        #expect(signals.value == 0)
        #expect(try await a.store.requestTime() == world.clock.wall)
        watch.cancel()
        #expect(try await a.store.isAsked())

        // Another command for the same was interrupted, or the engine found it too old.
        try await a.store.dropRequests()
        try await a.store.renewRequest(of: device)
        #expect(try await !a.store.isAsked())
        await base.expectFailure("(request-dropped)") { _ = try await request.advance() }
        #expect(try await !a.store.isAsked())
        try await a.cycle()
        #expect(try await a.id() == own)
        if let device { #expect(try await statuses.read(device)?.retired == nil) }
    }

    /// The program renews its request while it waits, and takes it back when it is
    /// interrupted.
    @Test(.timeLimit(.minutes(5)), arguments: Kind.allCases)
    func interrupted(kind: Kind) async throws {
        let (a, b) = try await base.pair()
        // It holds the lock, and does nothing.
        let device = try #require(try await a.device())
        let command = Task {
            try await DeviceRequest.begin(try await request(kind, b), a.store, entry: a)
                .run(renewal: .milliseconds(20))
        }
        func time() async throws -> Int64? {
            try await a.store.requestTime()
        }
        func wait(until isSo: () async throws -> Bool) async throws {
            for _ in 0..<6_000 {
                if try await isSo() { return }
                try await Task.sleep(for: .milliseconds(5))
            }
            Issue.record("It took too long")
        }
        try await wait { try await time() != nil }
        world.clock.advance(by: .seconds(3_600))
        try await wait { try await time() == world.clock.wall }
        command.cancel()
        await #expect(throws: CancellationError.self) { try await command.value }
        #expect(try await !a.store.isAsked())
        withExtendedLifetime(device) {}
    }

    /// Another program lets the device rejoin while this one waits for the changes. It
    /// must not retire the new id.
    @Test func rejoinsWhileThisWaits() async throws {
        let (a, b) = try await base.pair()
        try await a.addNode()
        let request = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        try await a.perform(.rejoin)
        for _ in 0..<2 { try await a.cycle() }
        #expect(try await a.store.unsentIDs() == [])
        await #expect(throws: LogStoreError.lookAgain) { _ = try await request.advance() }
        #expect(try await !a.store.isAsked())
        try await base.expectWhole([a, b])
    }

    // MARK: What is only here

    /// Another device has moved the graph, which this one can't know. The user learns
    /// where its last edits are, and how they get to the others.
    @Test func retiresInTheOldBucket() async throws {
        let (a, b) = try await base.pair()
        try await b.leave(into: nil)
        try await b.cycle()
        try await a.addFile(9)
        let outcome = try await a.perform(.retireThis(isForced: false))
        #expect(outcome == .retiredThis(unsent: 0))
        #expect(outcome.text(of: a.store.directory).contains("Everything was sent to \(testRemote). If the graph has moved"))
        #expect(outcome.text(of: a.store.directory).contains("rejoin and move there before it is erased"))
        try await a.perform(.rejoin)
        try await a.cycle()
        try await a.leave(into: nil)
        let (changes, files) = try await base.everything([a, b])
        try await world.expectWhole(
            [a, b], in: testGraph, holding: changes, files: files)
    }

    /// A forced retirement names the files, too.
    @Test func forcedWithAFile() async throws {
        let (a, b) = try await base.pair()
        let (file, node) = try await loseFile(of: a)
        try await a.addFile(101, of: node)
        let outcome = try await a.perform(.retireThis(isForced: true))
        #expect(outcome == .retiredThis(unsent: 0, files: 1, isForced: true))
        #expect(outcome.text(of: a.store.directory).contains("1 file is not sent, and lost if this device is erased"))
        #expect(await !statuses.hasFile(file))
        try await base.expectWhole([a, b])
        #expect(await statuses.hasFile(file))
    }

    /// The device isn't retired without a file that it has and can't read.
    @Test func fileThatCannotBeRead() async throws {
        let (a, _) = try await base.pair()
        let (file, node) = try await loseFile(of: a)
        try await a.addFile(101, of: node)
        let path = a.store.blobs.url(for: file).path
        chmod(path, 0)
        let request = try await DeviceRequest.begin(.retireThis(isForced: false), a.store, entry: a)
        guard case .waiting(let waiting) = try await request.advance() else { throw Stopped() }
        #expect("\(waiting)".contains("1 file is still to be sent: "))
        #expect("\(waiting)".contains(path))
        await base.expectFailure("since 1 file is not uploaded yet") {
            _ = try await a.finish(request)
        }
        #expect(try await !a.store.syncState().isRetired)
        chmod(path, 0o644)
    }

    /// The user asks for a repair while the status is written. It goes on after a rejoin.
    @Test func repairDuringTheWrite() async throws {
        let (a, b) = try await base.pair()
        let file = try await a.files().sorted()[0]
        try await statuses.loseFile(file)
        let hasRun = base.beforeWriting(statuses.key(try await a.id())) { [store = a.store] in
            try await store.requestRepair()
        }
        let outcome = try await a.perform(.retireThis(isForced: false))
        world.old.before(nil)
        #expect(hasRun.value)
        #expect(outcome == .retiredThis(unsent: 0, isRepairing: true))
        #expect(outcome.text(of: a.store.directory).contains("The repair of the bucket hasn't ended"))
        try await a.cycle()
        #expect(try await a.store.syncState().repair != nil)
        #expect(await !statuses.hasFile(file))
        try await base.expectWhole([a, b])
        #expect(await statuses.hasFile(file))
    }

    /// The engine counts only so many, and the user learns of all.
    @Test func countsAll() async throws {
        let (a, _) = try await base.pair()
        let more = LogStore.mostUnsentCounted + 5
        try await a.store.run(
            """
            INSERT INTO change (id, state, not_sent)
            WITH RECURSIVE number (i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM number WHERE i < \(more))
            SELECT CAST('test' || i AS BLOB), 3, 1 FROM number
            """)
        #expect(
            try await a.perform(.retireThis(isForced: true)) == .retiredThis(unsent: more, isForced: true))
    }

    // MARK: Retired

    /// A program that wants a file learns why it doesn't come. After a rejoin, it does.
    @Test func wants() async throws {
        let (a, b) = try await base.pair()
        let file = try await a.heldFiles().sorted()[0]
        try await a.perform(.retire(try await b.id()))
        #expect(try await b.cycle()?.state == .retired)
        for _ in 0..<2 {
            try await b.store.want(file)
            #expect(try await b.device()?.engine.serveWants() == nil)
            let error = try #require(try await b.store.want(for: file)?.error)
            #expect(error.contains("ge sync rejoin"))
            #expect(error.contains("(device-retired)"))
        }
        #expect(!b.store.blobs.contains(file))
        try await b.perform(.rejoin)
        try await b.cycle()
        _ = try await b.device()?.engine.serveWants()
        #expect(try b.store.blobs.isIntact(file))
        try await base.expectWhole([a, b])
    }

    // MARK: Beside the engine's cycles

    /// The files are uploaded beside the cycles. None goes on under the old id.
    @Test(.timeLimit(.minutes(5))) func uploadsEndWithTheOldID() async throws {
        let (a, b) = try await base.pair()
        let old = try await a.id()
        let engine = try #require(try await a.device()).engine
        let (hangs, inFlight, atTheNewID) = (Shared(true), Shared(0), Shared<Int?>(nil))
        world.old.before { request, key in
            guard hangs.value, request == .put, key.contains("/blobs/") else { return }
            inFlight.change { $0 += 1 }
            defer { inFlight.change { $0 -= 1 } }
            while hangs.value { try await Task.sleep(for: .milliseconds(5)) }
        }
        world.commit.change {
            $0 = {
                guard atTheNewID.value == nil, try a.idOnDisk() != old else { return }
                atTheNewID.change { $0 = inFlight.value }
                hangs.change { $0 = false }
            }
        }
        try await a.addFile(9)
        _ = await engine.cycle(.now)
        let files = Task { try await engine.serveFiles() }
        while inFlight.value == 0 { try await Task.sleep(for: .milliseconds(5)) }
        try await a.store.requestRejoin(of: old)
        _ = await engine.cycle(.now)
        #expect(atTheNewID.value == 0)
        world.commit.change { $0 = {} }
        world.old.before(nil)
        _ = try await files.value
        try await base.expectWhole([a, b])
    }

    /// A long upload, and a problem that has nothing to do with it. The command waits as
    /// long as parts of the file get through. Otherwise it gives up, and the device stays
    /// live.
    @Test(.timeLimit(.minutes(5)), arguments: [false, true])
    func longUpload(isMoving: Bool) async throws {
        let (a, b) = try await base.pair()
        let id = try await a.id()
        let other = statuses.key(try await b.id()), hangs = Shared(true)
        world.old.before { request, key in
            if request == .get, key == other { throw RetiringTests.forbidden }
        }
        world.old.sending { [clock = world.clock] key, onProgress in
            while hangs.value, key.contains("/blobs/") {
                if isMoving {
                    clock.advance(by: .seconds(30))
                    onProgress(1)
                }
                try await Task.sleep(for: .milliseconds(5))
            }
        }
        world.clock.holdWall()
        let before = try await a.store.uploadProgress()
        let device = try #require(try await a.device())
        let engine = Task { await device.engine.run() }
        try await a.addFile(9)
        await device.engine.wake(.now)
        while try await a.store.syncState().lastError == nil {
            try await Task.sleep(for: .milliseconds(5))
        }
        let request = try await DeviceRequest.begin(
            .retireThis(isForced: false), a.store, entry: a)
        if isMoving {
            while try await a.store.uploadProgress() == before {
                try await Task.sleep(for: .milliseconds(5))
            }
            let alarms = Alarms {
                world.old.before(nil)
                hangs.change { $0 = false }
            }
            let outcome = try await request.run(patience: .milliseconds(500), sleep: alarms.sleep)
            #expect(outcome == .retiredThis(unsent: 0))
            #expect(alarms.haveGoneOff)
        } else {
            await base.expectFailure("(changes-not-sent)") {
                _ = try await request.run(patience: .milliseconds(500), sleep: Alarms {}.sleep)
            }
            #expect(try await !a.store.isAsked())
            hangs.change { $0 = false }
            world.old.before(nil)
        }
        await device.engine.stop()
        await engine.value
        #expect(try await (statuses.read(id)?.retired != nil) == isMoving)
        try await base.expectWhole([try await a.restarted(), b])
    }
}

extension LogStore {
    fileprivate func requestTime() throws -> Int64? {
        try db.row(
            """
            SELECT max(time) FROM (
              SELECT retire_requested_ms AS time FROM device
              UNION ALL SELECT value FROM sync_state WHERE key = 'rejoin_requested')
            """)?[0].int64
    }
}
