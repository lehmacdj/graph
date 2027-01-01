import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// The entry of a machine, which says what was done with it, and in which order.
private struct RecordingEntry: GraphEntry {
    let machine: Machine
    let events: Shared<[String]>

    func read() async throws -> ConfiguredGraph? { await machine.read() }

    func change<T: Sendable>(
        _ body: @Sendable (inout ConfiguredGraph?) async throws -> T
    ) async throws -> T {
        let before = await machine.entry
        let result = try await machine.change(body)
        let after = await machine.entry
        var event = "write"
        if before?.remote != after?.remote { event += " place" }
        if before?.origin != after?.origin { event += after?.origin == nil ? " -origin" : " origin" }
        if (before?.recoveries ?? []) != (after?.recoveries ?? []) {
            event += after?.recoveries.isEmpty == true ? " -mark" : " mark"
        }
        if try EngineLock.isHeld(graph: machine.store.directory) { event += " (locked)" }
        events.change { [event] in $0.append(event) }
        return result
    }

    func flush() async throws {
        try await machine.flush()
        events.change { $0.append("flush") }
    }
}

/// How a graph goes to another place: the entry carries the request, and whoever starts an engine
/// does the step (docs/storage-sync/rebuilding-and-recovery.md, The place of a graph).
@Suite(.removingGraphs) struct PlaceOfAGraphTests {
    let world = World()
    private let third = RemoteOptions(endpoint: "https://third.example", bucket: "c", prefix: "")

    enum Way: CaseIterable {
        case move, merge, mergeOfALocalGraph, mergeOfARetiredGraph
        var target: GraphID { self == .move ? testGraph : targetGraph }
    }

    /// Another device at the target, and a graph that is to go there, with a change that it hasn't
    /// sent.
    private func setup(_ way: Way) async throws -> (other: Machine, source: Machine) {
        let other: Machine, source: Machine
        switch way {
        case .move:
            other = try await world.synced(testGraph, oldOptions, 50)
            source = try await world.joined(testGraph, oldOptions)
            try await other.leave(into: nil)
        case .merge:
            other = try await world.synced(targetGraph, newOptions, 50)
            source = try await world.synced(testGraph, oldOptions)
        case .mergeOfALocalGraph:
            other = try await world.synced(targetGraph, newOptions, 50)
            source = try await world.local()
        case .mergeOfARetiredGraph:
            other = try await world.synced(targetGraph, newOptions, 50)
            source = try await world.synced(testGraph, oldOptions)
            try await LeavingTests(world: world).retire(source)
            try await source.cycle()
            #expect(try await source.store.syncState().isRetired)
        }
        try await other.cycle()
        try await source.addFile(9)
        return (other, source)
    }

    private func ask(_ source: Machine, _ way: Way) async throws {
        try await source.ask(into: way == .move ? nil : targetGraph)
    }

    /// All of them have everything that any had, in the new bucket.
    private func expectWhole(
        _ machines: [Machine], _ way: Way, _ location: SourceLocation = #_sourceLocation
    ) async throws {
        var changes: Set<Data> = [], files: Set<ContentHash> = []
        for machine in machines {
            changes.formUnion(try await machine.store.changeIDs())
            files.formUnion(try await machine.files())
        }
        try await world.expectWhole(
            machines, in: way.target, holding: changes, files: files, location)
    }

    // MARK: The request and the step

    /// The request is one write, and nothing else has happened then. The step begins with what the
    /// file says on stable storage, and ends before the request goes.
    @Test(arguments: Way.allCases) func order(way: Way) async throws {
        let (other, source) = try await setup(way)
        let events = Shared<[String]>([])
        let entry = RecordingEntry(machine: source, events: events)
        let plan = try await source.plan(into: way == .move ? nil : targetGraph)
        let report = plan.needsLook ? try await source.look() : nil
        await source.stopEngine()
        let before = try await source.store.syncState(), settings = try await source.store.settings()
        try await GraphRecovery(source.store, entry: entry).carryOut(plan, after: report)
        // A graph without an entry has no engine to be kept away.
        #expect(events.value == (way == .mergeOfALocalGraph
            ? ["write place origin (locked)"]
            : ["write mark", "write place origin (locked)", "write -mark (locked)"]))
        #expect(try await source.store.settings() == settings)
        let origin = try #require(await source.entry?.origin)
        #expect(origin.from == before.place && origin.device == before.device)
        #expect(origin.to == GraphPlace(way.target, otherRemote))
        #expect(origin.kind == (way == .move ? .move : .merge(key: testKeys(targetGraph).id)))

        events.change { $0 = [] }
        let store = source.store
        world.commit.change {
            $0 = { events.change { $0.append("commit") } }
        }
        let lock = try #require(try await EngineLock.tryAcquire(graph: store.directory))
        let (after, failure) = try await entry.finishRequest(
            of: store, as: try #require(await source.entry)
        ) { _ in
            #expect((try? await store.isFlushed()) == true)
            events.change { $0.append("will change") }
        }
        withExtendedLifetime(lock) {}
        _ = consume lock
        world.commit.change { $0 = {} }
        #expect(events.value == ["flush", "commit", "will change", "write -origin (locked)"])
        #expect(failure == nil)
        #expect(await source.entry == after && after.origin == nil)
        #expect(try await store.syncState().place == after.place)
        #expect((try await store.deviceID() == before.device) == (way == .move))
        try await expectWhole([other, source], way)
    }

    /// While a request waits, no other begins, and the graph makes no request to any bucket.
    @Test func nothingElseBegins() async throws {
        let (_, source) = try await setup(.merge)
        try await ask(source, .merge)
        let entry = await source.entry
        for body in [
            { _ = try await source.plan(into: nil) },
            { _ = try await source.plan(into: targetGraph) },
            { _ = try await DeviceRequest.begin(.rejoin, source.store, entry: source) },
            {
                _ = try await DeviceRequest.begin(
                    .retireThis(isForced: true), source.store, entry: source)
            },
        ] as [@Sendable () async throws -> Void] {
            await #expect { try await body() } throws: {
                let text = "\($0)"
                return text.contains("(move-pending)") && text.contains("a merge of this graph")
                    && text.contains(testRemote.endpoint) && text.contains(otherRemote.endpoint)
                    && text.contains("isn't finished yet. The sync service finishes it")
            }
        }
        #expect(await source.entry == entry)
        #expect(try await !source.store.isAsked())
    }

    // MARK: Stops and failures

    /// The program is killed at every write and transaction of the step, and before and after the
    /// request is written. A new one goes on, and the graph is there with all it holds, once.
    @Test(arguments: Way.allCases) func stopsAnywhere(way: Way) async throws {
        var step = 0
        var isDone = false
        while !isDone {
            let test = PlaceOfAGraphTests()
            var (other, source) = try await test.setup(way)
            try await test.ask(source, way)
            let id = try await source.id()
            let stop = test.world.stop(after: step)
            _ = try? await source.device()
            isDone = stop.events.value <= step
            stop.isOn.change { $0 = false }

            source = try await source.restarted()
            let place = try await source.store.syncState().place
            // The request goes only after the step is done.
            if await source.entry?.origin == nil {
                #expect(place == GraphPlace(way.target, otherRemote), "after \(step)")
            }
            // Somebody works on meanwhile.
            try await source.addFile(10)
            #expect(try await source.cycle()?.error == nil, "after \(step)")
            #expect(await source.entry == ConfiguredGraph(way.target, remote: newOptions))
            #expect((try await source.id() == id) == (way == .move))
            try await test.expectWhole([other, source], way)
            step += 1
        }
        // Before and after the write, around the flush, and the transaction.
        #expect(step > 3, "\(step)")
    }

    /// Without a request on stable storage, a power failure could take the database to a place
    /// that no entry names. So no engine starts, and nothing has happened.
    @Test(arguments: Way.allCases) func fileThatCanNotBeFlushed(way: Way) async throws {
        let (other, source) = try await setup(way)
        try await ask(source, way)
        let (settings, entry) = (try await source.store.settings(), await source.entry)
        await source.setCanFlush(false)
        let requests = await [world.old.bucket.requestCounts, world.new.bucket.requestCounts]
        await #expect(throws: POSIXError.self) { try await source.cycle() }
        #expect(try await source.store.settings() == settings)
        #expect(await source.entry == entry)
        #expect(await [world.old.bucket.requestCounts, world.new.bucket.requestCounts] == requests)
        await source.setCanFlush(true)
        try await expectWhole([other, source], way)
    }

    /// Another program writes to the database for longer than a write tries to begin. The next
    /// start does the step.
    @Test func databaseThatIsLocked() async throws {
        let (other, source) = try await setup(.move)
        try await ask(source, .move)
        let entry = await source.entry
        let writer = try LogStore.openDatabase(in: source.store.directory, create: false)
        try writer.execute("BEGIN IMMEDIATE")
        world.betweenTries.change { $0 = .zero }
        await #expect(throws: (any Error).self) { try await source.device() }
        try writer.execute("ROLLBACK")
        #expect(await source.entry == entry)
        #expect(try await source.store.syncState().place == testPlace)
        try await expectWhole([other, source], .move)
    }

    /// The disk is full. The graph syncs all the same, and the next start removes the request
    /// without a second step.
    @Test(arguments: Way.allCases) func requestThatCanNotBeRemoved(way: Way) async throws {
        let (other, source) = try await setup(way)
        try await ask(source, way)
        await source.setCanRemoveRequests(false)
        for _ in 0..<2 {
            #expect(try await source.cycle()?.state == .syncing)
            #expect(await source.entry?.origin != nil)
            #expect(try await source.store.syncState().place == GraphPlace(way.target, otherRemote))
        }
        let id = try await source.id()
        #expect(try await source.store.unsentIDs() == [])
        await source.stopEngine()
        #expect(try await source.cycle()?.state == .syncing)
        #expect(try await source.store.unsentIDs() == [])
        await source.setCanRemoveRequests(true)
        await source.stopEngine()
        #expect(try await source.cycle()?.state == .syncing)
        #expect(await source.entry == ConfiguredGraph(way.target, remote: newOptions))
        #expect(try await source.id() == id)
        try await expectWhole([other, source], way)
    }

    /// The engine still runs once the entry can be written again, and the request goes without another
    /// start. Whatever it kept from beginning begins then.
    @Test(arguments: Way.allCases) func requestIsRemovedLater(way: Way) async throws {
        let (other, source) = try await setup(way)
        try await ask(source, way)
        await source.setCanRemoveRequests(false)
        var device = try await source.device()
        let entry = try #require(await source.entry)
        #expect(entry.origin != nil)
        #expect(try await #require(device).engine.cycle(.now).hasDiscovered)
        await #expect(throws: POSIXError.self) {
            _ = try await source.removeRequest(of: source.store, as: entry)
        }
        await #expect { _ = try await DeviceRequest.begin(.rejoin, source.store, entry: source) } throws: {
            "\($0)".contains("(move-pending)")
        }
        #expect(await source.entry == entry)

        await source.setCanRemoveRequests(true)
        #expect(try await #require(device).engine.cycle(.now).hasDiscovered)
        let after = try await source.removeRequest(of: source.store, as: entry)
        device = nil
        #expect(after == ConfiguredGraph(way.target, remote: newOptions))
        #expect(await source.entry == after)
        // Not a second time, and not for an entry that says something else by now.
        await #expect(throws: EntryHasChanged.self) {
            _ = try await source.removeRequest(of: source.store, as: entry)
        }
        try after.checkNothingWaits(source.store.directory)
        _ = try await source.recovery.planMove(to: oldOptions, in: world.old)
        try await expectWhole([other, source], way)
    }

    /// The database isn't at the place that the entry names, such as after a backup was put back. The
    /// next start decides about the request.
    @Test(arguments: Way.allCases) func requestStaysForAnotherDatabase(way: Way) async throws {
        let (_, source) = try await setup(way)
        try await ask(source, way)
        let entry = try #require(await source.entry)
        await #expect(throws: EntryHasChanged.self) {
            _ = try await source.removeRequest(of: source.store, as: entry)
        }
        #expect(await source.entry == entry)
    }

    // MARK: The entry has changed

    private func requests() async -> [[InMemoryObjectStore.Request: Int]] {
        await [world.old.bucket.requestCounts, world.new.bucket.requestCounts]
    }

    /// Somebody edits the entry while the request waits, which nobody can have agreed to. The graph
    /// goes nowhere, and nothing is sent anywhere unless the entry names the place it is at.
    @Test(arguments: Way.allCases, ["bucket", "graph", "back"])
    func entryChangedByHand(way: Way, what: String) async throws {
        let (_, source) = try await setup(way)
        try await ask(source, way)
        var entry = try #require(await source.entry)
        let before = try await source.store.syncState()
        switch what {
        case "bucket": entry.remote = third
        case "graph": entry.graph = .random()
        default: (entry.graph, entry.remote) = (testGraph, oldOptions)
        }
        await source.set(entry)
        let counts = await requests()
        let cycle = try #require(try await source.cycle())
        entry.origin = nil
        #expect(await source.entry == entry)
        let state = try await source.store.syncState()
        #expect(state.place == before.place && state.device == before.device)
        if what == "back", way == .mergeOfARetiredGraph {
            #expect(cycle.state == .retired)
            #expect(try await source.store.unsentIDs() != [])
        } else if what == "back", way != .mergeOfALocalGraph {
            #expect(cycle.state == .syncing && cycle.error == nil)
            #expect(try await source.store.unsentIDs() == [])
        } else {
            #expect(cycle.state == .remoteChanged)
            #expect(await requests() == counts)
        }
    }

    /// The service reads the entry, and it changes before the service has the lock of the file.
    @Test(arguments: Way.allCases, ["pause", "mark", "bucket", "no request", "gone"])
    func entryChangedBeforeTheStep(way: Way, what: String) async throws {
        let (other, source) = try await setup(way)
        try await ask(source, way)
        let read = try #require(await source.entry)
        var entry: ConfiguredGraph? = read
        switch what {
        case "pause": entry?.pausedSince = .now
        case "mark": entry?.recoveries = [RecoveryMark(.rebuild)]
        case "bucket": entry?.remote = third
        case "no request": entry?.origin = nil
        default: entry = nil
        }
        await source.set(entry)
        let settings = try await source.store.settings()
        await #expect(throws: EntryHasChanged.self) {
            _ = try await source.finishRequest(of: source.store, as: read)
        }
        // Nor does one that was stopped when it was read.
        if let entry, entry.isStopped {
            await #expect(throws: EntryHasChanged.self) {
                _ = try await source.finishRequest(of: source.store, as: entry)
            }
            #expect(try await source.cycle() == nil)
        }
        #expect(await source.entry == entry)
        #expect(try await source.store.settings() == settings)
        // It waits, and goes on from there.
        await source.set(read)
        try await expectWhole([other, source], way)
    }

    // MARK: The database was replaced

    /// While the request waits, a backup of the graph takes its place. That goes with all it holds,
    /// and what was edited since is in the old directory.
    @Test(arguments: Way.allCases) func olderBackupWhileItWaits(way: Way) async throws {
        let (other, source) = try await setup(way)
        let backup = try source.copied()
        try await source.addFile(11)
        try await ask(source, way)
        await backup.set(await source.entry)
        try await expectWhole([other, backup], way)
        #expect(try await backup.id() != source.id() || way == .move)
    }

    /// Another device's copy of the graph, or another graph, was put in the place. Nobody agreed to
    /// take that anywhere: it stays where it is, and sends nothing.
    @Test(arguments: Way.allCases, [false, true])
    func anotherDatabaseWhileItWaits(way: Way, isOtherGraph: Bool) async throws {
        let (_, source) = try await setup(way)
        let another: Machine
        if isOtherGraph {
            another = try await world.synced(.random(), oldOptions, 60)
        } else if way == .mergeOfALocalGraph {
            another = try await world.local()
        } else {
            another = try await world.joined(testGraph, oldOptions)
        }
        try await another.addFile(12)
        try await ask(source, way)
        let entry = try #require(await source.entry)
        let before = try await another.store.syncState()
        await another.set(entry)
        let counts = await requests()
        for _ in 0..<2 {
            #expect(try await another.cycle()?.state == .remoteChanged)
            #expect(await another.entry == ConfiguredGraph(entry.graph, remote: entry.remote))
            await another.stopEngine()
        }
        let state = try await another.store.syncState()
        #expect(state.place == before.place && state.device == before.device)
        #expect(try await another.store.unsentIDs() != [])
        #expect(await requests() == counts)
    }

    /// A copy of the database, with its device id, has gone to another bucket and is put back while
    /// the request waits. It isn't where the request found it, so it stays there.
    @Test(arguments: [Way.move, .merge]) func copyThatWentElsewhere(way: Way) async throws {
        let (_, source) = try await setup(way)
        let copy = try source.copied()
        let state = try await copy.store.syncState()
        try await copy.store.go(
            to: third.remote, of: testGraph, key: nil, from: state.place, as: state.device)
        try await ask(source, way)
        let entry = try #require(await source.entry)
        await copy.set(entry)
        let counts = await requests()
        #expect(try await copy.cycle()?.state == .remoteChanged)
        #expect(await requests() == counts)
        #expect(try await copy.store.syncState().place == GraphPlace(testGraph, third.remote))
        #expect(await copy.entry == ConfiguredGraph(entry.graph, remote: entry.remote))
    }

    /// A backup of a device that was still joining is put back while the request waits. At the new
    /// place it would count as complete, without what it hadn't read. So it stays where it is, and
    /// reads the rest once the entry is corrected.
    @Test(arguments: [Way.move, .merge]) func unfinishedJoin(way: Way) async throws {
        let other = try await world.synced(testGraph, oldOptions, 50)
        if way == .merge { _ = try await world.synced(targetGraph, newOptions, 60) }
        let store = try await world.setup(oldOptions).join(
            testGraph, at: temporaryGraphDirectory(), in: world.old, options: world.options)
        let old = ConfiguredGraph(testGraph, remote: oldOptions)
        let source = try Machine(world, store.directory, old)
        let backup = try source.copied()
        try await source.cycle()
        try await ask(source, way)
        let entry = try #require(await source.entry)
        #expect(entry.origin?.fits(try await source.store.syncState()) == true)
        #expect(entry.origin?.fits(try await backup.store.syncState()) == false)

        await backup.set(entry)
        let counts = await requests()
        // An engine that runs there would never try again to remove the request.
        await backup.setCanRemoveRequests(false)
        await #expect(throws: POSIXError.self) { try await backup.cycle() }
        #expect(await backup.entry == entry)
        await backup.setCanRemoveRequests(true)
        let cycle = try #require(try await backup.cycle())
        #expect(cycle.state == .remoteChanged)
        #expect(cycle.error?.contains("hasn't read the whole history") == true)
        #expect(await requests() == counts)
        #expect(await backup.entry == ConfiguredGraph(entry.graph, remote: entry.remote))
        #expect(try await backup.store.maintenance() == .joining)
        await backup.set(old)
        #expect(try await backup.cycle()?.error == nil)
        #expect(try await backup.store.maintenance() == nil)
        #expect(try await backup.store.contents() == other.store.contents())
    }

    /// A backup that was made during a rebuild lacks facts, but no changes. It goes to the new place,
    /// and finishes the rebuild before anything else.
    @Test(arguments: Way.allCases) func interruptedRebuild(way: Way) async throws {
        let (other, source) = try await setup(way)
        let backup = try source.copied()
        let contents = try await source.store.contents()
        world.commit.change { $0 = { throw Stopped() } }
        await #expect(throws: Stopped.self) { try await backup.store.rebuildFromLog() }
        world.commit.change { $0 = {} }
        try await ask(source, way)
        await backup.set(await source.entry)
        _ = try await backup.device()
        #expect(try await backup.store.syncState().place == GraphPlace(way.target, otherRemote))
        #expect(try await backup.store.maintenance() == .rebuilding)
        #expect(try await backup.store.contents() != contents)

        let tooEarly = Shared(0)
        for bucket in [world.old, world.new] {
            bucket.before { [store = backup.store] _, _ in
                if try await store.maintenance() != nil { tooEarly.change { $0 += 1 } }
            }
        }
        #expect(try await backup.cycle()?.error == nil)
        #expect(tooEarly.value == 0)
        #expect(try await backup.store.maintenance() == nil)
        try await expectWhole([other, backup], way)
    }

    /// A program migrates the database, or was interrupted at that. Nobody else may change it, so the
    /// request stays, and the graph goes once that is done.
    @Test(arguments: Way.allCases) func databaseThatMigrates(way: Way) async throws {
        let (other, source) = try await setup(way)
        try await ask(source, way)
        let entry = await source.entry, place = try await source.store.syncState().place
        try await source.store.run("INSERT INTO meta VALUES ('maintenance', 'migrating')")
        await #expect(throws: GraphStoreError.inMaintenance(.migrating)) {
            try await source.cycle()
        }
        #expect(await source.entry == entry)
        #expect(try await source.store.syncState().place == place)
        try await source.store.run("DELETE FROM meta WHERE key = 'maintenance'")
        #expect(try await source.cycle()?.state == .syncing)
        #expect(await source.entry?.origin == nil)
        try await expectWhole([other, source], way)
    }

    /// A repair was asked for, and isn't done when the graph goes. The engine repairs the new bucket,
    /// and asks nothing of the old one.
    @Test(arguments: [Way.move, .merge]) func repairFromBefore(way: Way) async throws {
        let (other, source) = try await setup(way)
        let plan = try await source.plan(into: way == .move ? nil : targetGraph)
        let report = try await source.look()
        try await source.store.requestRepair()
        try await source.recovery.carryOut(plan, after: report)
        #expect(try await source.store.syncState().isRepairNew)
        let old = await world.old.bucket.requestCounts
        #expect(try await source.cycle()?.error == nil)
        #expect(await world.old.bucket.requestCounts == old)
        #expect(try await source.store.syncState().repair == nil)
        #expect(try await source.store.repairReport() != nil)
        try await expectWhole([other, source], way)
    }

    /// Once the graph has gone, a backup from before that doesn't follow by itself. Its edits wait,
    /// and come along if the user asks for the same again.
    @Test(arguments: Way.allCases) func olderBackupAfterwards(way: Way) async throws {
        let (other, source) = try await setup(way)
        let backup = try source.copied()
        try await backup.addFile(13)
        try await source.leave(into: way == .move ? nil : targetGraph)
        try await source.cycle()
        await backup.set(await source.entry)
        let counts = await requests()
        #expect(try await backup.cycle()?.state == .remoteChanged)
        #expect(await requests() == counts)
        #expect(try await backup.store.unsentIDs() != [])
        try await ask(backup, way)
        try await expectWhole([other, source, backup], way)
    }

    /// Two copies of a database have a request each, and one of them could be the other's. Each
    /// goes by its own entry.
    @Test(arguments: Way.allCases) func twoEntries(way: Way) async throws {
        let (other, source) = try await setup(way)
        let copy = try source.copied(await source.entry)
        try await copy.addFile(14)
        try await ask(source, way)
        try await ask(copy, way)
        try await source.cycle()
        #expect(await copy.entry?.origin != nil)
        #expect(try await copy.store.syncState().place != source.store.syncState().place)
        try await expectWhole([other, source, copy], way)
        let ids = [try await other.id(), try await source.id(), try await copy.id()]
        // A copy keeps its id until it is merged.
        #expect(Set(ids).count == (way == .move ? 2 : 3))
    }

    // MARK: Stops of the user, and engines from before

    /// The request waits as long as the graph is paused or has a mark, and nothing is sent.
    @Test(arguments: Way.allCases, [false, true])
    func waitsForResume(way: Way, isPaused: Bool) async throws {
        let (other, source) = try await setup(way)
        try await ask(source, way)
        var entry = try #require(await source.entry)
        if isPaused { entry.pausedSince = .now } else { entry.recoveries = [RecoveryMark(.move)] }
        await source.set(entry)
        let settings = try await source.store.settings(), counts = await requests()
        #expect(try await source.cycle() == nil)
        #expect(await source.entry == entry)
        #expect(await requests() == counts)
        #expect(try await source.store.settings() == settings)
        try await source.addFile(15)
        _ = try await source.recovery.resume()
        try await expectWhole([other, source], way)
    }

    /// An engine that began before the step still runs, which the lock should prevent. It notices
    /// at its next cycle, and sends nothing of the graph to the place that it left, nor a file that
    /// it couldn't upload before.
    @Test(arguments: [Way.move, .merge]) func engineFromBefore(way: Way) async throws {
        let (other, source) = try await setup(way)
        try await source.cycle()
        let state = try await source.store.syncState()
        try await source.addFile(16)
        do {
            let device = try #require(try await source.device())
            world.old.before { request, key in
                if request == .put, key.contains("/blobs/") {
                    throw InMemoryObjectStore.Fault(.put).error
                }
            }
            #expect(await device.engine.cycle(.now).state == .syncing)
            _ = try await device.engine.serveFiles()
            #expect(try await source.store.unsentWithFiles().count == 1)
            world.old.before(nil)
            try await source.store.go(
                to: otherRemote, of: way.target,
                key: way == .move ? nil : testKeys(targetGraph).id,
                from: state.place, as: state.device)
            // As once the engine of the new place has repaired its bucket.
            try await source.store.run("DELETE FROM sync_state WHERE key = 'repair'")
            let counts = await requests()
            #expect(await device.engine.cycle(.now).state == .remoteChanged)
            _ = try await device.engine.serveFiles()
            #expect(try await device.engine.completeCycle(.now).state == .remoteChanged)
            #expect(await requests() == counts)
        }
        try await source.store.requestRepair()
        await source.set(ConfiguredGraph(way.target, remote: newOptions))
        try await expectWhole([other, source], way)
    }
}
