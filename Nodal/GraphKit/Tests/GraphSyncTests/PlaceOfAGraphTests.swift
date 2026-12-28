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
/// does the step (docs/storage-sync-next/rebuilding-and-recovery.md, The place of a graph).
@Suite struct PlaceOfAGraphTests {
    let world = World()
    private let third = RemoteOptions(endpoint: "https://third.example", bucket: "c", prefix: "")

    enum Way: CaseIterable {
        case move, merge, mergeOfALocalGraph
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
                    && text.contains("waits for the sync service")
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

    /// Another program writes to the database for longer than the 5 seconds. The next start does
    /// the step.
    @Test func databaseThatIsLocked() async throws {
        let (other, source) = try await setup(.move)
        try await ask(source, .move)
        let entry = await source.entry
        let writer = try LogStore.openDatabase(in: source.store.directory, create: false)
        try writer.execute("BEGIN IMMEDIATE")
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
}
