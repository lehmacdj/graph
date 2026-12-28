import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// The entry of a machine. Reading it under the graph's lock interrupts the reader.
private struct InterruptingEntry: GraphEntry {
    let machine: Machine
    let hasInterrupted = Shared(false)

    func read() async throws -> ConfiguredGraph? {
        if try EngineLock.isHeld(graph: machine.store.directory) {
            withUnsafeCurrentTask { $0?.cancel() }
            hasInterrupted.change { $0 = true }
        }
        return await machine.read()
    }

    func change<T: Sendable>(
        _ body: @Sendable (inout ConfiguredGraph?) throws -> T
    ) async throws -> T { try await machine.change(body) }
}

/// The entry of a machine whose configuration file can't be written.
private struct EntryThatCantChange: GraphEntry {
    let entry: any GraphEntry

    func read() async throws -> ConfiguredGraph? { try await entry.read() }
    func change<T: Sendable>(
        _ body: @Sendable (inout ConfiguredGraph?) throws -> T
    ) async throws -> T { throw POSIXError(.ENOSPC) }
}

/// Several recoveries, pauses and `ge sync resume` at once
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Running a recovery).
/// `verification/test_recovery_marks.py` has a model of these rules.
@Suite struct RecoveryMarkTests {
    private let world = World()
    private let third = RemoteOptions(endpoint: "https://third.example", bucket: "c", prefix: "")

    /// A merge or a move of a synced graph that has been checked, and its look.
    private struct Prepared {
        var source: Machine
        var plan: GraphRecovery.Plan
        var report: LeavingReport

        func carryOut(_ recovery: GraphRecovery? = nil) async throws {
            try await (recovery ?? source.recovery).carryOut(plan, after: report)
        }
    }

    private func prepare(_ kind: RecoveryMark.Kind) async throws -> Prepared {
        if kind == .merge { _ = try await world.synced(targetGraph, newOptions, 50) }
        let source = try await world.synced(testGraph, oldOptions)
        let plan = try await source.plan(into: kind == .merge ? targetGraph : nil)
        let report = try await source.look()
        return Prepared(source: source, plan: plan, report: report)
    }

    /// Runs `body` while the recovery waits for the lock, which another program has until
    /// `others` has ended.
    private func whileWaiting(
        _ machine: Machine, _ others: @escaping @Sendable () async throws -> Void,
        _ body: (GraphRecovery) async throws -> Void
    ) async throws {
        await machine.stopEngine()
        let lock = Shared(try await EngineLock.tryAcquire(graph: machine.store.directory))
        try #require(lock.value != nil)
        let hasRun = Shared(false)
        var recovery = machine.recovery
        recovery.patience = .seconds(60)
        recovery.onWait = { _ in
            Task {
                do { try await others() } catch { Issue.record(error) }
                hasRun.change { $0 = true }
                lock.change { $0 = nil }
            }
        }
        try await body(recovery)
        #expect(hasRun.value)
    }

    private func expect(
        _ code: String, _ location: SourceLocation = #_sourceLocation,
        _ body: () async throws -> Void
    ) async {
        await #expect(sourceLocation: location) { try await body() } throws: {
            "\($0)".contains("(\(code)")
        }
    }

    // MARK: The user's pause

    /// The pause comes after the question, or while the recovery waits. The step is done, and
    /// the engine does the rest once the user resumes the graph.
    @Test(arguments: [RecoveryMark.Kind.merge, .move], [false, true])
    func pausedMeanwhile(kind: RecoveryMark.Kind, isWaiting: Bool) async throws {
        let prepared = try await prepare(kind), source = prepared.source
        if isWaiting {
            try await whileWaiting(source) {
                _ = try await source.recovery.pause()
            } _: { try await prepared.carryOut($0) }
        } else {
            try await source.recovery.pause()
            try await prepared.carryOut()
        }
        let entry = try #require(await source.entry)
        #expect(entry.isPaused && entry.recoveries.isEmpty && entry.remote == newOptions)
        #expect(try await source.cycle() == nil)
        try await source.recovery.resume()
        try await source.cycle()
        #expect(try await source.hasLeft(for: kind == .merge ? targetGraph : testGraph))
        #expect(try await source.store.syncState().repair == nil)
    }

    @Test func pausedDuringARebuild() async throws {
        let source = try await world.synced(testGraph, oldOptions)
        try await whileWaiting(source) {
            _ = try await source.recovery.pause()
        } _: { try await $0.rebuild() }
        #expect(await source.entry?.isPaused == true)
        #expect(await source.entry?.recoveries == [])
        #expect(try await source.store.syncState().maintenance == nil)
        // Also one that was paused before.
        let since = await source.entry?.pausedSince
        try await source.recovery.rebuild()
        #expect(await source.entry?.pausedSince == since)
    }

    /// Only the user pauses a graph, so a pause that has ended isn't begun again.
    @Test func pauseThatEnds() async throws {
        let source = try await world.synced(testGraph, oldOptions)
        try await source.recovery.pause()
        try await whileWaiting(source) {
            _ = try await source.recovery.resume()
        } _: { recovery in
            await expect("pause-ended") { try await recovery.waitForPause() }
        }
        #expect(await source.entry == ConfiguredGraph(testGraph, remote: oldOptions))
    }

    /// Nothing was tried while the graph was stopped, so that isn't time for which syncing failed.
    @Test(arguments: [false, true]) func timeWithoutTries(isMark: Bool) async throws {
        let source = try await world.synced(testGraph, oldOptions)
        func since() async throws -> Int64? { try await source.store.syncState().failingSince }
        try await source.store.setLastErrors(["a (x)"])
        let start = try #require(try await since())
        world.clock.advance(by: .seconds(100))
        let stop = Date(timeIntervalSince1970: Double(world.clock.wall) / 1_000)
        await source.set(ConfiguredGraph(
            testGraph, remote: oldOptions, pausedSince: isMark ? nil : stop,
            recoveries: isMark ? [RecoveryMark(.rebuild, since: stop)] : []))
        world.clock.advance(by: .seconds(86_400))
        try await source.recovery.resume()
        #expect(try await since() == start + 86_400_000)
        // One that fails before the end leaves nothing out, so the next one leaves it out once.
        await source.set(ConfiguredGraph(testGraph, remote: oldOptions, pausedSince: stop + 86_400))
        world.clock.advance(by: .seconds(100))
        let failing = GraphRecovery(source.store, entry: EntryThatCantChange(entry: source))
        await #expect(throws: POSIXError.self) { try await failing.resume() }
        #expect(try await since() == start + 86_400_000)
        try await source.recovery.resume()
        #expect(try await since() == start + 86_500_000)
        // The graph wasn't stopped.
        world.clock.advance(by: .seconds(100))
        try await source.recovery.resume()
        #expect(try await since() == start + 86_500_000)
    }

    // MARK: Marks

    /// Each recovery removes only its own mark.
    @Test func marksOfOthers() async throws {
        let source = try await world.synced(testGraph, oldOptions)
        let other = RecoveryMark(.move)
        await source.set(ConfiguredGraph(testGraph, remote: oldOptions, recoveries: [other]))
        try await source.recovery.rebuild()
        #expect(await source.entry?.recoveries == [other])
        #expect(try await source.cycle() == nil)
        try await source.recovery.resume()
        #expect(await source.entry == ConfiguredGraph(testGraph, remote: oldOptions))
        #expect(try await source.cycle()?.state == .syncing)
    }

    /// Whatever refuses on a paused graph refuses here too, and names the way out.
    @Test func refusals() async throws {
        let source = try await world.synced(testGraph, oldOptions)
        let request = try await DeviceRequest.begin(
            .retireThis(isForced: true), source.store, entry: source)
        await source.set(
            ConfiguredGraph(testGraph, remote: oldOptions, recoveries: [RecoveryMark(.rebuild)]))
        for body in [
            { _ = try await source.plan(into: nil) },
            { _ = try await source.plan(into: targetGraph) },
            {
                _ = try await DeviceRequest.begin(.rejoin, source.store, entry: source)
            },
            { _ = try await request.advance() },
        ] as [@Sendable () async throws -> Void] {
            await #expect { try await body() } throws: {
                let text = "\($0)"
                return text.contains("(recovery-unfinished)") && text.contains("`ge sync resume ")
                    && text.contains("the end of a rebuild that began on 20")
            }
        }
        #expect(try await !source.store.isAsked())
    }

    /// No engine runs without an entry, so there is nothing to mark.
    @Test func withoutAnEntry() async throws {
        let source = try await world.local()
        let changes = Shared(0)
        let entry = InMemoryGraphEntry { _ in changes.change { $0 += 1 } }
        try await GraphRecovery(source.store, entry: entry).rebuild()
        #expect(changes.value == 0)
        #expect(await entry.read() == nil)
    }

    // MARK: The look under the lock

    /// A merge was interrupted, or a rebuild, while this one waited.
    @Test(arguments: [RecoveryMark.Kind.merge, .move, .rebuild], ["merge", "rebuild"])
    func unfinishedMeanwhile(kind: RecoveryMark.Kind, other: String) async throws {
        // A rebuild goes on with another one.
        if kind == .rebuild, other == "rebuild" { return }
        let prepared = try await prepare(kind == .rebuild ? .move : kind)
        let source = prepared.source, store = source.store
        try await whileWaiting(source) {
            if other == "merge" {
                try await store.merge(
                    into: targetGraph, at: newOptions, key: testKeys(targetGraph).id,
                    from: try await store.syncState())
            } else {
                try await store.run("INSERT INTO meta VALUES ('maintenance', 'rebuilding')")
            }
        } _: { recovery in
            await expect(other == "merge" ? "merge-pending" : "graph-in-maintenance") {
                if kind == .rebuild {
                    try await recovery.rebuild()
                } else {
                    try await prepared.carryOut(recovery)
                }
            }
        }
        #expect(await source.entry == ConfiguredGraph(testGraph, remote: oldOptions))
        #expect(try await store.syncState().maintenance == (other == "merge" ? nil : .rebuilding))
    }

    /// The entry, or the database, names another bucket than at the check. That was before
    /// the question, so also before this recovery's mark.
    @Test(
        arguments: [RecoveryMark.Kind.merge, .move],
        [(false, false), (false, true), (true, false), (true, true)])
    func movedMeanwhile(
        kind: RecoveryMark.Kind, how: (isWaiting: Bool, isDatabase: Bool)
    ) async throws {
        let (isWaiting, isDatabase) = how
        let prepared = try await prepare(kind), source = prepared.source
        let others: @Sendable () async throws -> Void = { [third] in
            if isDatabase {
                try await source.store.run(
                    "UPDATE sync_state SET value = json_set(value, '$.bucket', 'c') "
                        + "WHERE key = 'remote'")
            } else {
                try await source.change { $0?.remote = third }
            }
        }
        if isWaiting {
            try await whileWaiting(source, others) { recovery in
                await expect("configuration-changed") { try await prepared.carryOut(recovery) }
            }
        } else {
            try await others()
            await expect("configuration-changed") { try await prepared.carryOut() }
        }
        #expect(await source.entry
            == ConfiguredGraph(testGraph, remote: isDatabase ? oldOptions : third))
        let state = try await source.store.syncState()
        #expect(state.graph == testGraph && !state.isMergePending)
        #expect(state.repairRemote != otherRemote)
    }

    /// Interrupted while it waits, it gives up like after a timeout.
    @Test func interrupted() async throws {
        let source = try await world.synced(testGraph, oldOptions)
        await source.stopEngine()
        let lock = try #require(
            try await EngineLock.tryAcquire(graph: source.store.directory))
        let (waits, wait) = AsyncStream.makeStream(of: Void.self)
        var recovery = source.recovery
        recovery.patience = .seconds(60)
        recovery.onWait = { _ in wait.yield() }
        let rebuild = Task { [recovery] in try await recovery.rebuild() }
        for await _ in waits { break }
        #expect(await source.entry?.recoveries.map(\.kind) == [.rebuild])
        rebuild.cancel()
        await #expect(throws: CancellationError.self) { try await rebuild.value }
        #expect(await source.entry == ConfiguredGraph(testGraph, remote: oldOptions))
        withExtendedLifetime(lock) {}
    }

    /// Interrupted while it looks again under the lock, it hasn't begun with its step yet.
    @Test(arguments: [RecoveryMark.Kind.merge, .move])
    func interruptedUnderTheLock(kind: RecoveryMark.Kind) async throws {
        let prepared = try await prepare(kind), source = prepared.source
        await source.stopEngine()
        let entry = InterruptingEntry(machine: source)
        let command = Task {
            try await prepared.carryOut(GraphRecovery(source.store, entry: entry))
        }
        await #expect(throws: CancellationError.self) { try await command.value }
        #expect(entry.hasInterrupted.value)
        #expect(await source.entry == ConfiguredGraph(testGraph, remote: oldOptions))
        let state = try await source.store.syncState()
        #expect(state.graph == testGraph && !state.isMergePending)
        #expect(state.repairRemote != otherRemote)
    }

    // MARK: Resuming

    /// An engine that let go for a merge, or that the service hasn't started, hears of it.
    @Test func resumeAlwaysTells() async throws {
        let source = try await world.synced(testGraph, oldOptions)
        let changes = Shared(0)
        let entry = InMemoryGraphEntry(ConfiguredGraph(testGraph, remote: oldOptions)) { _ in
            changes.change { $0 += 1 }
        }
        #expect(try await !GraphRecovery(source.store, entry: entry).resume())
        #expect(changes.value == 1)
    }

    /// A merge was killed after its local step.
    private func interruptedMerge() async throws -> Machine {
        let prepared = try await prepare(.merge)
        await prepared.source.failAfterTheStep()
        await expect("still-paused") { try await prepared.carryOut() }
        return try await prepared.source.restarted()
    }

    /// Another `resume` finishes the merge first, and the graph then moves on.
    @Test func resumeReadsAgain() async throws {
        let source = try await interruptedMerge()
        try await whileWaiting(source) { [third] in
            try await source.store.endMerge()
            await source.set(ConfiguredGraph(testGraph, remote: third))
        } _: { recovery in
            let hasFinished = try await recovery.resume()
            #expect(!hasFinished)
        }
        #expect(await source.entry == ConfiguredGraph(testGraph, remote: third))
    }

    /// A merge that is running does its step after `resume` has looked for one, and is
    /// killed then. Nothing would say any more that the graph doesn't sync.
    @Test func resumeDuringAMerge() async throws {
        let source = try await world.synced(testGraph, oldOptions)
        let store = source.store
        await source.stopEngine()
        let lock = Shared(try await EngineLock.tryAcquire(graph: store.directory))
        try #require(lock.value != nil)
        let entry = InMemoryGraphEntry(
            ConfiguredGraph(testGraph, remote: oldOptions, recoveries: [RecoveryMark(.merge)])
        ) { _ in
            guard lock.value != nil else { return }
            try await store.merge(
                into: targetGraph, at: newOptions, key: testKeys(targetGraph).id,
                from: try await store.syncState())
            lock.change { $0 = nil }
        }
        #expect(try await GraphRecovery(store, entry: entry).resume())
        #expect(await entry.read() == ConfiguredGraph(targetGraph, remote: newOptions))
        #expect(try await store.pendingMerge() == nil)
    }

    /// The merge that it would finish may still be running.
    @Test func resumeGivesUp() async throws {
        let source = try await interruptedMerge()
        let entry = await source.entry
        #expect(entry?.recoveries.map(\.kind) == [.merge])
        let lock = try #require(
            try await EngineLock.tryAcquire(graph: source.store.directory))
        await expect("sync-service-busy") { try await source.recovery.resume() }
        #expect(await source.entry == entry)
        #expect(try await source.store.pendingMerge() == newOptions)
        withExtendedLifetime(lock) {}
        _ = consume lock
        #expect(try await source.recovery.resume())
        #expect(await source.entry == ConfiguredGraph(targetGraph, remote: newOptions))
    }
}
