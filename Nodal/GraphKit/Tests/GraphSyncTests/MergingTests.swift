import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// Merging a graph into another one
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Merging graphs).
@Suite struct MergingTests {
    let world = World()

    enum Source: CaseIterable {
        case local, synced, joined, copyOfTarget, stoppedCopy, copyElsewhere, sameBucket, retired
    }

    /// The target with a device that has everything, and a source.
    func setup(_ kind: Source) async throws -> (target: Machine, source: Machine) {
        let original = try await world.local(targetGraph, 50)
        let copy = try original.copied()
        try await original.add(to: newOptions)
        try await original.cycle()
        try await original.addNode()
        try await original.cycle()
        let source: Machine
        switch kind {
        case .local: source = try await world.local()
        case .synced: source = try await world.synced(testGraph, oldOptions)
        case .sameBucket: source = try await world.synced(testGraph, newOptions)
        case .joined:
            // Its files are only in the old bucket.
            _ = try await world.synced(testGraph, oldOptions)
            source = try await world.joined(testGraph, oldOptions)
        case .copyOfTarget: source = copy
        case .stoppedCopy:
            source = copy
            try await copy.add(to: newOptions, canLook: false)
            #expect(try await copy.cycle()?.error?.contains("graph-already-exists") == true)
        case .copyElsewhere:
            source = copy
            try await copy.add(to: oldOptions)
            try await copy.cycle()
        case .retired:
            let test = LeavingTests(world: world)
            source = try await world.synced(testGraph, oldOptions)
            try await test.retire(source)
            try await source.cycle()
            #expect(try await source.store.syncState().isRetired)
        }
        // Not sent yet.
        try await source.addFile(9)
        return (original, source)
    }

    /// All changes and files that these have.
    func everything(_ machines: [Machine]) async throws -> (Set<Data>, Set<ContentHash>) {
        var changes: Set<Data> = [], files: Set<ContentHash> = []
        for machine in machines {
            changes.formUnion(try await machine.store.changeIDs())
            files.formUnion(try await machine.files())
        }
        return (changes, files)
    }

    // MARK: Merging

    @Test(arguments: Source.allCases) func merges(kind: Source) async throws {
        let (target, source) = try await setup(kind)
        let id = try await source.store.deviceID()
        let (changes, files) = try await everything([target, source])
        let old = await world.old.bucket.objects()
        let report = try await source.leave(into: targetGraph)
        switch kind {
        case .local, .copyOfTarget, .stoppedCopy:
            #expect(report == nil)
            #expect(await world.old.bucket.objects() == old)
        case .retired: #expect(report?.unfinished?.contains("device-retired") == true)
        default: #expect(report?.isComplete == true)
        }
        #expect(try await source.store.deviceID() != id)
        #expect(try await source.store.syncState().lastError == nil)
        #expect(await source.entry == ConfiguredGraph(targetGraph, remote: newOptions))
        #expect(try await source.store.pendingMerge() == nil)
        let left = await world.old.bucket.objects()
        try await source.addFile(10)
        try await source.cycle()
        try await target.addNode()
        try await world.expectWhole([target, source], holding: changes, files: files)
        #expect(await world.old.bucket.objects() == left)
    }

    /// A target that has only its directory.
    @Test func emptyTarget() async throws {
        let store = try LogStore.create(
            at: temporaryGraphDirectory(), graph: targetGraph, options: world.options)
        let target = try Machine(world, store.directory)
        try await target.add(to: newOptions)
        try await target.cycle()
        let source = try await world.synced(testGraph, oldOptions)
        let (changes, files) = try await everything([source])
        try await source.leave(into: targetGraph)
        try await world.expectWhole([target, source], holding: changes, files: files)
    }

    /// What can't be brought along is missing, and nothing else. The user agreed.
    @Test(arguments: ["damaged change", "missing file", "offline"])
    func losses(kind: String) async throws {
        let (target, source) = try await setup(.joined)
        var lostFiles: Set<ContentHash> = []
        let (changes, files) = try await everything([target, source])
        switch kind {
        case "damaged change":
            try await source.cycle()
            try await source.store.run(
                "UPDATE change SET bytes = zeroblob(length) WHERE n = (SELECT max(n) FROM change)")
        case "missing file":
            lostFiles = [try await source.files().subtracting(source.heldFiles()).sorted()[0]]
            let tag = testKeys().blobTag(lostFiles.first!)
            try await world.old.bucket.delete("\(testGraph.hex)/\(ObjectName.blob(tag).path)")
        default:
            world.old.before { _, _ in throw InMemoryObjectStore.Fault(.list).error }
            lostFiles = try await source.files().subtracting(source.heldFiles())
        }
        let report = try await source.leave(into: targetGraph)
        #expect(report?.isComplete == false)
        #expect(Set(report?.files.keys ?? [:].keys) == lostFiles)
        #expect(report?.damagedChanges == (kind == "damaged change" ? 1 : 0))
        for _ in 0..<3 {
            for machine in [source, target] { try await machine.cycle() }
            world.clock.advance(by: .seconds(86_400))
        }
        let held = try await target.store.changeIDs()
        #expect(changes.subtracting(held).count == (kind == "damaged change" ? 1 : 0))
        // Whoever opens such a file is told, and the source says it by itself.
        let there = try await target.look()
        #expect(Set(there.files.keys) == lostFiles)
        for file in files.subtracting(lostFiles) where try await target.files().contains(file) {
            #expect(try target.store.blobs.isIntact(file))
        }
        #expect(try await source.store.notices().contains { $0.contains("file-missing") }
            == !lostFiles.isEmpty)
    }

    /// The source is restored from a backup, in its old place, whose entry names the target. An
    /// edit that is only in the backup would never reach the graph that its device has joined.
    @Test func backupFromBefore() async throws {
        let (target, source) = try await setup(.joined)
        let backup = try source.copied()
        try await source.leave(into: targetGraph)
        try await source.cycle()

        let restored = try backup.copied(await source.entry)
        try await restored.addFile(20)
        let (changes, files) = try await everything([target, source, restored])
        let objects = await world.new.bucket.objects()
        let cycle = try #require(try await restored.cycle())
        #expect(cycle.state == .remoteChanged)
        #expect(cycle.error?.contains("ge sync join --merge") == true)
        #expect(await world.new.bucket.objects() == objects)

        try await restored.leave(into: targetGraph)
        #expect(await restored.entry == ConfiguredGraph(targetGraph, remote: newOptions))
        #expect(try await restored.id() != source.id())
        try await world.expectWhole([target, source, restored], holding: changes, files: files)
    }

    /// In the target's directory, a device that never syncs there would show for ever, and
    /// someone could wait for its edits.
    @Test func otherDevicesOfTheSource() async throws {
        let target = try await world.synced(targetGraph, newOptions, 50)
        let source = try await world.synced(testGraph, oldOptions)
        let other = try await world.joined(testGraph, oldOptions)
        try await other.addNode()
        for machine in [other, source] { try await machine.cycle() }
        let id = try await other.id()
        #expect(try await source.store.devices().contains { $0.device == id })

        try await source.leave(into: targetGraph)
        try await world.settle([source, target])
        let remote = RemoteGraph(store: world.new.bucket, prefix: "", keys: testKeys(targetGraph))
        guard case .found(let version) = try await remote.directory(),
            case .valid(let directory) = version.content
        else { throw Stopped() }
        let devices: Set = [try await target.id(), try await source.id()]
        #expect(directory.devices == devices)
        #expect(try await remote.status(of: id) == .absent)
        for machine in [target, source] {
            #expect(Set(try await machine.store.devices().map(\.device)) == devices)
            // Its changes name it.
            #expect(try await machine.store.label(of: id) == String(id.hex.prefix(6)))
        }

        // It goes on in the old graph, until it is merged too.
        try await other.addNode()
        #expect(try await other.cycle()?.sent == 1)
        let (changes, files) = try await everything([target, source, other])
        try await other.leave(into: targetGraph)
        try await world.expectWhole([target, source, other], holding: changes, files: files)
    }

    // MARK: Refusals

    /// Nothing changes, neither here nor in the target.
    func expectRefusal(
        _ source: Machine, _ code: String, _ location: SourceLocation = #_sourceLocation,
        _ body: () async throws -> Void
    ) async throws {
        let settings = try await source.store.settings()
        let entry = await source.entry
        let objects = await world.new.bucket.objects()
        await #expect(sourceLocation: location) { try await body() } throws: {
            "\($0)".contains(code)
        }
        #expect(try await source.store.settings() == settings, sourceLocation: location)
        #expect(await source.entry == entry, sourceLocation: location)
        #expect(await world.new.bucket.objects() == objects, sourceLocation: location)
    }

    @Test(arguments: [
        "graph-not-found", "invalid-directory", "key-not-here", "wrong-graph-key",
        "upgrade-needed", "NSURLErrorDomain", "AccessDenied",
    ]) func targets(code: String) async throws {
        let (target, source) = try await setup(.synced)
        let remote = RemoteGraph(store: world.new.bucket, prefix: "", keys: testKeys(targetGraph))
        let directory = remote.key(.directory)
        var keyCode: String?
        switch code {
        case "graph-not-found": try await world.new.bucket.delete(directory)
        case "invalid-directory":
            try await world.new.bucket.put(directory, .data(Data("nonsense".utf8)))
        case "key-not-here":
            await world.keys.set(nil, graph: targetGraph, id: testKeys(targetGraph).id)
        case "wrong-graph-key": keyCode = try GraphKey.random().code
        case "upgrade-needed":
            try await world.new.bucket.put(
                directory,
                .data(try testKeys(targetGraph).seal(Data([0x82, 0x02, 0xff]), as: .directory)))
        case "NSURLErrorDomain":
            world.new.before { _, _ in throw InMemoryObjectStore.Fault(.list).error }
        default:
            // It could get objects, but the engine lists too.
            world.new.before { request, _ in
                guard request == .list else { return }
                throw ObjectStoreError.http(
                    status: 403, code: "AccessDenied", message: nil, request: "GET")
            }
        }
        try await expectRefusal(source, code) {
            _ = try await source.recovery.planMerge(
                into: targetGraph, at: newOptions, in: world.new, keys: world.keys, code: keyCode,
                retries: testOptions(world.clock).retries)
        }
        world.new.before(nil)
        #expect(try await source.cycle()?.sent == 1)
        _ = target
    }

    @Test func sources() async throws {
        let (target, source) = try await setup(.synced)
        try await expectRefusal(target, "(already-that-graph)") { _ = try await target.planMerge() }
        let paused = try source.copied(ConfiguredGraph(testGraph, remote: oldOptions, pausedSince: .distantPast))
        try await expectRefusal(paused, "(graph-paused)") { _ = try await paused.planMerge() }
        let busy = try source.copied()
        try await busy.store.run("INSERT INTO meta VALUES ('maintenance', 'rebuilding')")
        try await expectRefusal(busy, "(graph-in-maintenance") { _ = try await busy.planMerge() }

        let plan = try await source.planMerge()
        try await expectRefusal(source, "(old-bucket-unread)") {
            try await source.recovery.carryOut(plan)
        }
        // It is being rebuilt, or became another graph, while the user decided.
        let report = try await source.look()
        try await source.store.run("INSERT INTO meta VALUES ('maintenance', 'rebuilding')")
        try await expectRefusal(source, "(graph-in-maintenance") {
            try await source.recovery.carryOut(plan, after: report)
        }
        try await source.store.run("DELETE FROM meta WHERE key = 'maintenance'")
        #expect(try await source.leave(into: targetGraph)?.isComplete == true)
        try await expectRefusal(source, "(configuration-changed)") {
            try await source.recovery.carryOut(plan, after: report)
        }
    }

    /// While the first-sync check hasn't ended, the graph can be the target itself.
    @Test func unfinishedFirstSync() async throws {
        let source = try await LeavingTests(world: world).createdWithoutAnswer()
        try await expectRefusal(source, "(first-sync-pending)") {
            _ = try await source.planMerge(into: testGraph, at: oldOptions)
        }
    }

    /// The check that had stopped the graph has let it in since the plan.
    @Test func noLongerStopped() async throws {
        let (_, source) = try await setup(.stoppedCopy)
        let plan = try await source.planMerge()
        #expect(!plan.needsLook)
        try await source.store.setLastErrors([])
        try await expectRefusal(source, "(look-again)") { try await source.recovery.carryOut(plan) }
    }

    /// A device that was retired from the target has to rejoin it instead.
    @Test func retiredFromTheTarget() async throws {
        let (_, source) = try await setup(.retired)
        try await expectRefusal(source, "(device-retired)") {
            _ = try await source.planMerge(into: testGraph, at: oldOptions)
        }
    }

    /// An engine that doesn't stop: the graph goes on syncing.
    @Test(.timeLimit(.minutes(5))) func engineThatDoesNotStop() async throws {
        let (_, source) = try await setup(.synced)
        let plan = try await source.planMerge()
        let report = try await source.look()
        await source.stopEngine()
        let lock = try #require(try await EngineLock.tryAcquire(graph: source.store.directory))
        let waits = Shared<[String]>([])
        var recovery = source.recovery
        recovery.onWait = { text in waits.change { $0.append(text) } }
        try await expectRefusal(source, "(sync-service-busy)") {
            try await recovery.carryOut(plan, after: report)
        }
        #expect(waits.value.count == 1)
        withExtendedLifetime(lock) {}
        // One that stops late is waited for.
        recovery.patience = .seconds(30)
        let held = Shared<EngineLock?>(lock)
        async let merged: Void = recovery.carryOut(plan, after: report)
        while waits.value.count < 2 { try await Task.sleep(for: .milliseconds(5)) }
        #expect(await source.entry?.recoveries.map(\.kind) == [.merge])
        held.change { $0 = nil }
        _ = consume lock
        try await merged
        #expect(try await source.hasLeft(for: targetGraph))
    }

    // MARK: Stops

    /// Between the local step and the configuration, no engine makes a request,
    /// and nothing else begins, until the graph is resumed.
    @Test(arguments: [Source.local, .synced, .sameBucket])
    func configurationIsBehind(kind: Source) async throws {
        let (target, original) = try await setup(kind)
        let (changes, files) = try await everything([target, original])
        let plan = try await original.planMerge()
        let report = plan.needsLook ? try await original.look() : nil
        await original.failAfterTheStep()
        await #expect {
            try await original.recovery.carryOut(plan, after: report)
        } throws: { "\($0)".contains("(still-paused)") }
        #expect(try await original.store.pendingMerge() == newOptions)
        let source = try await original.restarted()
        // Someone removes the mark by hand.
        if var entry = await source.entry {
            entry.recoveries = []
            await source.set(entry)
        } else {
            await source.set(ConfiguredGraph(testGraph, remote: oldOptions))
        }
        let requests = await [world.old.bucket.requestCounts, world.new.bucket.requestCounts]
        #expect(try await source.cycle()?.state == .waiting)
        #expect(
            await [world.old.bucket.requestCounts, world.new.bucket.requestCounts] == requests)
        try await source.addNode()
        await #expect(throws: LogStoreError.mergePending(source.store.directory)) {
            try await source.planMerge()
        }
        await #expect(throws: LogStoreError.mergePending(source.store.directory)) {
            try await source.store.requestRepair(of: otherRemote)
        }
        if kind == .local { await source.set(nil) }
        // As the service does while the merge isn't finished.
        await source.stopEngine()
        try await source.recovery.resume()
        #expect(await source.entry == ConfiguredGraph(targetGraph, remote: newOptions))
        #expect(try await source.store.pendingMerge() == nil)
        try await world.expectWhole([target, source], holding: changes, files: files)
    }

    /// The step is on stable storage before the configuration changes, and the
    /// configuration before the step's flag goes.
    /// The mark goes only after that, and before the lock. Without an entry there is none.
    @Test(arguments: [Source.local, .synced]) func order(kind: Source) async throws {
        let (_, source) = try await setup(kind)
        let old = try await source.store.syncState()
        let other = try source.copied()
        try await other.leave(into: targetGraph)
        await #expect(throws: LogStoreError.lookAgain) {
            try await other.store.merge(
                into: targetGraph, at: newOptions, key: testKeys(targetGraph).id, from: old)
        }
        let writes = Shared<[String]>([])
        let configured = await source.entry
        let entry = InMemoryGraphEntry(configured) { [store = source.store] entry in
            let isPending = try await store.pendingMerge() != nil
            let isFlushed = try await store.isFlushed()
            let isHeld = try EngineLock.isHeld(graph: store.directory)
            // The machine's own engine has the lock before the first change.
            if entry?.remote == oldOptions { await source.stopEngine() }
            writes.change {
                $0.append(
                    "\(entry?.recoveries.count ?? 0) \(entry?.remote == newOptions) \(isPending) "
                        + "\(isFlushed) \(isHeld)")
            }
        }
        let plan = try await source.planMerge()
        let report = plan.needsLook ? try await source.look() : nil
        try await GraphRecovery(source.store, entry: entry).carryOut(plan, after: report)
        #expect(
            writes.value.suffix(2) == (kind == .local
                ? ["0 true true true true"]
                : ["1 true true true true", "0 true false true true"]))
        #expect(writes.value.count == (kind == .local ? 1 : 3))
        #expect(try !EngineLock.isHeld(graph: source.store.directory))
    }

    /// After a stop at every request, transaction and write of the entry, the user
    /// resumes the graph, and merges it again if it is where it was.
    @Test(arguments: [Source.local, .joined, .copyElsewhere])
    func stopsAnywhere(kind: Source) async throws {
        var step = 0
        var isDone = false
        while !isDone {
            let test = MergingTests()
            let world = test.world
            var (target, source) = try await test.setup(kind)
            let (changes, files) = try await test.everything([target, source])
            let stop = world.stop(after: step)
            _ = try? await source.leave(into: targetGraph)
            for _ in 0..<2 { _ = try? await source.cycle() }
            isDone = stop.events.value <= step
            stop.isOn.change { $0 = false }

            source = try await source.restarted()
            // What the other device sees meanwhile is no loss.
            world.clock.advance(by: .seconds(86_400))
            try await target.cycle()
            #expect(
                try await target.store.missingIDs().isSubset(of: source.store.unsentWithFiles()),
                "after \(step)")
            try await source.recovery.resume()
            #expect(await source.entry?.isStopped != true)
            try await source.addFile(8)
            if try await !source.hasLeft(for: targetGraph) {
                try await source.leave(into: targetGraph)
            }
            try await world.expectWhole([target, source], holding: changes, files: files)
            step += World.stepsPerStop
        }
        #expect(step > 60, "\(step)")
    }

    // MARK: Others meanwhile

    /// A device of the target lists everything before and after every request of
    /// the source, except while that lists segments, which mustn't take an hour. The
    /// user edits both graphs. Nobody reports a loss, except a
    /// change that waits for its file, and every edit arrives.
    @Test(arguments: [Source.local, .joined, .copyOfTarget, .copyElsewhere], [false, true])
    func othersLook(kind: Source, isMove: Bool) async throws {
        let target: Machine, source: Machine
        if isMove {
            // Another device of the graph has moved already.
            guard kind == .joined else { return }
            target = try await world.synced(testGraph, oldOptions)
            source = try await world.joined(testGraph, oldOptions)
            try await target.leave(into: nil)
            try await target.cycle()
        } else {
            (target, source) = try await setup(kind)
        }
        let isBusy = Shared(false)
        let count = Shared(0)
        let world = world
        world.event.change {
            $0 = {
                if isBusy.change({ let was = $0; $0 = true; return was }) { return }
                defer { isBusy.change { $0 = false } }
                if !world.isListing.value { world.clock.advance(by: .seconds(86_400)) }
                let error = try await target.cycle()?.error
                #expect(error == nil)
                let missing = try await target.store.missingIDs()
                #expect(missing.isSubset(of: try await source.store.unsentWithFiles()))
                if missing.isEmpty {
                    #expect(try await target.store.notices() == [])
                }
                let count = count.change { $0 += 1; return $0 }
                if count % 5 == 0, count < 60 {
                    try await source.addFile(UInt8(count))
                    try await target.addNode()
                }
            }
        }
        try await source.leave(into: isMove ? nil : targetGraph)
        for _ in 0..<3 { try await source.cycle() }
        world.event.change { $0 = {} }
        #expect(count.value > 30)
        let (changes, files) = try await everything([target, source])
        try await world.expectWhole(
            [target, source], in: isMove ? testGraph : targetGraph, holding: changes, files: files)
    }

    /// Two graphs merge into one target, each a step at a time.
    @Test func twoSourcesAtOnce() async throws {
        let (target, one) = try await setup(.joined)
        let other = GraphID(uncheckedBytes: Data(repeating: 5, count: 16))
        await world.keys.add(testKeys(other))
        let two = try await world.synced(other, oldOptions, 70)
        let (changes, files) = try await everything([target, one, two])
        let plans = [try await one.planMerge(), try await two.planMerge()]
        let reports = [try await one.look(), try await two.look()]
        try await one.recovery.carryOut(plans[0], after: reports[0])
        let isBusy = Shared(false)
        world.event.change {
            $0 = {
                if isBusy.change({ let was = $0; $0 = true; return was }) { return }
                defer { isBusy.change { $0 = false } }
                if try await two.hasLeft(for: targetGraph) {
                    try await two.cycle()
                } else {
                    try await two.recovery.carryOut(plans[1], after: reports[1])
                }
            }
        }
        for _ in 0..<2 { try await one.cycle() }
        world.event.change { $0 = {} }
        try await world.expectWhole([target, one, two], holding: changes, files: files)
    }

    // MARK: At random

    /// Devices of a graph in the old bucket and of the target are edited, stopped
    /// and restarted while requests fail, and leave for the target or, in every
    /// third run, move there with their graph. Whoever is stopped goes on. In the end
    /// all have left, and every device has every change and file of all.
    @Test(arguments: 0..<SyncEngineTests.seeds) func anyMerge(seed: Int) async throws {
        var random = SplitMix(state: UInt64(seed) &* 0x9e37_79b9 &+ 29)
        func chance(_ percent: Int) -> Bool { Int.random(in: 0..<100, using: &random) < percent }
        let isMove = seed % 3 == 2
        let target: GraphID? = isMove ? nil : targetGraph
        let graph = target ?? testGraph
        var machines = [try await world.synced(testGraph, oldOptions)]
        machines.append(try await world.joined(testGraph, oldOptions))
        if !isMove {
            let original = try await world.local(targetGraph, 50)
            let copy = try original.copied()
            try await original.add(to: newOptions)
            try await original.cycle()
            machines += [
                original, try await world.joined(targetGraph, newOptions), copy,
                try await world.local(GraphID(uncheckedBytes: Data(repeating: 5, count: 16)), 70),
            ]
        }
        let faults = Shared((percent: 0, left: Int.max, random: SplitMix(state: UInt64(seed) &+ 5)))
        let editor = SyncEngineTests()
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
        for _ in 0..<50 {
            let index = Int.random(in: 0..<machines.count, using: &random)
            let machine = machines[index]
            let isStopped = chance(20)
            let left = isStopped ? Int.random(in: 0..<40, using: &random) : Int.max
            faults.change { [percent = chance(60) ? 0 : 10] in
                $0.percent = percent
                $0.left = left
            }
            switch Int.random(in: 0..<100, using: &random) {
            case ..<35:
                faults.change { $0.left = .max }
                try await editor.edit(machine.store, &random)
            case ..<70: _ = try? await machine.cycle()
            case ..<80:
                world.clock.advance(by: .seconds([1, 40, 86_400].randomElement(using: &random)!))
            default:
                if try await !machine.hasLeft(for: graph) {
                    // A user who waits until the look is complete.
                    guard let plan = try? await machine.plan(into: target) else { break }
                    let report = plan.needsLook ? try? await machine.look() : nil
                    if report?.isComplete == false { break }
                    _ = try? await machine.recovery.carryOut(plan, after: report)
                }
            }
            faults.change { ($0.percent, $0.left) = (0, .max) }
            if isStopped { machines[index] = try await machine.restarted() }
            if chance(60) { try await machines[index].recovery.resume() }
        }

        for index in machines.indices {
            machines[index] = try await machines[index].restarted()
            try await machines[index].recovery.resume()
        }
        let (changes, files) = try await everything(machines)
        for machine in machines {
            if try await machine.hasLeft(for: graph) { continue }
            // Otherwise its engine has yet to begin with the move.
            let entry = await machine.entry
            if !isMove || entry?.remote == oldOptions {
                let report = try await machine.leave(into: target)
                // Another device can have a change that waits for its file, while a later
                // one that names it was sent.
                var other = report
                other?.missingChanges = 0
                #expect(other?.isComplete != false, "\(report!)")
                let missing = try await machine.store.missingIDs()
                #expect(report == nil || missing.isSubset(of: changes))
            }
        }
        try await world.expectWhole(machines, in: graph, holding: changes, files: files)
    }
}
