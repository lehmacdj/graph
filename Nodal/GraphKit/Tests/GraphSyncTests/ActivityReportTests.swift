import Foundation
import GraphEncryption
@testable import GraphLogStore
import GraphStore
import Testing
@testable import GraphSync

/// What a running engine says of its files and of its next try.
@Suite(.removingGraphs) struct ActivityReportTests {
    let clock = TimeBox()
    let bucket = InMemoryObjectStore()
    let front: HookedStore

    init() { front = HookedStore(bucket) }

    /// Pauses that end when the test says so.
    private final class Pauses: Sendable {
        private let ends = Shared(0)
        let begun = Shared(0)

        func pause() async throws {
            begun.change { $0 += 1 }
            while !ends.change({ if $0 == 0 { return false }; $0 -= 1; return true }) {
                try await Task.sleep(for: .milliseconds(2))
            }
        }
        func end() { ends.change { $0 += 1 } }
    }

    private struct Running {
        let device: TestDevice
        let pauses: Pauses
        let cycles: Shared<Int>
        /// Another program's.
        let store: LogStore
    }

    /// - Parameter isStill: whether no time passes for the engine, so that it has nothing to do.
    private func device(isStill: Bool = false) async throws -> Running {
        let pauses = Pauses(), cycles = Shared(0)
        let device = try await TestDevice(front, clock) {
            if !isStill { $0.now = { .now } }
            $0.sleep = { try await Task.sleep(for: isStill ? .seconds(3_600) : $0) }
            $0.activityPause = pauses.pause
            $0.didCycle = { _ in cycles.change { $0 += 1 } }
        }
        return Running(
            device: device, pauses: pauses, cycles: cycles,
            store: try LogStore(at: device.store.directory, options: .test()))
    }

    private func eventually(
        sourceLocation: SourceLocation = #_sourceLocation, _ holds: () async throws -> Bool
    ) async throws {
        let end = ContinuousClock.now + .seconds(60)
        while try await !holds(), .now < end { try await Task.sleep(for: .milliseconds(2)) }
        #expect(try await holds(), sourceLocation: sourceLocation)
    }

    /// Once files have been under way for one pause, and then once in each at most. The engine
    /// doesn't wake from that.
    @Test(.timeLimit(.minutes(5))) func aLongUpload() async throws {
        let running = try await device(isStill: true), store = running.store
        let size = 2 * 1_024 * 1_024
        let content = try running.device.store.content(Data(count: size))
        let sent = Shared<Int64>(0), reported = Shared<Int64>(0), isDone = Shared(false)
        front.sending { key, onProgress in
            guard key.contains("/blobs/") else { return }
            var last: Int64 = 0
            while !isDone.value {
                let now = sent.value
                if now != last { onProgress(now) }
                last = now
                reported.change { $0 = now }
                try await Task.sleep(for: .milliseconds(1))
            }
        }
        try await running.device.store.write { try $0.setData(content, of: try $0.createNode()) }
        let engine = Task { await running.device.engine.run() }
        defer { engine.cancel() }
        try await eventually { running.pauses.begun.value == 1 }
        #expect(try await store.activity().isEmpty)
        sent.change { $0 = 500_000 }
        try await eventually { reported.value == 500_000 }
        var (cycles, rows) = (-1, -1)
        try await eventually {
            let before = (cycles, rows)
            try await Task.sleep(for: .milliseconds(300))
            (cycles, rows) = (running.cycles.value, try await running.device.store.rowsWritten())
            return before == (cycles, rows)
        }

        func said(_ bytes: Int64) -> EngineActivity {
            let file = EngineActivity.Size(done: bytes, all: Int64(size))
            return EngineActivity(sending: .init(
                done: 0, all: 1, size: file, large: [.init(hash: content.hash!.hex, size: file)]))
        }
        running.pauses.end()
        try await eventually { try await store.activity() == said(500_000) }
        #expect(try await running.device.store.rowsWritten() == rows + 1)
        for bytes in stride(from: Int64(600_000), through: 1_000_000, by: 100_000) {
            sent.change { $0 = bytes }
            try await eventually { reported.value == bytes }
        }
        #expect(try await running.device.store.rowsWritten() == rows + 1)
        try await eventually { running.pauses.begun.value == 2 }
        running.pauses.end()
        try await eventually { try await store.activity() == said(1_000_000) }
        try await eventually { running.pauses.begun.value == 3 }
        // Nothing is written if it is the same.
        running.pauses.end()
        try await eventually { running.pauses.begun.value == 4 }
        #expect(try await running.device.store.rowsWritten() == rows + 2)
        #expect(running.cycles.value == cycles)

        isDone.change { $0 = true }
        try await eventually { try await store.activity().isEmpty }
        await running.device.engine.stop()
        await engine.value
    }

    /// A first sync sends in the same way, and nobody has asked for a repair there.
    @Test(.timeLimit(.minutes(5))) func whatARepairSendsIsSaidAsSending() async throws {
        let running = try await device(), store = running.device.store
        _ = try await running.device.engine.completeCycle()
        let content = try store.content(Data(count: 5_000))
        try await store.write { try $0.setData(content, of: try $0.createNode()) }
        try await store.requestRepair()
        #expect(try await GraphSyncState(of: store, nil).line([]) == "Repairing the bucket, 1 unsynced change")
        let isHeld = Shared(true)
        front.before { request, key in
            guard request == .put, key.contains("/blobs/") else { return }
            while isHeld.value { try await Task.sleep(for: .milliseconds(1)) }
        }
        let engine = Task { await running.device.engine.run() }
        defer { engine.cancel() }
        try await eventually { try await store.syncState().repair == .sending }
        #expect(try await GraphSyncState(of: store, nil).line([]) == "Sending 1 change")
        isHeld.change { $0 = false }
        try await eventually { try await store.syncState().repair == nil }
        await running.device.engine.stop()
        await engine.value
    }

    @Test(.timeLimit(.minutes(5))) func shortUploadsAreNotSaid() async throws {
        let running = try await device()
        for i in 0..<5 {
            let content = try running.device.store.content(Data(repeating: UInt8(i), count: 5_000))
            try await running.device.store.write { try $0.setData(content, of: try $0.createNode()) }
        }
        // Otherwise all can have ended before the report looks.
        front.before { [begun = running.pauses.begun] request, key in
            guard request == .put, key.contains("/blobs/") else { return }
            while begun.value == 0 { try await Task.sleep(for: .milliseconds(1)) }
        }
        let engine = Task { await running.device.engine.run() }
        try await eventually {
            #expect(try await running.store.activity().isEmpty)
            return try await running.store.unsentChanges().count == 0
        }
        await running.device.engine.stop()
        await engine.value
    }

    @Test(.timeLimit(.minutes(5))) func downloads() async throws {
        let other = try await TestDevice(front, clock)
        try await other.store.write { transaction in
            for i in 0..<3 {
                let content = try other.store.content(Data(repeating: UInt8(i), count: 5_000))
                try transaction.setData(content, of: try transaction.createNode())
            }
        }
        #expect(try await other.engine.completeCycle().error == nil)
        let isHeld = Shared(true)
        front.before { request, key in
            guard request == .get, key.contains("/blobs/") else { return }
            while isHeld.value { try await Task.sleep(for: .milliseconds(1)) }
        }
        let running = try await device()
        try await running.store.keepAllFiles(true)
        let engine = Task { await running.device.engine.run() }
        defer { engine.cancel() }
        try await eventually {
            running.pauses.end()
            return try await running.store.activity()
                == EngineActivity(receiving: .init(done: 0, all: 3))
        }
        let state = try await GraphSyncState(of: running.store, nil)
        #expect(state.isRunning && state.activity.receiving?.all == 3)
        isHeld.change { $0 = false }
        try await eventually { try await running.store.activity().isEmpty }
        await running.device.engine.stop()
        await engine.value
    }

    /// The time of the next try goes with the failure.
    @Test(.timeLimit(.minutes(5))) func theNextTry() async throws {
        let running = try await device(), store = running.store
        front.before { _, _ in throw InMemoryObjectStore.Fault(.get).error }
        let engine = Task { await running.device.engine.run() }
        try await eventually { try await store.activity().nextTry != nil }
        let wait = try await store.activity().nextTry! - clock.wall
        #expect(20_000...31_000 ~= wait)
        front.before(nil)
        await running.device.engine.wake(.now)
        try await eventually { try await store.activity().isEmpty }
        await running.device.engine.stop()
        await engine.value
    }

    /// One change that the bucket refuses for now has a time of its own.
    @Test(.timeLimit(.minutes(5))) func theNextTryOfAChange() async throws {
        let running = try await device(), store = running.store
        _ = try await running.device.engine.completeCycle()
        front.before { request, key in
            if request == .put, key.contains("/ops/") { throw InMemoryObjectStore.Fault(.put).error }
        }
        try await running.device.addNode()
        let engine = Task { await running.device.engine.run() }
        defer { engine.cancel() }
        try await eventually { try await store.activity().nextTry != nil }
        #expect(try await store.syncState().lastErrorKinds == ["upload"])
        let wait = try #require(try await store.activity().nextTry) - clock.wall
        #expect(20_000...31_000 ~= wait)
        engine.cancel()
        await engine.value
    }

    /// No change waits, and only the status of this device doesn't go up.
    @Test(.timeLimit(.minutes(5))) func theNextTryOfTheStatus() async throws {
        let running = try await device(), store = running.store
        _ = try await running.device.engine.completeCycle()
        // It has to be written again.
        let name = ObjectName.status(try await store.deviceID())
        try await bucket.delete(RemoteGraph(store: bucket, prefix: "", keys: testKeys()).key(name))
        front.before { request, _ in
            if request == .put { throw InMemoryObjectStore.Fault(.put).error }
        }
        let engine = Task { await running.device.engine.run() }
        defer { engine.cancel() }
        try await eventually { try await store.activity().nextTry != nil }
        #expect(try await store.syncState().lastErrorKinds == ["upload"])
        #expect(try await store.unsentChanges().count == 0)
        let wait = try #require(try await store.activity().nextTry) - clock.wall
        #expect(20_000...31_000 ~= wait)
        front.before(nil)
        clock.advance(by: .seconds(31))
        try await running.device.store.requestLook()
        try await eventually { try await store.activity().isEmpty }
        #expect(try await store.syncState().lastErrors == [])
        engine.cancel()
        await engine.value
    }

    /// While only files don't go up, and everything else goes on, the user learns when they are tried.
    @Test(.timeLimit(.minutes(5))) func theNextTryOfFiles() async throws {
        let running = try await device(), store = running.store
        _ = try await running.device.engine.completeCycle()
        front.before { request, key in
            guard request == .put, key.contains("/blobs/") else { return }
            throw ObjectStoreError.http(
                status: 403, code: "AccessDenied", message: nil, request: "PUT")
        }
        for byte in 1...4 as ClosedRange<UInt8> {
            let content = try running.device.store.content(Data(repeating: byte, count: 3_000))
            try await running.device.store.write {
                try $0.setData(content, of: try $0.createNode())
            }
        }
        let engine = Task { await running.device.engine.run() }
        defer { engine.cancel() }
        try await eventually { try await store.activity().nextTry != nil }
        let kinds = try await store.syncState().lastErrorKinds
        #expect(!kinds.isEmpty && kinds.allSatisfy { $0 == "files" })
        let state = try await GraphSyncState(of: store, nil)
        let now = Date(timeIntervalSince1970: Double(clock.wall) / 1_000)
        let problems = state.problems(of: store.directory, advice: .ge, now: now)
        #expect(state.line(problems, now: now)
            == "Syncing failed. 4 unsynced changes, retry within a minute")
        engine.cancel()
        await engine.value
    }

    /// The end of an engine waits for nothing that is only shown, so the next one of the process
    /// clears it.
    @Test(.timeLimit(.minutes(5))) func ofTheEngineBefore() async throws {
        let device = try await TestDevice(front, clock)
        try await device.store.setActivity(EngineActivity(nextTry: 5))
        let options = EngineOptions(cache: device.cache, deviceName: { "test" }, program: "test")
        let report = Task {
            await ActivityReport(device.store, options).run { EngineActivity() }
        }
        try await eventually { try await device.store.activity().isEmpty }
        report.cancel()
        await report.value
    }

    @Test(.timeLimit(.minutes(5))) func anEndDoesntWaitForTheDatabase() async throws {
        let running = try await device(), store = running.store
        front.before { _, _ in throw InMemoryObjectStore.Fault(.get).error }
        let engine = Task { await running.device.engine.run() }
        try await eventually { try await store.activity().nextTry != nil }
        // Somebody writes for as long as this test wants.
        let holder = try SQLiteConnection(
            path: store.directory.appending(path: LogStore.databaseFileName).path, create: false)
        try holder.execute("BEGIN IMMEDIATE")
        let longWrite = Announcement(.longWrite, in: store.directory)
        engine.cancel()
        await engine.value
        #expect(try await store.activity().nextTry != nil)
        withExtendedLifetime((holder, longWrite)) {}
    }

    /// What it was doing isn't believed, also while another program holds its lock.
    @Test func ofAnEngineThatWasKilled() async throws {
        let first = try await TestDevice(front, clock)
        _ = try await first.engine.completeCycle()
        let activity = EngineActivity(sending: .init(done: 1, all: 2), nextTry: .max)
        try await first.store.setActivity(activity)
        #expect(try await GraphSyncState(of: first.store, nil).activity == activity)
        let store = try LogStore(at: try first.copy(), options: .test())
        #expect(try await store.activity() == activity)
        #expect(try await GraphSyncState(of: store, nil).activity.isEmpty)
        // macOS and iOS give no process such an id.
        try await store.run(
            "UPDATE sync_state SET value = json_set(value, '$.process', 1000000) WHERE key = 'activity'")
        let lock = try await EngineLock.tryAcquire(graph: store.directory)
        let state = try await GraphSyncState(of: store, nil)
        #expect(state.isRunning && state.activity.isEmpty)
        try await store.setActivity(activity)
        #expect(try await GraphSyncState(of: store, nil).activity == activity)
        withExtendedLifetime(lock) {}
    }

    /// Nobody but the rebuild may write then, and it has to end.
    @Test func ofAnEngineThatWasKilledBeforeARebuild() async throws {
        let first = try await TestDevice(front, clock)
        try await first.addNode()
        _ = try await first.engine.completeCycle()
        try await first.store.setActivity(EngineActivity(nextTry: 5))
        let next = try await TestDevice(front, clock, at: try first.copy())
        try await next.store.run("INSERT INTO meta VALUES ('maintenance', 'rebuilding')")
        #expect(await next.engine.cycle(.now).errors == [])
        #expect(try await next.store.maintenance() == nil)
        try await next.addNode()
    }

    /// Of a version that writes it in another way, nothing is shown.
    @Test func ofAnotherVersion() async throws {
        let device = try await TestDevice(front, clock)
        try await device.store.run("INSERT INTO sync_state VALUES ('activity', '[1]')")
        #expect(try await device.store.activity().isEmpty)
        try await device.store.setActivity(EngineActivity(nextTry: 5))
        #expect(try await device.store.activity().nextTry == 5)
    }

    /// Nothing is written at rest but the time of each look, and nothing more is requested.
    @Test(.timeLimit(.minutes(5))) func atRest() async throws {
        let cycles = Shared(0)
        let (ends, end) = AsyncStream.makeStream(of: Void.self)
        let device = try await TestDevice(front, clock) {
            $0.didCycle = { _ in
                if cycles.change({ $0 += 1; return $0 }) == 40 { end.yield() }
            }
        }
        _ = try await device.engine.completeCycle()
        front.before { request, key in #expect(request == .get, "\(request) \(key)") }
        let (before, written) = (front.gets, try await device.store.rowsWritten())
        let engine = Task { await device.engine.run() }
        for await _ in ends { break }
        // Each look reads the list of devices once.
        let looked = front.gets.map { $0.value - before[$0.key, default: 0] }.max() ?? 0
        let rows = try await device.store.rowsWritten() - written
        engine.cancel()
        await engine.value
        #expect(looked >= 35 && abs(looked - rows) <= 1, "\(looked) looks, \(rows) rows")
    }
}

extension LogStore {
    /// By this store. A transaction can end without any.
    fileprivate func rowsWritten() throws -> Int { Int(try syncState().version[1]) }
}
