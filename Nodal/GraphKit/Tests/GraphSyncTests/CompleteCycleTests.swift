import Foundation
import GraphEncryption
import GraphStore
import ObjectStoreTesting
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// Where `completeCycle` ends if something fails.
@Suite(.removingGraphs) struct CompleteCycleTests {
    private let files = FileUploadsTests()
    private var front: HookedStore { files.front }

    enum Failure: CaseIterable {
        /// The bucket gets the segment, and the database refuses to record it.
        case unrecorded
        case connectionLost, tooLarge
    }

    private static func isSegment(_ key: String) -> Bool { key.contains("/ops/v1/") }

    private static let refuseSegments = """
        CREATE TRIGGER refuse BEFORE INSERT ON segment
        BEGIN SELECT RAISE(ABORT, 'refused (test)'); END
        """

    /// Fails if it doesn't end by itself before `tries` reaches the limit.
    private func complete(
        _ device: TestDevice, _ occasion: SyncEngine.Occasion, _ tries: Shared<Int>, limit: Int = 400,
        sourceLocation: SourceLocation = #_sourceLocation
    ) async throws -> SyncEngine.Cycle {
        let hasEnded = Shared(false)
        let cycles = Task {
            defer { hasEnded.change { $0 = true } }
            return try await device.engine.completeCycle(occasion)
        }
        while !hasEnded.value, tries.value < limit { try await Task.sleep(for: .milliseconds(1)) }
        cycles.cancel()
        #expect(tries.value < limit, "it goes on without an end", sourceLocation: sourceLocation)
        return try await cycles.value
    }

    /// After each upload that failed, the engine looks for the files of its changes again. With two
    /// changes in turns, that gets on in every round. Only `.now` ends the waits after failures, so
    /// for the others time goes on so much that each change is due again.
    @Test(arguments: Failure.allCases, [SyncEngine.Occasion.now, .flush, .due])
    func endsIfSegmentsFail(_ failure: Failure, _ occasion: SyncEngine.Occasion) async throws {
        let device = try await TestDevice(front, files.clock) { [clock = files.clock] in
            guard occasion != .now else { return }
            $0.now = {
                clock.advance(by: SyncEngine.longestBackoff)
                return clock.now
            }
        }
        // This file is in the bucket when the engine learns of the other one.
        try await files.addFile(device, 1)
        _ = await device.engine.cycle(.now)
        _ = try await device.engine.serveFiles()
        try await files.addFile(device, 2)
        let tries = Shared(0)
        front.before { request, key in
            guard request == .put, Self.isSegment(key) else { return }
            tries.change { $0 += 1 }
            switch failure {
            case .unrecorded: break
            case .connectionLost: throw InMemoryObjectStore.Fault(.put).error
            case .tooLarge: throw UploaderTests.tooLarge
            }
        }
        if failure == .unrecorded { try await device.store.run(Self.refuseSegments) }
        _ = try await complete(device, occasion, tries)
        #expect(try await files.unsent(device) == 2)

        front.before(nil)
        if failure == .unrecorded { try await device.store.run("DROP TRIGGER refuse") }
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(try await files.unsent(device) == 0)
    }

    /// A new reason is progress, since the user is told.
    @Test func endsIfAFileFailsForAnotherReasonEachTime() async throws {
        let device = try await TestDevice(front, files.clock)
        _ = try await device.engine.completeCycle()
        let key = files.blobKey(try await files.addFile(device))
        let tries = Shared(0)
        front.before { request, other in
            guard request == .put, other == key else { return }
            let number = tries.change { $0 += 1; return $0 }
            throw ObjectStoreError.transport(
                code: -1_005, description: "The connection was lost (\(number)).", request: "PUT")
        }
        #expect(try await complete(device, .now, tries).error != nil)
        #expect(try await files.unsent(device) == 1)
    }

    /// So does a program that writes a file in each cycle. Each 1,000 changes give one round more.
    @Test(arguments: [0, 2_000]) func endsAfterTheBound(changes: Int) async throws {
        let bucket = CycleCounter(front)
        let device = try await TestDevice(bucket, files.clock)
        for _ in 0..<changes { try await device.addNode() }
        _ = try await device.engine.completeCycle()
        try await files.addFile(device, 0)
        bucket.onCycle.change { [files] in
            $0 = { number in
                _ = try? await files.addFile(device, UInt8(truncatingIfNeeded: number))
            }
        }
        bucket.cycles.change { $0 = 0 }
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(bucket.cycles.value == 21 + changes / 1_000)
    }

    enum Files: CaseIterable { case here, gone, refused }

    /// The bucket lost all files of one change, for which the bound alone has too few rounds. This
    /// device may have none of them, or fail to upload them.
    @Test(arguments: Files.allCases) func repairsMoreFilesThanTheBound(_ state: Files) async throws {
        let bucket = files.bucket
        let device = try await TestDevice(front, files.clock) { $0.filesOfRepair = 3 }
        let contents = try (0..<100).map {
            try device.store.content(Data(repeating: UInt8($0), count: 3_000))
        }
        try await device.store.write {
            for content in contents { try $0.setData(content, of: try $0.createNode()) }
        }
        #expect(try await device.engine.completeCycle().error == nil)
        for content in contents {
            try await bucket.delete(files.blobKey(content.hash!))
            if state == .gone {
                try FileManager.default.removeItem(at: device.store.blobs.url(for: content.hash!))
            }
        }
        front.before { [files] request, key in
            if state == .refused, request == .put, files.isBlob(key) { throw UploaderTests.tooLarge }
        }
        try await device.store.requestRepair()
        let cycle = try await device.engine.completeCycle()
        #expect(try await device.store.syncState().repair == nil)
        #expect(cycle.error == nil)
        #expect(await bucket.keys.filter(files.isBlob).count == (state == .here ? 100 : 0))
    }

    /// A new file gets on in every round, while no segment does.
    @Test func endsIfAProgramWritesInEveryRound() async throws {
        let device = try await TestDevice(front, files.clock)
        _ = try await device.engine.completeCycle()
        try await files.addFile(device, 0)
        let tries = Shared(0)
        front.before { [files] request, key in
            guard request == .put, Self.isSegment(key) else { return }
            let number = tries.change { $0 += 1; return $0 }
            try await files.addFile(device, UInt8(truncatingIfNeeded: number))
            throw InMemoryObjectStore.Fault(.put).error
        }
        try await expectSaid(try await complete(device, .now, tries), device)
        #expect(try await files.unsent(device) > 1)
    }

    /// The next occasion can be a day away.
    @Test(arguments: [false, true])
    func sendsAllAfterAFailureThatPasses(inDatabase: Bool) async throws {
        let device = try await TestDevice(front, files.clock)
        _ = try await device.engine.completeCycle()
        try await device.addNode()
        try await files.addFile(device)
        let isFailing = Shared(true), failures = Shared(0), store = device.store
        if inDatabase { try await store.run(Self.refuseSegments) }
        front.before { [files] request, key in
            guard request == .put else { return }
            if files.isBlob(key) {
                isFailing.change { $0 = false }
                if inDatabase { try await store.run("DROP TRIGGER IF EXISTS refuse") }
            }
            if !inDatabase, isFailing.value, key.contains("/devices/") {
                failures.change { $0 += 1 }
                throw InMemoryObjectStore.Fault(.put).error
            }
        }
        let cycle = try await device.engine.completeCycle()
        #expect(cycle.error == nil)
        #expect(cycle.sent == 2)
        #expect(try await files.unsent(device) == 0)
        #expect(inDatabase || failures.value > 0)
    }

    enum Loss: CaseIterable {
        /// The bucket gets the file, and the answers are lost.
        case answers
        /// The bucket has the file, and can't be asked for it at first.
        case look
    }

    /// The round after only finds the file, and the one after that sends the change.
    @Test(arguments: Loss.allCases) func sendsAChangeWhoseFileIsFoundLater(_ loss: Loss) async throws {
        let device = try await TestDevice(front, files.clock)
        let key = files.blobKey(try await files.addFile(device))
        if loss == .look {
            _ = try await device.engine.completeCycle()
            try await files.addFile(device)
        }
        let failures = Shared(0)
        let hook: HookedStore.Hook = { request, other in
            guard request == (loss == .look ? .head : .put), other == key else { return }
            // a round looks once, and tries an upload twice
            if failures.change({ $0 += 1; return $0 }) <= (loss == .look ? 1 : 2) {
                throw InMemoryObjectStore.Fault(request).error
            }
        }
        if loss == .look { front.before(hook) } else { front.after(hook) }
        #expect(try await complete(device, .now, failures).error == nil)
        #expect(failures.value == 2)
        #expect(try await files.unsent(device) == 0)
    }

    /// The other one waits for its file, and is sent only in the round after. The large one shares
    /// no segment with it.
    @Test func sendsOthersBesideAChangeThatIsAlwaysRefused() async throws {
        let device = try await TestDevice(front, files.clock)
        _ = try await device.engine.completeCycle()
        // The large change is older, and so it comes first in each round.
        let tries = Shared(0)
        front.before { request, key in
            guard request == .put, Self.isSegment(key) else { return }
            if tries.change({ $0 += 1; return $0 }) <= 2 { throw UploaderTests.tooLarge }
        }
        try await device.store.write {
            for _ in 0..<2 {
                try $0.setData(.inline(Data(repeating: 9, count: 2_500_000)), of: try $0.createNode())
            }
        }
        try await files.addFile(device)
        #expect(try await device.engine.completeCycle().sent == 1)
        #expect(tries.value == 3)
        #expect(try await files.unsent(device) == 1)
    }

    // MARK: What it says of what it leaves

    /// Whether the call has said why this is left, also in the database.
    private func expectSaid(
        _ cycle: SyncEngine.Cycle, _ device: TestDevice, _ comment: Comment? = nil,
        sourceLocation: SourceLocation = #_sourceLocation
    ) async throws {
        let store = device.store, state = try await store.syncState()
        #expect(state.lastErrors == cycle.errors, comment, sourceLocation: sourceLocation)
        if cycle.error != nil || state.isRejoinRequested { return }
        let notices = try await store.notices().joined()
        let unsaid = try await store.unsentIDs().map(\.hexString).filter { !notices.contains($0) }
        #expect(unsaid == [], comment, sourceLocation: sourceLocation)
        #expect(state.repair == nil, comment, sourceLocation: sourceLocation)
    }

    /// The round before it was in vain too, so no cycle follows that could tell.
    @Test(arguments: [Failure.connectionLost, .tooLarge])
    func saysThatAFileFailedInTheLastRound(_ failure: Failure) async throws {
        let old = try await TestDevice(front, files.clock)
        _ = try await old.engine.completeCycle()
        try await files.addFile(old)
        // A new engine looks at the key first, and tries that twice.
        let device = try await TestDevice(front, files.clock, at: try old.copy())
        let requests = Shared(0)
        front.before { [files] request, key in
            if requests.change({ $0 += 1; return $0 }) <= 2 {
                throw InMemoryObjectStore.Fault(request).error
            }
            guard request == .put, files.isBlob(key) else { return }
            throw failure == .tooLarge ? UploaderTests.tooLarge : InMemoryObjectStore.Fault(.put).error
        }
        let cycle = try await complete(device, .now, requests)
        #expect(try await files.unsent(device) == 1)
        #expect(cycle.error != nil)
        try await expectSaid(cycle, device)
    }

    enum Reason: CaseIterable { case cutOff, endsInTheLastRound, paused, rejoin, repair }

    /// A flush leaves a repair to a cycle of another kind. The call says so if a program that
    /// writes files makes it reach its bound, unless something else waits for the next call or the
    /// user. A call that ends by itself says nothing, also in the last round that it may have.
    @Test(arguments: Reason.allCases) func saysThatItWasCutOff(_ reason: Reason) async throws {
        let bucket = CycleCounter(front), isStopped = Shared(false)
        let device = try await TestDevice(bucket, files.clock) {
            $0.isStopped = { isStopped.value }
        }
        _ = try await device.engine.completeCycle()
        let store = device.store
        try await store.requestRepair()
        // It finds that this file lacks, and leaves it to the call.
        try await files.addFile(device, 0)
        _ = await device.engine.cycle(.now)
        #expect(try await store.syncState().repair == .sending)
        bucket.onCycle.change { [files] in
            $0 = { number in
                if number < 19 || reason != .endsInTheLastRound {
                    _ = try? await files.addFile(device, UInt8(number))
                }
                if number < 21 { return }
                switch reason {
                case .cutOff, .endsInTheLastRound: break
                case .paused: isStopped.change { $0 = true }
                case .rejoin: try? await store.requestRejoin(of: try await store.deviceID())
                case .repair: try? await store.requestRepair()
                }
            }
        }
        bucket.cycles.change { $0 = 0 }
        let cycle = try await device.engine.completeCycle(.flush)
        #expect(bucket.cycles.value == (reason == .endsInTheLastRound ? 20 : 21))
        #expect(cycle.errors == (reason == .cutOff ? ["\(NotAllSent())"] : []))
        #expect(try await store.syncState().lastErrors == cycle.errors)
    }

    /// Whatever the reason, as here another program that marks a change right after the last cycle.
    /// That files don't come, which another engine has recorded, is none.
    @Test(arguments: [[], ["a (x)"]]) func saysThatAChangeIsLeft(downloads: [String]) async throws {
        let bucket = CycleCounter(front)
        let device = try await TestDevice(bucket, files.clock), store = device.store
        try await store.setLastErrors(downloads, kinds: downloads.map { _ in "downloads" })
        try await device.addNode()
        bucket.onCycle.change { $0 = { _ in try? await store.markAsNotSent([1]) } }
        #expect(try await device.engine.completeCycle().errors == ["\(NotAllSent())"] + downloads)
        let state = try await store.syncState()
        #expect(state.lastErrors == ["\(NotAllSent())"] + downloads)
        #expect(state.lastErrorKinds == ["upload"] + downloads.map { _ in "downloads" })
        // Another engine says it until it has sent the change, for which this is too early.
        let next = try await TestDevice(front, files.clock, at: device.copy())
        #expect(await next.engine.cycle().errors == ["\(NotAllSent())"] + downloads)
        #expect(await next.engine.cycle(.now).errors == downloads)
        bucket.onCycle.change { $0 = { _ in } }
        #expect(try await device.engine.completeCycle().errors == downloads)
        #expect(try await files.unsent(device) == 0)
    }

    /// A new engine that hasn't uploaded anything doesn't know what is refused.
    @Test func keepsTheNoticesOfTheEngineBefore() async throws {
        let old = try await TestDevice(front, files.clock)
        try await files.addFile(old)
        front.before { [files] request, key in
            if request == .put, files.isBlob(key) { throw UploaderTests.tooLarge }
        }
        _ = try await old.engine.completeCycle()
        let notices = try await old.store.notices()
        #expect(notices.count == 1)
        let device = try await TestDevice(front, files.clock, at: try old.copy())
        #expect(await device.engine.cycle(.due).state == .syncing)
        #expect(try await device.store.notices() == notices)
    }

    /// The last round only finds the file of the change again, which is no error of its own.
    @Test func saysWhyAChangeWasNotAnnounced() async throws {
        let device = try await TestDevice(front, files.clock)
        _ = try await device.engine.completeCycle()
        try await files.addFile(device)
        let tries = Shared(0)
        front.before { request, key in
            guard request == .put, key.contains("/devices/") else { return }
            tries.change { $0 += 1 }
            throw InMemoryObjectStore.Fault(.put).error
        }
        let cycle = try await complete(device, .now, tries)
        #expect(try await files.unsent(device) == 1)
        #expect(cycle.error?.contains("NSURLErrorDomain") == true)
        #expect(!cycle.errors.contains("\(NotAllSent())"))
        try await expectSaid(cycle, device)
    }

    /// The engine then has new `FileUploads`, whose progress begins again.
    @Test func sendsAllAfterItRejoined() async throws {
        let device = try await TestDevice(front, files.clock)
        try await files.addFile(device, 1)
        _ = try await device.engine.completeCycle()
        try await files.addFile(device, 2)
        try await device.store.requestRejoin(of: try await device.store.deviceID())
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(try await files.unsent(device) == 0)
    }

    /// Requests fail at random, with new engines, repairs, pauses and rejoins in between, and with
    /// a program that asks for a rejoin again and again while the call runs.
    @Test(arguments: 0..<SyncEngineTests.seeds) func endsAndSaysWhatItLeaves(seed: Int) async throws {
        var random = SplitMix(state: UInt64(seed) &* 0x9e37_79b9 &+ 5)
        func chance(_ percent: Int) -> Bool { Int.random(in: 0..<100, using: &random) < percent }
        let faults = Shared((percent: 0, random: SplitMix(state: UInt64(seed) &+ 99)))
        let isStopped = Shared(false), asking = Shared<LogStore?>(nil)
        let hook: HookedStore.Hook = { [files] request, key in
            if files.isBlob(key), let store = asking.value {
                try await store.requestRejoin(of: try await store.deviceID())
            }
            let failure = faults.change { faults -> Int? in
                guard Int.random(in: 0..<100, using: &faults.random) < faults.percent else {
                    return nil
                }
                return Int.random(in: 0..<3, using: &faults.random)
            }
            switch failure {
            case nil: break
            case 0 where request == .put && (files.isBlob(key) || Self.isSegment(key)):
                throw UploaderTests.tooLarge
            case 1:
                throw ObjectStoreError.http(
                    status: 403, code: "AccessDenied", message: nil, request: "test")
            default: throw InMemoryObjectStore.Fault(request).error
            }
        }
        front.before(hook)
        front.after(hook)
        let bucket = CycleCounter(front)
        func newDevice(at directory: URL? = nil) async throws -> TestDevice {
            try await TestDevice(bucket, files.clock, at: directory) {
                $0.isStopped = { isStopped.value }
            }
        }
        var device = try await newDevice()
        for step in 0..<20 {
            if chance(30) { device = try await newDevice(at: try device.copy()) }
            let store = device.store
            for _ in 0..<Int.random(in: 0..<3, using: &random) {
                if chance(40) { try await device.addNode() } else {
                    try await files.addFile(device, .random(in: 0...255, using: &random))
                }
            }
            if chance(10) { try await store.requestRepair() }
            if chance(20) { try await store.requestRejoin(of: try await store.deviceID()) }
            let isPaused = chance(20)
            isStopped.change { $0 = isPaused }
            if chance(20) { asking.change { $0 = store } }
            let percent = [0, 20, 40, 70].randomElement(using: &random)!
            faults.change { $0.percent = percent }
            // A flush leaves a repair, and so what waits for it.
            let isRepairing = try await store.syncState().repair != nil
            let occasion = !isRepairing && chance(30) ? SyncEngine.Occasion.flush : .now
            bucket.cycles.change { $0 = 0 }
            let cycle = try await complete(device, occasion, bucket.cycles, limit: 23)
            faults.change { $0.percent = 0 }
            // A flush keeps the error of a discovery, since it makes none.
            if percent == 0, occasion == .now, !isPaused, asking.value == nil {
                #expect(cycle.error == nil, "step \(step)")
            }
            // A flush leaves what waits for something else, as does a call while the graph is paused.
            if occasion == .now, !isPaused { try await expectSaid(cycle, device, "step \(step)") }
            asking.change { $0 = nil }
            files.clock.advance(by: .seconds([1, 40, 4_000].randomElement(using: &random)!))
        }
        isStopped.change { $0 = false }
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(try await files.unsent(device) == 0)
        #expect(try await device.store.syncState().repair == nil)
    }

    /// It is cut short while it writes the status, or while it uploads a file.
    @Test(arguments: ["/devices/", "/blobs/"]) func throwsIfCancelled(at place: String) async throws {
        let device = try await TestDevice(front, files.clock)
        _ = try await device.engine.completeCycle()
        if place == "/blobs/" { try await files.addFile(device) } else { try await device.addNode() }
        let isHanging = Shared(false)
        front.before { request, key in
            guard request == .put, key.contains(place) else { return }
            isHanging.change { $0 = true }
            try await Task.sleep(for: .seconds(1_000))
        }
        let call = Task { try await device.engine.completeCycle() }
        while !isHanging.value { try await Task.sleep(for: .milliseconds(1)) }
        call.cancel()
        await #expect(throws: CancellationError.self) { try await call.value }
        #expect(try await files.unsent(device) == 1)
        #expect(try await device.store.syncState().lastErrors == [])
        #expect(try await device.store.notices() == [])

        front.before(nil)
        #expect(try await device.engine.completeCycle().sent == 1)
        #expect(try await files.unsent(device) == 0)
    }

    // MARK: What outlasts it

    /// Is set for what the progress of an upload begins.
    @TaskLocal private static var isNote = false

    /// The note of an upload's progress is being written when the engine is cut short. Whoever then
    /// suspends the app or takes the graph relies on that nothing of the engine writes any more.
    @Test(.timeLimit(.forHangs), arguments: [false, true])
    func endsAfterTheNoteOfProgress(isRun: Bool) async throws {
        let isHeld = Shared(false), hasEnded = Shared(false)
        let device = try await TestDevice(
            front, files.clock, change: { $0.sleep = { try await Task.sleep(for: $0) } })
        _ = try await device.engine.completeCycle()
        files.clock.advance(by: .seconds(60))
        try await files.addFile(device)
        device.didCommit.change {
            $0 = {
                guard Self.isNote else { return }
                isHeld.change { $0 = true }
                for _ in 0..<300 where !hasEnded.value { usleep(1_000) }
                isHeld.change { $0 = false }
            }
        }
        front.sending { key, onProgress in
            guard key.contains("/blobs/") else { return }
            Self.$isNote.withValue(true) { onProgress(1) }
            try await Task.sleep(for: .seconds(1_000))
        }
        let call = Task {
            if isRun { await device.engine.run() } else { _ = try? await device.engine.completeCycle() }
            hasEnded.change { $0 = true }
            return isHeld.value
        }
        while !isHeld.value { try await Task.sleep(for: .milliseconds(1)) }
        call.cancel()
        #expect(await !call.value)
    }

    /// Another program can write for a long time, and the end of the engine waits for the note.
    @Test func theNoteOfProgressWaitsForNobody() async throws {
        let tries = Shared(0)
        let device = try await TestDevice(
            front, files.clock, ofStore: { $0.betweenTries = { tries.change { $0 += 1 } } })
        let holder = try SQLiteConnection(
            path: device.store.directory.appending(path: LogStore.databaseFileName).path,
            create: false)
        try holder.execute("BEGIN IMMEDIATE")
        await #expect(throws: GraphStoreError.self) { try await device.store.noteUploadProgress() }
        #expect(tries.value == 0)
        try holder.execute("ROLLBACK")
        try await device.store.noteUploadProgress()
        #expect(try await device.store.uploadProgress() == files.clock.wall)
    }

    /// The task that follows the connection has the engine, and so the graph's lock.
    @Test(.timeLimit(.forHangs)) func endsAfterWhatFollowsTheConnection() async throws {
        let isHeld = Shared(false), hasEnded = Shared(false), isFirst = Shared(true)
        let device = try await TestDevice(front, files.clock) {
            $0.conditions = {
                AsyncStream {
                    if isFirst.change({ defer { $0 = false }; return $0 }) {
                        return DeviceConditions(isMetered: false)
                    }
                    isHeld.change { $0 = true }
                    for _ in 0..<300 where !hasEnded.value {
                        await Task { try? await Task.sleep(for: .milliseconds(1)) }.value
                    }
                    isHeld.change { $0 = false }
                    return nil
                }
            }
        }
        front.before { _, _ in
            while !isHeld.value { try await Task.sleep(for: .milliseconds(1)) }
        }
        let call = Task {
            _ = try await device.engine.completeCycle()
            hasEnded.change { $0 = true }
            return isHeld.value
        }
        #expect(try await !call.value)
    }

    // MARK: What it sends

    /// The time of an app in the background can end during a large file.
    @Test func sendsWhatIsSmallBeforeALargeFile() async throws {
        let device = try await TestDevice(front, files.clock), store = device.store
        _ = try await device.engine.completeCycle()
        let large = files.blobKey(try await files.addFile(device, 1, size: FileUploadsTests.large))
        try await files.addFile(device, 2)
        let left = Shared<Int?>(nil)
        front.before { request, key in
            guard request == .put, key == large else { return }
            let count = try await store.unsentChanges().count
            left.change { $0 = count }
        }
        #expect(try await device.engine.completeCycle().sent == 2)
        #expect(left.value == 1)
    }

    /// Somebody else writes the status right before this device does. The engine writes it again.
    @Test(arguments: [1, 2, 3], [false, true])
    func sendsAfterAnotherWroteTheStatus(times: Int, isAnswerLost: Bool) async throws {
        let device = try await TestDevice(front, files.clock)
        _ = try await device.engine.completeCycle()
        try await files.addFile(device)
        let writes = Shared(0), bucket = files.bucket
        let hook: HookedStore.Hook = { request, key in
            guard request == .put, key.contains("/devices/"),
                writes.change({ $0 += 1; return $0 }) <= times
            else { return }
            if isAnswerLost { throw InMemoryObjectStore.Fault(.put).error }
            if let data = await bucket.object(key) {
                _ = try await bucket.put(key, .data(data), if: .none)
            }
        }
        if isAnswerLost { front.after(hook) } else { front.before(hook) }
        try await expectSaid(try await device.engine.completeCycle(), device)
        front.before(nil)
        front.after(nil)
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(try await files.unsent(device) == 0)
    }

    /// The bucket lost a file and refuses it from here. Another device puts it back, and the user
    /// repairs again.
    @Test func endsTheNoticeOfAFileThatIsBack() async throws {
        let device = try await TestDevice(front, files.clock), bucket = files.bucket
        let key = files.blobKey(try await files.addFile(device))
        _ = try await device.engine.completeCycle()
        let data = try #require(await bucket.object(key))
        try await bucket.delete(key)
        front.before { request, other in
            if request == .put, other == key { throw UploaderTests.tooLarge }
        }
        try await device.store.requestRepair()
        try await expectSaid(try await device.engine.completeCycle(), device)
        #expect(try await device.store.notices().count == 1)
        _ = try await bucket.put(key, .data(data), if: .none)
        try await device.store.requestRepair()
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(try await files.unsent(device) == 0)
        #expect(try await device.store.notices() == [])
    }
}

/// Counts the cycles of an engine, each of which asks for the clock at its end.
private final class CycleCounter: PassingObjectStore {
    let cycles = Shared(0)
    /// Called with the number of the cycle that ends.
    let onCycle = Shared<@Sendable (Int) async -> Void>({ _ in })
    let base: any ObjectStore
    init(_ base: any ObjectStore) { self.base = base }

    func clockOffset() async -> Int64? {
        await onCycle.value(cycles.change { $0 += 1; return $0 })
        return nil
    }
}
