import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import ObjectStoreTesting
import Testing
@testable import GraphLogStore
@testable import GraphSync

private extension BlobTransfers {
    func connectionChanged(isMetered: Bool?) { conditionsChanged(.init(isMetered: isMetered)) }
    var waitingForWiFi: Int? { get async throws { try await waiting.forWiFi } }
}

/// Files that only the setting "keep all files" wants wait for a connection that isn't metered, and in
/// Low Power Mode on battery also for power (docs/storage-sync/blobs.md, Wants and pins).
@Suite(.removingGraphs, .timeLimit(.forHangs)) struct MeteredConnectionTests {
    let bucket = InMemoryObjectStore(), clock = TimeBox()
    let front: HookedStore
    /// The keys of the files that were asked for, one for each request.
    let asked = Shared<[String]>([])

    init() {
        front = HookedStore(bucket)
        front.before { [asked] request, key in
            if request == .get, key.contains("/blobs/") { asked.change { $0.append(key) } }
        }
    }

    private func remote() -> RemoteGraph {
        RemoteGraph(
            store: front, prefix: "", keys: testKeys(), retries: RetryPolicy(attempts: 2) { _ in })
    }

    private func transfers(
        _ device: TestDevice, isMetered: Bool? = true, savesPower: Bool = false,
        goingOnFrom pinnedFiles: PinnedFilesMemory = PinnedFilesMemory()
    ) -> BlobTransfers {
        BlobTransfers(
            remote: remote(), store: device.store, cache: device.cache, requestsInFlight: 1,
            pinnedFiles: pinnedFiles,
            conditions: DeviceConditions(isMetered: isMetered, savesPower: savesPower))
    }

    private func key(_ hash: ContentHash) -> String { remote().key(.blob(testKeys().blobTag(hash))) }

    private func damage(_ hash: ContentHash) async throws {
        var object = try #require(await bucket.object(key(hash)))
        object[object.count - 5] ^= 1
        try await bucket.put(key(hash), .data(object))
    }

    private func add(_ contents: [Data], to device: TestDevice) async throws -> [ContentHash] {
        let contents = try contents.map { try device.store.content($0) }
        try await device.store.write { transaction in
            for content in contents {
                try transaction.setData(content, of: try transaction.createNode())
            }
        }
        #expect(try await device.engine.completeCycle().error == nil)
        return contents.compactMap(\.hash)
    }

    private static func small(_ bytes: ClosedRange<UInt8>) -> [Data] {
        bytes.map { Data(repeating: $0, count: 2_000) }
    }

    /// Two devices, of which the second one knows of these files and has none.
    private func devices(
        _ contents: [Data], change: (inout EngineOptions) -> Void = { _ in },
        ofStore changeStore: (inout LogStore.Options) -> Void = { _ in }
    ) async throws -> (TestDevice, TestDevice, [ContentHash]) {
        let a = try await TestDevice(front, clock)
        let b = try await TestDevice(front, clock, change: change, ofStore: changeStore)
        let hashes = try await add(contents, to: a)
        #expect(try await b.engine.completeCycle().error == nil)
        return (a, b, hashes)
    }

    @Test func onlyWhatAClientAsksForComes() async throws {
        let (_, b, hashes) = try await devices(Self.small(1...5))
        try await b.store.keepAllFiles(true)
        let transfers = transfers(b)
        #expect(try await transfers.serveWants() == nil)
        #expect(asked.value == [])
        #expect(try await transfers.waitingForWiFi == 5)
        #expect(await transfers.problem == nil)

        try await b.store.want(hashes[3])
        #expect(try await transfers.serveWants() == nil)
        #expect(asked.value == [key(hashes[3])])
        #expect(try await transfers.waitingForWiFi == 4)

        await transfers.connectionChanged(isMetered: false)
        #expect(try await transfers.serveWants() == nil)
        #expect(asked.value.sorted() == hashes.map(key).sorted())
        #expect(try await transfers.waitingForWiFi == nil)
    }

    /// Each reason alone is enough, and what waits for both is counted once.
    @Test func waitsForPower() async throws {
        let (_, b, hashes) = try await devices(Self.small(1...5))
        try await b.store.keepAllFiles(true)
        let transfers = transfers(b, isMetered: false, savesPower: true)
        #expect(try await transfers.serveWants() == nil)
        #expect(asked.value == [])
        #expect(try await transfers.waiting == (nil, 5))
        #expect(await transfers.problem == nil)
        try await b.store.want(hashes[3])
        #expect(try await transfers.serveWants() == nil)
        #expect(asked.value == [key(hashes[3])])

        for (isMetered, savesPower, waiting) in [
            (true, true, (4, 4)), (true, false, (4, nil)), (nil, true, (nil, nil)), (false, true, (nil, 4)),
        ] as [(Bool?, Bool, (Int?, Int?))] {
            await transfers.conditionsChanged(.init(isMetered: isMetered, savesPower: savesPower))
            #expect(try await transfers.serveWants() == nil)
            #expect(try await transfers.waiting == waiting)
        }
        #expect(asked.value.count == 1)
        await transfers.conditionsChanged(.init(isMetered: false))
        #expect(try await transfers.serveWants() == nil)
        #expect(asked.value.sorted() == hashes.map(key).sorted())
        #expect(try await transfers.waiting == (nil, nil))
    }

    /// Low Power Mode is turned on during a large file, and what the user allows then holds for it too.
    @Test func loadsInLowPowerModeIfAllowed() async throws {
        let (_, b, hashes) = try await devices([BlobTransfersTests.large] + Self.small(1...2))
        try await b.store.keepAllFiles(true)
        let transfers = transfers(b, isMetered: false)
        front.before { [asked] request, key in
            guard request == .get, key.contains("/blobs/") else { return }
            asked.change { $0.append(key) }
            await transfers.conditionsChanged(.init(isMetered: false, savesPower: true))
        }
        #expect(try await transfers.serveWants() == nil)
        #expect(asked.value.count == 1)
        #expect(try await transfers.waiting.forWiFi == nil)
        #expect(try await transfers.waiting.forPower ?? 0 >= 2)
        try await b.store.keepAllFiles(true, anywhere: true)
        #expect(try await transfers.waiting == (nil, nil))
        #expect(try await transfers.serveWants() == nil)
        #expect(hashes.allSatisfy(b.store.blobs.contains))
        #expect(try await b.store.loadingAnywhere() == nil)
    }

    /// Without a connection, or before the system has said how the device is connected, nobody is told
    /// that files wait for Wi-Fi.
    @Test func unknownConnection() async throws {
        let (_, b, _) = try await devices(Self.small(1...2))
        try await b.store.keepAllFiles(true)
        let transfers = transfers(b, isMetered: nil)
        #expect(try await transfers.serveWants() == nil)
        #expect(asked.value == [])
        #expect(try await transfers.waitingForWiFi == nil)
    }

    @Test func withoutTheSetting() async throws {
        let (_, b, hashes) = try await devices(Self.small(1...3))
        let transfers = transfers(b)
        #expect(try await transfers.serveWants() == nil)
        #expect(try await transfers.waitingForWiFi == nil)
        #expect(try await b.store.wants() == [])
        try await b.store.want(hashes[0])
        #expect(try await transfers.serveWants() == nil)
        #expect(asked.value == [key(hashes[0])])
    }

    /// The first request finds out that the file is large, and two more bring two of its three parts.
    @Test func largeFileStopsAtTheNextPart() async throws {
        let (_, b, hashes) = try await devices([BlobTransfersTests.large])
        try await b.store.keepAllFiles(true)
        let transfers = transfers(b, isMetered: false)
        front.before { [asked] request, key in
            guard request == .get, key.contains("/blobs/") else { return }
            if asked.change({ $0.append(key); return $0.count }) == 3 {
                await transfers.connectionChanged(isMetered: true)
            }
        }
        #expect(try await transfers.serveWants() == nil)
        #expect(asked.value.count == 3)
        #expect(try await transfers.waitingForWiFi == 1)

        await transfers.connectionChanged(isMetered: false)
        #expect(try await transfers.serveWants() == nil)
        // Its first chunk comes again, and then the last part.
        #expect(asked.value.count == 6)
        #expect(try b.store.blobs.read(hashes[0]) == BlobTransfersTests.large)
    }

    /// Somebody opens it then, or while its first part comes.
    @Test(arguments: [false, true]) func stoppedLargeFileIsOpened(duringThePart: Bool) async throws {
        let (_, b, hashes) = try await devices([BlobTransfersTests.large] + Self.small(1...4))
        let large = key(hashes[0])
        try await b.store.keepAllFiles(true)
        let transfers = transfers(b, isMetered: false)
        front.before { [asked, store = b.store] request, key in
            guard request == .get, key.contains("/blobs/") else { return }
            let count = asked.change { $0.append(key); return $0.count { $0 == key } }
            if key == large, count == 2 {
                await transfers.connectionChanged(isMetered: true)
                if duringThePart { try await store.want(hashes[0]) }
            }
        }
        #expect(try await transfers.serveWants() == nil)
        let others = asked.value.count { $0 != large }
        if !duringThePart {
            #expect(!b.store.blobs.contains(hashes[0]))
            try await b.store.want(hashes[0])
            #expect(try await transfers.serveWants() == nil)
        }
        #expect(try b.store.blobs.read(hashes[0]) == BlobTransfersTests.large)
        #expect(asked.value.count { $0 != large } == others)
    }

    /// The connection changes while the engine makes several requests.
    @Test func stopsWhileItAsks() async throws {
        let hook = Shared<@Sendable () -> Void>({}), changes = DispatchSemaphore(value: 0)
        let (_, b, _) = try await devices(Self.small(1...50), ofStore: {
            $0.availableSpace = { _ in
                hook.value()
                return 1 << 40
            }
        })
        try await b.store.keepAllFiles(true)
        let transfers = BlobTransfers(
            remote: remote(), store: b.store, cache: b.cache, requestsInFlight: 40)
        let isFirst = Shared(true)
        // Called for each file before it is asked for.
        hook.change {
            $0 = {
                guard isFirst.change({ defer { $0 = false }; return $0 }) else { return }
                Task {
                    changes.signal()
                    await transfers.connectionChanged(isMetered: true)
                }
                changes.wait()
            }
        }
        #expect(try await transfers.serveWants() == nil)
        #expect((1..<40).contains(asked.value.count))
    }

    /// What is here is wrong, which shows only at the end. So the file is begun anew, which takes as
    /// many requests, and that doesn't go on without Wi-Fi either.
    @Test func largeFileBegunAnewStopsToo() async throws {
        let (_, b, hashes) = try await devices([BlobTransfersTests.large])
        try await b.store.keepAllFiles(true)
        let transfers = transfers(b, isMetered: false), blobs = b.store.blobs
        front.before { [asked] request, key in
            guard request == .get, key.contains("/blobs/") else { return }
            if asked.change({ $0.append(key); return $0.count }) % 3 == 0 {
                await transfers.connectionChanged(isMetered: true)
            }
        }
        var kept: [(length: Int, isAnew: Bool)] = []
        for visit in 1...3 {
            await transfers.connectionChanged(isMetered: false)
            #expect(try await transfers.serveWants() == nil)
            #expect(asked.value.count == 3 * visit)
            kept.append(try #require(blobs.keptDownload(of: hashes[0])))
            if visit > 1 { continue }
            let name = try #require(
                try FileManager.default.contentsOfDirectory(atPath: blobs.root.path)
                    .first { $0.hasPrefix(".tmp-download-") })
            let file = try FileHandle(forUpdating: blobs.root.appending(path: name))
            // Not in the first chunk, which comes again.
            try file.seek(toOffset: 1_000_000)
            try file.write(contentsOf: [BlobTransfersTests.large[1_000_000] ^ 1])
            try file.close()
        }
        #expect(kept.map(\.isAnew) == [false, true, true])
        #expect(kept[0].length > 0 && kept[1].length == 0 && kept[2].length == kept[0].length)
        await transfers.connectionChanged(isMetered: false)
        #expect(try await transfers.serveWants() == nil)
        #expect(asked.value.count == 12)
        #expect(try blobs.read(hashes[0]) == BlobTransfersTests.large)
    }

    /// With Wi-Fi, requests fail that are under way, and none begins. What failed is asked for at once
    /// when there is Wi-Fi again. On mobile data it is no problem either.
    @Test(arguments: [nil, true]) func lostWiFi(next: Bool?) async throws {
        let (_, b, hashes) = try await devices(Self.small(1...2))
        try await b.store.keepAllFiles(true)
        let transfers = transfers(b, isMetered: false)
        front.before { [asked] request, key in
            guard request == .get, key.contains("/blobs/") else { return }
            asked.change { $0.append(key) }
            await transfers.connectionChanged(isMetered: next)
            throw InMemoryObjectStore.Fault(.get).error
        }
        #expect(try await transfers.serveWants() == nil)
        #expect(Set(asked.value).count == 1)
        #expect(await transfers.problem == nil)
        #expect(try await transfers.waitingForWiFi == (next == nil ? nil : 2))
        front.before(nil)
        await transfers.connectionChanged(isMetered: false)
        #expect(try await transfers.serveWants() == nil)
        #expect(hashes.allSatisfy(b.store.blobs.contains))
    }

    /// Also one that failed before another was stored, which says that the bucket can be reached.
    @Test func failedBeforeAStoredFile() async throws {
        let (_, b, hashes) = try await devices(Self.small(1...3))
        try await b.store.keepAllFiles(true)
        let transfers = transfers(b, isMetered: false), isBroken = Shared(true)
        front.before { [asked] request, key in
            guard request == .get, key.contains("/blobs/") else { return }
            if asked.change({ $0.append(key); return $0[0] }) == key, isBroken.value {
                throw ObjectStoreError.invalidResponse("test")
            }
        }
        #expect(try await transfers.serveWants() != nil)
        #expect(hashes.count(where: b.store.blobs.contains) == 2)
        isBroken.change { $0 = false }
        for isMetered in [nil, false] {
            await transfers.connectionChanged(isMetered: isMetered)
            #expect(try await transfers.serveWants() == nil)
        }
        #expect(hashes.allSatisfy(b.store.blobs.contains))
    }

    /// That the bucket lacks a file, or has only junk, has nothing to do with the connection, so it
    /// waits for its time.
    @Test(arguments: [false, true]) func aMissingFileKeepsItsTime(isJunk: Bool) async throws {
        let (_, b, hashes) = try await devices(Self.small(1...2))
        if isJunk { try await damage(hashes[0]) } else { try await bucket.delete(key(hashes[0])) }
        try await b.store.keepAllFiles(true)
        let transfers = transfers(b, isMetered: false)
        let retry = try #require(try await transfers.serveWants())
        // Junk is fetched twice.
        #expect(asked.value.count == (isJunk ? 3 : 2))
        for isMetered in [nil, true, false] {
            await transfers.connectionChanged(isMetered: isMetered)
            #expect(try await transfers.serveWants() == (isMetered == false ? retry : nil))
        }
        #expect(asked.value.count == (isJunk ? 3 : 2))
    }

    /// - Parameter goesOn: whether the next engine knows what the one before it has pinned.
    @Test(arguments: [false, true]) func loadsAnywhereUntilAllIsThere(goesOn: Bool) async throws {
        var (a, b, hashes) = try await devices(Self.small(1...4))
        let pinnedFiles = PinnedFilesMemory()
        try await b.store.keepAllFiles(true, anywhere: true)
        // The app ends after two of them.
        front.before { [asked] request, key in
            guard request == .get, key.contains("/blobs/") else { return }
            if asked.value.count == 2 { throw CancellationError() }
            asked.change { $0.append(key) }
        }
        await #expect(throws: CancellationError.self) {
            try await transfers(b, goingOnFrom: pinnedFiles).serveWants()
        }
        #expect(asked.value.count == 2)
        #expect(try await b.store.loadingAnywhere() != nil)
        hashes += try await add(Self.small(7...7), to: a)
        #expect(try await b.engine.completeCycle().error == nil)

        front.before { [asked, store = b.store] request, key in
            guard request == .get, key.contains("/blobs/") else { return }
            asked.change { $0.append(key) }
            let permission = try await store.loadingAnywhere()
            #expect(permission != nil)
        }
        let transfers = goesOn ? transfers(b, goingOnFrom: pinnedFiles) : transfers(b)
        // While the device reads the history, more can follow.
        try await b.store.run("INSERT INTO meta VALUES ('maintenance', 'joining')")
        #expect(try await transfers.serveWants() == nil)
        #expect(hashes.allSatisfy(b.store.blobs.contains))
        #expect(try await b.store.loadingAnywhere() != nil)
        try await b.store.run("DELETE FROM meta WHERE key = 'maintenance'")
        #expect(try await transfers.serveWants() == nil)
        #expect(try await b.store.loadingAnywhere() == nil)

        let requests = asked.value.count
        _ = try await add(Self.small(5...6), to: a)
        #expect(try await b.engine.completeCycle().error == nil)
        #expect(try await transfers.serveWants() == nil)
        #expect(asked.value.count == requests)
        #expect(try await transfers.waitingForWiFi == 2)
    }

    enum Obstacle: CaseIterable {
        case missing, junk, doesNotFit, fullDisk, refusal, serverError, noAnswer, cutOff

        var canPass: Bool { [.serverError, .noAnswer, .cutOff].contains(self) }
        var error: (any Error)? {
            func http(_ status: Int, _ code: String) -> ObjectStoreError {
                .http(status: status, code: code, message: nil, request: "GET")
            }
            return switch self {
            case .refusal: http(403, "AccessDenied")
            case .serverError: http(503, "SlowDown")
            case .noAnswer: InMemoryObjectStore.Fault(.get).error
            case .cutOff: ObjectStoreError.invalidResponse("the answer was cut off")
            default: nil
            }
        }
    }

    /// A file that can't come doesn't keep the permission for all that are added later. One whose error
    /// can pass by itself does.
    @Test(arguments: Obstacle.allCases) func endsWithoutAFile(obstacle: Obstacle) async throws {
        let space = Shared<Int64>(1 << 40)
        let (a, b, hashes) = try await devices(
            [BlobTransfersTests.large] + Self.small(1...2),
            ofStore: { $0.availableSpace = { _ in space.value } })
        let lost = key(hashes[0])
        switch obstacle {
        case .missing: try await bucket.delete(lost)
        case .junk: try await damage(hashes[0])
        case .doesNotFit: space.change { $0 = LogStore.spaceLeftFree + 1_000_000 }
        case .fullDisk: space.change { $0 = LogStore.spaceLeftFree - 1 }
        default: break
        }
        front.before { [asked] request, key in
            guard request == .get, key.contains("/blobs/") else { return }
            asked.change { $0.append(key) }
            if key == lost, let error = obstacle.error { throw error }
        }
        try await b.store.keepAllFiles(true, anywhere: true)
        let transfers = transfers(b)
        _ = try await transfers.serveWants()
        #expect(!b.store.blobs.contains(hashes[0]))
        #expect(hashes.dropFirst().allSatisfy(b.store.blobs.contains) == (obstacle != .fullDisk))
        #expect(try await (b.store.loadingAnywhere() != nil) == obstacle.canPass)

        space.change { $0 = 1 << 40 }
        asked.change { $0 = [] }
        let later = try await add(Self.small(5...6), to: a)
        #expect(try await b.engine.completeCycle().error == nil)
        _ = try await transfers.serveWants()
        #expect(later.allSatisfy(b.store.blobs.contains) == obstacle.canPass)
        if !obstacle.canPass { #expect(asked.value == []) }
        // Nobody is offered to load what the bucket lacks or has only as junk.
        let waiting: [Obstacle: Int] = [
            .missing: 2, .junk: 2, .doesNotFit: 3, .fullDisk: 5, .refusal: 3,
        ]
        #expect(try await transfers.waitingForWiFi == waiting[obstacle])
    }

    /// The user gives the permission again during the pass that ends the first one.
    @Test(arguments: [Obstacle.fullDisk, .refusal])
    func allowedAgainMeanwhile(obstacle: Obstacle) async throws {
        let space = Shared<Int64>(1 << 40), isFirst = Shared(true)
        let (_, b, _) = try await devices(
            Self.small(1...3), ofStore: { $0.availableSpace = { _ in space.value } })
        try await b.store.keepAllFiles(true, anywhere: true)
        let first = try #require(try await b.store.loadingAnywhere())
        front.before { [clock, store = b.store] request, key in
            guard request == .get, key.contains("/blobs/"),
                isFirst.change({ defer { $0 = false }; return $0 })
            else { return }
            clock.advance(by: .seconds(1))
            try await store.keepAllFiles(true, anywhere: true)
            if obstacle == .fullDisk { space.change { $0 = LogStore.spaceLeftFree - 1 } }
            if let error = obstacle.error { throw error }
        }
        #expect(try await transfers(b).serveWants() != nil || obstacle == .fullDisk)
        #expect(try await b.store.wants().isEmpty == false)
        #expect(try await b.store.loadingAnywhere() == first + 1_000)
    }

    /// It loads nothing, over any connection.
    @Test func nothingWaitsOnARetiredDevice() async throws {
        let (_, b, _) = try await devices(Self.small(1...2))
        try await b.store.keepAllFiles(true)
        let transfers = transfers(b)
        #expect(try await transfers.serveWants() == nil)
        #expect(try await transfers.waitingForWiFi == 2)
        try await b.store.run(
            """
            UPDATE device SET retired_ms = 1
            WHERE device = (SELECT value FROM meta WHERE key = 'device_id')
            """)
        #expect(try await transfers.waitingForWiFi == nil)
    }

    @Test func turningItOffOrOnAgainEndsThePermission() async throws {
        let (_, b, _) = try await devices(Self.small(1...2))
        for isOn in [false, true] {
            try await b.store.keepAllFiles(true, anywhere: true)
            #expect(try await b.store.loadingAnywhere() != nil)
            try await b.store.keepAllFiles(isOn)
            #expect(try await b.store.loadingAnywhere() == nil)
        }
        // An engine that has loaded everything doesn't end what the user allowed after that.
        try await b.store.keepAllFiles(true, anywhere: true)
        let permission = try #require(try await b.store.loadingAnywhere())
        try await b.store.endLoadingAnywhere(permission - 1)
        #expect(try await b.store.loadingAnywhere() == permission)
    }

    /// An app that is opened without a connection, and then gets mobile data in Low Power Mode, then
    /// Wi-Fi, and then a charger. That alone wakes the engine, whose next discovery is far away.
    @Test func goesOnByItself() async throws {
        let conditions = TestConditions(.init(isMetered: nil))
        let (a, b, hashes) = try await devices(Self.small(1...3)) {
            $0.now = { .now }
            $0.sleep = { try await Task.sleep(for: $0) }
            $0.conditions = conditions.follow
        }
        let store = b.store
        try await store.keepAllFiles(true)
        let engine = Task { await b.engine.run() }
        defer { engine.cancel() }
        try await eventually { try await store.syncState().lastLook != nil }
        #expect(try await store.activity().waiting == nil)
        #expect(asked.value == [])
        conditions.set(.init(isMetered: true, savesPower: true))
        try await eventually { try await store.activity().waitingForWiFi == 3 }
        #expect(asked.value == [])
        let state = try await GraphSyncState(of: store, nil)
        #expect(state.line([]).hasSuffix(
            ". 3 files wait until this device is on Wi-Fi, and plugged in or out of Low Power Mode"))
        #expect(state.lastErrors == [])

        // What is made here goes up all the same.
        let content = try store.content(Data(repeating: 9, count: 2_000))
        try await store.write { try $0.setData(content, of: try $0.createNode()) }
        await b.engine.wake(.now)
        try await eventually { try await store.unsentChanges().count == 0 }
        #expect(try await remote().has(content.hash!))
        #expect(asked.value == [])

        conditions.set(.init(isMetered: false, savesPower: true))
        try await eventually { try await store.activity() == EngineActivity(waitingForPower: 3) }
        #expect(asked.value == [])
        conditions.set(.init(isMetered: false))
        try await eventually { hashes.allSatisfy(store.blobs.contains) }
        try await eventually { try await store.activity().isEmpty }
        #expect(asked.value.sorted() == hashes.map(key).sorted())
        await b.engine.stop()
        await engine.value
        _ = a
    }
}
