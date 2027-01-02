import Foundation
import GraphEncryption
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// Files are uploaded beside the cycle, and hold up only what names them.
@Suite(.removingGraphs) struct FileUploadsTests {
    let bucket = InMemoryObjectStore()
    let front: HookedStore
    let clock = TimeBox()

    init() { front = HookedStore(bucket) }

    func isBlob(_ key: String) -> Bool { key.contains("/blobs/v1/") }

    /// A change with a file of this size.
    @discardableResult
    func addFile(_ device: TestDevice, _ byte: UInt8 = 1, size: Int = 3_000) async throws
        -> ContentHash
    {
        let content = try device.store.content(Data(repeating: byte, count: size))
        try await device.store.write { try $0.setData(content, of: try $0.createNode()) }
        return content.hash!
    }

    func blobKey(_ hash: ContentHash) -> String {
        RemoteGraph(store: bucket, prefix: "", keys: testKeys())
            .key(.blob(testKeys().blobTag(hash)))
    }

    func unsent(_ device: TestDevice) async throws -> Int {
        try await device.store.unsentChanges().count
    }

    static let large = 2 * 1_024 * 1_024

    /// A long upload is noted at most every 30 seconds, without waking anybody.
    @Test(.timeLimit(.forHangs)) func notesProgress() async throws {
        let front = HookedStore(bucket)
        let device = try await TestDevice(front, clock)
        _ = try await device.engine.completeCycle()
        try await addFile(device)
        let times = Shared<[Int64?]>([]), wakes = Shared(0)
        front.sending { [clock, store = device.store] key, onProgress in
            guard key.contains("/blobs/") else { return }
            let changes = await store.changes()
            let following = Task { for await _ in changes { wakes.change { $0 += 1 } } }
            defer { following.cancel() }
            for seconds in [0, 0, 29, 1] {
                clock.advance(by: .seconds(seconds))
                onProgress(1)
                // Only the first and the last are to be noted.
                let count = seconds == 1 ? 2 : 1
                if seconds == 29 { try await Task.sleep(for: .milliseconds(100)) }
                repeat {
                    let time = try await store.uploadProgress()
                    if let time, times.value.last != time { times.change { $0.append(time) } }
                    try await Task.sleep(for: .milliseconds(1))
                } while times.value.count < count
            }
        }
        let start = clock.wall
        _ = try await device.engine.completeCycle()
        #expect(times.value == [start, start + 30_000])
        #expect(wakes.value == 0)

        for (milliseconds, isMoving) in [(-1, false), (1, true), (100_000, true), (1, false)] {
            clock.advance(by: .milliseconds(milliseconds))
            #expect(try await device.store.isGettingOn(within: .seconds(100)) == isMoving)
        }
    }

    // MARK: Called by hand

    /// Changes that need no file go on in their order, and the others follow once
    /// the file is there.
    @Test func otherChangesGoOn() async throws {
        let device = try await TestDevice(front, clock)
        try await device.addNode()
        let file = try await addFile(device)
        try await device.addNode()
        let cycle = await device.engine.cycle(.now)
        #expect(cycle.sent == 2)
        #expect(cycle.error == nil)
        #expect(try await unsent(device) == 1)
        #expect(await bucket.object(blobKey(file)) == nil)
        // A change that only waits is no reason for a notice, or to wake.
        #expect(try await device.store.notices() == [])
        clock.advance(by: .seconds(10))
        #expect(try #require(await device.engine.cycle().next) > clock.now + .seconds(10))

        #expect(try await device.engine.serveFiles() == nil)
        #expect(await bucket.object(blobKey(file)) != nil)
        #expect(try await unsent(device) == 1)
        // It is sent like a new change.
        #expect(await device.engine.cycle().next == clock.now + .seconds(3))
        clock.advance(by: .seconds(3))
        #expect(await device.engine.cycle().sent == 1)
        let log = await bucket.writeLog.filter { !$0.contains("/devices/") }
        #expect(log.map { isBlob($0) } == [false, true, false])
        #expect(try await device.store.unsentChanges().count == 0)
    }

    /// Another program can write short content without putting it into the change. Nobody could
    /// read it if its file didn't come first.
    @Test func shortFilesComeFirstToo() async throws {
        let device = try await TestDevice(front, clock)
        let content = try device.store.blobs.store(Data("short".utf8))
        try await device.store.write { try $0.setData(content, of: try $0.createNode()) }
        #expect(await device.engine.cycle(.now).sent == 0)
        #expect(try await device.engine.serveFiles() == nil)
        clock.advance(by: .seconds(3))
        #expect(await device.engine.cycle(.now).sent == 1)
        let log = await bucket.writeLog.filter { !$0.contains("/devices/") }
        #expect(log.map { isBlob($0) } == [true, false])
    }

    /// All that is there to do, in an order that is always the same.
    @Test func completeCycles() async throws {
        var logs: [[String]] = []
        for _ in 0..<2 {
            let test = FileUploadsTests()
            let device = try await TestDevice(test.front, test.clock)
            var files: [ContentHash] = []
            for number in 1...5 {
                files.append(try await test.addFile(
                    device, UInt8(number), size: 2_000 * (6 - number)))
            }
            let cycle = try await device.engine.completeCycle()
            #expect(cycle.sent == 5)
            #expect(cycle.hasDiscovered)
            #expect(cycle.error == nil)
            let log = await test.bucket.writeLog.filter(isBlob)
            #expect(log == files.map(blobKey))
            logs.append(log)
        }
        #expect(logs[0] == logs[1])
    }

    /// A longer note is a file too, and a flush sends it. It doesn't wait for a
    /// large file.
    @Test func flushSendsSmallFiles() async throws {
        let device = try await TestDevice(front, clock)
        let large = try await addFile(device, 1, size: Self.large)
        let small = try await addFile(device, 2)
        #expect(await device.engine.cycle(.flush).sent == 1)
        #expect(await bucket.object(blobKey(small)) != nil)
        #expect(await bucket.object(blobKey(large)) == nil)
        #expect(try await unsent(device) == 1)
    }

    /// Each file has waits of its own. One that the bucket refuses gets a notice,
    /// and a connection that fails is an error of the engine.
    @Test(arguments: [false, true]) func failures(isTemporary: Bool) async throws {
        let device = try await TestDevice(front, clock)
        let bad = blobKey(try await addFile(device, 1)), good = try await addFile(device, 2)
        let tries = Shared(0)
        front.before { request, key in
            guard request == .put, key == bad else { return }
            tries.change { $0 += 1 }
            throw isTemporary ? InMemoryObjectStore.Fault(.put).error : UploaderTests.tooLarge
        }
        let cycle = try await device.engine.completeCycle()
        #expect(cycle.sent == 1)
        #expect(await bucket.object(blobKey(good)) != nil)
        let notices = try await device.store.notices()
        #expect(notices.count == (isTemporary ? 0 : 1))
        #expect((notices.first ?? cycle.error)?.contains("can't be uploaded now") == true)
        #expect((cycle.error == nil) == !isTemporary)

        // The first try after the cycle was made by it.
        var waits: [Duration] = []
        for _ in 0..<9 {
            let before = tries.value
            let next = try #require(try await device.engine.serveFiles())
            #expect(tries.value == before)
            waits.append(next - clock.now)
            clock.advance(by: next - clock.now - .seconds(1))
            _ = try await device.engine.serveFiles()
            #expect(tries.value == before)
            clock.advance(by: .seconds(1))
            _ = try await device.engine.serveFiles()
            #expect(tries.value > before)
        }
        #expect(waits == [30, 60, 120, 240, 480, 960, 1_920, 3_600, 3_600].map { .seconds($0) })
        front.before(nil)
        let last = try await device.engine.completeCycle()
        #expect(last.sent == 1)
        #expect(last.error == nil)
        #expect(try await device.store.notices() == [])
    }

    /// Refused credentials say nothing about a file. They are an error of the engine, as for a segment.
    @Test(arguments: [401, 403]) func refusedCredentials(status: Int) async throws {
        let device = try await TestDevice(front, clock)
        try await addFile(device)
        front.before { request, key in
            guard request == .put, key.contains("/blobs/") else { return }
            throw ObjectStoreError.http(
                status: status, code: "AccessDenied", message: nil, request: "PUT")
        }
        let cycle = try await device.engine.completeCycle()
        #expect(cycle.sent == 0)
        #expect(cycle.error?.contains("(HTTP \(status), AccessDenied)") == true)
        #expect(try await device.store.notices() == [])
        #expect(try await unsent(device) == 1)
        front.before(nil)
        let last = try await device.engine.completeCycle()
        #expect(last.sent == 1 && last.error == nil)
    }

    /// While the bucket takes no files, only as many as may be in flight, here one, are tried after
    /// each of the longer and longer pauses, or once a change was sent. When one gets there, the
    /// others follow at once.
    @Test(arguments: [
        .http(status: 403, code: "AccessDenied", message: nil, request: "PUT"),
        .http(status: 507, code: "InsufficientStorage", message: nil, request: "PUT"),
        .transport(code: -1009, description: "offline", request: "PUT"),
    ] as [ObjectStoreError])
    func pausesWhileTheBucketTakesNoFiles(error: ObjectStoreError) async throws {
        let device = try await TestDevice(front, clock)
        for byte in 1...12 as ClosedRange<UInt8> { try await addFile(device, byte) }
        _ = await device.engine.cycle(.now)
        let tried = Shared<[String]>([])
        front.before { request, key in
            guard request == .put, key.contains("/blobs/") else { return }
            // Some of these are sent twice in one try.
            tried.change { if $0.last != key { $0.append(key) } }
            throw error
        }
        var waits: [Duration] = []
        for round in 0..<9 {
            let next = try #require(try await device.engine.serveFiles())
            #expect(tried.value.count == 3 + round)
            waits.append(next - clock.now)
            clock.advance(by: next - clock.now - .seconds(1))
            // It looks for changes to send, and all of them wait for a file.
            #expect(await device.engine.cycle().sent == 0)
            #expect(try await device.engine.serveFiles() == next)
            #expect(tried.value.count == 3 + round)
            clock.advance(by: .seconds(1))
        }
        #expect(waits == [30, 60, 120, 240, 480, 960, 1_920, 3_600, 3_600].map { .seconds($0) })
        #expect(Set(tried.value).count == tried.value.count)

        _ = try await device.engine.serveFiles()
        try await device.addNode()
        #expect(await device.engine.cycle().sent == 0)
        clock.advance(by: .seconds(3))
        #expect(await device.engine.cycle().sent == 1)
        _ = try await device.engine.serveFiles()
        #expect(tried.value.count == 13)

        front.before(nil)
        clock.advance(by: .seconds(3_600))
        #expect(try await device.engine.serveFiles() == nil)
        #expect(await bucket.keys.filter(isBlob).count == 12)
    }

    /// Files that always fail come first, and the others go nevertheless.
    @Test(.timeLimit(.forHangs)) func someAlwaysFail() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        let hashes = try await add(Array(repeating: 2_000, count: 10), to: uploads, of: device)
        let bad = Set(hashes[..<5].map(blobKey))
        front.before { request, key in
            if request == .put, bad.contains(key) { throw InMemoryObjectStore.Fault(.put).error }
        }
        await uploads.serve()
        for seconds in [30, 60, 120] {
            #expect(await uploads.snapshot().settled == [])
            #expect(await uploads.nextRetry == clock.now + .seconds(seconds))
            clock.advance(by: .seconds(seconds))
            await uploads.serve()
        }
        #expect(await uploads.snapshot().settled == Set(hashes[5...]))
    }

    /// Whatever the reason seems to be, one file that fails again and again says nothing of others.
    @Test(.timeLimit(.forHangs)) func oneAlwaysFails() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 4)
        let bad = blobKey(try await add([2_000], to: uploads, of: device)[0])
        front.before { request, key in
            guard request == .put, key == bad else { return }
            throw ObjectStoreError.http(
                status: 400, code: "InvalidRequest", message: nil, request: "PUT")
        }
        // The other isn't tried for coming during a pause.
        await uploads.willSend(through: 2)
        await uploads.serve()
        for _ in 1...5 {
            clock.advance(by: try #require(await uploads.nextRetry) - clock.now)
            await uploads.serve()
        }
        let good = try await add([2_000], from: 1, to: uploads, of: device)
        await uploads.serve()
        #expect(await uploads.snapshot().settled == Set(good))
    }

    /// Only failures since the last file that got there count.
    @Test(.timeLimit(.forHangs)) func failuresBetweenFilesThatGetThere() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        let hashes = try await add(Array(repeating: 2_000, count: 5), to: uploads, of: device)
        let good = [hashes[2], hashes[4]], keys = Set(good.map(blobKey))
        front.before { request, key in
            if request == .put, !keys.contains(key) { throw Self.refusal }
        }
        await uploads.serve()
        #expect(await uploads.snapshot().settled == Set(good))
    }

    /// After a short loss of the connection, the file that failed waits behind all others. One that
    /// fails again and again is said without a gap, also if somebody ends its wait.
    @Test(.timeLimit(.forHangs)) func errorsThatAreOver() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        let bad = blobKey(
            try await add(Array(repeating: 2_000, count: 5), to: uploads, of: device)[0])
        let said = Shared<[Int]>([])
        front.before { [clock] request, key in
            guard request == .put else { return }
            let count = await uploads.errors.count
            said.change { $0.append(count) }
            if key == bad { throw InMemoryObjectStore.Fault(.put).error }
            clock.advance(by: .seconds(10))
        }
        await uploads.serve()
        #expect(said.value == [0, 1, 1, 1, 0, 0])
        for number in 5...8 {
            #expect(await uploads.errors.count == 1)
            _ = try await add([2_000], from: number, to: uploads, of: device)
            clock.advance(by: try #require(await uploads.nextRetry) - clock.now)
            if number == 7 { await uploads.retryNow() }
            await uploads.serve()
        }
        #expect(said.value.dropFirst(6) == [0, 0, 1, 1, 1, 1, 1, 1])
        await uploads.retryNow()
        #expect(await uploads.errors.count == 1)
        await uploads.retryNow(isBucketBack: true)
        #expect(await uploads.errors.isEmpty)
    }

    /// Whoever only ends the waits, as the app does whenever somebody comes back to it, changes
    /// nothing in what is said.
    @Test(.timeLimit(.forHangs)) func errorsWhenWaitsEnd() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        let fails = Shared(true), said = Shared<[Int]>([])
        front.before { request, _ in
            guard request == .put else { return }
            let count = await uploads.errors.count
            said.change { $0.append(count) }
            if fails.value { throw InMemoryObjectStore.Fault(.put).error }
        }
        _ = try await add([2_000], to: uploads, of: device)
        await uploads.serve()
        await uploads.retryNow()
        #expect(await uploads.errors.count == 1)
        clock.advance(by: .seconds(30))
        #expect(await uploads.errors.isEmpty)
        await uploads.retryNow()
        #expect(await uploads.errors.isEmpty)

        // While the bucket takes none, all stand until one gets there.
        _ = try await add([2_000, 2_000, 2_000], from: 1, to: uploads, of: device)
        await uploads.serve()
        #expect(await uploads.errors.count == 4)
        clock.advance(by: .seconds(60))
        for _ in 1...2 {
            await uploads.retryNow()
            #expect(await uploads.errors.count == 4)
        }
        said.change { $0 = [] }
        fails.change { $0 = false }
        await uploads.serve()
        #expect(said.value == [4, 0, 0, 0])
    }

    /// A person may have corrected the bucket just before. So one file is tried when they ask, also if
    /// it is the only one and only waits for itself, and a failure makes no wait longer. The look of a
    /// program makes nothing due.
    @Test(.timeLimit(.forHangs), arguments: [1, 5]) func aPersonAsks(count: Int) async throws {
        let device = try await TestDevice(front, clock), store = device.store
        for byte in 1...UInt8(count) { try await addFile(device, byte) }
        _ = await device.engine.cycle(.now)
        let tries = Shared(0)
        front.before { request, key in
            guard request == .put, key.contains("/blobs/") else { return }
            tries.change { $0 += 1 }
            throw Self.refusal
        }
        let next = try #require(try await device.engine.serveFiles())
        let before = tries.value
        clock.advance(by: .seconds(1))
        #expect(try await store.requestLookInPassing(unlessWithin: .zero))
        #expect(await device.engine.cycle().hasDiscovered)
        #expect(try await device.engine.serveFiles() == next)
        #expect(tries.value == before)

        try await store.requestLook()
        #expect(await device.engine.cycle().hasDiscovered)
        for _ in 1...2 {
            #expect(try await device.engine.serveFiles() == next)
            #expect(tries.value == before + 1)
            _ = await device.engine.cycle()
        }
        // The next look can be a program's again.
        clock.advance(by: .seconds(1))
        #expect(try await store.requestLookInPassing(unlessWithin: .zero))
        #expect(await device.engine.cycle().hasDiscovered)
        #expect(try await device.engine.serveFiles() == next)
        #expect(tries.value == before + 1)
        clock.advance(by: next - clock.now)
        // One that is due now isn't tried twice.
        try await store.requestLook()
        #expect(await device.engine.cycle().hasDiscovered)
        #expect(try await device.engine.serveFiles() == clock.now + .seconds(60))
        #expect(tries.value == before + 2)

        front.before(nil)
        try await store.requestLook()
        #expect(await device.engine.cycle().hasDiscovered)
        #expect(try await device.engine.serveFiles() == nil)
        #expect(await bucket.keys.filter(isBlob).count == count)
    }

    /// The first one that waits is gone here, so another one tells whether the bucket takes files.
    @Test(.timeLimit(.forHangs)) func aPersonAsksWhileAFileIsMissing() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        let hashes = try await add(Array(repeating: 2_000, count: 6), to: uploads, of: device)
        front.before { request, _ in if request == .put { throw Self.refusal } }
        await uploads.serve()
        try FileManager.default.removeItem(at: device.store.blobs.url(for: hashes[3]))
        front.before(nil)
        await uploads.tryOne()
        await uploads.serve()
        #expect(await uploads.snapshot().settled == Set(hashes))
        #expect(await uploads.snapshot().missing == [hashes[3]])
    }

    /// Of two large files, the second doesn't go up beside the first, but a small one does.
    @Test(.timeLimit(.forHangs)) func aPersonAsksDuringALargeFile() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 4)
        let large = Int(FileUploads.largeSize) + 1, isRefusing = Shared(true), mayEnd = Shared(false)
        front.before { request, _ in
            if request == .put, isRefusing.value { throw Self.refusal }
        }
        var hashes: [ContentHash] = []
        for (number, size) in [large, large, 2_000].enumerated() {
            hashes += try await add([size], from: number, to: uploads, of: device)
            await uploads.serve()
            clock.advance(by: .seconds(1))
        }
        isRefusing.change { $0 = false }
        let first = blobKey(hashes[0])
        front.before { request, key in
            guard request == .put, key == first else { return }
            while !mayEnd.value { try await Task.sleep(for: .milliseconds(2)) }
        }
        await uploads.tryOne()
        await uploads.tryOne()
        for _ in 1...1_000 where await uploads.snapshot().settled.isEmpty {
            try await Task.sleep(for: .milliseconds(2))
        }
        #expect(await uploads.snapshot().settled == [hashes[2]])
        mayEnd.change { $0 = true }
        await uploads.serve()
        #expect(await uploads.snapshot().settled == Set(hashes))
    }

    /// The bucket couldn't be reached and can be again, so all may go.
    @Test(.timeLimit(.forHangs)) func aDiscoveryAfterAFailureEndsThePause() async throws {
        let device = try await TestDevice(front, clock), store = device.store
        for byte in 1...5 as ClosedRange<UInt8> { try await addFile(device, byte) }
        _ = await device.engine.cycle(.now)
        let isOffline = Shared(true)
        front.before { request, _ in
            if isOffline.value { throw InMemoryObjectStore.Fault(request).error }
        }
        #expect(try await device.engine.serveFiles() == clock.now + .seconds(30))
        for isLost in [true, false] {
            isOffline.change { $0 = isLost }
            clock.advance(by: .seconds(1))
            #expect(try await store.requestLookInPassing(unlessWithin: .zero))
            #expect(await device.engine.cycle().hasDiscovered == !isLost)
        }
        #expect(try await device.engine.serveFiles() == nil)
        #expect(await bucket.keys.filter(isBlob).count == 5)
    }

    /// That the bucket can be reached again doesn't say that the connection holds for a large file.
    @Test(.timeLimit(.forHangs), arguments: [true, false])
    func aLargeFileAfterALostConnection(wasCutOff: Bool) async throws {
        let device = try await TestDevice(front, clock), store = device.store
        try await addFile(device, size: Int(FileUploads.largeSize) + 1)
        _ = await device.engine.cycle(.now)
        let lost = Shared<InMemoryObjectStore.Request?>(wasCutOff ? .put : .head), puts = Shared(0)
        let isOffline = Shared(false)
        front.before { request, key in
            if request == .put, isBlob(key) { puts.change { $0 += 1 } }
            if isOffline.value || request == lost.value, isBlob(key) || isOffline.value {
                throw InMemoryObjectStore.Fault(request).error
            }
        }
        let next = try #require(try await device.engine.serveFiles())
        let before = puts.value
        #expect(before == (wasCutOff ? 1 : 0))
        lost.change { $0 = nil }
        var end = next
        for isLost in [true, false] {
            isOffline.change { $0 = isLost }
            clock.advance(by: isLost ? next - clock.now : .seconds(1))
            #expect(try await store.requestLookInPassing(unlessWithin: .zero))
            #expect(await device.engine.cycle().hasDiscovered == !isLost)
            // Its next try is the HEAD that fails without a connection.
            if isLost { end = try #require(try await device.engine.serveFiles()) }
        }
        #expect(try await device.engine.serveFiles() == (wasCutOff ? end : nil))
        #expect(puts.value == (wasCutOff ? before : 1))
        // A person can know better.
        try await store.requestLook()
        #expect(await device.engine.cycle().hasDiscovered)
        #expect(try await device.engine.serveFiles() == nil)
        #expect(await bucket.keys.filter(isBlob).count == 1)
    }

    /// Files of these sizes, each named by a change of its own.
    private func add(
        _ sizes: [Int], from number: Int = 0, to uploads: FileUploads, of device: TestDevice
    ) async throws -> [ContentHash] {
        var hashes: [ContentHash] = []
        for (i, size) in sizes.enumerated() {
            let content = try device.store.content(Data(repeating: UInt8(number + i), count: size))
            hashes.append(try #require(content.hash))
            try await uploads.add(Int64(number + i), waitingFor: [hashes[i]])
        }
        return hashes
    }

    static let refusal = ObjectStoreError.http(
        status: 403, code: "AccessDenied", message: nil, request: "PUT")

    /// Those that fail can be the only ones that do. If the bucket takes none, not all that come
    /// during a pause are tried.
    @Test(.timeLimit(.forHangs)) func aFileThatComesDuringAPause() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        let tried = Shared<[String]>([]), isRefusing = Shared(true)
        let bad = Set(try await add([2_000, 2_000, 2_000], to: uploads, of: device).map(blobKey))
        _ = try await add([2_000, 2_000], from: 3, to: uploads, of: device)
        await uploads.willSend(through: 5)
        front.before { request, key in
            guard request == .put else { return }
            tried.change { $0.append(key) }
            if isRefusing.value || bad.contains(key) { throw Self.refusal }
        }
        await uploads.serve()
        let end = await uploads.nextRetry
        #expect(tried.value.count == 3)
        // In a first upload, not all are named at once.
        _ = try await add([2_000], from: 5, to: uploads, of: device)
        await uploads.serve()
        #expect(tried.value.count == 3)
        let new = try await add([2_000, 2_000], from: 6, to: uploads, of: device)
        await uploads.serve()
        #expect(tried.value.dropFirst(3) == [blobKey(new[0])])
        #expect(await uploads.nextRetry == end)
        // Nor those of an import, which came before that failure.
        _ = try await add([2_000], from: 7, to: uploads, of: device)
        await uploads.serve()
        #expect(tried.value.count == 4)
        isRefusing.change { $0 = false }
        let last = try await add([2_000], from: 8, to: uploads, of: device)
        await uploads.serve()
        #expect(tried.value.dropFirst(4).first == blobKey(last[0]))
        #expect(await uploads.snapshot().settled.count == 5)
    }

    /// With room for four, four are tried after a pause, and one at a time of those that come during
    /// one, and when a person asks twice.
    @Test(.timeLimit(.forHangs)) func triesOneAtATime() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 4)
        let tries = Shared(0), mayEnd = Shared(true)
        front.before { request, _ in
            guard request == .put else { return }
            tries.change { $0 += 1 }
            while !mayEnd.value { try await Task.sleep(for: .milliseconds(2)) }
            throw Self.refusal
        }
        _ = try await add(Array(repeating: 2_000, count: 12), to: uploads, of: device)
        await uploads.serve()
        #expect(tries.value == 4)
        clock.advance(by: .seconds(30))
        await uploads.serve()
        #expect(tries.value == 8)
        _ = try await add([2_000, 2_000, 2_000], from: 12, to: uploads, of: device)
        await uploads.serve()
        #expect(tries.value == 9)
        mayEnd.change { $0 = false }
        for _ in 1...2 { await uploads.tryOne() }
        mayEnd.change { $0 = true }
        await uploads.serve()
        #expect(tries.value == 10)
    }

    /// Some files always fail, and after a long outage the others don't wait for a pause for each.
    @Test(.timeLimit(.forHangs)) func someAlwaysFailAfterAnOutage() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 4)
        let hashes = try await add(Array(repeating: 2_000, count: 13), to: uploads, of: device)
        let bad = Set(hashes[..<8].map(blobKey)), isOut = Shared(true)
        front.before { request, key in
            if request == .put, isOut.value || bad.contains(key) { throw Self.refusal }
        }
        let start = clock.now
        func goOn(until isDone: () async -> Bool) async throws {
            while await !isDone() {
                await uploads.serve()
                clock.advance(by: try #require(await uploads.nextRetry) - clock.now)
            }
        }
        try await goOn { clock.now >= start + .seconds(8 * 3_600) }
        isOut.change { $0 = false }
        let end = clock.now
        try await goOn { await uploads.snapshot().settled.count == 5 }
        #expect(clock.now <= end + .seconds(2 * 3_600))
    }

    /// A large file goes up when the pause begins, and another comes during it.
    @Test(.timeLimit(.forHangs)) func oneLargeFileAtATimeDuringAPause() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 4)
        let size = Int(FileUploads.largeSize) + 1
        let hashes = try await add([size, 2_000, 2_000, 2_000], to: uploads, of: device)
        let large = blobKey(hashes[0]), mayEnd = Shared(false)
        front.before { request, key in
            guard request == .put else { return }
            while key == large, !mayEnd.value { try await Task.sleep(for: .milliseconds(2)) }
            if key != large { throw Self.refusal }
        }
        await uploads.startDue()
        while await uploads.errors.count < 3 { try await Task.sleep(for: .milliseconds(2)) }
        _ = try await add([size], from: 4, to: uploads, of: device)
        await uploads.startDue()
        #expect(await uploads.activity?.large.count == 1)
        mayEnd.change { $0 = true }
        await uploads.finishStarted()
    }

    /// If a large file is what is tried after a pause, a smaller one is tried beside it.
    @Test(.timeLimit(.forHangs)) func triesASmallFileBesideALargeOne() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 4)
        let small = try await add([2_000, 2_000, 2_000], to: uploads, of: device)
        await uploads.willSend(through: 3)
        let fails = Shared(true), mayEnd = Shared(false), large = Shared("")
        front.before { request, key in
            guard request == .put else { return }
            while key == large.value, !mayEnd.value { try await Task.sleep(for: .milliseconds(2)) }
            if fails.value { throw Self.refusal }
        }
        await uploads.serve()
        let last = try await add([Int(FileUploads.largeSize) + 1], from: 3, to: uploads, of: device)
        large.change { $0 = blobKey(last[0]) }
        fails.change { $0 = false }
        clock.advance(by: .seconds(30))
        for _ in 1...1_000 where await uploads.snapshot().settled.count < 3 {
            await uploads.startDue()
            try await Task.sleep(for: .milliseconds(2))
        }
        #expect(await uploads.snapshot().settled == Set(small))
        mayEnd.change { $0 = true }
        await uploads.serve()
        #expect(await uploads.snapshot().settled == Set(small + last))
    }

    /// A file that comes during a pause has a wait of its own, also if it is refused for its size.
    @Test(.timeLimit(.forHangs)) func aFileThatIsTooLargeDuringAPause() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        _ = try await add([2_000, 2_000, 2_000], to: uploads, of: device)
        let tries = Shared(0)
        front.before { request, _ in
            guard request == .put else { return }
            throw tries.change({ $0 += 1; return $0 }) > 3 ? UploaderTests.tooLarge : Self.refusal
        }
        await uploads.serve()
        #expect(tries.value == 3)
        _ = try await add([2_000], from: 3, to: uploads, of: device)
        await uploads.serve()
        #expect(tries.value == 4)
    }

    /// What began before the pause can take any time, a large file hours, and says nothing of the
    /// others.
    @Test(.timeLimit(.forHangs), arguments: [2_000, Int(FileUploads.largeSize) + 1])
    func oneHangsDuringAPause(size: Int) async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 4)
        let hashes = try await add([size] + Array(repeating: 2_000, count: 5), to: uploads, of: device)
        let slow = blobKey(hashes[0]), fails = Shared(true), mayEnd = Shared(false)
        front.before { request, key in
            guard request == .put else { return }
            while key == slow, !mayEnd.value { try await Task.sleep(for: .milliseconds(2)) }
            if key != slow, fails.value { throw Self.refusal }
        }
        await uploads.startDue()
        while await uploads.errors.count < 3 { try await Task.sleep(for: .milliseconds(2)) }
        fails.change { $0 = false }
        clock.advance(by: .seconds(30))
        for _ in 1...1_000 where await uploads.snapshot().settled.count < 5 {
            await uploads.startDue()
            try await Task.sleep(for: .milliseconds(2))
        }
        #expect(await uploads.snapshot().settled == Set(hashes[1...]))
        mayEnd.change { $0 = true }
        await uploads.serve()
        #expect(await uploads.snapshot().settled == Set(hashes))
    }

    @Test(.timeLimit(.forHangs)) func triesASmallFileFirst() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        let sizes = [2_000, 2_000, 2_000, Self.large, 2_000]
        let hashes = try await add(sizes, to: uploads, of: device)
        let tried = Shared<[String]>([])
        front.before { request, key in
            guard request == .put else { return }
            tried.change { $0.append(key) }
            throw Self.refusal
        }
        await uploads.serve()
        for seconds in [30, 60] {
            clock.advance(by: .seconds(seconds))
            await uploads.serve()
        }
        #expect(tried.value == [0, 1, 2, 4, 3].map { blobKey(hashes[$0]) })
    }

    /// A credential that only reads finds files there too: by a HEAD, by a listing, or by a HEAD
    /// after one if they are no longer here.
    @Test(.timeLimit(.forHangs), arguments: [nil, true, false])
    func filesThatAreThereEndNoPause(isListed: Bool?) async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        let hashes = try await add(Array(repeating: 2_000, count: 12), to: uploads, of: device)
        for hash in hashes[3...5] + [hashes[7]] {
            try await bucket.put(blobKey(hash), .data(Data([1])))
        }
        let tries = Shared(0)
        front.before { request, _ in
            guard request == .put else { return }
            tries.change { $0 += 1 }
            throw Self.refusal
        }
        await uploads.serve()
        if let isListed {
            let there = hashes[3...5] + [hashes[7]]
            try await device.store.beginBlobListing()
            if isListed {
                try await device.store.addListedBlobs(there.map { testKeys().blobTag($0) })
            } else {
                for hash in there {
                    try FileManager.default.removeItem(at: device.store.blobs.url(for: hash))
                }
            }
            await device.store.finishBlobListing()
        }
        clock.advance(by: .seconds(30))
        await uploads.serve()
        #expect(tries.value == 4)
        #expect(await uploads.snapshot().settled == Set(hashes[3...5]))
        #expect(await uploads.snapshot().missing == [])
        #expect(await uploads.nextRetry == clock.now + .seconds(60))
        // Whoever asks learns whether the bucket takes one.
        front.before(nil)
        await uploads.tryOne()
        await uploads.serve()
        #expect(await uploads.snapshot().settled == Set(hashes))
    }


    /// A flush tries no more files than it takes to see that the bucket takes none, and the next
    /// one begins with others.
    @Test(.timeLimit(.forHangs)) func flushDuringAPause() async throws {
        let device = try await TestDevice(front, clock)
        var added: [String] = []
        for byte in 1...12 as ClosedRange<UInt8> {
            added.append(blobKey(try await addFile(device, byte)))
        }
        let keys = added, tried = Shared<[String]>([]), refused = Shared(Set(keys))
        front.before { request, key in
            guard request == .put, key.contains("/blobs/") else { return }
            tried.change { $0.append(key) }
            if refused.value.contains(key) { throw Self.refusal }
        }
        _ = await device.engine.cycle(.flush)
        #expect(tried.value == Array(keys[..<3]))
        _ = await device.engine.cycle(.flush)
        #expect(tried.value == Array(keys[..<4]))
        refused.change { $0 = Set(keys[..<4]) }
        #expect(await device.engine.cycle(.flush).sent == 8)
        #expect(await bucket.keys.filter(isBlob).count == 8)
    }

    /// So many small files, and of so many bytes, are all that a flush sends.
    @Test(.timeLimit(.forHangs), arguments: [
        (sizes: Array(repeating: 2_000, count: 201), sent: Array(0..<200)),
        (sizes: [1_048_577] + Array(repeating: 1_048_576, count: 9), sent: Array(1...8)),
    ]) func flushHasLimits(sizes: [Int], sent: [Int]) async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 4)
        let hashes = try await add(sizes, to: uploads, of: device)
        await uploads.finishSmall()
        #expect(await uploads.snapshot().settled == Set(sent.map { hashes[$0] }))
    }

    /// The pause can end while its end is asked for, and whoever calls again then is told so.
    @Test func pauseEndsMeanwhile() async throws {
        let calls = Shared(Int?.none)
        let device = try await TestDevice(front, clock, change: { [clock] options in
            options.now = {
                if calls.change({ $0 = $0.map { $0 + 1 }; return $0 == 2 }) {
                    clock.advance(by: .seconds(30))
                }
                return clock.now
            }
        })
        for byte in 1...4 as ClosedRange<UInt8> { try await addFile(device, byte) }
        _ = await device.engine.cycle(.now)
        front.before { request, key in
            guard request == .put, key.contains("/blobs/") else { return }
            throw InMemoryObjectStore.Fault(.put).error
        }
        let end = clock.now + .seconds(30)
        #expect(try await device.engine.serveFiles() == end)
        calls.change { $0 = 0 }
        #expect(try await device.engine.serveFiles() == end)
    }

    /// No file can be sealed, as on a full disk, so not each of them is tried, and no change is blocked
    /// because of its own file.
    @Test(.timeLimit(.forHangs)) func pausesWhileNothingCanBeSealed() async throws {
        let device = try await TestDevice(front, clock)
        for byte in 1...12 as ClosedRange<UInt8> { try await addFile(device, byte) }
        _ = await device.engine.cycle(.now)
        let heads = Shared(0), cache = device.cache.path
        front.before { request, key in
            if request == .head, key.contains("/blobs/") { heads.change { $0 += 1 } }
        }
        try FileManager.default.setAttributes([.posixPermissions: 0o500], ofItemAtPath: cache)
        defer {
            try? FileManager.default.setAttributes([.posixPermissions: 0o700], ofItemAtPath: cache)
        }
        for (count, wait) in [(3, 30), (4, 60), (5, 120)] {
            #expect(try await device.engine.serveFiles() == clock.now + .seconds(wait))
            #expect(heads.value == count)
            let cycle = await device.engine.cycle()
            #expect(cycle.error?.contains("there is no permission for it (errno 13)") == true)
            #expect(try await device.store.notices() == [])
            clock.advance(by: .seconds(wait))
        }
        try FileManager.default.setAttributes([.posixPermissions: 0o700], ofItemAtPath: cache)
        #expect(try await device.engine.serveFiles() == nil)
        #expect(await bucket.keys.filter(isBlob).count == 12)
    }

    /// A sealed file fills the disk until it has failed. That isn't room that somebody made, so its
    /// wait goes on.
    @Test(.timeLimit(.forHangs)) func aSealedFileFillsTheDisk() async throws {
        let cache = Shared(URL?.none), others = Shared<Int64>(0), size = Int(FileUploads.largeSize) + 1
        let device = try await TestDevice(front, clock, ofStore: {
            $0.availableSpace = { _ in
                let files = try? cache.value.map {
                    try FileManager.default.contentsOfDirectory(
                        at: $0, includingPropertiesForKeys: nil)
                }
                let sizes = (files ?? []).map { Int64((try? Data(contentsOf: $0))?.count ?? 0) }
                return LogStore.leastFreeSpace + 10_000_000 - sizes.reduce(0, +) - others.value
            }
        })
        cache.change { [url = device.cache] in $0 = url }
        try await addFile(device, size: size)
        _ = await device.engine.cycle(.now)
        let puts = Shared(0), wasFull = Shared(false), engine = device.engine, store = device.store
        front.before { request, key in
            guard request == .put, key.contains("/blobs/") else { return }
            puts.change { $0 += 1 }
            wasFull.change { $0 = store.isDiskFull() }
            _ = await engine.cycle()
            throw Self.refusal
        }
        let next = clock.now + .seconds(30)
        for _ in 1...3 {
            #expect(try await device.engine.serveFiles() == next)
            _ = await device.engine.cycle()
        }
        #expect(wasFull.value)
        #expect(puts.value == 1)

        // Room that somebody made ends it.
        for space in [20_000_000, 0] as [Int64] {
            others.change { $0 = space }
            _ = await device.engine.cycle()
        }
        _ = try await device.engine.serveFiles()
        #expect(puts.value == 2)
    }

    /// The cache of a graph on an external drive is on the Mac's own.
    @Test func filesOnAnotherVolumeFillNoDisk() throws {
        let cache = temporaryGraphDirectory("cache")
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
        try Data(count: 10_000).write(to: cache.appending(path: "sealed-x"))
        #expect(SyncEngine.size(of: cache, onVolumeOf: cache) >= 10_000)
        // The system mounts a file system of its own there.
        #expect(SyncEngine.size(of: cache, onVolumeOf: URL(filePath: "/dev")) == 0)
    }

    /// Without a connection, no try seals a large file, which would write it to the disk.
    @Test(.timeLimit(.forHangs)) func largeFileOffline() async throws {
        let device = try await TestDevice(front, clock)
        _ = try await device.engine.completeCycle()
        let file = blobKey(try await addFile(device, size: Self.large))
        _ = await device.engine.cycle(.now)
        // Also if a listing says what the bucket has.
        try await device.store.beginBlobListing()
        await device.store.finishBlobListing()
        let sent = Shared(0), isOffline = Shared(true)
        front.before { request, _ in
            if request == .put { sent.change { $0 += 1 } }
            if isOffline.value {
                throw ObjectStoreError.transport(code: -1009, description: "offline", request: "")
            }
        }
        for _ in 1...5 {
            let next = try #require(try await device.engine.serveFiles())
            clock.advance(by: next - clock.now)
        }
        #expect(sent.value == 0)
        isOffline.change { $0 = false }
        #expect(try await device.engine.serveFiles() == nil)
        #expect(sent.value == 1)
        #expect(await bucket.object(file) != nil)
    }

    /// If only the answer is lost, a small file is sent again at once, and a large one never.
    @Test(.timeLimit(.forHangs)) func largeFileWithoutAnAnswer() async throws {
        let device = try await TestDevice(front, clock)
        let small = blobKey(try await addFile(device))
        let large = blobKey(try await addFile(device, size: Int(FileUploads.largeSize) + 1))
        _ = await device.engine.cycle(.now)
        let sent = Shared<[String]>([])
        front.after { request, key in
            guard request == .put, key.contains("/blobs/") else { return }
            sent.change { $0.append(key) }
            throw InMemoryObjectStore.Fault(.put).error
        }
        let next = try #require(try await device.engine.serveFiles())
        clock.advance(by: next - clock.now)
        #expect(try await device.engine.serveFiles() == nil)
        #expect(sent.value == [small, small, large])
    }

    /// A file that nobody seemed to have is here again before its change is sent. It goes first,
    /// like any other, as the change would lead other devices to a file that the bucket lacks.
    /// Its content may be right also while it can't be read, so the change goes on waiting then.
    @Test(arguments: [true, false])
    func fileThatTurnsUpBeforeItsSegment(isReadable: Bool) async throws {
        let device = try await TestDevice(front, clock)
        let hash = try await addFile(device)
        let path = device.store.blobs.url(for: hash)
        let data = try Data(contentsOf: path)
        try FileManager.default.removeItem(at: path)
        _ = await device.engine.cycle(.now)
        _ = try await device.engine.serveFiles()
        #expect(try await unsent(device) == 1)

        try data.write(to: path)
        if !isReadable { chmod(path.path, 0) }
        #expect(await device.engine.cycle(.now).sent == 0)
        if !isReadable {
            _ = try await device.engine.serveFiles()
            #expect(await device.engine.cycle(.now).sent == 0)
            chmod(path.path, 0o644)
            clock.advance(by: .seconds(30))
        }
        _ = try await device.engine.serveFiles()
        #expect(await device.engine.cycle(.now).sent == 1)
        let order = await bucket.writeLog.compactMap { key in
            ["/blobs/", "/ops/"].first { key.contains($0) }
        }
        #expect(order == ["/blobs/", "/ops/"])
        #expect(try await device.store.missingFiles() == [])
    }

    /// If the segment isn't sent, its files are looked for again.
    @Test func looksForFilesAgainAfterARefusal() async throws {
        let device = try await TestDevice(front, clock)
        let file = blobKey(try await addFile(device))
        _ = await device.engine.cycle(.now)
        _ = try await device.engine.serveFiles()
        front.before { [bucket] request, key in
            guard request == .put, key.contains("/ops/v1/") else { return }
            try await bucket.delete(file)
            throw UploaderTests.tooLarge
        }
        #expect(await device.engine.cycle(.now).sent == 0)
        #expect(try await device.store.notices().contains { $0.contains("EntityTooLarge") })
        front.before(nil)
        #expect(try await device.engine.completeCycle().sent == 1)
        #expect(await bucket.object(file) != nil)
    }

    /// A cycle that finds the directory sealed with another key ends the uploads
    /// that run beside it, and none begins until that is over.
    @Test(.timeLimit(.forHangs)) func stopsWithAWrongKey() async throws {
        let device = try await TestDevice(front, clock)
        let file = blobKey(try await addFile(device))
        #expect(await device.engine.cycle(.now).error == nil)
        let directory = RemoteGraph(store: bucket, prefix: "", keys: testKeys()).key(.directory)
        let good = try #require(await bucket.object(directory))
        let bad = try GraphKeys(graph: testGraph, key: .random()).seal(
            DeviceDirectory(graph: testGraph, devices: []).encoded(), as: .directory)
        try await bucket.put(directory, .data(bad))

        let (started, signal) = AsyncStream.makeStream(of: Void.self)
        front.before { request, key in
            guard request == .put, key == file else { return }
            signal.yield()
            try await Task.sleep(for: .seconds(3_600))
        }
        let serving = Task { try await device.engine.serveFiles() }
        for await _ in started { break }
        #expect(await device.engine.cycle(.now).error?.contains("wrong-graph-key") == true)
        await withTaskCancellationHandler { _ = await serving.result } onCancel: { serving.cancel() }
        front.before(nil)
        #expect(try await device.engine.serveFiles() == nil)
        #expect(await bucket.object(file) == nil)

        try await bucket.put(directory, .data(good))
        #expect(try await device.engine.completeCycle().sent == 1)
        #expect(await bucket.object(file) != nil)
    }

    /// Of a file that is uploaded now, and whether its request still runs.
    private func hang(_ file: String) -> (isSending: Shared<Bool>, started: AsyncStream<Void>) {
        let isSending = Shared(false)
        let (started, signal) = AsyncStream.makeStream(of: Void.self)
        front.before { request, key in
            guard request == .put, key == file else { return }
            isSending.change { $0 = true }
            defer { isSending.change { $0 = false } }
            signal.yield()
            try await Task.sleep(for: .seconds(3_600))
        }
        return (isSending, started)
    }

    /// Once the graph has another place, the engine of the one before sends it nothing more, also
    /// not the rest of a file.
    @Test(.timeLimit(.forHangs)) func stopsWhenTheGraphHasMoved() async throws {
        let device = try await TestDevice(front, clock)
        let file = blobKey(try await addFile(device))
        #expect(await device.engine.cycle(.now).error == nil)
        let (isSending, started) = hang(file)
        let serving = Task { try await device.engine.serveFiles() }
        for await _ in started { break }
        try await device.store.move(
            to: SyncRemote(endpoint: "https://other.example", bucket: "b", prefix: ""))
        #expect(await device.engine.cycle(.now).state == .remoteChanged)
        #expect(!isSending.value)
        serving.cancel()
        _ = await serving.result
        front.before(nil)
        #expect(try await device.engine.serveFiles() == nil)
        #expect(await bucket.object(file) == nil)
    }

    /// An engine that stops, such as for a pause, ends a file's upload before it sends the last
    /// edits, which have only 15 seconds.
    @Test(.timeLimit(.forHangs)) func stopsBeforeTheLastUpload() async throws {
        let device = try await TestDevice(front, clock)
        let file = blobKey(try await addFile(device, size: Self.large))
        let (isSending, started) = hang(file)
        let running = Task { await device.engine.run() }
        for await _ in started { break }

        let isStopping = Shared(false)
        let wasSending = Shared<[Bool]>([])
        let (editStarted, signal) = AsyncStream.makeStream(of: Void.self)
        front.before { request, key in
            guard request == .put, key.contains("/ops/v1/") else { return }
            if isStopping.value { return wasSending.change { $0.append(isSending.value) } }
            signal.yield()
            try await Task.sleep(for: .seconds(3_600))
        }
        try await device.addNode()
        for await _ in editStarted { break }
        isStopping.change { $0 = true }
        await device.engine.stop()
        await running.value
        #expect(wasSending.value == [false])
        #expect(try await unsent(device) == 1)
        #expect(await bucket.object(file) == nil)
    }

    // MARK: Bounds and stops

    func files(_ store: LogStore, inFlight: Int) throws -> FileUploads {
        var options = testOptions(clock, cache: temporaryGraphDirectory("cache"))
        try FileManager.default.createDirectory(at: options.cache, withIntermediateDirectories: true)
        options.filesInFlight = inFlight
        return FileUploads(
            remote: RemoteGraph(
                store: front, prefix: "", keys: testKeys(),
                retries: RetryPolicy(attempts: 1) { _ in }),
            store: store, options: options)
    }

    /// Of large files, one at a time, and small ones pass them.
    @Test(.timeLimit(.forHangs)) func bounds() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 3)
        var large: Set<String> = []
        for number in 1...6 {
            let size = number <= 2 ? Int(FileUploads.largeSize) + 1 : 2_000
            let data = Data(repeating: UInt8(number), count: size)
            let hash = try #require(try device.store.content(data).hash)
            if number <= 2 { large.insert(blobKey(hash)) }
            try await uploads.add(Int64(number), waitingFor: [hash])
        }
        let inFlight = Shared<[String]>([]), order = Shared<[String]>([])
        let most = Shared((all: 0, large: 0))
        let mayEnd = Shared(false)
        let largeKeys = large
        front.before { request, key in
            guard request == .put else { return }
            order.change { $0.append(key) }
            let now = inFlight.change { $0.append(key); return $0 }
            most.change {
                $0.all = max($0.all, now.count)
                $0.large = max($0.large, now.filter(largeKeys.contains).count)
            }
            // Long enough for others to come beside it.
            try await Task.sleep(for: .milliseconds(30))
            // The large one lasts until every small one is done.
            while largeKeys.contains(key), !mayEnd.value {
                try await Task.sleep(for: .milliseconds(5))
            }
        }
        front.after { request, key in
            guard request == .put else { return }
            inFlight.change { $0.removeAll { $0 == key } }
        }
        await uploads.startDue()
        while order.value.count < 5 {
            await uploads.startDue()
            try await Task.sleep(for: .milliseconds(5))
        }
        #expect(order.value.filter(largeKeys.contains).count == 1)
        mayEnd.change { $0 = true }
        await uploads.serve()
        #expect(await uploads.progress == 6)
        #expect(most.value.all <= 3)
        #expect(most.value.large == 1)
    }

    /// Until nothing is left that can go up, also if one file goes up after the other.
    @Test(.timeLimit(.forHangs)) func countsWhatWasSent() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 3)
        var change: Int64 = 0
        func add(size: Int) async throws -> ContentHash {
            change += 1
            let content = try device.store.content(Data(repeating: UInt8(change), count: size))
            try await uploads.add(change, waitingFor: [content.hash!])
            return content.hash!
        }
        let said = Shared<[String]>([])
        front.before { request, _ in
            guard request == .put, let files = await uploads.activity else { return }
            said.change { $0.append("\(files.done) of \(files.all)") }
        }
        for _ in 1...3 { _ = try await add(size: Int(FileUploads.largeSize) + 1) }
        await uploads.serve()
        #expect(said.value == ["0 of 3", "1 of 3", "2 of 3"])

        said.change { $0 = [] }
        let unreadable = device.store.blobs.url(for: try await add(size: 2_000)).path
        try FileManager.default.setAttributes([.posixPermissions: 0], ofItemAtPath: unreadable)
        await uploads.serve()
        #expect(await uploads.blocked.count == 1)
        for _ in 1...2 {
            _ = try await add(size: 2_000)
            await uploads.serve()
        }
        #expect(said.value == ["0 of 2", "0 of 2"])
    }

    /// Files begin in the order of the first change that names them, and those of one change
    /// in the order of their hashes.
    @Test(.timeLimit(.forHangs)) func order() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        var expected: [(change: Int64, hash: ContentHash)] = []
        for number in 0..<30 {
            let data = Data(repeating: UInt8(number), count: 2_000)
            let hash = try #require(try device.store.content(data).hash)
            expected.append((Int64(number * 7 % 5), hash))
        }
        for change in Int64(0)..<5 {
            try await uploads.add(
                change, waitingFor: Set(expected.filter { $0.change == change }.map(\.hash)))
        }
        expected.sort { ($0.change, $0.hash.hex) < ($1.change, $1.hash.hex) }
        let order = Shared<[String]>([])
        front.before { request, key in if request == .put { order.change { $0.append(key) } } }
        await uploads.serve()
        #expect(order.value == expected.map { blobKey($0.hash) })
    }

    /// A stop in the middle of a file is no failure, and it is uploaded later.
    @Test(.timeLimit(.forHangs)) func stopsInTheMiddle() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        let hash = try #require(try device.store.content(Data(repeating: 1, count: 3_000)).hash)
        try await uploads.add(1, waitingFor: [hash])
        let (started, signal) = AsyncStream.makeStream(of: Void.self)
        front.before { request, _ in
            guard request == .put else { return }
            signal.yield()
            try await Task.sleep(for: .seconds(3_600))
        }
        let serving = Task { await uploads.serve() }
        for await _ in started { break }
        serving.cancel()
        await serving.value
        #expect(await uploads.progress == 0)
        #expect(await uploads.errors.isEmpty)
        #expect(await uploads.nextRetry == nil)
        #expect(await uploads.snapshot().waiting == [1])
        front.before(nil)
        await uploads.serve()
        #expect(await uploads.snapshot().settled == [hash])
        #expect(await bucket.object(blobKey(hash)) != nil)
    }

    /// A file that the bucket refuses holds up its change or the repair. That the bucket can't
    /// be reached is an error, and the first are those of the first changes.
    @Test(.timeLimit(.forHangs)) func kindsOfFailures() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        let hashes = try (1...10).map {
            try #require(try device.store.content(Data(repeating: $0, count: 2_000)).hash)
        }
        let refused = Set(hashes[8...].map(blobKey))
        front.before { request, key in
            guard request == .put else { return }
            throw refused.contains(key)
                ? UploaderTests.tooLarge : InMemoryObjectStore.Fault(.put).error
        }
        for (number, hash) in hashes.enumerated() {
            try await uploads.add(Int64(20 - number), waitingFor: [hash])
        }
        await uploads.addForRepair(hashes[0], of: 20)
        await uploads.addForRepair(hashes[9], of: 11)
        for _ in 1...3 {
            await uploads.retryNow()
            await uploads.serve()
        }
        #expect(await uploads.blocked == Set(hashes[8...]))
        #expect(await uploads.blockedOfRepair == [hashes[9]: 11])
        let paths = hashes[..<8].reversed().map { device.store.blobs.url(for: $0).path }
        let errors = await uploads.errors.map { "\($0)" }
        #expect(errors.count == paths.count)
        #expect(zip(errors, paths).allSatisfy { $0.contains($1) })
    }

    /// A file that arrived is forgotten, unless a change waits for it.
    @Test(.timeLimit(.forHangs)) func forgetsWhatArrived() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        let hashes = try (1...2).map {
            try #require(try device.store.content(Data(repeating: $0, count: 2_000)).hash)
        }
        await uploads.lookAgain(for: [hashes[0]])
        try await uploads.add(1, waitingFor: [hashes[1]])
        await uploads.serve()
        #expect(await uploads.snapshot().settled == Set(hashes))
        #expect(await uploads.takeArrived() == Set(hashes))
        #expect(await uploads.snapshot().settled == [hashes[1]])
        #expect(await uploads.takeArrived() == [])
    }

    /// Also of a file that was settled since, and that has to be uploaded once more.
    @Test(.timeLimit(.forHangs)) func forgetsWaits() async throws {
        let device = try await TestDevice(front, clock)
        let uploads = try files(device.store, inFlight: 1)
        let data = Data(repeating: 1, count: 2_000)
        let hash = try #require(try device.store.content(data).hash)
        try await uploads.add(1, waitingFor: [hash])
        front.before { request, _ in
            if request == .put { throw InMemoryObjectStore.Fault(.put).error }
        }
        await uploads.serve()
        #expect(await uploads.nextRetry == clock.now + .seconds(30))

        clock.advance(by: .seconds(30))
        try FileManager.default.removeItem(at: device.store.blobs.url(for: hash))
        await uploads.serve()
        #expect(await uploads.snapshot().missing == [hash])
        _ = try device.store.content(data)
        #expect(await uploads.returned(among: [hash]) == [hash])
        await uploads.retryNow()
        await uploads.serve()
        #expect(await uploads.nextRetry == clock.now + .seconds(30))
    }

    // MARK: The engine by itself

    /// While a large file is uploaded, edits are sent, others' changes and a
    /// wanted file arrive, and a flush doesn't wait. Its own change follows by
    /// itself, or stays unsent if the engine is stopped before.
    @Test(.timeLimit(.forHangs), arguments: [false, true])
    func besideTheCycle(isStopped: Bool) async throws {
        let other = try await TestDevice(bucket, clock)
        let wanted = try await addFile(other, 9)
        _ = try await other.engine.completeCycle()

        let device = try await TestDevice(front, clock, fetches: 2) {
            $0.now = { .now }
            $0.sleep = { try await Task.sleep(for: $0) }
        }
        let large = blobKey(try await addFile(device, 1, size: Self.large))
        let mayEnd = Shared(false)
        let (started, signal) = AsyncStream.makeStream(of: Void.self)
        front.before { request, key in
            guard request == .put, key == large else { return }
            signal.yield()
            while !mayEnd.value { try await Task.sleep(for: .milliseconds(5)) }
        }
        let changes = await device.store.changes()
        func waitUntil(_ condition: () async throws -> Bool) async throws {
            if try await condition() { return }
            for await _ in changes where try await condition() { return }
            throw Stopped()
        }
        let running = Task { await device.engine.run() }
        /// Ends also when the time is up and the engine waits for the file.
        func stop() async {
            await withTaskCancellationHandler {
                await device.engine.stop()
                await running.value
            } onCancel: {
                mayEnd.change { $0 = true }
            }
        }
        for await _ in started { break }

        try await device.store.want(wanted)
        try await waitUntil { device.store.blobs.contains(wanted) }
        #expect(try await device.store.nodes().count == 3)
        try await device.addNode()
        await device.engine.wake(.flush)
        try await waitUntil { try await unsent(device) == 1 }
        #expect(await bucket.object(large) == nil)

        if isStopped {
            await stop()
            #expect(try await unsent(device) == 1)
            #expect(await bucket.object(large) == nil)
            #expect(try await device.store.notices() == [])
            #expect(try FileManager.default.contentsOfDirectory(atPath: device.cache.path) == [])
        } else {
            mayEnd.change { $0 = true }
            try await waitUntil { try await unsent(device) == 0 }
            #expect(await bucket.object(large) != nil)
            await stop()
        }
    }
}

extension LogStore {
    func uploadProgress() throws -> Int64? {
        try tables.syncState(SyncStateKey.uploadProgress)?.int64
    }
}
