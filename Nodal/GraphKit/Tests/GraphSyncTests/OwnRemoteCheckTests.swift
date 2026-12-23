import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

@Suite struct OwnRemoteCheckTests {
    let bucket = InMemoryObjectStore()
    let remote: RemoteGraph
    let cache = temporaryGraphDirectory("cache")

    init() throws {
        remote = RemoteGraph(
            store: bucket, prefix: "", keys: testKeys(),
            retries: RetryPolicy(attempts: 2) { _ in })
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
    }

    /// A synced graph with this many own changes.
    func makeStore(_ changes: Int, fullLog: Bool = true) async throws -> LogStore {
        let store = try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph, keepsFullLog: fullLog,
            options: LogStore.Options(
                now: { 1_760_000_000_000 }, machineID: { Data(repeating: 7, count: 16) }))
        for _ in 0..<changes { try await store.write { _ = try $0.createNode() } }
        return store
    }

    func check(_ store: LogStore) async throws -> OwnRemoteCheck.Finding {
        try await OwnRemoteCheck(remote: remote, store: store, cache: cache).run()
    }

    func own(_ store: LogStore) async throws -> OwnRemoteCheck.Own? {
        if case .own(let own) = try await check(store) { own } else { nil }
    }

    func isCopy(_ store: LogStore) async throws -> Bool {
        if case .copy = try await check(store) { true } else { false }
    }

    /// Uploads these changes of the store under its id.
    @discardableResult
    func upload(_ store: LogStore, _ seqs: ClosedRange<UInt64>) async throws -> RemoteSegment {
        let device = try await store.deviceID()
        var operations: [Data] = []
        for seq in seqs {
            operations.append(
                try #require(await store.operation(OperationID(device: device, seq: seq))))
        }
        return try await upload(device, seqs, operations)
    }

    func upload(
        _ device: DeviceID, _ seqs: ClosedRange<UInt64>, _ operations: [Data]
    ) async throws -> RemoteSegment {
        let content = LogSegment.encode(
            graph: testGraph, device: device, start: seqs.lowerBound, operations: operations)
        var tagger = remote.keys.segmentTagger
        tagger.update(content)
        let name = ObjectName.segment(device: device, seqs: seqs, tag: tagger.tagPrefix)
        try await bucket.put(remote.key(name), .data(remote.keys.seal(content, as: name)))
        return try #require(
            await remote.segments(of: device, above: 0).segments.first { $0.name == name })
    }

    func announce(
        _ store: LogStore, _ head: UInt64, retired: DeviceStatus.Retirement? = nil
    ) async throws {
        let device = try await store.deviceID()
        var base: ETag?
        if case .found(let version) = try await remote.status(of: device) { base = version.etag }
        let status = DeviceStatus(
            graph: testGraph, device: device, head: head, vector: [:], name: "Mac",
            program: "test", retired: retired)
        #expect(try await remote.write(status, over: base) != .changed)
    }

    func record(_ store: LogStore, _ segment: RemoteSegment) async throws {
        try await store.recordAnnounced(
            segment.seqs.upperBound, of: segment.device,
            segment: (segment.name.path, segment.etag.rawValue))
    }

    @Test func normalStart() async throws {
        let store = try await makeStore(3)
        let empty = try #require(try await own(store))
        #expect(empty.status == .absent)
        #expect(empty.confirmed == 0)
        #expect(empty.missing == [])

        let segment = try await upload(store, 1...2)
        try await announce(store, 2)
        try await record(store, segment)
        let gets = await bucket.requestCounts[.get]!
        let normal = try #require(try await own(store))
        #expect(normal.head == 2)
        #expect(normal.confirmed == 2)
        #expect(normal.segment == segment)
        #expect(normal.missing == [])
        // Only the status.
        #expect(await bucket.requestCounts[.get] == gets + 1)
    }

    /// The engine crashed at some step after an upload.
    @Test func confirmsItsOwnUploads() async throws {
        let store = try await makeStore(6)
        try await record(store, try await upload(store, 1...1))
        try await upload(store, 2...3)
        let last = try await upload(store, 4...4)
        try await upload(store, 6...6)  // behind a gap
        try await announce(store, 3)
        let found = try #require(try await own(store))
        #expect(found.head == 3)
        #expect(found.confirmed == 4)
        #expect(found.segment == last)
    }

    @Test func findsCopies() async throws {
        // Another change at a pending seq.
        let store = try await makeStore(2)
        let device = try await store.deviceID()
        let other = try LogOperation(
            id: OperationID(device: device, seq: 2), timestamp: HLC(wall: 5, counter: 0),
            actions: []
        ).encoded()
        let foreign = try await upload(device, 2...2, [other])
        #expect(try await isCopy(store))
        try await bucket.delete(remote.key(foreign.name))
        #expect(try await !isCopy(store))
        // A change that this database hasn't written.
        let later = try LogOperation(
            id: OperationID(device: device, seq: 3), timestamp: HLC(wall: 5, counter: 0),
            actions: []
        ).encoded()
        let unknown = try await upload(device, 3...3, [later])
        #expect(try await isCopy(store))
        try await bucket.delete(remote.key(unknown.name))
        // A head above everything that it has written.
        try await announce(store, 3)
        #expect(try await isCopy(store))

        try await store.leaveIdentity(device)
        #expect(try await store.deviceID() != device)
        #expect(try await store.waitingIDs() == [device: 2])
        #expect(try await !isCopy(store))
        await #expect(throws: LogStoreError.identityChanged) {
            try await store.recordAnnounced(1, of: device, segment: nil)
        }
    }

    /// The other database's change has a seq that this one has announced.
    @Test func keepsItsIDWithTwoHistories() async throws {
        let store = try await makeStore(2)
        let device = try await store.deviceID()
        try await record(store, try await upload(store, 1...2))
        let other = try LogOperation(
            id: OperationID(device: device, seq: 2), timestamp: HLC(wall: 5, counter: 0),
            actions: []
        ).encoded()
        _ = try await upload(device, 2...2, [other])
        let found = try #require(try await own(store))
        #expect(found.missing == [])
        #expect(try await store.notices().contains { $0.hasPrefix("copy diverged: ") })
    }

    @Test(arguments: [true, false]) func findsLosses(fullLog: Bool) async throws {
        let store = try await makeStore(6, fullLog: fullLog)
        let segments = [
            try await upload(store, 1...2), try await upload(store, 3...3),
            try await upload(store, 4...5),
        ]
        try await announce(store, 5)
        try await record(store, segments[2])
        #expect(try await own(store)?.missing == [])
        #expect(try await (store.operation(
            OperationID(device: store.deviceID(), seq: 5)) != nil) == fullLog)

        // Something else was written under the expected name.
        try await bucket.put(remote.key(segments[2].name), .data(Data("junk".utf8)))
        let lost = fullLog ? 4...5 : UInt64(5)...5
        #expect(try await own(store)?.missing == [lost])
        #expect(try await store.notices().contains { $0.hasPrefix("invalid segment: ") })

        try await bucket.delete(remote.key(segments[1].name))
        #expect(try await own(store)?.missing == (fullLog ? [3...5] : [5...5]))

        // A later segment alone doesn't count.
        try await upload(store, 6...6)
        let found = try #require(try await own(store))
        #expect(found.missing == (fullLog ? [3...5] : [5...5]))
    }

    /// Merged segments still hold what this device announced.
    @Test func acceptsMergedSegments() async throws {
        let store = try await makeStore(4)
        let own2 = try await upload(store, 1...2)
        try await announce(store, 2)
        try await record(store, own2)
        try await bucket.delete(remote.key(own2.name))
        try await upload(store, 1...3)
        let found = try #require(try await own(store))
        #expect(found.missing == [])
        #expect(found.confirmed == 3)
    }

    @Test func retirementIsFinal() async throws {
        let store = try await makeStore(1)
        try await announce(store, 0, retired: .init(wall: 5, by: testDevice(9)))
        guard case .retired(.found(let version)) = try await check(store),
            case .valid(let status) = version.content
        else {
            Issue.record("the retirement was not seen")
            return
        }
        try await store.record(DeviceRecord(status, seen: version.lastModified))
        try await announce(store, 0)
        guard case .retired = try await check(store) else {
            Issue.record("the device went on as a live one")
            return
        }
    }

    @Test func rangesInBothListings() {
        #expect(OwnRemoteCheck.intersection([1...4, 8...9], [3...8]) == [3...4, 8...8])
        #expect(OwnRemoteCheck.intersection([1...4], []) == [])
    }
}
