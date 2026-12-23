import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore
import Testing
@testable import GraphSync

@Suite struct DiscoveryTests {
    let bucket = InMemoryObjectStore()
    let remote: RemoteGraph
    let store: LogStore
    let discovery: Discovery

    init() throws {
        let root = temporaryGraphDirectory()
        remote = RemoteGraph(
            store: bucket, prefix: "", keys: testKeys(),
            retries: RetryPolicy(attempts: 2) { _ in })
        store = try LogStore.create(
            at: root, mode: .synced, graph: testGraph, keepsFullLog: false,
            options: LogStore.Options(
                now: { 1_760_000_000_000 }, machineID: { Data(repeating: 7, count: 16) }))
        let cache = root.appending(path: "cache")
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
        var options = Discovery.Options(cache: cache)
        options.pause = {}
        options.listingLimit = .milliseconds(100)
        discovery = Discovery(remote: remote, store: store, options: options)
    }

    /// Writes the device's status, over the one that is there, and lists it.
    func announce(
        _ device: UInt8, _ head: UInt64, retired: DeviceStatus.Retirement? = nil
    ) async throws {
        var base: ETag?
        if case .found(let version) = try await remote.status(of: testDevice(device)) {
            base = version.etag
        }
        _ = try await remote.addToDirectory([testDevice(device)])
        guard case .written = try await remote.write(
            testStatus(device, head: head, retired: retired), over: base)
        else {
            Issue.record("the status was not written")
            return
        }
    }

    func operations(_ device: UInt8, _ seqs: ClosedRange<UInt64>, node: Int = 1) throws -> [Data] {
        try seqs.map { try testOperation(device, $0, node: node) }
    }

    func run() async throws -> Discovery.Report {
        try await discovery.run(ownStatus: nil) { _ in }
    }

    func applied(_ device: UInt8) async throws -> UInt64 {
        try await store.appliedSeq(of: testDevice(device))
    }

    func notices(_ kind: NoticeKind) async throws -> [String] {
        try await store.notices().filter { $0.hasPrefix(kind.rawValue + ": ") }
    }

    @Test func appliesWhatIsAnnounced() async throws {
        try await remote.putSegment(1, from: 1, operations(1, 1...2))
        try await remote.putSegment(1, from: 3, operations(1, 3...4))
        try await remote.putSegment(2, from: 1, operations(2, 1...1))
        try await announce(1, 2)
        #expect(try await run() == .init())
        #expect(try await applied(1) == 2)
        // It has no status, so nothing of it is announced.
        #expect(try await applied(2) == 0)
        let record = try #require(await store.devices().first { $0.device == testDevice(1) })
        #expect(record.head == 2)
        #expect(record.name == "Mac")

        let gets = await bucket.requestCounts[.get]!
        let lists = await bucket.requestCounts[.list]!
        #expect(try await run() == .init())
        // The directory, the status and the own status.
        #expect(await bucket.requestCounts[.get] == gets + 3)
        #expect(await bucket.requestCounts[.list] == lists)

        try await announce(1, 4)
        #expect(try await run() == .init())
        #expect(try await applied(1) == 4)
    }

    @Test func checksTheOwnStatusFirst() async throws {
        struct Stop: Error {}
        try await remote.putSegment(1, from: 1, operations(1, 1...1))
        try await announce(1, 1)
        await #expect(throws: Stop.self) {
            _ = try await discovery.run(ownStatus: nil) { _ in throw Stop() }
        }
        #expect(try await applied(1) == 0)
    }

    @Test func reportsMissingChanges() async throws {
        try await remote.putSegment(1, from: 1, operations(1, 1...2))
        try await remote.putSegment(1, from: 5, operations(1, 5...6))
        // The head stands inside a segment.
        try await remote.putSegment(2, from: 1, operations(2, 1...3))
        try await announce(1, 6)
        try await announce(2, 2)
        let report = try await run()
        #expect(report.missing == [testDevice(1): 3...4, testDevice(2): 1...2])
        #expect(try await applied(1) == 2)
        #expect(try await applied(2) == 0)

        // What waits isn't fetched again, and applies once the gap closes.
        try await remote.putSegment(1, from: 3, operations(1, 3...4))
        let gets = await bucket.requestCounts[.get]!
        #expect(try await run().missing == [testDevice(2): 1...2])
        #expect(await bucket.requestCounts[.get] == gets + 5)
        #expect(try await applied(1) == 6)
    }

    @Test func stopsAtTwoHistories() async throws {
        let first = try await remote.putSegment(1, from: 1, operations(1, 1...3))
        let other = try await remote.putSegment(
            1, from: 2, operations(1, 2...2) + operations(1, 3...4, node: 2))
        try await remote.putSegment(1, from: 5, operations(1, 5...5))
        try await remote.putSegment(2, from: 1, operations(2, 1...1))
        try await announce(1, 5)
        try await announce(2, 1)
        for _ in 0..<2 {
            #expect(try await run().diverged == [testDevice(1): 3])
            #expect(try await applied(1) == 2)
            #expect(try await applied(2) == 1)
        }
        let notice = try #require(await notices(.copyDiverged).first)
        #expect(notice.contains(first.path) && notice.contains(other.path))
        #expect(try await notices(.copyDiverged).count == 1)

        try await bucket.delete(remote.key(first))
        #expect(try await run() == .init())
        #expect(try await applied(1) == 5)
    }

    /// The second history arrives while the first waits behind a gap.
    @Test func keepsWaitingChangesThatDiffer() async throws {
        try await remote.putSegment(1, from: 2, operations(1, 2...3))
        try await announce(1, 3)
        #expect(try await run().missing == [testDevice(1): 1...1])
        try await remote.putSegment(1, from: 2, operations(1, 2...3, node: 2))
        #expect(try await run().diverged == [testDevice(1): 2])
        try await remote.putSegment(1, from: 1, operations(1, 1...1))
        #expect(try await run().diverged == [testDevice(1): 2])
        #expect(try await applied(1) == 1)

        // They don't apply either when an engine starts and can't compare.
        let again = Discovery(
            remote: remote, store: store,
            options: .init(cache: FileManager.default.temporaryDirectory))
        await bucket.inject(
            .init(.list, keyPrefix: remote.root + "ops/v1/\(testDevice(1).hex)/"))
        let report = try await again.run(ownStatus: nil) { _ in }
        #expect(Set(report.failures.keys) == [testDevice(1)])
        #expect(try await applied(1) == 1)
        #expect(try await store.holds(2...3, of: testDevice(1)))
    }

    /// One of two histories is deleted from the bucket, and it is the one that
    /// waits here.
    @Test(arguments: [false, true])
    func stopsWhereWaitingChangesDiffer(hasRestarted: Bool) async throws {
        let first = try await remote.putSegment(1, from: 2, operations(1, 2...4))
        try await announce(1, 4)
        #expect(try await run().missing == [testDevice(1): 1...1])
        try await bucket.delete(remote.key(first))
        // The first is the same in both.
        try await remote.putSegment(
            1, from: 2, operations(1, 2...2) + operations(1, 3...4, node: 2))
        try await remote.putSegment(1, from: 1, operations(1, 1...1))
        let engine = hasRestarted
            ? Discovery(
                remote: remote, store: store,
                options: .init(cache: FileManager.default.temporaryDirectory))
            : discovery
        for _ in 0..<2 {
            #expect(try await engine.run(ownStatus: nil) { _ in }.diverged == [testDevice(1): 3])
            #expect(try await applied(1) == 2)
            #expect(try await store.holds(3...4, of: testDevice(1)))
        }
        #expect(try await !store.nodeExists(#require(NodeID("nnnnnnnnnnn2"))))
        #expect(try await notices(.copyDiverged).count == 1)
        #expect(try await notices(.copyDiverged)[0].contains("ge sync rebuild --from-remote"))
    }

    @Test func appliesWaitingChangesThatTheBucketLost() async throws {
        let lost = try await remote.putSegment(1, from: 2, operations(1, 2...3))
        try await announce(1, 3)
        _ = try await run()
        try await bucket.delete(remote.key(lost))
        try await remote.putSegment(1, from: 1, operations(1, 1...1))
        #expect(try await run() == .init())
        #expect(try await applied(1) == 3)
        #expect(try await notices(.copyDiverged) == [])
    }

    @Test func fetchesJunkTwice() async throws {
        let name = try await remote.putSegment(1, from: 1, operations(1, 1...1))
        try await announce(1, 1)
        await bucket.damageDownloads(of: remote.key(name))
        #expect(try await run() == .init())
        #expect(try await applied(1) == 1)

        let junk = try await remote.putSegment(1, from: 2, operations(1, 2...2))
        try await announce(1, 2)
        await bucket.damageDownloads(of: remote.key(junk), count: 2)
        #expect(try await run().missing == [testDevice(1): 2...2])
        #expect(try await notices(.invalidSegment).count == 1)
    }

    @Test func goesOnAfterFailures() async throws {
        try await remote.putSegment(1, from: 1, operations(1, 1...1))
        try await remote.putSegment(2, from: 1, operations(2, 1...1))
        try await announce(1, 1)
        try await announce(2, 1)
        let prefix = remote.root + "ops/v1/\(testDevice(1).hex)/"
        await bucket.inject(.init(.list, keyPrefix: prefix))
        let report = try await run()
        #expect(Set(report.failures.keys) == [testDevice(1)])
        #expect(report.missing == [:])
        #expect(try await applied(2) == 1)
        #expect(try await run() == .init())
        #expect(try await applied(1) == 1)

        // A status that can't be read is reported too.
        let status = remote.key(.status(testDevice(2)))
        await bucket.inject(.init(.get, keyPrefix: status))
        #expect(Set(try await run().failures.keys) == [testDevice(2)])
    }

    @Test func readsRetiredDevicesRarely() async throws {
        try await remote.putSegment(1, from: 1, operations(1, 1...1))
        let retirement = DeviceStatus.Retirement(wall: 5, by: testDevice(2))
        try await announce(1, 1, retired: retirement)
        #expect(try await run() == .init())
        #expect(try await store.devices().first { $0.device == testDevice(1) }?.retired
            == .init(wall: 5, by: testDevice(2)))
        let gets = await bucket.requestCounts[.get]!
        #expect(try await run() == .init())
        #expect(await bucket.requestCounts[.get] == gets + 2)

        // An old backup was copied back. An engine that starts reads it.
        try await announce(1, 1)
        let again = Discovery(
            remote: remote, store: store,
            options: .init(cache: FileManager.default.temporaryDirectory))
        _ = try await again.run(ownStatus: nil) { _ in }
        #expect(try await notices(.retirementLost).count == 1)
        #expect(try await store.devices().first { $0.device == testDevice(1) }?.retired == nil)
    }

    @Test func groupsOverlappingSegments() {
        func segment(_ seqs: ClosedRange<UInt64>) -> RemoteSegment {
            let content = Data("\(seqs)".utf8)
            var tagger = remote.keys.segmentTagger
            tagger.update(content)
            return RemoteSegment(
                device: testDevice(1), seqs: seqs, tag: tagger.tagPrefix, size: 1,
                etag: ETag(rawValue: "e"))
        }
        let groups = Discovery.overlapping([1...2, 3...3, 3...8, 5...6, 9...9].map(segment))
        #expect(groups.map { $0.map(\.seqs) } == [[1...2], [3...3, 3...8, 5...6], [9...9]])
    }
}
