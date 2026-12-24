import Foundation
import GraphEncryption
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
        remote = RemoteGraph(
            store: bucket, prefix: "", keys: testKeys(),
            retries: RetryPolicy(attempts: 2) { _ in })
        store = try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph,
            options: LogStore.Options(now: { 1_760_000_000_000 }))
        discovery = Discovery(remote: remote, store: store)
    }

    /// Writes the device's status, over the one that is there, and lists it.
    func announce(_ status: DeviceStatus) async throws {
        var base: ETag?
        if case .found(let version) = try await remote.status(of: status.device) {
            base = version.etag
        }
        _ = try await remote.addToDirectory([status.device])
        guard case .written = try await remote.write(status, over: base) else {
            Issue.record("the status was not written")
            return
        }
    }

    func put(_ content: Data, as name: ObjectName) async throws {
        try await bucket.put(remote.key(name), .data(testKeys().seal(content, as: name)))
    }

    func record(_ device: UInt8) async throws -> DeviceRecord? {
        try await store.devices().first { $0.device == testDevice(device) }
    }

    func notices(_ kind: NoticeKind) async throws -> [String] {
        try await store.notices().filter { $0.hasPrefix(kind.rawValue + ": ") }
    }

    @Test func recordsStatuses() async throws {
        try await announce(testStatus(1, count: 2))
        try await announce(testStatus(2, retired: .init(wall: 5, by: testDevice(1))))
        #expect(try await discovery.run() == .init())
        let first = try #require(try await record(1))
        #expect(first.count == 2)
        #expect(first.name == "Mac")
        #expect(first.program == "test")
        #expect(first.lastIDs == Array(testStatus(1).lastIDs))
        #expect(first.retired == nil)
        #expect(try await record(2)?.retired == .init(wall: 5, by: testDevice(1)))
        // This device is listed too.
        let own = try await store.deviceID()
        guard case .found(let version) = try await remote.directory(),
            case .valid(let directory) = version.content
        else {
            Issue.record("no directory")
            return
        }
        #expect(directory.devices == [testDevice(1), testDevice(2), own])

        // The directory and three statuses, and nothing is written.
        _ = try await discovery.run()
        let gets = await bucket.requestCounts[.get]!
        let puts = await bucket.requestCounts[.put]!
        #expect(try await discovery.run() == .init())
        #expect(await bucket.requestCounts[.get] == gets + 4)
        #expect(await bucket.requestCounts[.put] == puts)

        try await announce(testStatus(1, count: 4))
        #expect(try await discovery.run() == .init())
        #expect(try await record(1)?.count == 4)
    }

    @Test func junkStatuses() async throws {
        try await announce(testStatus(1, count: 2))
        _ = try await discovery.run()
        let short = CBOR.array([
            .unsigned(1), .bytes(testGraph.bytes), .bytes(testDevice(1).bytes),
        ])
        try await put(short.encoded(), as: .status(testDevice(1)))
        for _ in 0..<2 { #expect(try await discovery.run() == .init()) }
        #expect(try await notices(.invalidDeviceStatus).count == 1)
        #expect(try await record(1)?.count == 2)
    }

    /// Even if nothing after the version can be read.
    @Test(arguments: [0, 2, UInt64.max]) func newerVersions(version: UInt64) async throws {
        try await announce(testStatus(1, count: 2))
        try await announce(testStatus(2, count: 3))
        let content = Data([0x82]) + CBOR.unsigned(version).encoded() + Data([0xff])
        try await put(content, as: .status(testDevice(1)))
        for _ in 0..<2 {
            #expect(try await discovery.run().needsUpgrade == [testDevice(1)])
        }
        #expect(try await record(1) == nil)
        #expect(try await record(2)?.count == 3)

        try await put(content, as: .directory)
        let object = await bucket.object(remote.key(.directory))
        try await put(testStatus(2, count: 4).encoded(), as: .status(testDevice(2)))
        #expect(try await discovery.run().directoryNeedsUpgrade)
        // The devices that are known are still read, and nothing is replaced.
        #expect(try await record(2)?.count == 4)
        #expect(await bucket.object(remote.key(.directory)) == object)
    }

    @Test func goesOnAfterFailures() async throws {
        try await announce(testStatus(1, count: 1))
        try await announce(testStatus(2, count: 1))
        await bucket.inject(.init(.get, keyPrefix: remote.key(.status(testDevice(1)))))
        #expect(try await Set(discovery.run().failures.keys) == [testDevice(1)])
        #expect(try await record(1) == nil)
        #expect(try await record(2) != nil)
        #expect(try await discovery.run() == .init())
        #expect(try await record(1) != nil)
    }
}
