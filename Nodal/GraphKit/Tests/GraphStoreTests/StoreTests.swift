import Foundation
@testable import GraphStore
import Synchronization
import Testing

extension GraphStore {
    func count(_ table: String, where condition: String = "1") throws -> Int {
        Int(try db.row("SELECT count(*) FROM \(table) WHERE \(condition)")?.int(0) ?? 0)
    }

    func sql(_ statement: String) throws { try db.execute(statement) }

    /// The live tags of every fact, for comparing what a write changed.
    func tags(_ table: String) throws -> Set<ActionTag> {
        Set(try db.rows("SELECT device, seq, idx FROM \(table)").map(tables.tag))
    }

    func metaBlob(_ key: String) throws -> Data? { try tables.meta(key)?.blob }

    func metaInteger(_ key: String) throws -> Int64? { try tables.meta(key)?.int64 }
}

@Suite struct StoreTests {
    @Test func editsWithoutOperations() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory())
        let n = try await store.createNode()
        #expect(n.count == 12)
        try await store.insertEdge(edge(NID.origin, "child", n))
        #expect(try await store.nodeExists(n))
        #expect(try await !store.write { try $0.ensureEdge(edge(NID.origin, "child", n)) })
        #expect(try await !store.write { try $0.ensureNode(n) })
        let record = try #require(try await store.node(n))
        #expect(record.incoming == [edge(NID.origin, "child", n)])
        #expect(try await store.count("op") == 0)
        // Each changing transaction consumes one seq for its tags.
        #expect(try await store.metaInteger("next_seq") == 3)

        #expect(try await store.setData(Data("hello".utf8), for: n))
        guard case .local(let ref, let url) = try await store.dataState(of: n) else {
            Issue.record("data should be local")
            return
        }
        #expect(ref.size == 5)
        #expect(try Data(contentsOf: url) == Data("hello".utf8))
        #expect(try await !store.setData(Data("hello".utf8), for: n))  // same value

        #expect(try await store.deleteNode(n))
        #expect(try await !store.nodeExists(n))
        #expect(try await store.edges().isEmpty)
        #expect(try await store.dataState(of: n) == DataState.none)
        #expect(try await store.count("op") == 0)
    }

    @Test func refusesNewerSchemaAndNonGraphs() async throws {
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(at: dir)
        try await store.sql("PRAGMA user_version = 2")
        await #expect(throws: GraphStoreError.newerSchema(found: 2, supported: 1)) {
            _ = try await GraphStore.open(at: dir)
        }
        await #expect(throws: GraphStoreError.notAGraph(dir.deletingLastPathComponent())) {
            _ = try await GraphStore.open(at: dir.deletingLastPathComponent())
        }
        await #expect(throws: GraphStoreError.alreadyExists(dir)) {
            _ = try await GraphStore.create(at: dir)
        }
    }

    /// A graph that the removed prototype synced can't be opened, and stays
    /// as it is.
    @Test func refusesPrototypeSyncedGraphs() async throws {
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(at: dir)
        try await store.sql("UPDATE meta SET value = 'synced' WHERE key = 'mode'")
        let device = store.deviceID
        for readOnly in [false, true] {
            let error = await #expect(throws: GraphStoreError.prototypeSyncedGraph(dir)) {
                _ = try await GraphStore.open(at: dir, readOnly: readOnly)
            }
            #expect(error?.description.hasSuffix("(prototype-synced-graph)") == true)
        }
        #expect(try await store.metaBlob("device_id") == device.bytes)
    }

    /// Explicit adds always give a fresh tag; ensuring what is there writes
    /// nothing, not even a seq.
    @Test func explicitAddsAlwaysAdd() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory())
        let device = store.deviceID
        func tag(_ seq: UInt64, _ index: UInt64) -> ActionTag {
            ActionTag(device: device, seq: seq, index: index)
        }
        let e = edge("s", "l", "o")
        try await store.insertEdge(e)
        try await store.insertEdge(e)
        try await store.addNode(nid("n"))
        try await store.addNode(nid("n"))
        #expect(try await !store.write { try $0.ensureEdge(e) })
        #expect(try await !store.write { try $0.ensureNode(nid("n")) })
        // Endpoints get add-node actions only when they don't exist.
        #expect(try await store.tags("edge") == [tag(1, 2), tag(2, 0)])
        #expect(try await store.tags("node") == [tag(1, 0), tag(1, 1), tag(3, 0), tag(4, 0)])
        #expect(try await store.metaInteger("next_seq") == 5)
        try await store.removeEdge(e)
        #expect(try await store.tags("edge").isEmpty)
        #expect(try await store.tags("tombstone") == [tag(1, 2), tag(2, 0)])
    }

    @Test func deleteNodeRemovesEdgesTagsAndData() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory())
        let n = try await store.createNode()
        try await store.insertEdge(edge(n, "a", "x"))
        try await store.insertEdge(edge("y", "b", n))
        try await store.insertEdge(edge(n, "self", n))
        try await store.setData(Data([1, 2, 3]), for: n)
        try await store.deleteNode(n)
        #expect(try await !store.nodeExists(n))
        #expect(try await store.count("edge") == 0)
        #expect(try await store.count("data", where: "hash IS NOT NULL") == 0)
        // Inserting the edges added their endpoints as nodes, so those stay.
        #expect(try await store.nodes() == [NID.origin, nid("x"), nid("y")])
    }

    /// A write that throws leaves nothing behind.
    @Test func aFailedTransactionIsRolledBack() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory())
        await #expect(throws: GraphStoreError.invalidLabel("a\u{0}b")) {
            try await store.write { tx in
                try tx.addNode(nid("a"))
                try tx.insertEdge(edge("a", "a\u{0}b", "b"))
            }
        }
        #expect(try await !store.nodeExists(nid("a")))
        #expect(try await store.metaInteger("next_seq") == 1)
        #expect(try await store.clock() == .zero)
    }

    @Test func writersRefuseInvalidText() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory())
        await #expect(throws: GraphStoreError.invalidNodeID("a")) {
            try await store.insertEdge(GraphEdge(source: "a", label: "l", sink: nid("b")))
        }
        await #expect(throws: GraphStoreError.invalidLabel("a\u{0}b")) {
            try await store.insertEdge(edge("a", "a\u{0}b", "b"))
        }
        await #expect(throws: GraphStoreError.invalidNodeID("Ab3dEf6hIj9é")) {
            try await store.addNode("Ab3dEf6hIj9é")
        }
        #expect(try await store.metaInteger("next_seq") == 1)
    }

    @Test func canonicallyEquivalentLabelsAreDifferent() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory())
        let nfc = edge("a", "caf\u{e9}", "b")
        let nfd = edge("a", "cafe\u{301}", "b")
        #expect(nfc.label == nfd.label)  // Swift's String == says equal...
        #expect(nfc != nfd)  // ...edges do not.
        try await store.insertEdge(nfc)
        #expect(try await store.write { try $0.ensureEdge(nfd) })  // not the same edge
        #expect(try await store.edges() == [nfc, nfd])
        #expect(try await store.node(nid("a"))?.outgoing.count == 2)
        try await store.removeEdge(nfd)
        #expect(try await store.edges() == [nfc])
        #expect(Array(try await store.edges()).first?.label.unicodeScalars.count == 4)
    }
}

/// Programs refuse to write while another one maintains the database.
@Suite struct MaintenanceTests {
    @Test func checkedAtEveryWriteNotOnlyOnOpening() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory())
        try await store.addNode(nid("a"))
        let other = try await GraphStore.open(at: store.directory)
        try await other.sql("UPDATE meta SET value = 'migrating' WHERE key = 'maintenance'")
        await #expect(throws: GraphStoreError.inMaintenance(.migrating)) {
            try await store.addNode(nid("b"))
        }
        // It can still be opened and read.
        let reader = try await GraphStore.open(at: store.directory)
        #expect(try await reader.maintenance() == .migrating)
        #expect(try await reader.nodeExists(nid("a")))
        try await other.sql("UPDATE meta SET value = NULL WHERE key = 'maintenance'")
        try await other.sql("PRAGMA user_version = 2")
        await #expect(throws: GraphStoreError.newerSchema(found: 2, supported: 1)) {
            try await store.addNode(nid("b"))
        }
    }
}

/// Copies of a database (docs/storage-sync.md at 809106c0): a database whose copy marker
/// differs takes a new identity before it writes.
@Suite struct CopyTests {
    static let machineA = Data(repeating: 0xa, count: 16)
    static let machineB = Data(repeating: 0xb, count: 16)

    func options(_ time: ManualTime, _ machine: Data) -> GraphStore.Options {
        .init(now: { time.now }, machineID: { machine })
    }

    @Test func markerHoldsMachineAndInode() async throws {
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(
            at: dir, options: options(ManualTime(), Self.machineA))
        let marker = try #require(try await store.metaBlob("copy_marker"))
        let inode = try FileManager.default.attributesOfItem(
            atPath: dir.appending(path: GraphStore.databaseFileName).path)[.systemFileNumber]
            as! UInt64
        var expected = Self.machineA
        for shift in stride(from: 56, through: 0, by: -8) {
            expected.append(UInt8(truncatingIfNeeded: inode >> UInt64(shift)))
        }
        #expect(marker == expected)
        #expect(try await store.maintenance() == nil)
        // Reopening on the same machine keeps the identity.
        let again = try await GraphStore.open(at: dir, options: options(ManualTime(), Self.machineA))
        #expect(again.deviceID == store.deviceID)
    }

    @Test func theCheckWaitsForMaintenance() async throws {
        let time = ManualTime()
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(at: dir, options: options(time, Self.machineA))
        let old = store.deviceID
        for maintenance in ["rebuilding", "new-identity", "something-newer"] {
            try await store.sql("UPDATE meta SET value = '\(maintenance)' WHERE key = 'maintenance'")
            let copy = try await GraphStore.open(at: dir, options: options(time, Self.machineB))
            #expect(copy.deviceID == old, "\(maintenance)")
            try await store.sql("UPDATE meta SET value = NULL WHERE key = 'maintenance'")
            // The first write after it checks.
            if maintenance == "something-newer" {
                try await copy.addNode(nid("b"))
                #expect(copy.deviceID != old)
            }
        }
    }

    /// A read-only open never writes, not even a new identity.
    @Test func readOnlyOpeningNeverWrites() async throws {
        let time = ManualTime()
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(at: dir, options: options(time, Self.machineA))
        try await store.addNode(nid("a"))
        let reader = try await GraphStore.open(
            at: dir, options: options(time, Self.machineB), readOnly: true)
        #expect(reader.deviceID == store.deviceID)
        #expect(try await reader.nodeExists(nid("a")))
        await #expect(throws: GraphStoreError.self) { try await reader.addNode(nid("b")) }
        let again = try await GraphStore.open(at: dir, options: options(time, Self.machineA))
        #expect(again.deviceID == store.deviceID)
    }

    /// The copy keeps the tags it has, and makes new ones under its own id.
    @Test func aCopyTakesAFreshDeviceID() async throws {
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(at: dir, options: options(ManualTime(), Self.machineA))
        try await store.addNode(nid("a"))
        let old = store.deviceID
        let copy = try await GraphStore.open(at: dir, options: options(ManualTime(), Self.machineB))
        #expect(copy.deviceID != old)
        try await copy.addNode(nid("b"))
        #expect(try await copy.tags("node") == [
            ActionTag(device: old, seq: 1, index: 0),
            ActionTag(device: copy.deviceID, seq: 2, index: 0),
        ])
        // The other store sees the new id at its next write.
        try await store.addNode(nid("c"))
        #expect(store.deviceID == copy.deviceID)
    }
}

@Suite struct ChangeNotificationTests {
    @Test func inProcessAndExternalChanges() async throws {
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(at: dir)
        let changes = await store.changes()
        var iterator = changes.makeAsyncIterator()

        try await store.insertEdge(edge("a", "l", "b"))
        #expect(await iterator.next() == .nodes([nid("a"), nid("b")]))

        // Another connection (as another process would) commits; the Darwin
        // notification plus data_version report it.
        let other = try await GraphStore.open(at: dir)
        try await other.addNode(nid("c"))
        #expect(await iterator.next() == .external)
    }
}

@Suite struct BlobTests {
    @Test func storeAndVerify() async throws {
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(at: dir)
        let content = Data((0..<10_000).map { UInt8($0 % 251) })
        let ref = try store.blobs.write(content)
        #expect(store.blobs.url(for: ref.hash).path
            == dir.appending(path: BlobStore.relativePath(for: ref.hash)).path)
        #expect(try store.blobs.read(ref.hash, verify: true) == content)
        #expect(throws: GraphStoreError.self) {
            try store.blobs.write(Data("x".utf8), expecting: ref.hash)
        }
        // No temporary files are left behind.
        let leftovers = try FileManager.default.contentsOfDirectory(atPath: store.blobs.root.path)
            .filter { $0.hasPrefix(".tmp") }
        #expect(leftovers.isEmpty)
    }

    @Test func damagedBlobFilesAreReplaced() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory())
        let content = Data("content".utf8)
        let ref = try store.blobs.write(content)
        try Data("damaged".utf8).write(to: store.blobs.url(for: ref.hash))
        #expect(!store.blobs.isIntact(ref.hash))
        try store.blobs.write(content)
        #expect(try store.blobs.read(ref.hash, verify: true) == content)
    }
}

@Suite struct EngineLockTests {
    /// A check whether an engine runs takes a shared lock for an instant,
    /// so another check at the same time still finds no engine running.
    @Test func lockProbesDoNotSeeEachOther() async throws {
        let directory = temporaryGraphDirectory()
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        // Another process's probe, caught while it holds its lock.
        let fd = open(EngineLock.url(forGraph: directory).path, O_RDWR | O_CREAT, 0o644)
        defer { close(fd) }
        #expect(flock(fd, LOCK_SH | LOCK_NB) == 0)
        #expect(try !EngineLock.isHeld(graph: directory))
        flock(fd, LOCK_UN)
        let engine = try #require(try await EngineLock.tryAcquire(graph: directory))
        #expect(try EngineLock.isHeld(graph: directory))
        withExtendedLifetime(engine) {}
    }

    /// An engine starting while a probe holds its shared lock for an
    /// instant tries again, and starts once the probe lets go; a lock that
    /// stays held is reported as held.
    @Test func aLockProbeDoesNotKeepAnEngineFromStarting() async throws {
        let directory = temporaryGraphDirectory()
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        let probe = Mutex(try EngineLock.take(graph: directory, LOCK_SH))
        #expect(probe.withLock { $0 } != nil)
        let pauses = Mutex(0)
        let engine = try await EngineLock.tryAcquire(graph: directory) {
            pauses.withLock { $0 += 1 }
            probe.withLock { $0 = nil }  // the probe lets go
        }
        #expect(engine != nil)
        #expect(pauses.withLock { $0 } == 1)
        let tries = Mutex(0)
        #expect(try await EngineLock.tryAcquire(graph: directory) {
            tries.withLock { $0 += 1 }
        } == nil)
        #expect(tries.withLock { $0 } == EngineLock.probeRetries)
        withExtendedLifetime(engine) {}
    }

    @Test func waitingUntilTheEngineLockIsFree() async throws {
        let directory = temporaryGraphDirectory()
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        let lock = Mutex(try await EngineLock.tryAcquire(graph: directory))
        let cancelled = Task { try await EngineLock.waitUntilFree(graph: directory) }
        let waiting = Task { try await EngineLock.waitUntilFree(graph: directory) }
        cancelled.cancel()
        await #expect(throws: CancellationError.self) { try await cancelled.value }
        lock.withLock { $0 = nil }
        try await waiting.value
        // Free already: at once.
        try await EngineLock.waitUntilFree(graph: directory)
    }
}

@Suite struct HLCLawTests {
    @Test func localEventsStrictlyIncrease() {
        var rng = SplitMix64(seed: 7)
        var clock = HLC.zero
        for _ in 0..<10_000 {
            let now = Int64(rng.next() % 1000)
            let next = clock.localEvent(now: now)
            #expect(next > clock)
            #expect(next.wall >= now)
            clock = next
        }
    }

    @Test func receiveDominatesBothAndStaysNearNow() {
        var rng = SplitMix64(seed: 11)
        for _ in 0..<10_000 {
            let now = 1_000_000 + Int64(rng.next() % 1_000_000)
            let local = HLC(wall: now - 500_000 + Int64(rng.next() % 1_000_000),
                            counter: UInt32(rng.next() % 3))
            let remote = HLC(wall: now - 500_000 + Int64(rng.next() % 600_000),
                             counter: UInt32(rng.next() % 3))
            guard let next = local.receiving(remote, now: now) else {
                #expect(remote.wall > now + HLC.maxDrift)
                continue
            }
            #expect(next > local)
            #expect(next > remote)
            #expect(next.wall <= max(now, local.wall, remote.wall) + 1)
        }
    }

    @Test func counterOverflowAdvancesWall() {
        let full = HLC(wall: 10, counter: .max)
        #expect(full.localEvent(now: 5) == HLC(wall: 11, counter: 0))
        #expect(HLC.zero.receiving(full, now: 0) == HLC(wall: 11, counter: 0))
    }

    @Test func timestampOrderIsTotal() {
        let a = DeviceID(bytes: Data(repeating: 1, count: 16))!
        let b = DeviceID(bytes: Data(repeating: 2, count: 16))!
        let h = HLC(wall: 5, counter: 0)
        #expect(Timestamp(hlc: h, device: a) < Timestamp(hlc: h, device: b))
        #expect(Timestamp(hlc: h, device: b) < Timestamp(hlc: h.successor, device: a))
    }
}
