import Foundation
import GraphStore
@testable import GraphSync
import SQLite3
import Synchronization
import Testing

/// Runs SQL on a graph's database through a separate connection, as another
/// program would.
func runSQL(_ directory: URL, _ sql: String, blob: Data? = nil) throws {
    var db: OpaquePointer?
    guard sqlite3_open(directory.appending(path: "graph.sqlite3").path, &db) == SQLITE_OK
    else { throw ObjectStoreError.invalidResponse("open") }
    defer { sqlite3_close(db) }
    sqlite3_busy_timeout(db, 5000)
    var statement: OpaquePointer?
    guard sqlite3_prepare_v2(db, sql, -1, &statement, nil) == SQLITE_OK else {
        throw ObjectStoreError.invalidResponse(String(cString: sqlite3_errmsg(db)))
    }
    defer { sqlite3_finalize(statement) }
    if let blob {
        _ = blob.withUnsafeBytes {
            sqlite3_bind_blob(
                statement, 1, $0.baseAddress, Int32($0.count),
                unsafeBitCast(-1, to: sqlite3_destructor_type.self))
        }
    }
    guard sqlite3_step(statement) == SQLITE_DONE else {
        throw ObjectStoreError.invalidResponse(String(cString: sqlite3_errmsg(db)))
    }
}

func engine(
    _ store: GraphStore, _ remote: any ObjectStore, clock: ManualClock = ManualClock()
) async throws -> SyncEngine {
    SyncEngine(
        store: store, remote: remote, prefix: "graphs",
        lock: try #require(try await EngineLock.tryAcquire(graph: store.directory)), clock: clock)
}

/// The operations of `device`'s segments in the remote.
func uploadedOperations(_ remote: InMemoryObjectStore, _ device: DeviceID) async throws -> Int {
    var count = 0
    for key in await remote.segmentKeys() where key.contains(device.hex) {
        count += try Segment.decode(try #require(await remote.object(key))).operations.count
    }
    return count
}

@Suite struct DiscoveryTests {
    @Test func segmentKeysStartWithTheLastSeq() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        for i in 0..<3 { try await a.store.addNode(nid("n\(i)")) }
        try await a.engine.flush()
        let key = try #require(await remote.segmentKeys().first)
        #expect(key.hasSuffix("/00000000000000000003-00000000000000000001-"
            + key.split(separator: "-").last!))
        let layout = a.engine.layout
        #expect(layout.startAfter(device: a.store.deviceID, seq: 2)
            == layout.devicePrefix(a.store.deviceID) + "00000000000000000002.")
        #expect(layout.parseSegmentKey(key.uppercased()) == nil)
    }

    @Test func overlappingAndMergedSegmentsAreFound() async throws {
        let remote = InMemoryObjectStore()
        let devices = try await makeDevices(2, remote: remote)
        let (a, b) = (devices[0], devices[1])
        for i in 0..<4 {
            try await a.store.addNode(nid("n\(i)"))
            try await a.engine.flush()
        }
        // B has the first two. Then "compaction" replaces the four segments
        // with one holding seq 1-4.
        let keys = await remote.segmentKeys()
        var operations: [Data] = []
        for key in keys {
            operations += try Segment.decode(try #require(await remote.object(key))).operations
        }
        try await b.store.applyRemote(Array(operations.prefix(2)))
        let merged = Segment(
            graph: a.store.graphID, device: a.store.deviceID, seqStart: 1, seqEnd: 4,
            operations: operations)
        let encoded = merged.encoded()
        try await remote.put(a.engine.layout.segmentKey(merged, encoded: encoded), data: encoded)
        for key in keys { try await remote.delete(key) }
        await b.engine.trigger()
        await b.engine.runDueWork()
        #expect(try await b.store.versionVector()[a.store.deviceID] == 4)
        #expect(try await b.store.materializedSnapshot() == a.store.materializedSnapshot())
    }

    @Test func aSegmentThatDisappearsMeansListingAgain() async throws {
        let remote = InMemoryObjectStore()
        let devices = try await makeDevices(2, remote: remote)
        try await devices[0].store.addNode(nid("a"))
        try await devices[0].engine.flush()
        let key = try #require(await remote.segmentKeys().first)
        await remote.inject(.init(.get, keyPrefix: key, error: ObjectStoreError.notFound(key: key)))
        await devices[1].engine.runDueWork()
        #expect(try await devices[1].store.nodeExists(nid("a")))
        #expect(try await devices[1].store.syncText(SyncStateKey.lastError) == nil)
    }

    @Test func deferredSegmentsAreNotFetchedAgain() async throws {
        let remote = InMemoryObjectStore()
        let clock = ManualClock()
        let graph = GraphID.random()
        let fast = try await makeDevices(
            1, remote: remote, clock: clock, time: ManualTime(1_760_000_000_000 + 120_000),
            graph: graph)[0]
        let slow = try await makeDevices(1, remote: remote, clock: clock, graph: graph)[0]
        try await fast.store.addNode(nid("future"))
        try await fast.engine.flush()
        await slow.engine.runDueWork()
        #expect(try await slow.engine.status().deferred.count == 1)
        let gets = await remote.count(.get)
        await slow.engine.trigger()
        await slow.engine.runDueWork()
        #expect(await remote.count(.get) == gets)
    }

    @Test func invalidSegmentsAreRecordedAndSkipped() async throws {
        let remote = InMemoryObjectStore()
        let devices = try await makeDevices(2, remote: remote)
        let (a, b) = (devices[0], devices[1])
        try await a.store.addNode(nid("a"))
        try await a.engine.flush()
        let key = try #require(await remote.segmentKeys().first)
        // The same content under a key naming another range.
        let data = try #require(await remote.object(key))
        let wrong = key.replacingOccurrences(
            of: "/00000000000000000001-00000000000000000001-",
            with: "/00000000000000000002-00000000000000000002-")
        try await remote.put(wrong, data: data)
        await b.engine.runDueWork()
        #expect(try await b.store.nodeExists(nid("a")))
        #expect(try await b.store.notices().contains {
            $0.hasPrefix("invalid segment: ") && $0.contains("does not hold the device and seq range")
        })
        // Reported once, and not fetched again.
        try await b.store.dismissNotices()
        let gets = await remote.count(.get)
        try await a.store.addNode(nid("b"))
        try await a.engine.flush()
        await b.engine.trigger()
        await b.engine.runDueWork()
        #expect(try await b.store.nodeExists(nid("b")))
        #expect(await remote.count(.get) == gets + 1)
        #expect(try await b.store.notices().isEmpty)
    }

    /// A segment whose content does not match its key's hash may have been
    /// damaged in transit: it is not skipped for the run but fetched again
    /// with the download backoff, and the other devices' segments are
    /// applied meanwhile.
    @Test func aContentHashMismatchIsRetriedWithBackoff() async throws {
        let remote = HookedObjectStore()
        let clock = ManualClock()
        let devices = try await makeDevices(2, remote: remote.inner, clock: clock)
        let (a, c) = (devices[0], devices[1])
        try await a.store.addNode(nid("a"))
        try await a.engine.flush()
        try await c.store.addNode(nid("c"))
        try await c.engine.flush()
        let damaged = Mutex(1)
        let aHex = a.store.deviceID.hex
        remote.transformGet.withLock {
            $0 = { key, data in
                guard key.contains(aHex), damaged.withLock({ $0 -= 1; return $0 >= 0 })
                else { return data }
                var copy = data
                copy[copy.count - 1] ^= 0xff
                return copy
            }
        }
        let b = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graphID: a.store.graphID)
        let engineB = try await engine(b, remote, clock: clock)
        await engineB.runDueWork()
        #expect(try await b.nodeExists(nid("c")))
        #expect(try await !b.nodeExists(nid("a")))
        #expect(try await b.syncText(SyncStateKey.lastError)?.contains("content hash") == true)
        #expect(try await engineB.status().notices.isEmpty)
        // Not before the backoff ends.
        await engineB.runDueWork()
        #expect(try await !b.nodeExists(nid("a")))
        clock.advance(by: .seconds(2))
        await engineB.runDueWork()
        #expect(try await b.nodeExists(nid("a")))
        #expect(try await b.syncText(SyncStateKey.lastError) == nil)
    }

    @Test func malformedSegmentKeysAreSkippedAndRecorded() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        let other = DeviceID.random()
        let prefix = a.engine.layout.devicePrefix(other)
        let hash = "-" + String(repeating: "0", count: 32) + ".seg"
        for range in [
            "00000000000000000005-00000000000000000000",
            "00000000000000000003-00000000000000000004",
        ] {
            try await remote.put(prefix + range + hash, data: Data([1, 2, 3]))
        }
        await a.engine.runDueWork()
        #expect(await remote.count(.get) == 0)
        #expect(try await a.store.versionVector()[other] == nil)
        #expect(try await a.store.notices().filter {
            $0.hasPrefix("invalid segment: ") && $0.contains("is not a segment")
        }.count == 2)
        // Reported once.
        try await a.store.dismissNotices()
        await a.engine.trigger()
        await a.engine.runDueWork()
        #expect(try await a.store.notices().isEmpty)
    }

    /// A segment of a format version this reader does not know is fetched
    /// once, and the upgrade notice stays through the format checks.
    @Test func newerFormatSegmentsAreFetchedOnce() async throws {
        let remote = InMemoryObjectStore()
        let clock = ManualClock()
        let a = try await makeDevices(1, remote: remote, clock: clock)[0]
        let other = DeviceID.random()
        let v2 = CBOR.array([
            .unsigned(2), .bytes(a.store.graphID.bytes), .bytes(other.bytes), .unsigned(1),
            .unsigned(1), .array([.bytes(Data([1, 2, 3]))]),
        ]).encoded()
        let key = a.engine.layout.devicePrefix(other) + RemoteLayout.padded(1) + "-"
            + RemoteLayout.padded(1) + "-" + RemoteLayout.contentHash(v2) + ".seg"
        try await remote.put(key, data: v2)
        for _ in 0..<3 {
            await a.engine.trigger()
            await a.engine.runDueWork()
            clock.advance(by: a.engine.policy.formatCheckInterval)
        }
        #expect(await remote.count(.get) == 1)
        #expect(try await a.store.notices().count == 1)
        #expect(try await a.store.notices().first?.hasPrefix("upgrade needed: ") == true)
        #expect(try await a.engine.status().upgradeNeeded?.contains("version 2") == true)
    }

    @Test func newerFormatsAreReported() async throws {
        let remote = InMemoryObjectStore()
        let clock = ManualClock()
        let a = try await makeDevices(1, remote: remote, clock: clock)[0]
        try await remote.put(a.engine.layout.formatsPrefix + "v2/x/1.seg", data: Data())
        await a.engine.runDueWork()
        let status = try await a.engine.status()
        #expect(status.upgradeNeeded?.contains("v2") == true)
        // The notice survives later clean passes...
        await a.engine.trigger()
        await a.engine.runDueWork()
        #expect(try await a.store.syncText(SyncStateKey.lastError) == nil)
        let notices = try await a.store.notices()
        #expect(notices.count == 1)
        #expect(notices.first?.hasPrefix("upgrade needed: ") == true)
        #expect(notices.first?.contains("update this program") == true)
        // ...until the format check no longer finds a newer format.
        try await remote.delete(a.engine.layout.formatsPrefix + "v2/x/1.seg")
        clock.advance(by: a.engine.policy.formatCheckInterval)
        await a.engine.runDueWork()
        #expect(try await a.store.notices().isEmpty)
        #expect(try await a.engine.status().upgradeNeeded == nil)
    }

    @Test func clockOffsetIsRecordedAndWarnedAbout() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        await remote.setSimulatedClockOffset(-45_000)
        await a.engine.runDueWork()
        let status = try await a.engine.status()
        #expect(status.clockOffsetMilliseconds == -45_000)
        #expect(status.clockSkewWarning)
        await remote.setSimulatedClockOffset(-45_500)
        await a.engine.trigger()
        await a.engine.runDueWork()
        // Small changes are not written (each write wakes every client).
        #expect(try await a.engine.status().clockOffsetMilliseconds == -45_000)
    }

    @Test func sharedInvalidSegmentVectors() throws {
        struct Vectors: Decodable {
            struct InvalidSegment: Decodable {
                let name: String
                let cbor: String
                let key: String
            }
            let invalidSegments: [InvalidSegment]
        }
        let vectors = try JSONDecoder().decode(
            Vectors.self, from: Data(contentsOf: SegmentTests.vectorsURL))
        #expect(vectors.invalidSegments.count >= 10)
        let graph = GraphID(hex: "6772617068206964206578616d706c65")!
        let layout = RemoteLayout(prefix: "", graph: graph)
        for v in vectors.invalidSegments {
            let key = layout.root + v.key
            if let name = layout.parseSegmentKey(key) {
                #expect(throws: SegmentError.self, "\(v.name)") {
                    try Segment.validated(Data(hex: v.cbor)!, key: key, name: name, graph: graph)
                }
            } else {
                // Only a key whose own range is impossible is no segment key.
                let range = v.key.split(separator: "/").last!.split(separator: "-")
                let (end, start) = (UInt64(range[0]), UInt64(range[1]))
                #expect(
                    start == 0 || end.flatMap { e in start.map { $0 > e } } == true,
                    "\(v.name): \(v.key) is not a segment key")
            }
        }
    }

    /// Discovery applies nothing from any invalid segment, and records why.
    @Test func sharedInvalidSegmentVectorsThroughDiscovery() async throws {
        struct Vectors: Decodable {
            struct InvalidSegment: Decodable {
                let name: String
                let cbor: String
                let key: String
            }
            let invalidSegments: [InvalidSegment]
        }
        let vectors = try JSONDecoder().decode(
            Vectors.self, from: Data(contentsOf: SegmentTests.vectorsURL))
        let graph = GraphID(hex: "6772617068206964206578616d706c65")!
        for v in vectors.invalidSegments {
            let remote = InMemoryObjectStore()
            let clock = ManualClock()
            let a = try await makeDevices(
                1, remote: remote, clock: clock, graph: graph, prefix: "")[0]
            try await remote.put(a.engine.layout.root + v.key, data: Data(hex: v.cbor)!)
            // A segment that does not match its hash is fetched again first.
            for _ in 0..<SyncEngine.hashMismatchFetches {
                await a.engine.runDueWork()
                clock.advance(by: .seconds(600))
            }
            #expect(try await a.store.versionVector().isEmpty, "\(v.name)")
            // A key ending at seq 0 sorts before every listing's start.
            let listed = !v.key.split(separator: "/").last!.hasPrefix(RemoteLayout.padded(0))
            let notices = try await a.store.notices().filter { $0.hasPrefix("invalid segment: ") }
            #expect(!notices.isEmpty || !listed, "\(v.name)")
            // Each names the object, and says once that it is invalid.
            for notice in notices {
                #expect(notice.contains(v.key), "\(v.name): \(notice)")
                #expect(!notice.lowercased().dropFirst().contains("invalid segment"), "\(notice)")
            }
        }
    }
}

@Suite struct OwnRemoteCheckTests {
    @Test func aCrashAfterUploadingAdvancesUploadedSeq() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.addNode(nid("a"))
        // The segment is stored but the response is lost; the process ends.
        await remote.inject(.init(.put, keyPrefix: "graphs/", afterApplying: true))
        await #expect(throws: (any Error).self) { try await a.engine.flush() }
        #expect(try await a.store.uploadedSeq() == 0)
        let puts = await remote.count(.put)
        await a.engine.simulateExit()
        let restarted = try await engine(a.store, remote)
        try await restarted.flush()
        #expect(try await a.store.uploadedSeq() == 1)
        #expect(await remote.count(.put) == puts)
        #expect(try await a.store.count(ownOperationsOf: a.store) == 0)
        #expect(try await a.store.syncText(SyncStateKey.uploadedKey)
            == remote.segmentKeys().first)
    }

    /// At a normal start (nothing pending, the remote as it was left) the
    /// check fetches no segment, since the one ending at `uploaded_seq` is
    /// the one this engine uploaded and recorded, and lists only from
    /// `uploaded_seq` on, however many segments the device has.
    @Test func aNormalStartFetchesNoSegment() async throws {
        let remote = InMemoryObjectStore(pageSize: 10)
        let a = try await makeDevices(1, remote: remote)[0]
        for i in 0..<35 {
            try await a.store.addNode(nid("n\(i)"))
            try await a.engine.flush()
        }
        #expect(await remote.segmentKeys().count == 35)
        await a.engine.simulateExit()
        let (gets, lists) = (await remote.count(.get), await remote.count(.list))
        let restarted = try await engine(a.store, remote)
        try await restarted.flush()
        #expect(await remote.count(.get) == gets)
        // One page for the check; discovery lists devices, looks for a
        // copy above the last own seq and lists the formats.
        #expect(await remote.count(.list) == lists + 4)
        #expect(try await a.store.uploadedSeq() == 35)
    }

    /// A copy of `store`'s directory whose copy marker matches it (as if the
    /// copy kept its inode, which the marker cannot see), not opened yet.
    func missedCopy(of store: GraphStore) throws -> URL {
        let copyDir = temporaryGraphDirectory("copy")
        try FileManager.default.createDirectory(
            at: copyDir.deletingLastPathComponent(), withIntermediateDirectories: true)
        try FileManager.default.copyItem(at: store.directory, to: copyDir)
        try? FileManager.default.removeItem(at: copyDir.appending(path: "sync.lock"))
        let inode = try FileManager.default.attributesOfItem(
            atPath: copyDir.appending(path: "graph.sqlite3").path)[.systemFileNumber] as! UInt64
        var marker = try MachineIdentity.current()
        for shift in stride(from: 56, through: 0, by: -8) {
            marker.append(UInt8(truncatingIfNeeded: inode >> UInt64(shift)))
        }
        try runSQL(copyDir, "UPDATE meta SET value = ? WHERE key = 'copy_marker'", blob: marker)
        return copyDir
    }

    @Test func aCopyTheMarkerMissedTakesANewIdentity() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.insertEdge(edge("a", "l", "b"))
        try await a.engine.flush()
        try await a.store.addNode(nid("pending"))
        let copyDir = try missedCopy(of: a.store)
        let time = ManualTime()
        let copy = try await GraphStore.open(at: copyDir, options: .init(now: { time.now }))
        #expect(copy.deviceID == a.store.deviceID)

        // The original uploads the pending seq 2 that the copy has too; then
        // both write their own seq 3 and the original uploads first.
        try await a.engine.flush()
        try await a.store.addNode(nid("original"))
        try await a.engine.flush()
        try await copy.addNode(nid("copy"))
        let copyEngine = try await engine(copy, remote)
        try await copyEngine.flush()
        #expect(copy.deviceID != a.store.deviceID)
        await copyEngine.trigger()
        await copyEngine.runDueWork()
        #expect(try await copyEngine.status().notices.contains {
            $0.hasPrefix("copy detected: ") && $0.contains("is a copy")
        })
        // Seq 2 matched the remote, so only seq 3 is the copy's own.
        #expect(try await uploadedOperations(remote, copy.deviceID) == 1)
        #expect(try await copy.versionVector()[a.store.deviceID] == 3)
        await copyEngine.trigger()
        await copyEngine.runDueWork()
        await a.engine.trigger()
        await a.engine.runDueWork()
        #expect(try await copy.materializedSnapshot() == a.store.materializedSnapshot())
        for n in ["a", "b", "pending", "original", "copy"] {
            #expect(try await copy.nodeExists(nid(n)), "\(n)")
        }
    }

    /// The engine checks its own segments when it starts even with nothing
    /// pending, so a copy never applies the original's operations as its
    /// own.
    @Test func aCopyWithNothingPendingNeverAdoptsTheOriginalsOperations() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.addNode(nid("first"))
        try await a.engine.flush()
        let copyDir = try missedCopy(of: a.store)
        try await a.store.addNode(nid("second"))
        try await a.engine.flush()

        let time = ManualTime()
        let copy = try await GraphStore.open(at: copyDir, options: .init(now: { time.now }))
        let copyEngine = try await engine(copy, remote)
        await copyEngine.runDueWork()
        #expect(copy.deviceID != a.store.deviceID)
        #expect(try await copy.lastOwnSeq() == 0)
        #expect(try await copy.versionVector()[a.store.deviceID] == 2)
        #expect(try await copy.nodeExists(nid("second")))

        try await copy.addNode(nid("copy"))
        try await copyEngine.flush()
        #expect(try await copyEngine.status().pendingOperations == 0)
        await a.engine.trigger()
        await a.engine.runDueWork()
        #expect(try await copy.materializedSnapshot() == a.store.materializedSnapshot())
        try await copy.addNode(nid("later"))
        try await copyEngine.flush()
        #expect(try await copy.lastOwnSeq() == 2)
    }

    /// Discovery and upload wait until the check has succeeded once: a copy
    /// whose first check fails does not download the original's removal of
    /// a tag that its own pending add also has.
    @Test func discoveryWaitsForTheOwnRemoteCheck() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.addNode(nid("base"))
        try await a.engine.flush()
        let copyDir = try missedCopy(of: a.store)
        let time = ManualTime()
        let copy = try await GraphStore.open(at: copyDir, options: .init(now: { time.now }))
        try await copy.addNode(nid("y"))  // seq 2, tag (device, 2, 0)
        try await a.store.addNode(nid("x"))  // seq 2, the same tag
        try await a.store.write { tx in _ = try tx.removeNodeTags(nid("x")) }
        try await a.engine.flush()

        let clock = ManualClock()
        let copyEngine = try await engine(copy, remote, clock: clock)
        await remote.inject(.init(.list, keyPrefix: copyEngine.layout.devicePrefix(copy.deviceID)))
        let gets = await remote.count(.get)
        await copyEngine.runDueWork()
        #expect(await remote.count(.get) == gets)
        #expect(copy.deviceID == a.store.deviceID)
        #expect(try await copy.nodeExists(nid("y")))
        // Retried with backoff, not at once.
        let deadline = try #require(await copyEngine.nextDeadline())
        #expect(deadline > clock.now)
        clock.advance(by: deadline - clock.now)
        await copyEngine.runDueWork()
        try await copyEngine.flush()
        #expect(copy.deviceID != a.store.deviceID)
        #expect(try await copy.nodeExists(nid("y")))
        #expect(try await !copy.nodeExists(nid("x")))

        let fresh = try await makeDevices(1, remote: remote, graph: a.store.graphID)[0]
        await fresh.engine.runDueWork()
        #expect(try await fresh.store.nodes() == copy.nodes())
    }

    /// A copy found later by discovery (the original uploads after the copy's
    /// engine started) takes a new identity before anything is applied.
    @Test func discoveryFindsACopyLater() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.addNode(nid("base"))
        try await a.engine.flush()
        let copyDir = try missedCopy(of: a.store)
        let time = ManualTime()
        let copy = try await GraphStore.open(at: copyDir, options: .init(now: { time.now }))
        let copyEngine = try await engine(copy, remote)
        await copyEngine.runDueWork()
        #expect(copy.deviceID == a.store.deviceID)

        try await a.store.addNode(nid("theirs"))  // seq 2
        try await a.store.addNode(nid("more"))  // seq 3
        try await a.engine.flush()
        await copyEngine.trigger()
        await copyEngine.runDueWork()
        #expect(copy.deviceID != a.store.deviceID)
        #expect(try await copy.versionVector()[a.store.deviceID] == 3)
        #expect(try await copy.lastOwnSeq() == 0)
        try await copy.addNode(nid("mine"))
        try await copyEngine.flush()
        await a.engine.trigger()
        await a.engine.runDueWork()
        #expect(try await copy.materializedSnapshot() == a.store.materializedSnapshot())
        for n in ["base", "mine", "theirs", "more"] {
            #expect(try await copy.nodeExists(nid(n)), "\(n)")
        }
    }

    /// A fetch of an own segment damaged in transit while discovery looks
    /// for a copy fails the discovery before anything of another device
    /// applies: otherwise another device's removal of the original's tag
    /// would kill the copy's pending add, which has the same tag until the
    /// copy takes its new identity.
    @Test func aDamagedOwnFetchFailsDiscoveryFirst() async throws {
        let remote = HookedObjectStore()
        let clock = ManualClock()
        let a = try await makeDevices(1, remote: remote.inner, clock: clock)[0]
        let original = a.store.deviceID
        try await a.store.addNode(nid("base"))
        try await a.engine.flush()
        let copyDir = try missedCopy(of: a.store)
        let time = ManualTime()
        let copy = try await GraphStore.open(at: copyDir, options: .init(now: { time.now }))
        try await copy.addNode(nid("y"))  // seq 2, tag (original, 2, 0)
        let copyEngine = try await engine(copy, remote, clock: clock)
        await copyEngine.runDueWork()  // the check passes: nothing above seq 1
        #expect(copy.deviceID == original)

        // The original writes seq 2 (the same tag) and 3; another device
        // removes the original's node, listing that tag.
        try await a.store.addNode(nid("x"))
        try await a.store.addNode(nid("z"))
        try await a.engine.flush()
        let c = try await makeDevices(
            1, remote: remote.inner, clock: clock, graph: a.store.graphID)[0]
        await c.engine.runDueWork()
        try await c.store.write { tx in _ = try tx.removeNodeTags(nid("x")) }
        try await c.engine.flush()

        // The first fetch of the original's segment is damaged in transit.
        let damaged = Mutex(1)
        let hex = original.hex
        remote.transformGet.withLock {
            $0 = { key, data in
                guard key.contains(hex), damaged.withLock({ $0 -= 1; return $0 >= 0 })
                else { return data }
                var copy = data
                copy[copy.count - 1] ^= 0xff
                return copy
            }
        }
        await copyEngine.trigger()
        await copyEngine.runDueWork()
        #expect(copy.deviceID == original)
        #expect(try await copy.versionVector()[c.store.deviceID] == nil)
        #expect(try await copy.nodeExists(nid("y")))
        // Retried with the download backoff: now the copy is found first.
        clock.advance(by: .seconds(2))
        await copyEngine.runDueWork()
        #expect(copy.deviceID != original)
        #expect(try await copy.versionVector()[c.store.deviceID] == 1)
        #expect(try await copy.nodeExists(nid("y")))
        #expect(try await !copy.nodeExists(nid("x")))
        try await copyEngine.flush()
        for device in [a, c] {
            await device.engine.trigger()
            await device.engine.runDueWork()
            #expect(try await device.store.materializedSnapshot()
                == copy.materializedSnapshot())
        }
    }

    /// A fetch damaged in transit during the own-remote check fails the
    /// check, which is retried with its backoff; the second fetch heals it
    /// (a crash between uploading and recording, here), with no notice.
    @Test func anOwnCheckMismatchHealsOnTheSecondFetch() async throws {
        let remote = HookedObjectStore()
        let clock = ManualClock()
        let a = try await makeDevices(1, remote: remote.inner, clock: clock)[0]
        try await a.store.addNode(nid("a"))
        // The segment is stored but the response is lost; the process ends.
        await remote.inner.inject(.init(.put, keyPrefix: "graphs/", afterApplying: true))
        await #expect(throws: (any Error).self) { try await a.engine.flush() }
        await a.engine.simulateExit()
        let puts = await remote.inner.count(.put)
        let damaged = Mutex(1)
        remote.transformGet.withLock {
            $0 = { key, data in
                guard key.hasSuffix(".seg"), damaged.withLock({ $0 -= 1; return $0 >= 0 })
                else { return data }
                var copy = data
                copy[copy.count - 1] ^= 0xff
                return copy
            }
        }
        let restarted = try await engine(a.store, remote, clock: clock)
        await restarted.runDueWork()
        #expect(try await a.store.uploadedSeq() == 0)
        #expect(try await a.store.syncText(SyncStateKey.lastError)?.contains("content hash")
            == true)
        clock.advance(by: .seconds(2))
        await restarted.runDueWork()
        #expect(try await a.store.uploadedSeq() == 1)
        #expect(await remote.inner.count(.put) == puts)
        #expect(try await a.store.notices().isEmpty)
        #expect(try await a.store.syncText(SyncStateKey.lastError) == nil)
    }

    /// Another program takes a new identity while a segment is being
    /// uploaded: the upload records nothing for the new id (whose seqs name
    /// other operations), and the renumbered operations are uploaded too.
    @Test func aNewIdentityDuringAnUploadRecordsNothing() async throws {
        let remote = HookedObjectStore()
        let store = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced,
            options: .init(machineID: { Data(repeating: 0xaa, count: 16) }))
        let a = try await engine(store, remote)
        try await a.flush()
        let old = store.deviceID
        for (s, o) in [("a", "b"), ("b", "c"), ("c", "d")] {
            try await store.insertEdge(edge(s, "l", o))
        }
        remote.afterPut.withLock {
            $0 = { key in
                guard key.hasSuffix(".seg") else { return }
                remote.afterPut.withLock { $0 = nil }
                // A program whose copy marker differs opens the graph.
                _ = try await GraphStore.open(
                    at: store.directory,
                    options: .init(machineID: { Data(repeating: 0xbb, count: 16) }))
            }
        }
        try await a.flush()
        let new = try await store.refreshedDeviceID()
        #expect(new != old)
        // Each id's segment holds its three operations.
        #expect(try await uploadedOperations(remote.inner, old) == 3)
        #expect(try await uploadedOperations(remote.inner, new) == 3)
        #expect(try await store.uploadedSeq() == 3)

        try await store.insertEdge(edge("d", "l", "e"))
        try await store.removeEdge(edge("a", "l", "b"))
        try await a.flush()
        #expect(try await a.status().pendingOperations == 0)
        await a.trigger()
        await a.runDueWork()
        let other = try await makeDevices(
            1, remote: remote.inner, time: ManualTime(GraphStore.Options.systemNow()),
            graph: store.graphID)[0]
        await other.engine.runDueWork()
        #expect(try await other.store.deferredSummary().count == 0)
        #expect(try await other.store.edges() == store.edges())
        #expect(try await other.store.materializedSnapshot() == store.materializedSnapshot())
    }

    /// The same during the own-remote check: a segment that matches the
    /// operations of the old id records nothing under the new one.
    @Test func aNewIdentityDuringTheOwnRemoteCheckRecordsNothing() async throws {
        let remote = HookedObjectStore()
        let store = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced,
            options: .init(machineID: { Data(repeating: 0xaa, count: 16) }))
        let a = try await engine(store, remote)
        // Two segments (seq 1, then seq 1-2) are stored but their responses
        // are lost; the process ends.
        for n in ["a", "b"] {
            try await store.addNode(nid(n))
            await remote.inner.inject(.init(.put, keyPrefix: "graphs/", afterApplying: true))
            await #expect(throws: (any Error).self) { try await a.flush() }
        }
        await a.simulateExit()
        // The check confirms seq 1 from the first segment; while it fetches
        // the second, another program takes a new identity.
        let gets = Mutex(0)
        remote.beforeGet.withLock {
            $0 = { key in
                guard key.hasSuffix(".seg"), gets.withLock({ $0 += 1; return $0 }) == 2
                else { return }
                _ = try await GraphStore.open(
                    at: store.directory,
                    options: .init(machineID: { Data(repeating: 0xbb, count: 16) }))
            }
        }
        let old = store.deviceID
        let restarted = try await engine(store, remote)
        try await restarted.flush()
        #expect(store.deviceID != old)
        #expect(try await uploadedOperations(remote.inner, store.deviceID) == 2)
        #expect(try await store.uploadedSeq() == 2)
    }

    /// The same while the check lists the remote and finds nothing to
    /// compare: the check verifies the identity before it passes, and the
    /// upload before it starts, so the operations of the new id are
    /// uploaded at once, with no missing-operation failure.
    @Test func aNewIdentityWhileTheCheckListsIsNoticed() async throws {
        let remote = HookedObjectStore()
        let store = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced,
            options: .init(machineID: { Data(repeating: 0xaa, count: 16) }))
        try await store.insertEdge(edge("a", "l", "b"))
        let old = store.deviceID
        remote.beforeList.withLock {
            $0 = { prefix in
                guard prefix.contains(old.hex) else { return }
                remote.beforeList.withLock { $0 = nil }
                _ = try await GraphStore.open(
                    at: store.directory,
                    options: .init(machineID: { Data(repeating: 0xbb, count: 16) }))
            }
        }
        let a = try await engine(store, remote)
        try await a.flush()
        #expect(store.deviceID != old)
        #expect(try await a.status().pendingOperations == 0)
        #expect(try await uploadedOperations(remote.inner, store.deviceID) == 1)
        #expect(try await uploadedOperations(remote.inner, old) == 0)
    }

    /// A cut recorded under an old identity (above the new id's last seq)
    /// heals: it counts for nothing, and a fresh cut is recorded (durable)
    /// before anything is uploaded.
    @Test func aStaleCutHeals() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.addNode(nid("a"))
        try await a.engine.flush()
        try runSQL(
            a.store.directory,
            "INSERT OR REPLACE INTO sync_state (key, value) VALUES ('cut_seq', 10)")
        try await a.store.addNode(nid("b"))
        try await a.engine.flush()
        #expect(try await a.store.cutSeq() == 2)
        #expect(try await a.store.uploadedSeq() == 2)
        #expect(try await a.store.syncText(SyncStateKey.lastError) == nil)
    }

    /// Recording a cut checks the identity in its transaction: a cut of the
    /// old id's operations is not recorded under a new one.
    @Test func aCutIsRecordedOnlyUnderItsIdentity() async throws {
        let store = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced,
            options: .init(machineID: { Data(repeating: 0xaa, count: 16) }))
        try await store.addNode(nid("a"))
        let old = store.deviceID
        _ = try await GraphStore.open(
            at: store.directory, options: .init(machineID: { Data(repeating: 0xbb, count: 16) }))
        await #expect(throws: GraphStoreError.self) {
            try await store.recordCut(1, device: old)
        }
        #expect(try await store.cutSeq() == 0)
        try await store.recordCut(1, device: store.refreshedDeviceID())
        #expect(try await store.cutSeq() == 1)
    }

    /// An object under the own prefix that is not a valid segment cannot be
    /// one of this device's uploads (keys are content-hashed): it is
    /// skipped with a notice, and fetched only as often as a segment
    /// damaged in transit would be (it does not match its hash).
    @Test func aCorruptOwnObjectIsSkipped() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        let junk = a.engine.layout.devicePrefix(a.store.deviceID)
            + "00000000000000000005-00000000000000000005-"
            + String(repeating: "0", count: 32) + ".seg"
        try await remote.put(junk, data: Data("not a segment".utf8))
        try await a.store.addNode(nid("a"))
        await #expect(throws: SegmentError.self) { try await a.engine.flush() }
        #expect(try await a.store.uploadedSeq() == 0)
        try await a.engine.flush()
        #expect(try await a.store.uploadedSeq() == 1)
        // Naming the key once.
        #expect(try await a.engine.status().notices.contains {
            $0.hasPrefix("invalid segment: ") && $0.components(separatedBy: junk).count == 2
        })
        for _ in 0..<3 {
            await a.engine.trigger()
            await a.engine.runDueWork()
        }
        try await a.store.addNode(nid("b"))
        try await a.engine.flush()
        #expect(try await a.store.uploadedSeq() == 2)
        #expect(await remote.count(.get) == SyncEngine.hashMismatchFetches)
        #expect(try await a.store.syncText(SyncStateKey.lastError) == nil)

        // The engine restarts against a remote that lost this device's
        // segments and holds only the junk above uploaded_seq: the junk
        // does not hide that the remote is behind.
        await a.engine.simulateExit()
        let lost = InMemoryObjectStore()
        try await lost.put(junk, data: Data("not a segment".utf8))
        let restarted = try await engine(a.store, lost)
        try await a.store.addNode(nid("c"))
        await #expect(throws: SegmentError.self) { try await restarted.flush() }
        await #expect(throws: SyncEngineError.remoteBehind(remoteLastSeq: 0, uploadedSeq: 2)) {
            try await restarted.flush()
        }
        #expect(await lost.segmentKeys() == [junk])
        #expect(try await restarted.status().stopped != nil)
    }

    /// An own segment above `uploaded_seq` in a format this version does
    /// not know was written by a newer program holding this device id (a
    /// copy, most likely): the engine takes a new identity rather than
    /// upload a second operation under the same seq.
    @Test func aNewerFormatOwnSegmentMeansANewIdentity() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.addNode(nid("a"))
        try await a.engine.flush()
        // The other copy, on a newer version, uploaded its seq 2 in format 2.
        let device = a.store.deviceID
        let op = GraphOperation(
            device: device, seq: 2, hlc: HLC(wall: 1_760_000_000_000, counter: 5),
            actions: [.addNode(nid("copy"))]
        ).encoded()
        let v2 = CBOR.array([
            .unsigned(2), .bytes(a.store.graphID.bytes), .bytes(device.bytes), .unsigned(2),
            .unsigned(2), .array([.bytes(op)]),
        ]).encoded()
        let key = a.engine.layout.devicePrefix(device) + RemoteLayout.padded(2) + "-"
            + RemoteLayout.padded(2) + "-" + RemoteLayout.contentHash(v2) + ".seg"
        try await remote.put(key, data: v2)
        await a.engine.simulateExit()
        let restarted = try await engine(a.store, remote)
        try await a.store.addNode(nid("mine"))
        try await restarted.flush()
        #expect(a.store.deviceID != device)
        #expect(await remote.segmentKeys().filter { $0.contains(device.hex) }.count == 2)
        #expect(try await uploadedOperations(remote, a.store.deviceID) == 1)
        await restarted.trigger()
        await restarted.runDueWork()
        let notices = try await a.store.notices()
        #expect(notices.contains { $0.hasPrefix("copy detected: ") })
        #expect(notices.contains { $0.hasPrefix("upgrade needed: ") })
        #expect(!notices.contains { $0.hasPrefix("invalid segment: ") })
    }

    /// A segment of a format this version does not know that ends at
    /// `uploaded_seq` (a newer program holding this device id rewrote it,
    /// say) is a segment all the same: the remote is not behind, and the
    /// engine goes on uploading under the same id.
    @Test func aNewerFormatSegmentEndingAtUploadedSeqHoldsTheUploads() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.addNode(nid("a"))
        try await a.store.addNode(nid("b"))
        try await a.engine.flush()
        #expect(try await a.store.uploadedSeq() == 2)
        await a.engine.simulateExit()
        let device = a.store.deviceID
        let original = try #require(await remote.segmentKeys().first)
        let operations = try Segment.decode(try #require(await remote.object(original)))
            .operations
        let v2 = CBOR.array([
            .unsigned(2), .bytes(a.store.graphID.bytes), .bytes(device.bytes), .unsigned(1),
            .unsigned(2), .array(operations.map { .bytes($0) }),
        ]).encoded()
        try await remote.delete(original)
        try await remote.put(
            a.engine.layout.devicePrefix(device) + RemoteLayout.padded(2) + "-"
                + RemoteLayout.padded(1) + "-" + RemoteLayout.contentHash(v2) + ".seg",
            data: v2)
        let restarted = try await engine(a.store, remote)
        try await a.store.addNode(nid("c"))
        try await restarted.flush()
        #expect(try await a.store.uploadedSeq() == 3)
        #expect(a.store.deviceID == device)
        #expect(try await restarted.status().stopped == nil)
    }

    /// Junk under a key that ends exactly at `uploaded_seq` does not hide
    /// a remote that lost this device's segments either: the remote must
    /// hold a valid segment ending there.
    @Test func junkEndingAtUploadedSeqDoesNotHideALostRemote() async throws {
        let a = try await makeDevices(1, remote: InMemoryObjectStore())[0]
        try await a.store.addNode(nid("a"))
        try await a.store.addNode(nid("b"))
        try await a.engine.flush()
        #expect(try await a.store.uploadedSeq() == 2)
        await a.engine.simulateExit()
        let lost = InMemoryObjectStore()
        let junk = a.engine.layout.devicePrefix(a.store.deviceID)
            + "00000000000000000002-00000000000000000002-"
            + String(repeating: "0", count: 32) + ".seg"
        try await lost.put(junk, data: Data("not a segment".utf8))
        let restarted = try await engine(a.store, lost)
        // Fetched twice, since the first mismatch may be damage in transit.
        await #expect(throws: SegmentError.self) { try await restarted.flush() }
        await #expect(throws: SyncEngineError.remoteBehind(remoteLastSeq: 0, uploadedSeq: 2)) {
            try await restarted.flush()
        }
        #expect(await lost.keys == [junk])
        #expect(try await a.store.notices().contains {
            $0.hasPrefix("invalid segment: ") && $0.contains(junk)
        })
    }

    /// A remote found behind by discovery (whose look for a copy runs the
    /// check again) stops syncing too: nothing is uploaded above the gap.
    @Test func aRemoteFoundBehindByDiscoveryStopsSyncing() async throws {
        let remote = InMemoryObjectStore()
        let clock = ManualClock()
        let a = try await makeDevices(1, remote: remote, clock: clock)[0]
        try await a.store.addNode(nid("a"))
        try await a.store.addNode(nid("b"))
        try await a.engine.flush()
        await a.engine.runDueWork()
        #expect(try await a.store.uploadedSeq() == 2)
        // The remote loses this device's segments, and junk appears above
        // them, which discovery takes for a copy's.
        for key in await remote.segmentKeys() { try await remote.delete(key) }
        let junk = a.engine.layout.devicePrefix(a.store.deviceID)
            + "00000000000000000005-00000000000000000005-"
            + String(repeating: "0", count: 32) + ".seg"
        try await remote.put(junk, data: Data("not a segment".utf8))
        // Fetched twice, since the first mismatch may be damage in transit.
        for _ in 0..<2 {
            clock.advance(by: .seconds(600))
            await a.engine.trigger()
            await a.engine.runDueWork()
        }
        #expect(try await a.engine.status().stopped?.contains("re-seed") == true)
        try await a.store.addNode(nid("c"))
        await #expect(throws: SyncEngineError.remoteBehind(remoteLastSeq: 0, uploadedSeq: 2)) {
            try await a.engine.flush()
        }
        #expect(await remote.keys == [junk])
        #expect(await a.engine.nextDeadline() == nil)
    }

    @Test func aRemoteThatLostOperationsStopsSyncing() async throws {
        let oldRemote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: oldRemote)[0]
        try await a.store.addNode(nid("a"))
        try await a.engine.flush()
        try await a.store.addNode(nid("b"))
        // The engine restarts against an empty remote.
        let empty = InMemoryObjectStore()
        await a.engine.simulateExit()
        let restarted = try await engine(a.store, empty)
        await #expect(throws: SyncEngineError.remoteBehind(remoteLastSeq: 0, uploadedSeq: 1)) {
            try await restarted.flush()
        }
        #expect(await empty.keys.isEmpty)
        let status = try await restarted.status()
        #expect(status.stopped?.contains("re-seed") == true)
        await restarted.runDueWork()
        #expect(await empty.keys.isEmpty)
        #expect(await restarted.nextDeadline() == nil)
    }
}

@Suite struct StatusTests {
    /// Status only reads: a want whose blob is here stays for the engine's
    /// next pass to drop.
    @Test func statusNeverWrites() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        let content = Data("here".utf8)
        try a.store.blobs.write(content)
        let missing = BlobHash(of: Data("missing".utf8))
        try await a.store.want(BlobHash(of: content))
        try await a.store.want(missing)
        #expect(try await a.engine.status().missingBlobs == 1)
        #expect(try await a.store.blobWant(BlobHash(of: content)) != nil)
    }

    @Test func statusSurvivesADamagedSyncState() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try runSQL(
            a.store.directory,
            "INSERT OR REPLACE INTO sync_state (key, value) VALUES ('uploaded_seq', 7)")
        try runSQL(a.store.directory, "UPDATE meta SET value = 0 WHERE key = 'next_seq'")
        #expect(try await a.engine.status().pendingOperations == 0)
        #expect(try await a.store.lastOwnSeq() == 0)
    }
}

@Suite struct UploadValidityTests {
    @Test func cutsAreRecordedBeforeUploading() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.addNode(nid("a"))
        await remote.inject(.init(.put))
        await #expect(throws: (any Error).self) { try await a.engine.flush() }
        #expect(try await a.store.cutSeq() == 1)
        #expect(try await a.store.uploadedSeq() == 0)
    }

    /// Record a later cut after the first PUT lands but before it returns.
    /// The engine can acknowledge only the bytes it actually sent.
    @Test func anUploadAcknowledgesOnlyWhatItSent() async throws {
        let remote = HookedObjectStore()
        let store = try await GraphStore.create(at: temporaryGraphDirectory(), mode: .synced)
        let a = try await engine(store, remote)
        let device = store.deviceID
        try await store.addNode(nid("a"))

        remote.afterPut.withLock {
            $0 = { key in
                guard key.hasSuffix(".seg") else { return }
                let uploaded = try await store.uploadedSeq()
                if try await store.lastOwnSeq() == 1 {
                    #expect(uploaded == 0)
                    try await store.addNode(nid("b"))
                    try await store.recordCut(2, device: device)
                } else {
                    #expect(uploaded == 1)
                }
            }
        }

        func coverage() async throws -> [ClosedRange<UInt64>] {
            var ranges: [ClosedRange<UInt64>] = []
            for key in await remote.inner.segmentKeys() {
                let name = try #require(a.layout.parseSegmentKey(key))
                let segment = try Segment.validated(
                    try #require(await remote.inner.object(key)), key: key, name: name,
                    graph: store.graphID)
                #expect(segment.device == device)
                ranges.append(segment.seqStart...segment.seqEnd)
            }
            return ranges
        }

        try await a.flush()
        #expect(try await store.cutSeq() == 2)
        #expect(try await store.lastOwnSeq() == 2)
        // The prototype handles one cut per pass. Even if a pass later
        // drains several cuts, the second PUT must still happen.
        if await remote.inner.count(.put) == 1 {
            #expect(try await coverage() == [1...1])
            #expect(try await store.uploadedSeq() == 1)
            #expect(try await store.syncText(SyncStateKey.uploadedKey)
                == remote.inner.segmentKeys().first)
            #expect(try await store.operations(device: device, after: 0).map(\.id.seq) == [2])
            #expect(try await a.status().pendingOperations == 1)
        }

        try await a.flush()
        #expect(try await coverage() == [1...1, 2...2])
        #expect(await remote.inner.count(.put) == 2)
        #expect(try await store.uploadedSeq() == 2)
        #expect(try await store.operations(device: device, after: 0).isEmpty)
        #expect(try await a.status().pendingOperations == 0)
    }

    @Test func invalidOwnOperationsAreNotUploaded() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.addNode(nid("a"))
        // A writer (another implementation) stored a node that is not a NID.
        let bad = CBOR.map([
            0: .unsigned(1), 1: .bytes(a.store.deviceID.bytes), 2: .unsigned(1),
            3: .unsigned(5), 4: .unsigned(0), 5: .array([.map([0: .unsigned(3), 1: .text("a")])]),
        ]).encoded()
        try runSQL(a.store.directory, "UPDATE op SET bytes = ?", blob: bad)
        await #expect(throws: SyncEngineError.self) { try await a.engine.flush() }
        #expect(await remote.segmentKeys().isEmpty)
        #expect(try await a.engine.status().lastError?.contains("is invalid") == true)
    }

    @Test func aBlobLostBeforeUploadDoesNotBlockTheSegment() async throws {
        let remote = InMemoryObjectStore()
        let devices = try await makeDevices(2, remote: remote)
        let (a, b) = (devices[0], devices[1])
        try await a.store.setData(Data("lost".utf8), for: nid("n"))
        let ref = try #require(try await a.store.data(of: nid("n")))
        try FileManager.default.removeItem(at: a.store.blobs.url(for: ref.hash))
        try await a.store.addNode(nid("after"))
        try await a.engine.flush()
        #expect(await remote.segmentKeys().count == 1)
        #expect(await remote.blobKeys().isEmpty)
        await a.engine.trigger()
        await a.engine.runDueWorkAndBlobTransfers()
        let notices = try await a.engine.status().notices
        #expect(notices.count == 1)
        #expect(notices.first?.hasPrefix("data lost before upload: ") == true)
        await b.engine.runDueWorkAndBlobTransfers()
        #expect(try await b.store.nodeExists(nid("after")))
        try await b.store.want(ref.hash)
        await b.engine.runDueWorkAndBlobTransfers()
        let want = try #require(try await b.store.blobWant(ref.hash))
        #expect(want.error?.contains("lost before") == true)
    }

    /// Only absence or a hash mismatch means a blob was lost: a blob that
    /// can't be read for another reason fails the upload, which is retried,
    /// with a notice that names the file and the error.
    @Test func anUnreadableBlobFailsTheUpload() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.setData(Data("unreadable".utf8), for: nid("n"))
        let ref = try #require(try await a.store.data(of: nid("n")))
        let path = a.store.blobs.url(for: ref.hash).path
        #expect(chmod(path, 0) == 0)
        for _ in 0..<2 {
            await #expect(throws: GraphStoreError.self) { try await a.engine.flush() }
        }
        #expect(await remote.segmentKeys().isEmpty)
        let notices = try await a.engine.status().notices
        #expect(notices.count == 1)
        #expect(notices.first?.hasPrefix("upload blocked: ") == true)
        #expect(notices.first?.contains(path) == true)
        #expect(notices.first?.contains("errno \(EACCES)") == true)
        #expect(chmod(path, 0o644) == 0)
        try await a.engine.flush()
        #expect(await remote.segmentKeys().count == 1)
        #expect(await remote.blobKeys().count == 1)
    }

    @Test func damagedBlobsAreNotUploaded() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.setData(Data("good".utf8), for: nid("n"))
        let ref = try #require(try await a.store.data(of: nid("n")))
        try Data("bad".utf8).write(to: a.store.blobs.url(for: ref.hash))
        try await a.engine.flush()
        // The damaged file counts as absent: the blob is not uploaded, the
        // segment is, and the loss is reported until dismissed.
        #expect(await remote.blobKeys().isEmpty)
        #expect(try await uploadedOperations(remote, a.store.deviceID) == 1)
        await a.engine.trigger()
        await a.engine.runDueWork()
        let notices = try await a.store.notices()
        #expect(notices.count == 1)
        #expect(notices.first?.contains(ref.hash.hex) == true)
        #expect(notices.first?.hasPrefix("data lost before upload: ") == true)
        #expect(notices.first?.contains("damaged") == true)
        #expect(notices.first?.contains("neither on this device") == false)
    }

    @Test func damagedBlobsAreDownloadedAgain() async throws {
        let remote = InMemoryObjectStore()
        let time = ManualTime()
        let devices = try await makeDevices(2, remote: remote, time: time)
        let (a, b) = (devices[0], devices[1])
        let content = Data("good".utf8)
        try await a.store.setData(content, for: nid("n"))
        try await a.engine.flush()
        await b.engine.runDueWorkAndBlobTransfers()
        let ref = try #require(try await b.store.data(of: nid("n")))
        // A damaged file where the blob belongs, wanted plain and pinned.
        let url = b.store.blobs.url(for: ref.hash)
        for pinned in [false, true] {
            try FileManager.default.createDirectory(
                at: url.deletingLastPathComponent(), withIntermediateDirectories: true)
            try Data("bad".utf8).write(to: url)
            try await b.store.want(ref.hash, pinned: pinned)
            await b.engine.runDueWorkAndBlobTransfers()
            #expect(try Data(contentsOf: url) == content, "pinned: \(pinned)")
        }
        // A pinned blob recorded present is not hashed again at every pass,
        // but wanting it again verifies it.
        #expect(try await b.store.blobWant(ref.hash)?.presentAt != nil)
        try Data("bad".utf8).write(to: url)
        let gets = await remote.count(.get)
        await b.engine.runDueWorkAndBlobTransfers()
        #expect(await remote.count(.get) == gets)
        time.advance(by: 1)
        try await b.store.want(ref.hash, pinned: true)
        await b.engine.runDueWorkAndBlobTransfers()
        #expect(try Data(contentsOf: url) == content)
    }
}

@Suite struct BlobRetryTests {
    @Test func failedWantsAreRetriedWithBackoff() async throws {
        let remote = InMemoryObjectStore()
        let clock = ManualClock()
        let a = try await makeDevices(1, remote: remote, clock: clock)[0]
        let content = Data("later".utf8)
        let hash = BlobHash(of: content)
        try await a.store.want(hash)
        await a.engine.runDueWorkAndBlobTransfers()
        #expect(try await a.store.blobWant(hash)?.attempts == 1)
        let key = a.engine.layout.blobKey(hash)
        func gets() async -> Int { await remote.count(.get) }
        let before = await gets()
        await a.engine.runDueWorkAndBlobTransfers()
        #expect(await gets() == before)  // not yet
        let first = try #require(await a.engine.nextDeadline())
        #expect(first - clock.now <= .seconds(30))
        clock.advance(by: .seconds(30))
        await a.engine.runDueWorkAndBlobTransfers()
        #expect(try await a.store.blobWant(hash)?.attempts == 2)
        clock.advance(by: .seconds(30))
        await a.engine.runDueWorkAndBlobTransfers()
        #expect(try await a.store.blobWant(hash)?.attempts == 2)  // now 60 s
        // A client wanting it again retries at once.
        try await remote.put(key, data: content)
        try await a.store.want(hash)
        await a.engine.runDueWorkAndBlobTransfers()
        #expect(try await a.store.blobWant(hash) == nil)
        #expect(a.store.blobs.contains(hash))
    }

    @Test func pinnedBlobsRecordWhenTheyArrive() async throws {
        let remote = InMemoryObjectStore()
        let devices = try await makeDevices(2, remote: remote)
        try await devices[0].store.setData(Data("pinned".utf8), for: nid("n"))
        try await devices[0].engine.flush()
        try await devices[1].store.setPinAll(true)
        await devices[1].engine.runDueWork()  // downloads the operation
        await devices[1].engine.runDueWorkAndBlobTransfers()  // and the pinned blob
        let hash = BlobHash(of: Data("pinned".utf8))
        let want = try #require(try await devices[1].store.blobWant(hash))
        #expect(want.pinned && want.presentAt != nil)
    }
}

/// Blob requests (GETs, or PUTs) that wait until the test opens the gate: at
/// most 10 s, so that an engine that waits for them makes the test fail, not
/// hang.
final class BlobGate: Sendable {
    private let isOpen = Mutex(false)
    /// The blob keys whose GETs started, in order.
    let started = Mutex<[String]>([])

    func open() { isOpen.withLock { $0 = true } }

    /// Waits (at most 10 s) until a request reached the gate.
    func waitUntilStarted() async {
        for _ in 0..<2000 where started.withLock({ $0.isEmpty }) {
            try? await Task.sleep(for: .milliseconds(5))
        }
    }

    func hook(_ key: String) async throws {
        guard key.contains("/blobs/v1/") else { return }
        started.withLock { $0.append(key) }
        for _ in 0..<2000 where !isOpen.withLock({ $0 }) {
            try await Task.sleep(for: .milliseconds(5))
        }
    }
}

/// Blob downloads run beside the passes: uploading, discovering and
/// flushing never wait for them.
@Suite struct BlobSchedulingTests {
    func device(
        _ graph: GraphID, _ remote: any ObjectStore, time: ManualTime = ManualTime(),
        policy: SyncPolicy = SyncPolicy()
    ) async throws -> Device {
        let store = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graphID: graph,
            options: .init(now: { time.now }))
        let engine = SyncEngine(
            store: store, remote: remote, prefix: "graphs",
            lock: try #require(try await EngineLock.tryAcquire(graph: store.directory)),
            clock: ManualClock(), policy: policy)
        return Device(store: store, engine: engine)
    }

    @Test func flushAndDiscoveryDoNotWaitForBlobDownloads() async throws {
        let remote = HookedObjectStore()
        let gate = BlobGate()
        remote.beforeGet.withLock { $0 = gate.hook }
        let a = try await makeDevices(1, remote: remote.inner)[0]
        for i in 0..<8 { try await a.store.setData(Data("blob \(i)".utf8), for: nid("n\(i)")) }
        try await a.engine.flush()
        let b = try await device(a.store.graphID, remote)
        await b.engine.runDueWork()
        let hashes = try await b.store.referencedBlobs().map(\.hash)
        #expect(hashes.count == 8)
        // Keeping everything downloaded starts eight downloads that hang.
        try await b.store.setPinAll(true)
        await b.engine.runDueWork()
        #expect(hashes.allSatisfy { !b.store.blobs.contains($0) })
        try await b.store.addNode(nid("mine"))
        try await b.engine.flush()
        #expect(try await uploadedOperations(remote.inner, b.store.deviceID) == 1)
        try await a.store.addNode(nid("theirs"))
        try await a.engine.flush()
        await b.engine.trigger()
        await b.engine.runDueWork()
        #expect(try await b.store.nodeExists(nid("theirs")))
        #expect(hashes.allSatisfy { !b.store.blobs.contains($0) })
        gate.open()
        await b.engine.blobTransfersFinished()
        await b.engine.runDueWorkAndBlobTransfers()
        #expect(hashes.allSatisfy { b.store.blobs.contains($0) })
    }

    /// Wants that a client waits on (unpinned) are served before pinned
    /// ones, the newest first.
    @Test func unpinnedWantsComeFirstNewestFirst() async throws {
        let remote = HookedObjectStore()
        let gate = BlobGate()
        remote.beforeGet.withLock { $0 = gate.hook }
        let a = try await makeDevices(1, remote: remote.inner)[0]
        let names = ["p0", "p1", "p2", "p3", "u1", "u2"]
        for name in names { try await a.store.setData(Data(name.utf8), for: nid(name)) }
        try await a.engine.flush()
        let time = ManualTime()
        var policy = SyncPolicy()
        policy.maxConcurrentBlobDownloads = 1
        let b = try await device(a.store.graphID, remote, time: time, policy: policy)
        await b.engine.runDueWork()
        func key(_ name: String) -> String {
            b.engine.layout.blobKey(BlobHash(of: Data(name.utf8)))
        }
        for name in ["p0", "p1", "p2", "p3"] {
            try await b.store.want(BlobHash(of: Data(name.utf8)), pinned: true)
            time.advance(by: 1)
        }
        await b.engine.runDueWork()  // p0's download starts and hangs
        for _ in 0..<2000 where gate.started.withLock({ $0.isEmpty }) {
            try await Task.sleep(for: .milliseconds(5))
        }
        for name in ["u1", "u2"] {
            try await b.store.want(BlobHash(of: Data(name.utf8)))
            time.advance(by: 1)
        }
        await b.engine.runDueWork()
        gate.open()
        await b.engine.blobTransfersFinished()
        #expect(gate.started.withLock { $0 } == ["p0", "u2", "u1", "p1", "p2", "p3"].map(key))
    }

    /// A client's want of a pinned blob (bit 4 set on a pinned row) is
    /// served before the rest of a pin-all backlog: the client waits for
    /// it.
    @Test func aWaitedForPinnedBlobComesBeforeThePinBacklog() async throws {
        let remote = HookedObjectStore()
        let gate = BlobGate()
        remote.beforeGet.withLock { $0 = gate.hook }
        let a = try await makeDevices(1, remote: remote.inner)[0]
        let names = (0..<6).map { "p\($0)" }
        for name in names { try await a.store.setData(Data(name.utf8), for: nid(name)) }
        try await a.engine.flush()
        let time = ManualTime()
        var policy = SyncPolicy()
        policy.maxConcurrentBlobDownloads = 1
        let b = try await device(a.store.graphID, remote, time: time, policy: policy)
        await b.engine.runDueWork()
        func key(_ name: String) -> String {
            b.engine.layout.blobKey(BlobHash(of: Data(name.utf8)))
        }
        try await b.store.setPinAll(true)
        await b.engine.runDueWork()  // one download starts and hangs
        for _ in 0..<2000 where gate.started.withLock({ $0.isEmpty }) {
            try await Task.sleep(for: .milliseconds(5))
        }
        let first = try #require(gate.started.withLock { $0.first })
        let waited = try #require(names.last { key($0) != first })
        time.advance(by: 1)
        try await b.store.want(BlobHash(of: Data(waited.utf8)))
        await b.engine.runDueWork()
        gate.open()
        await b.engine.blobTransfersFinished()
        let started = gate.started.withLock { $0 }
        #expect(started.count == names.count)
        #expect(started.dropFirst().first == key(waited))
        #expect(try await b.store.blobWant(BlobHash(of: Data(waited.utf8)))?.pinned == true)
    }
}

@Suite struct EngineMaintenanceTests {
    @Test func anInterruptedRebuildIsResumed() async throws {
        let remote = InMemoryObjectStore()
        let devices = try await makeDevices(2, remote: remote)
        let (a, b) = (devices[0], devices[1])
        try await a.store.insertEdge(edge("a", "l", "b"))
        try await a.engine.flush()
        await b.engine.runDueWork()
        try await b.store.addNode(nid("mine"))
        let before = try await b.store.materializedSnapshot()
        // The rebuild's first step ran, then the process ended.
        try await b.store.beginRebuild()
        #expect(try await b.store.edges().isEmpty)
        await #expect(throws: GraphStoreError.inMaintenance(.rebuilding)) {
            try await b.store.addNode(nid("refused"))
        }
        await b.engine.simulateExit()
        let restarted = try await engine(b.store, remote)
        await restarted.runDueWork()
        #expect(try await b.store.maintenance() == nil)
        #expect(try await b.store.materializedSnapshot() == before)
    }
}

/// An object store that is offline: every request fails at once.
final class OfflineObjectStore: ObjectStore {
    let requests = Mutex(0)

    private func fail() throws -> Never {
        requests.withLock { $0 += 1 }
        throw ObjectStoreError.transport(
            code: URLError.notConnectedToInternet.rawValue,
            description: "The Internet connection appears to be offline.", request: "test")
    }

    func put(_ key: String, data: Data) async throws { try fail() }
    func get(_ key: String) async throws -> Data { try fail() }
    func head(_ key: String) async throws -> ObjectInfo? { try fail() }
    func delete(_ key: String) async throws { try fail() }
    func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage { try fail() }
}

/// The engine's real run loop (not `runDueWork`) while maintenance cannot
/// finish.
@Suite struct EngineLoopTests {
    /// A stopped engine (its lock released) does no more work when asked:
    /// another engine, with other settings, may hold the lock by then.
    @Test func aStoppedEngineDoesNothing() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory(), mode: .synced)
        let remote = InMemoryObjectStore()
        let a = try #require(try await SyncEngine.startIfLockAvailable(
            store: store, remote: remote, prefix: "p"))
        try await store.insertEdge(edge("a", "l", "b"))
        await a.stop()  // flushes and releases the lock
        let segments = await remote.segmentKeys()
        #expect(segments.count == 1)
        // Another engine, syncing with another remote that has what was
        // uploaded (so that it syncs, rather than stop for a lost remote).
        let other = InMemoryObjectStore()
        for key in segments { try await other.put(key, data: try #require(await remote.object(key))) }
        let b = try #require(try await SyncEngine.startIfLockAvailable(
            store: store, remote: other, prefix: "p"))
        try await store.insertEdge(edge("b", "l", "c"))
        let requests = await remote.requestCounts
        await #expect(throws: SyncEngineError.stopped) { try await a.flush() }
        await a.runDueWork()
        await #expect(throws: SyncEngineError.stopped) { try await a.rebuild() }
        #expect(await remote.requestCounts == requests)
        try await b.flush()
        #expect(try await b.status().stopped == nil)
        #expect(try await store.uploadedSeq() == 2)
        #expect(await other.segmentKeys().count == 2)
        #expect(await remote.requestCounts == requests)
        await b.stop()
    }

    @Test func failingMaintenanceBacksOff() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory(), mode: .synced)
        try await store.addNode(nid("a"))
        // A rebuild was started and the process ended; now it is offline.
        try runSQL(store.directory, "UPDATE meta SET value = 'rebuilding' WHERE key = 'maintenance'")
        let remote = OfflineObjectStore()
        let clock = ManualClock()
        let engine = try await engine(store, remote, clock: clock)
        await engine.runDueWork()
        #expect(remote.requests.withLock { $0 } == 1)
        #expect(try await store.syncText(SyncStateKey.lastError)?.contains("offline") == true)
        // Wakes (change notifications) before the backoff ends try nothing.
        #expect(await engine.nextDeadline() == clock.now + .seconds(2))
        for _ in 0..<3 { await engine.runDueWork() }
        #expect(remote.requests.withLock { $0 } == 1)
        // Then it tries again, and backs off twice as long.
        clock.advance(by: .seconds(2))
        await engine.runDueWork()
        #expect(remote.requests.withLock { $0 } == 2)
        #expect(await engine.nextDeadline() == clock.now + .seconds(4))
    }

    @Test func aFailedFlushKeepsTheBackoff() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.addNode(nid("x"))
        for _ in 0..<10 { await remote.inject(.init(.list)) }
        await #expect(throws: ObjectStoreError.self) { try await a.engine.flush() }
        let lists = await remote.count(.list)
        // Change notifications wake the engine; its clock has not moved.
        for _ in 0..<5 { await a.engine.runDueWork() }
        #expect(await remote.count(.list) == lists)
    }

    /// A maintenance value this version does not know is recorded as the
    /// last error, for the other programs to show.
    @Test func anUnknownMaintenanceIsRecorded() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try runSQL(
            a.store.directory, "UPDATE meta SET value = 'compacting' WHERE key = 'maintenance'")
        await a.engine.runDueWork()
        #expect(try await a.store.syncText(SyncStateKey.lastError)?.contains("compacting") == true)
        #expect(try await a.engine.status().lastError?.contains("compacting") == true)
        #expect(await a.engine.nextDeadline() == nil)
        await #expect(throws: GraphStoreError.unknownMaintenance("compacting")) {
            try await a.store.addNode(nid("refused"))
        }
    }

    @Test func anotherProgramsMaintenanceIsWaitedFor() async throws {
        for value in ["migrating", "something-new"] {
            let store = try await GraphStore.create(at: temporaryGraphDirectory(), mode: .synced)
            try runSQL(
                store.directory, "UPDATE meta SET value = '\(value)' WHERE key = 'maintenance'")
            let remote = InMemoryObjectStore()
            let engine = try #require(
                try await SyncEngine.startIfLockAvailable(store: store, remote: remote, prefix: "p"))
            // After a pass (serialized with the loop's), nothing to do until
            // the notification.
            await engine.runDueWork()
            #expect(await engine.nextDeadline() == nil, "\(value)")
            #expect(await remote.count(.list) == 0, "\(value)")
            // The program that set it clears it and posts the notification.
            try runSQL(store.directory, "UPDATE meta SET value = NULL WHERE key = 'maintenance'")
            DarwinNotification.post()
            for _ in 0..<100 where await remote.count(.list) == 0 {
                try await Task.sleep(for: .milliseconds(20))
            }
            #expect(await remote.count(.list) > 0, "\(value)")
            await engine.simulateExit()
        }
    }

    @Test func theEngineAppliesKeptOperationsWhenItStarts() async throws {
        let remote = InMemoryObjectStore()
        let time = ManualTime()
        let graph = GraphID.random()
        let writer = try await makeDevices(1, remote: remote, time: time, graph: graph)[0]
        try await writer.store.setData(Data("x".utf8), for: nid("n"))
        try await writer.engine.flush()
        // An "old" reader that does not know set-data keeps the operation.
        let dir = temporaryGraphDirectory()
        let old = try await GraphStore.create(
            at: dir, mode: .synced, graphID: graph,
            options: .init(now: { time.now }, knownActionKinds: [1, 2, 3, 4]))
        let oldEngine = try await engine(old, remote)
        await oldEngine.runDueWork()
        #expect(try await old.data(of: nid("n")) == nil)
        await oldEngine.simulateExit()
        // After the upgrade, opening alone changes nothing; the engine does.
        let upgraded = try await GraphStore.open(at: dir, options: .init(now: { time.now }))
        #expect(try await upgraded.data(of: nid("n")) == nil)
        try await engine(upgraded, remote).runDueWork()
        #expect(try await upgraded.data(of: nid("n")) == writer.store.data(of: nid("n")))
    }
}

extension EngineMaintenanceTests {
    /// A rebuild applies the own segments through `uploaded_seq` only; one
    /// above it (uploaded, but not recorded before a crash) is checked
    /// against the kept operation once the rebuild is done.
    @Test func aRebuildLeavesUnrecordedOwnSegmentsToTheCheck() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.addNode(nid("a"))
        try await a.engine.flush()
        try await a.store.addNode(nid("b"))
        await remote.inject(.init(.put, keyPrefix: "graphs/", afterApplying: true))
        await #expect(throws: (any Error).self) { try await a.engine.flush() }
        #expect(try await a.store.uploadedSeq() == 1)
        let device = a.store.deviceID
        try await a.store.beginRebuild()
        await a.engine.simulateExit()
        let puts = await remote.count(.put)
        let restarted = try await engine(a.store, remote)
        try await restarted.flush()
        #expect(try await a.store.maintenance() == nil)
        #expect(a.store.deviceID == device)
        #expect(try await a.store.uploadedSeq() == 2)
        #expect(await remote.count(.put) == puts)
        #expect(try await a.store.nodeExists(nid("a")))
        #expect(try await a.store.nodeExists(nid("b")))
    }
}

extension GraphStore {
    func count(ownOperationsOf store: GraphStore) throws -> Int {
        try operations(device: store.deviceID, after: 0).count
    }
}
