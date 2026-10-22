import Foundation
import GraphStore
@testable import GraphSync
import Testing

@Suite struct UploadTests {
    @Test func cutsAfterThreeIdleSecondsBlobsFirst() async throws {
        let remote = InMemoryObjectStore()
        let clock = ManualClock()
        let a = try await makeDevices(1, remote: remote, clock: clock)[0]
        try await a.store.setData(Data("blob".utf8), for: nid("n"))
        await a.engine.runDueWork()
        #expect(await remote.segmentKeys().isEmpty)
        clock.advance(by: .milliseconds(2999))
        await a.engine.runDueWork()
        #expect(await remote.segmentKeys().isEmpty)
        clock.advance(by: .milliseconds(1))
        await a.engine.runDueWork()
        let segments = await remote.segmentKeys()
        #expect(segments.count == 1)
        // The blob was written before the segment that refers to it.
        let log = await remote.writeLog
        #expect(log.count == 2)
        #expect(log.first?.contains("/blobs/v1/") == true)
        #expect(log.last == segments.first)
        #expect(try await a.store.uploadedSeq() == 1)
        #expect(try await a.engine.status().pendingOperations == 0)
        #expect(segments.first!.hasPrefix("graphs/\(a.store.graphID.hex)/ops/v1/"
            + "\(a.store.deviceID.hex)/00000000000000000001-00000000000000000001-"))
    }

    @Test func cutsWhenTheOldestOperationIsFortyFiveSecondsOld() async throws {
        let remote = InMemoryObjectStore()
        let clock = ManualClock()
        let a = try await makeDevices(1, remote: remote, clock: clock)[0]
        // An edit every two seconds never leaves three idle seconds.
        for i in 0..<22 {
            try await a.store.addNode(nid("n\(i)"))
            await a.engine.runDueWork()
            #expect(await remote.segmentKeys().isEmpty)
            clock.advance(by: .seconds(2))
        }
        clock.advance(by: .seconds(1))
        try await a.store.addNode(nid("last"))
        await a.engine.runDueWork()
        #expect(await remote.segmentKeys().count == 1)
    }

    @Test func cutsBySizeIntoBoundedSegments() async throws {
        let remote = InMemoryObjectStore()
        var policy = SyncPolicy()
        policy.maxSegmentBytes = 300
        let a = try await makeDevices(1, remote: remote, policy: policy)[0]
        for i in 0..<10 {
            try await a.store.insertEdge(edge("node\(i)", String(repeating: "l", count: 60), "x"))
        }
        await a.engine.runDueWork()  // over 300 bytes pending: no waiting
        var segments: [Segment] = []
        for key in await remote.segmentKeys() {
            segments.append(try Segment.decode(try #require(await remote.object(key))))
        }
        segments.sort { $0.seqStart < $1.seqStart }
        #expect(segments.count > 1)
        #expect(segments.flatMap { Array($0.seqStart...$0.seqEnd) } == Array(1...10))
        for (segment, next) in zip(segments, segments.dropFirst().map(Optional.some) + [nil]) {
            // Each encoded segment is within the limit...
            #expect(segment.encoded().count <= 300 || segment.operations.count == 1)
            // ...and as large as it can be: the next operation would not fit.
            if let next {
                var larger = segment
                larger.seqEnd += 1
                larger.operations.append(next.operations[0])
                #expect(larger.encoded().count > 300)
            }
        }
        #expect(try await a.store.uploadedSeq() == 10)
    }

    @Test func flushUploadsAtOnce() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        try await a.store.addNode(nid("x"))
        try await a.engine.flush()
        #expect(await remote.segmentKeys().count == 1)
    }

    @Test func retriesAreIdempotent() async throws {
        let remote = InMemoryObjectStore()
        let clock = ManualClock()
        let a = try await makeDevices(1, remote: remote, clock: clock)[0]
        try await a.store.setData(Data("b".utf8), for: nid("n"))
        try await a.store.addNode(nid("m"))
        // The segment is stored but the response is lost; the blob upload
        // fails outright the first time.
        await remote.inject(.init(.put, keyPrefix: "graphs/", afterApplying: false))
        await #expect(throws: (any Error).self) { try await a.engine.flush() }
        #expect(try await a.store.uploadedSeq() == 0)
        #expect(try await a.store.syncText("last_error") != nil)
        await remote.inject(.init(.put, keyPrefix: "graphs/\(a.store.graphID.hex)/ops/",
                                  afterApplying: true))
        await #expect(throws: (any Error).self) { try await a.engine.flush() }
        let firstKeys = await remote.segmentKeys()
        #expect(firstKeys.count == 1)
        #expect(try await a.store.uploadedSeq() == 0)
        // Before the retry delay nothing is retried; after it, the same key
        // is written with the same content.
        await a.engine.runDueWork()
        #expect(await remote.count(.put) == 3)
        clock.advance(by: .seconds(10))
        await a.engine.runDueWork()
        #expect(await remote.segmentKeys() == firstKeys)
        #expect(try await a.store.uploadedSeq() == 2)
        #expect(try await a.store.syncText("last_error") == nil)
        // The blob was found with HEAD and not uploaded again.
        #expect(await remote.blobKeys().count == 1)
    }

    @Test func existingBlobsAreNotUploadedAgain() async throws {
        let remote = InMemoryObjectStore()
        let devices = try await makeDevices(2, remote: remote)
        try await devices[0].store.setData(Data("same".utf8), for: nid("a"))
        try await devices[0].engine.flush()
        try await devices[1].store.setData(Data("same".utf8), for: nid("b"))
        try await devices[1].engine.flush()
        #expect(await remote.blobKeys().count == 1)
        #expect(await remote.count(.put) == 3)  // one blob, two segments
    }
}

@Suite struct DownloadTests {
    @Test func devicesExchangeOperations() async throws {
        let remote = InMemoryObjectStore(pageSize: 2)
        let devices = try await makeDevices(3, remote: remote)
        for (i, d) in devices.enumerated() {
            for j in 0..<3 {
                try await d.store.insertEdge(edge("d\(i)", "e", "n\(j)"))
                try await d.engine.flush()  // one segment per operation
            }
        }
        for d in devices {
            await d.engine.trigger()
            await d.engine.runDueWork()
        }
        let expected = try await devices[0].store.materializedSnapshot()
        #expect(expected.edgeTags.count == 9)
        for d in devices {
            #expect(try await d.store.materializedSnapshot() == expected)
            // Received operations are applied and discarded.
            #expect(try await d.store.operations(device: d.store.deviceID, after: 0).isEmpty)
        }
        // Cursors: discovering again downloads nothing.
        let gets = await remote.count(.get)
        for d in devices {
            await d.engine.trigger()
            await d.engine.runDueWork()
        }
        #expect(await remote.count(.get) == gets)
    }

    @Test func discoveryBacksOffWhenIdle() async throws {
        let remote = InMemoryObjectStore()
        let clock = ManualClock()
        let a = try await makeDevices(1, remote: remote, clock: clock)[0]
        await a.engine.runDueWork()  // start: discovers at once
        var intervals: [Duration] = []
        for _ in 0..<6 {
            let deadline = try #require(await a.engine.nextDeadline())
            intervals.append(deadline - clock.now)
            clock.advance(by: deadline - clock.now)
            await a.engine.runDueWork()
        }
        #expect(intervals == [.seconds(60), .seconds(120), .seconds(240), .seconds(300),
                              .seconds(300), .seconds(300)])
        // A local change brings the interval back to 30 seconds (the flush's
        // upload discovers at once), and it doubles again from there.
        try await a.store.addNode(nid("x"))
        try await a.engine.flush()
        intervals = []
        for _ in 0..<3 {
            let deadline = try #require(await a.engine.nextDeadline())
            intervals.append(deadline - clock.now)
            clock.advance(by: deadline - clock.now)
            await a.engine.runDueWork()
        }
        #expect(intervals == [.seconds(30), .seconds(60), .seconds(120)])
    }

    @Test func wrongRemoteIsReported() async throws {
        let remote = InMemoryObjectStore()
        let devices = try await makeDevices(1, remote: remote)
        try await devices[0].store.addNode(nid("x"))
        try await devices[0].engine.flush()
        // A store of another graph, configured with the same key layout.
        let other = try await GraphStore.create(at: temporaryGraphDirectory(), mode: .synced)
        let key = try #require(await remote.segmentKeys().first)
        let data = try #require(await remote.object(key))
        try await remote.put(
            key.replacingOccurrences(of: devices[0].store.graphID.hex, with: other.graphID.hex),
            data: data)
        let engine = SyncEngine(
            store: other, remote: remote, prefix: "graphs",
            lock: try #require(try await EngineLock.tryAcquire(graph: other.directory)))
        await engine.runDueWork()
        #expect(try await other.notices().contains { $0.contains("wrong remote") })
        // Nothing of the other graph was applied.
        #expect(try await other.versionVector().isEmpty)
        #expect(try await !other.nodeExists(nid("x")))
    }

    @Test func driftDeferredOperationsApplyAtTheKnownTime() async throws {
        let remote = InMemoryObjectStore()
        let clock = ManualClock()
        let fastTime = ManualTime(1_760_000_000_000 + 75_000)
        let slowTime = ManualTime(1_760_000_000_000)
        let graph = GraphID.random()
        let fast = try await makeDevices(1, remote: remote, clock: clock, time: fastTime, graph: graph)[0]
        let slow = try await makeDevices(1, remote: remote, clock: clock, time: slowTime, graph: graph)[0]
        try await fast.store.addNode(nid("future"))
        try await fast.engine.flush()
        await slow.engine.runDueWork()
        let status = try await slow.engine.status()
        #expect(status.deferred.count == 1)
        #expect(status.deferred.maxSkew == 75_000)
        #expect(try await !slow.store.nodeExists(nid("future")))
        // The engine's next wake-up is when the operation becomes applicable.
        let deadline = try #require(await slow.engine.nextDeadline())
        #expect(deadline - clock.now == .seconds(15))
        clock.advance(by: .seconds(15))
        slowTime.advance(by: 15_000)
        await slow.engine.runDueWork()
        #expect(try await slow.store.nodeExists(nid("future")))
        #expect(try await slow.engine.status().deferred.count == 0)
    }
}

@Suite struct BlobFetchTests {
    @Test func wantedBlobsAreDownloaded() async throws {
        let remote = InMemoryObjectStore()
        let devices = try await makeDevices(2, remote: remote)
        let (a, b) = (devices[0], devices[1])
        try await a.store.setData(Data("payload".utf8), for: nid("n"))
        try await a.engine.flush()
        await b.engine.runDueWorkAndBlobTransfers()
        let ref = try #require(try await b.store.data(of: nid("n")))
        #expect(try await b.store.dataState(of: nid("n")) == .remote(ref))
        let changes = await b.store.changes()
        try await b.store.want(ref.hash)
        await b.engine.runDueWorkAndBlobTransfers()
        guard case .local(_, let url) = try await b.store.dataState(of: nid("n")) else {
            Issue.record("the blob should be local")
            return
        }
        #expect(try Data(contentsOf: url) == Data("payload".utf8))
        #expect(try await b.store.blobWant(ref.hash) == nil)
        // Observers learn that the node's data became available.
        for await change in changes {
            if change == .nodes([nid("n")]) { break }
        }
    }

    @Test func failuresAreRecordedOnTheWant() async throws {
        let remote = InMemoryObjectStore()
        let a = try await makeDevices(1, remote: remote)[0]
        let missing = BlobHash(of: Data("not uploaded".utf8))
        try await a.store.want(missing, pinned: true)
        await a.engine.runDueWorkAndBlobTransfers()
        let want = try #require(try await a.store.blobWant(missing))
        #expect(want.error?.contains("Not found in object storage") == true)
        #expect(want.attempts == 1)
    }

    @Test func clientFetchThroughARunningEngine() async throws {
        let remote = InMemoryObjectStore()
        let graph = GraphID.random()
        let writerStore = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graphID: graph)
        try await writerStore.setData(Data("over the network".utf8), for: nid("n"))
        let writer = try #require(try await SyncEngine.startIfLockAvailable(
            store: writerStore, remote: remote, prefix: ""))
        try await writer.flush()
        await writer.stop()

        let store = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graphID: graph)
        let engine = try #require(try await SyncEngine.startIfLockAvailable(
            store: store, remote: remote, prefix: ""))
        // A second engine on the same database is refused.
        #expect(try await SyncEngine.startIfLockAvailable(
            store: store, remote: remote, prefix: "") == nil)
        // A client (here: the same store) waits for the engine's download.
        var ref: BlobRef?
        for _ in 0..<200 where ref == nil {
            ref = try await store.data(of: nid("n"))
            if ref == nil { try await Task.sleep(for: .milliseconds(10)) }
        }
        let hash = try #require(ref).hash
        let url = try await store.fetchBlob(hash, timeout: .seconds(10))
        #expect(try Data(contentsOf: url) == Data("over the network".utf8))
        await engine.stop()
        #expect(try !EngineLock.isHeld(graph: store.directory))
    }
}

@Suite struct RecoveryTests {
    @Test func rebuildRestoresTheSameState() async throws {
        let remote = InMemoryObjectStore()
        let devices = try await makeDevices(2, remote: remote)
        let (a, b) = (devices[0], devices[1])
        try await a.store.insertEdge(edge("a", "l", "b"))
        try await a.engine.flush()
        try await b.store.insertEdge(edge("b", "l", "c"))
        try await b.engine.flush()
        try await b.store.addNode(nid("unuploaded"))
        await b.engine.runDueWork()  // downloads A's operation, does not cut yet
        let before = try await b.store.materializedSnapshot()
        try await b.engine.rebuild()
        #expect(try await b.store.materializedSnapshot() == before)
        try await b.engine.flush()
        await a.engine.trigger()
        await a.engine.runDueWork()
        #expect(try await a.store.materializedSnapshot() == before)
    }

    @Test func reseedAndJoinMerge() async throws {
        let oldRemote = InMemoryObjectStore()
        let devices = try await makeDevices(2, remote: oldRemote)
        let (a, b) = (devices[0], devices[1])
        try await a.store.insertEdge(edge("a", "l", "b"))
        try await a.store.setData(Data("kept".utf8), for: nid("a"))
        try await a.store.setData(Data("x from A".utf8), for: nid("x"))
        try await a.engine.flush()
        await b.engine.runDueWork()
        // B's uploads that A never downloads: an edge only B has, data that
        // conflicts with A's, and data whose blob A never fetches.
        try await b.store.insertEdge(edge("b", "only-b", "d"))
        try await b.store.setData(Data("x from B".utf8), for: nid("x"))
        try await b.store.setData(Data("y blob".utf8), for: nid("y"))
        try await b.engine.flush()
        await a.engine.trigger()
        await a.engine.runDueWork()
        try await a.store.setData(Data("x from A again".utf8), for: nid("x"))
        try await a.engine.flush()
        await a.engine.stop()
        // B's last edits never reach the remote, which is then lost.
        try await b.store.insertEdge(edge("b", "pending", "c"))
        try await b.store.removeEdge(edge("a", "l", "b"))
        await oldRemote.inject(.init(.put))
        await b.engine.stop()
        // B never learned of A's latest data for x.
        #expect(try await b.store.data(of: nid("x"))?.hash == BlobHash(of: Data("x from B".utf8)))

        // A re-seeds a new remote, without the y blob it does not have.
        let newRemote = InMemoryObjectStore()
        let oldDeviceA = a.store.deviceID
        let newGraph = try await GraphStore.reseed(at: a.store.directory)
        let a2 = try await GraphStore.open(at: a.store.directory)
        #expect(a2.graphID == newGraph)
        #expect(a2.deviceID != oldDeviceA)
        let engineA = try #require(try await SyncEngine.startIfLockAvailable(
            store: a2, remote: newRemote, prefix: "graphs"))
        try await engineA.flush()
        await engineA.stop()
        #expect(await newRemote.segmentKeys().count == 1)
        let yBlob = RemoteLayout(prefix: "graphs", graph: newGraph)
            .blobKey(BlobHash(of: Data("y blob".utf8)))
        #expect(await newRemote.object(yBlob) == nil)

        // B joins: its facts survive, its unuploaded edits are re-issued, and
        // the differing data is reported.
        let oldDeviceB = b.store.deviceID
        try await GraphStore.joinReseeded(at: b.store.directory, graphID: newGraph)
        let b2 = try await GraphStore.open(at: b.store.directory)
        #expect(b2.deviceID != oldDeviceB)
        #expect(try await b2.maintenance() == .newIdentity)
        #expect(try await b2.edges().isEmpty)
        await #expect(throws: GraphStoreError.inMaintenance(.newIdentity)) {
            try await b2.addNode(nid("refused"))
        }
        let engineB = try await engine(b2, newRemote)
        await engineB.runDueWork()
        #expect(try await b2.maintenance() == nil)
        #expect(try await !b2.isJoining())
        #expect(try await b2.edges() == [edge("b", "only-b", "d"), edge("b", "pending", "c")])
        #expect(try await b2.data(of: nid("a"))?.hash == BlobHash(of: Data("kept".utf8)))
        #expect(try await b2.data(of: nid("x"))?.hash
            == BlobHash(of: Data("x from A again".utf8)))
        #expect(try await engineB.status().joinDifferingData == [nid("x")])
        await engineB.trigger()
        await engineB.runDueWork()
        #expect(try await b2.notices().contains {
            $0.hasPrefix("join conflict: ") && $0.hasSuffix(nid("x"))
        })
        #expect(await newRemote.object(yBlob) != nil)
        try await engineB.flush()

        let a3 = try await GraphStore.open(at: a.store.directory)
        let engineA3 = try await engine(a3, newRemote)
        await engineA3.runDueWork()
        #expect(try await a3.materializedSnapshot() == b2.materializedSnapshot())
    }

    /// A join waits while operations of the new remote are deferred: its
    /// re-issued removal must see the re-seeded tags it removes, or the
    /// removed edge comes back when the deferral ends.
    @Test func joiningWaitsForDeferredOperations() async throws {
        let oldRemote = InMemoryObjectStore()
        let graph = GraphID.random()
        let clock = ManualClock()
        let (timeA, timeB) = (ManualTime(), ManualTime())
        let a = try await makeDevices(
            1, remote: oldRemote, clock: clock, time: timeA, graph: graph)[0]
        let b = try await makeDevices(
            1, remote: oldRemote, clock: clock, time: timeB, graph: graph)[0]
        try await a.store.insertEdge(edge("a", "l", "b"))
        try await a.engine.flush()
        await b.engine.runDueWork()
        #expect(try await b.store.edges() == [edge("a", "l", "b")])
        // B's removal never reaches the remote, which is then lost.
        try await b.store.removeEdge(edge("a", "l", "b"))
        await a.engine.stop()
        await oldRemote.inject(.init(.put))
        await b.engine.stop()

        // A, whose clock is now two minutes fast, re-seeds.
        timeA.advance(by: 120_000)
        let newRemote = InMemoryObjectStore()
        let newGraph = try await GraphStore.reseed(
            at: a.store.directory, options: .init(now: { timeA.now }))
        let a2 = try await GraphStore.open(
            at: a.store.directory, options: .init(now: { timeA.now }))
        let engineA = try await engine(a2, newRemote, clock: clock)
        try await engineA.flush()
        await engineA.stop()

        try await GraphStore.joinReseeded(
            at: b.store.directory, graphID: newGraph, options: .init(now: { timeB.now }))
        let b2 = try await GraphStore.open(
            at: b.store.directory, options: .init(now: { timeB.now }))
        let engineB = try await engine(b2, newRemote, clock: clock)
        await engineB.runDueWork()
        #expect(try await b2.deferredSummary().count > 0)
        #expect(try await b2.isJoining())
        #expect(try await b2.maintenance() == .newIdentity)
        // Clients can't write meanwhile, and a flush uploads nothing.
        await #expect(throws: GraphStoreError.inMaintenance(.newIdentity)) {
            try await b2.addNode(nid("refused"))
        }
        await #expect(throws: JoinWaitsForClockDrift.self) { try await engineB.flush() }
        // Retried when the deferral ends, not before.
        let deadline = try #require(await engineB.nextDeadline())
        #expect(deadline >= clock.now + .seconds(59))
        timeB.advance(by: 61_000)
        clock.advance(by: .seconds(61))
        await engineB.runDueWork()
        #expect(try await b2.maintenance() == nil)
        #expect(try await b2.edges().isEmpty)
        try await engineB.flush()

        let a3 = try await GraphStore.open(
            at: a.store.directory, options: .init(now: { timeA.now }))
        let engineA3 = try await engine(a3, newRemote, clock: clock)
        await engineA3.runDueWork()
        #expect(try await a3.edges().isEmpty)
        #expect(try await a3.materializedSnapshot() == b2.materializedSnapshot())
    }

    /// The join waits for clock drift only up to a bound (10 minutes from
    /// when it first waits): operations further ahead are left out, with a
    /// notice, rather than keep every write on the device refused.
    @Test func aJoinWaitsForClockDriftOnlyUpToABound() async throws {
        let time = ManualTime()
        let clock = ManualClock()
        let options = GraphStore.Options(now: { time.now })
        let b = try await makeDevices(1, remote: InMemoryObjectStore(), time: time)[0]
        try await b.store.insertEdge(edge("a", "l", "b"))
        try await b.engine.flush()
        await b.engine.stop()

        // Two devices of the re-seeded remote, 5 and 20 minutes ahead.
        let newRemote = InMemoryObjectStore()
        let newGraph = GraphID.random()
        let layout = RemoteLayout(prefix: "graphs", graph: newGraph)
        let (near, far) = (DeviceID.random(), DeviceID.random())
        for (device, ahead) in [(near, UInt64(5 * 60_000)), (far, UInt64(20 * 60_000))] {
            let op = GraphOperation(
                device: device, seq: 1, hlc: HLC(wall: time.now + ahead, counter: 0),
                actions: [.addNode(nid(device == near ? "near" : "far"))]
            ).encoded()
            let segment = Segment(
                graph: newGraph, device: device, seqStart: 1, seqEnd: 1, operations: [op])
            let encoded = segment.encoded()
            try await newRemote.put(layout.segmentKey(segment, encoded: encoded), data: encoded)
        }

        try await GraphStore.joinReseeded(
            at: b.store.directory, graphID: newGraph, options: options)
        let b2 = try await GraphStore.open(at: b.store.directory, options: options)
        let engineB = try await engine(b2, newRemote, clock: clock)
        await engineB.runDueWork()
        #expect(try await b2.isJoining())
        // Retried when the nearer one applies.
        #expect(await engineB.nextDeadline() == clock.now + .seconds(4 * 60))
        time.advance(by: 4 * 60_000)
        clock.advance(by: .seconds(4 * 60))
        await engineB.runDueWork()
        // The farther one would apply after the bound: the join goes on.
        #expect(try await b2.maintenance() == nil)
        #expect(try await b2.nodeExists(nid("near")))
        #expect(try await !b2.nodeExists(nid("far")))
        #expect(try await b2.edges() == [edge("a", "l", "b")])
        #expect(try await b2.deferredSummary().reasons == ["clock drift": 1])
        #expect(try await b2.notices().contains {
            $0.hasPrefix("join incomplete: ")
                && $0.contains("without 1 operation that can't apply yet (1 clock drift)")
        })
        try await b2.addNode(nid("mine"))
    }

    /// A join of a remote whose one operation is `ahead` of this device's
    /// clock: the joining device's store, its engine, and the clocks.
    func joinWithAnOperation(ahead: UInt64) async throws -> (
        store: GraphStore, engine: SyncEngine, remote: InMemoryObjectStore,
        time: ManualTime, clock: ManualClock
    ) {
        let time = ManualTime()
        let clock = ManualClock()
        let options = GraphStore.Options(now: { time.now })
        let b = try await makeDevices(1, remote: InMemoryObjectStore(), time: time)[0]
        try await b.store.insertEdge(edge("a", "l", "b"))
        try await b.engine.flush()
        await b.engine.stop()
        let newRemote = InMemoryObjectStore()
        let newGraph = GraphID.random()
        let layout = RemoteLayout(prefix: "graphs", graph: newGraph)
        let other = DeviceID.random()
        let op = GraphOperation(
            device: other, seq: 1, hlc: HLC(wall: time.now + ahead, counter: 0),
            actions: [.addNode(nid("ahead"))]
        ).encoded()
        let segment = Segment(
            graph: newGraph, device: other, seqStart: 1, seqEnd: 1, operations: [op])
        let encoded = segment.encoded()
        try await newRemote.put(layout.segmentKey(segment, encoded: encoded), data: encoded)
        try await GraphStore.joinReseeded(
            at: b.store.directory, graphID: newGraph, options: options)
        let b2 = try await GraphStore.open(at: b.store.directory, options: options)
        let engineB = try await engine(b2, newRemote, clock: clock)
        return (b2, engineB, newRemote, time, clock)
    }

    /// The bound starts when the join first waits for clock drift, not when
    /// it starts: a download that failed before does not shorten it.
    @Test func aJoinsDriftBoundStartsAtItsFirstWait() async throws {
        let (b2, engineB, remote, time, clock) = try await joinWithAnOperation(
            ahead: 15 * 60_000)
        await remote.inject(.init(.list))
        await engineB.runDueWork()
        #expect(try await b2.syncText(SyncStateKey.lastError) != nil)
        #expect(try await b2.deferredSummary().count == 0)
        // Eight minutes later the download succeeds: the operation applies in
        // six more (15 minutes ahead, less maxDrift), within the bound.
        time.advance(by: 8 * 60_000)
        clock.advance(by: .seconds(8 * 60))
        await engineB.runDueWork()
        #expect(try await b2.isJoining())
        #expect(await engineB.nextDeadline() == clock.now + .seconds(6 * 60))
        time.advance(by: 6 * 60_000)
        clock.advance(by: .seconds(6 * 60))
        await engineB.runDueWork()
        #expect(try await !b2.isJoining())
        #expect(try await b2.nodeExists(nid("ahead")))
        #expect(try await !b2.notices().contains { $0.hasPrefix("join incomplete: ") })
    }

    /// A join whose first operation deferred for clock drift is already
    /// beyond the bound does not wait at all; the operation applies later,
    /// through the ordinary retry.
    @Test func aJoinDoesNotWaitForAnOperationBeyondTheBound() async throws {
        let (b2, engineB, _, time, clock) = try await joinWithAnOperation(ahead: 20 * 60_000)
        await engineB.runDueWork()
        #expect(try await !b2.isJoining())
        #expect(try await b2.maintenance() == nil)
        #expect(try await !b2.nodeExists(nid("ahead")))
        #expect(try await b2.notices().contains {
            $0.hasPrefix("join incomplete: ")
                && $0.contains("without 1 operation that can't apply yet (1 clock drift)")
        })
        time.advance(by: 19 * 60_000)
        clock.advance(by: .seconds(19 * 60))
        await engineB.runDueWork()
        #expect(try await b2.nodeExists(nid("ahead")))
    }

    /// What waiting cannot make applicable does not hold a join (only clock
    /// drift does): a segment of a newer format, an operation of a newer
    /// format, and operations behind a gap that an invalid segment left.
    /// The join goes on, keeps the device's facts, and says what it left out.
    enum Unarrivable: CaseIterable { case newerFormatSegment, newerFormatOperation, gap }

    @Test(arguments: Unarrivable.allCases)
    func aJoinGoesOnWithoutWhatCannotArrive(_ what: Unarrivable) async throws {
        let b = try await makeDevices(1, remote: InMemoryObjectStore())[0]
        try await b.store.insertEdge(edge("a", "l", "b"))
        try await b.engine.flush()
        await b.engine.stop()

        let newRemote = InMemoryObjectStore()
        let newGraph = GraphID.random()
        let reseeder = DeviceID.random()
        let layout = RemoteLayout(prefix: "graphs", graph: newGraph)
        func put(
            _ data: Data, _ start: UInt64, _ end: UInt64, hash: String? = nil
        ) async throws {
            try await newRemote.put(
                layout.devicePrefix(reseeder) + RemoteLayout.padded(end) + "-"
                    + RemoteLayout.padded(start) + "-"
                    + (hash ?? RemoteLayout.contentHash(data)) + ".seg",
                data: data)
        }
        func op(_ seq: UInt64, _ n: String) -> Data {
            GraphOperation(
                device: reseeder, seq: seq, hlc: HLC(wall: 1_760_000_000_000, counter: 0),
                actions: [.addNode(nid(n))]
            ).encoded()
        }
        func segment(_ ops: [Data], from start: UInt64) -> Data {
            Segment(
                graph: newGraph, device: reseeder, seqStart: start,
                seqEnd: start + UInt64(ops.count) - 1, operations: ops
            ).encoded()
        }
        switch what {
        case .newerFormatSegment:
            try await put(CBOR.array([
                .unsigned(2), .bytes(newGraph.bytes), .bytes(reseeder.bytes), .unsigned(1),
                .unsigned(1), .array([.bytes(op(1, "r1"))]),
            ]).encoded(), 1, 1)
        case .newerFormatOperation:
            let v2 = try CBOR.decode(op(1, "r1")).setting(0, .unsigned(2)).encoded()
            try await put(segment([v2], from: 1), 1, 1)
        case .gap:
            // Not matching its key's hash, so fetched twice (the first
            // mismatch may be damage in transit) before it counts as
            // invalid.
            try await put(
                Data("not a segment".utf8), 1, 1, hash: String(repeating: "0", count: 32))
            try await put(segment([op(2, "r2")], from: 2), 2, 2)
        }

        try await GraphStore.joinReseeded(at: b.store.directory, graphID: newGraph)
        let b2 = try await GraphStore.open(at: b.store.directory)
        let clock = ManualClock()
        let engineB = try await engine(b2, newRemote, clock: clock)
        await engineB.runDueWork()
        if what == .gap {
            #expect(try await b2.isJoining())
            #expect(try await b2.syncText(SyncStateKey.lastError)?.contains("content hash")
                == true)
            clock.advance(by: .seconds(2))
            await engineB.runDueWork()
        }
        #expect(try await b2.maintenance() == nil)
        #expect(try await !b2.isJoining())
        #expect(try await b2.edges() == [edge("a", "l", "b")])
        #expect(try await b2.notices().contains { $0.hasPrefix("join incomplete: ") })
        if what != .newerFormatSegment {
            #expect(try await b2.deferredSummary().count == 1)
        }
        try await engineB.flush()
        #expect(try await engineB.status().pendingOperations == 0)
    }

    /// An object under a device's segments whose key is not a segment key
    /// leaves nothing out of a join: it is reported as an invalid segment,
    /// and the join is complete.
    @Test func aStrayObjectDoesNotMakeAJoinIncomplete() async throws {
        let b = try await makeDevices(1, remote: InMemoryObjectStore())[0]
        try await b.store.addNode(nid("b"))
        try await b.engine.flush()
        await b.engine.stop()
        let newRemote = InMemoryObjectStore()
        let newGraph = GraphID.random()
        let layout = RemoteLayout(prefix: "graphs", graph: newGraph)
        try await newRemote.put(
            layout.devicePrefix(DeviceID.random()) + "README.txt", data: Data("hello".utf8))
        try await GraphStore.joinReseeded(at: b.store.directory, graphID: newGraph)
        let b2 = try await GraphStore.open(at: b.store.directory)
        await (try await engine(b2, newRemote)).runDueWork()
        #expect(try await b2.maintenance() == nil)
        let notices = try await b2.notices()
        #expect(notices.contains { $0.hasPrefix("invalid segment: ") })
        #expect(!notices.contains { $0.hasPrefix("join incomplete: ") })
    }

    /// Under the rule "all", data that the join merges back is pinned.
    @Test func aJoinPinsMergedDataUnderPinAll() async throws {
        let b = try await makeDevices(1, remote: InMemoryObjectStore())[0]
        try await b.store.setPinAll(true)
        try await b.store.setData(Data("b data".utf8), for: nid("n"))
        try await b.engine.flush()
        await b.engine.stop()
        let hash = BlobHash(of: Data("b data".utf8))
        #expect(try await b.store.blobWant(hash) == nil)  // written here

        let newRemote = InMemoryObjectStore()
        let newGraph = GraphID.random()
        try await GraphStore.joinReseeded(at: b.store.directory, graphID: newGraph)
        let b2 = try await GraphStore.open(at: b.store.directory)
        await (try await engine(b2, newRemote)).runDueWork()
        #expect(try await b2.maintenance() == nil)
        #expect(try await b2.data(of: nid("n"))?.hash == hash)
        #expect(try await b2.blobWant(hash)?.pinned == true)
    }

    /// A blob damaged on this device when a join uploads the blobs the new
    /// remote lacks is reported as damaged, not as never stored.
    @Test func aJoinReportsADamagedBlobAsDamaged() async throws {
        let b = try await makeDevices(1, remote: InMemoryObjectStore())[0]
        try await b.store.setData(Data("b data".utf8), for: nid("n"))
        try await b.engine.flush()
        await b.engine.stop()
        let hash = BlobHash(of: Data("b data".utf8))
        try Data("bad".utf8).write(to: b.store.blobs.url(for: hash))

        try await GraphStore.joinReseeded(at: b.store.directory, graphID: GraphID.random())
        let b2 = try await GraphStore.open(at: b.store.directory)
        await (try await engine(b2, InMemoryObjectStore())).runDueWorkAndBlobTransfers()
        #expect(try await b2.maintenance() == nil)
        let notices = try await b2.notices().filter { $0.contains(hash.hex) }
        #expect(notices.count == 1)
        #expect(notices.first?.contains("damaged") == true)
        #expect(notices.first?.contains("neither on this device") == false)
    }

    /// A joining device whose remote lacks a blob it holds (the re-seeding
    /// device did not have it), with an edit of its own to re-issue. The
    /// join is begun; the new remote, the joining store and the blob's key
    /// are returned.
    func joinLackingABlob() async throws -> (
        remote: InMemoryObjectStore, store: GraphStore, blob: String, reseeder: URL
    ) {
        let oldRemote = InMemoryObjectStore()
        let devices = try await makeDevices(2, remote: oldRemote)
        let (a, b) = (devices[0], devices[1])
        // B's data, whose blob A never downloads.
        try await b.store.setData(Data("y blob".utf8), for: nid("y"))
        try await b.engine.flush()
        await a.engine.runDueWork()
        await a.engine.stop()
        // An edit of B's that never reaches the remote, which is then lost.
        try await b.store.addNode(nid("pending"))
        await oldRemote.inject(.init(.put))
        await b.engine.stop()

        let newRemote = InMemoryObjectStore()
        let newGraph = try await GraphStore.reseed(at: a.store.directory)
        let a2 = try await GraphStore.open(at: a.store.directory)
        let engineA = try await engine(a2, newRemote)
        try await engineA.flush()
        await engineA.stop()
        let yBlob = RemoteLayout(prefix: "graphs", graph: newGraph)
            .blobKey(BlobHash(of: Data("y blob".utf8)))
        #expect(await newRemote.object(yBlob) == nil)

        try await GraphStore.joinReseeded(at: b.store.directory, graphID: newGraph)
        let b2 = try await GraphStore.open(at: b.store.directory)
        return (newRemote, b2, yBlob, a.store.directory)
    }

    /// Uploading the blobs the new remote lacks (step 5) is engine work
    /// after the merge: clients write again at once, the remote's blobs are
    /// listed once rather than checked one by one, and a failure is retried
    /// with backoff.
    @Test func aJoinsBlobUploadsDoNotHoldWrites() async throws {
        let (newRemote, b2, yBlob, reseeder) = try await joinLackingABlob()
        let clock = ManualClock()
        let engineB = try await engine(b2, newRemote, clock: clock)
        let blobs = engineB.layout.blobsPrefix
        let heads = await newRemote.count(.head)
        // Object storage fails while the blobs are listed.
        await newRemote.inject(.init(.list, keyPrefix: blobs))
        await engineB.runDueWorkAndBlobTransfers()
        #expect(try await !b2.isJoining())
        #expect(try await b2.maintenance() == nil)
        #expect(try await b2.syncInteger(SyncStateKey.joinUploadingBlobs) == 1)
        try await b2.addNode(nid("written"))
        #expect(await newRemote.object(yBlob) == nil)
        await engineB.runDueWorkAndBlobTransfers()
        #expect(await newRemote.object(yBlob) == nil)  // not before the backoff
        clock.advance(by: .seconds(2))
        await engineB.runDueWorkAndBlobTransfers()
        #expect(await newRemote.object(yBlob) != nil)
        #expect(try await b2.syncInteger(SyncStateKey.joinUploadingBlobs) == nil)
        #expect(await newRemote.count(.head) == heads)
        try await engineB.flush()
        let a3 = try await GraphStore.open(at: reseeder)
        let engineA3 = try await engine(a3, newRemote)
        await engineA3.runDueWork()
        #expect(try await a3.nodeExists(nid("pending")))
        #expect(try await a3.nodeExists(nid("written")))
        #expect(try await a3.materializedSnapshot() == b2.materializedSnapshot())
    }

    /// A join interrupted after merging (step 4) and before the blobs are
    /// uploaded resumes at step 5 when the engine restarts: it uploads them,
    /// without merging again.
    @Test func aJoinsBlobUploadsResumeAfterARestart() async throws {
        let (newRemote, b2, yBlob, reseeder) = try await joinLackingABlob()
        // Uploading the blob fails, and the process ends.
        await newRemote.inject(.init(.put, keyPrefix: yBlob))
        let engineB = try await engine(b2, newRemote)
        await engineB.runDueWorkAndBlobTransfers()
        #expect(try await !b2.isJoining())
        #expect(try await b2.maintenance() == nil)
        let merged = try await b2.lastOwnSeq()
        #expect(merged == 1)  // the re-issued add of "pending"
        await engineB.simulateExit()

        let restarted = try await engine(b2, newRemote)
        await restarted.runDueWorkAndBlobTransfers()
        #expect(await newRemote.object(yBlob) != nil)
        #expect(try await b2.syncInteger(SyncStateKey.joinUploadingBlobs) == nil)
        #expect(try await b2.lastOwnSeq() == merged)
        try await restarted.flush()
        let a3 = try await GraphStore.open(at: reseeder)
        let engineA3 = try await engine(a3, newRemote)
        await engineA3.runDueWork()
        #expect(try await a3.nodeExists(nid("pending")))
        #expect(try await a3.materializedSnapshot() == b2.materializedSnapshot())
    }

    /// The blobs of a join are uploaded beside the passes: while one hangs,
    /// the device's own edits are uploaded (by a flush too), other devices'
    /// are downloaded, and the engine stops; the join's upload resumes at
    /// the next start.
    @Test func aJoinsBlobUploadsGoOnBesideOtherWork() async throws {
        let (inner, b2, yBlob, reseeder) = try await joinLackingABlob()
        let newRemote = HookedObjectStore(inner)
        let gate = BlobGate()
        newRemote.afterPut.withLock { $0 = gate.hook }
        let clock = ManualClock()
        let engineB = try await engine(b2, newRemote, clock: clock)
        await engineB.runDueWork()
        await gate.waitUntilStarted()
        #expect(gate.started.withLock { $0 } == [yBlob])
        try await b2.addNode(nid("written"))
        try await engineB.flush()
        let a3 = try await GraphStore.open(at: reseeder)
        let engineA3 = try await engine(a3, newRemote, clock: clock)
        await engineA3.runDueWork()
        #expect(try await a3.nodeExists(nid("written")))
        try await a3.addNode(nid("froma"))
        try await engineA3.flush()
        await engineB.trigger()
        await engineB.runDueWork()
        #expect(try await b2.nodeExists(nid("froma")))
        #expect(try await b2.syncInteger(SyncStateKey.joinUploadingBlobs) == 1)
        await engineB.stop()
        #expect(try await b2.syncInteger(SyncStateKey.joinUploadingBlobs) == 1)

        gate.open()
        let restarted = try await engine(b2, newRemote, clock: clock)
        await restarted.runDueWorkAndBlobTransfers()
        #expect(try await b2.syncInteger(SyncStateKey.joinUploadingBlobs) == nil)
        #expect(await inner.object(yBlob) != nil)
    }

    /// A blob of the join that keeps failing does not delay the device's own
    /// uploads: the join's uploads back off on their own.
    @Test func aFailingJoinBlobDoesNotDelayOwnUploads() async throws {
        let (newRemote, b2, yBlob, _) = try await joinLackingABlob()
        let clock = ManualClock()
        let engineB = try await engine(b2, newRemote, clock: clock)
        for _ in 0..<4 { await newRemote.inject(.init(.put, keyPrefix: yBlob)) }
        await engineB.runDueWorkAndBlobTransfers()
        let merged = try await b2.lastOwnSeq()
        // Failed three times: the next try is 8 s away.
        for seconds in [2, 4] {
            clock.advance(by: .seconds(seconds))
            await engineB.runDueWorkAndBlobTransfers()
        }
        #expect(try await b2.uploadedSeq() == merged)
        try await b2.addNode(nid("written"))
        await engineB.runDueWork()  // sees the new operation
        clock.advance(by: SyncPolicy().idleBeforeCut)
        await engineB.runDueWork()
        #expect(try await b2.uploadedSeq() == merged + 1)
        #expect(await newRemote.object(yBlob) == nil)
        #expect(try await b2.syncInteger(SyncStateKey.joinUploadingBlobs) == 1)
    }

    /// docs/storage-sync.md, Seed operations: re-seeding and joining write
    /// as many operations of at most 4 MiB as the graph needs, which every
    /// engine uploads and applies like any others.
    @Test func reseedAndJoinSplitLargeGraphs() async throws {
        let oldRemote = InMemoryObjectStore()
        let devices = try await makeDevices(2, remote: oldRemote)
        let (a, b) = (devices[0], devices[1])
        // About 5 MiB of labels on each device, in transactions of 1 MiB,
        // that the other never downloads.
        let padding = String(repeating: "p", count: 4000)
        for (device, name) in [(a, "a"), (b, "b")] {
            for batch in 0..<5 {
                try await device.store.write { tx in
                    for i in 0..<250 {
                        try tx.insertEdge(edge(name, "\(batch)-\(i)\(padding)", "\(name)\(i % 7)"))
                    }
                }
            }
            try await device.engine.flush()
            await device.engine.stop()
        }

        let newGraph = try await GraphStore.reseed(at: a.store.directory)
        let a2 = try await GraphStore.open(at: a.store.directory)
        let seeds = try await a2.operations(device: a2.deviceID, after: 0)
        #expect(seeds.count == 2)
        #expect(seeds.allSatisfy { $0.bytes.count <= GraphOperation.seedOperationSize })
        let newRemote = InMemoryObjectStore()
        let engineA = try #require(try await SyncEngine.startIfLockAvailable(
            store: a2, remote: newRemote, prefix: "graphs"))
        try await engineA.flush()
        await engineA.stop()
        #expect(await newRemote.segmentKeys().count == 2)

        try await GraphStore.joinReseeded(at: b.store.directory, graphID: newGraph)
        let b2 = try await GraphStore.open(at: b.store.directory)
        let engineB = try await engine(b2, newRemote)
        await engineB.runDueWork()
        #expect(try await b2.maintenance() == nil)
        try await engineB.flush()
        // B's re-adds, uploaded as two segments of one operation each
        let rejoined = await newRemote.segmentKeys().filter { $0.contains(b2.deviceID.hex) }
        #expect(rejoined.count == 2)
        for key in rejoined {
            let segment = try Segment.decode(try #require(await newRemote.object(key)))
            #expect(segment.operations.count == 1)
            #expect(segment.operations.allSatisfy { $0.count <= GraphOperation.seedOperationSize })
        }
        #expect(try await b2.edges().count == 2500)

        let a3 = try await GraphStore.open(at: a.store.directory)
        let engineA3 = try await engine(a3, newRemote)
        await engineA3.runDueWork()
        #expect(try await a3.materializedSnapshot() == b2.materializedSnapshot())
    }
}

/// Merge laws through the whole stack: devices edit at random and sync
/// through the fake object store in random orders, with failures; once
/// everyone has synced, all states are equal.
@Suite struct EngineConvergenceTests {
    @Test(arguments: 0..<8)
    func randomSyncConverges(seed: Int) async throws {
        var seeded = SeededRandom(seed: UInt64(seed) + 100)
        let remote = InMemoryObjectStore(pageSize: 3)
        let clock = ManualClock()
        let devices = try await makeDevices(3, remote: remote, clock: clock)
        let pool = ["n0", "n1", "n2", "n3"].map(nid)
        for _ in 0..<60 {
            let d = devices[Int(seeded.next() % 3)]
            switch seeded.next() % 6 {
            case 0:
                if seeded.next() % 4 == 0 { await remote.inject(.init(.put)) }
                try? await d.engine.flush()
            case 1:
                if seeded.next() % 4 == 0 { await remote.inject(.init(.get)) }
                await d.engine.trigger()
                await d.engine.runDueWork()
            case 2:
                let n = pool[Int(seeded.next() % 4)]
                try await d.store.setData(Data([UInt8(seeded.next() % 3)]), for: n)
            case 3:
                try await d.store.deleteNode(pool[Int(seeded.next() % 4)])
            case 4:
                try await d.store.removeEdge(
                    edge(pool[Int(seeded.next() % 4)], "e", pool[Int(seeded.next() % 4)]))
            default:
                try await d.store.insertEdge(
                    edge(pool[Int(seeded.next() % 4)], "e", pool[Int(seeded.next() % 4)]))
            }
            clock.advance(by: .milliseconds(Int64(seeded.next() % 2000)))
        }
        // Everyone uploads, then everyone downloads.
        await remote.clearFaults()
        clock.advance(by: .seconds(600))
        for d in devices { try await d.engine.flush() }
        for d in devices {
            await d.engine.trigger()
            await d.engine.runDueWork()
        }
        let expected = try await devices[0].store.materializedSnapshot()
        for d in devices {
            #expect(try await d.store.materializedSnapshot() == expected, "seed \(seed)")
            #expect(try await d.engine.status().pendingOperations == 0)
        }
    }
}

struct SeededRandom {
    var state: UInt64
    init(seed: UInt64) { state = seed }
    mutating func next() -> UInt64 {
        state &+= 0x9E37_79B9_7F4A_7C15
        var z = state
        z = (z ^ (z >> 30)) &* 0xBF58_476D_1CE4_E5B9
        z = (z ^ (z >> 27)) &* 0x94D0_49BB_1331_11EB
        return z ^ (z >> 31)
    }
}
