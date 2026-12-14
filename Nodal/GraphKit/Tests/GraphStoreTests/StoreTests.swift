import Foundation
@testable import GraphStore
import Synchronization
import Testing

extension GraphStore {
    func count(_ table: String, where condition: String = "1") throws -> Int {
        Int(try db.row("SELECT count(*) FROM \(table) WHERE \(condition)")?.int(0) ?? 0)
    }

    func sql(_ statement: String) throws { try db.execute(statement) }

    func metaBlob(_ key: String) throws -> Data? { try tables.meta(key)?.blob }

    func metaInteger(_ key: String) throws -> Int64? { try tables.meta(key)?.int64 }
}

@Suite struct LocalModeTests {
    @Test func editsWithoutOperations() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory())
        #expect(try await store.mode() == .local)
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
        #expect(try await store.lastOwnSeq() == 2)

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

    @Test func enableSyncBacksEveryFactWithOneOperation() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory())
        let a = try await store.createNode()
        try await store.insertEdge(edge(a, "x", "b"))
        try await store.removeEdge(edge(a, "x", "b"))
        try await store.insertEdge(edge(NID.origin, "", a))
        try await store.setData(Data("d".utf8), for: a)
        let before = (try await store.edges(), try await store.nodes(), try await store.allData())
        #expect(try await store.lastOwnSeq() == 5)

        try await store.enableSync()
        #expect(try await store.mode() == .synced)
        #expect(try await store.edges() == before.0)
        #expect(try await store.nodes() == before.1)
        #expect(try await store.allData() == before.2)
        // seq restarts at 1, so other devices see a gap-free sequence.
        let ops = try await ownOperations(store)
        #expect(ops.count == 1)
        guard case .v1(let op, true) = try GraphOperation.decode(ops[0]) else {
            Issue.record("expected a fully decoded operation")
            return
        }
        #expect(op.seq == 1)
        // Add nodes a and b (b was added with the removed edge), add the
        // edge, set data.
        #expect(op.actions.count == 4)
        #expect(try await store.versionVector() == [store.deviceID: 1])
        #expect(try await store.count("tombstone") == 0)
        #expect(try await store.count("edge", where: "seq <> 1") == 0)
        await #expect(throws: GraphStoreError.alreadySynced) { try await store.enableSync() }

        // A local graph made by ge before it had synced mode has no
        // blob_want; switching adds it.
        let cli = try await GraphStore.create(at: temporaryGraphDirectory())
        try await cli.sql("DROP TABLE blob_want")
        try await cli.enableSync()
        try await cli.want(BlobHash(of: Data()))

        // A second device receiving the one operation has the same state.
        let other = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graphID: store.graphID)
        try await other.applyRemote(ops)
        #expect(try await other.materializedSnapshot() == store.materializedSnapshot())
    }

    /// docs/storage-sync.md, Seed operations: a graph too large for one
    /// operation is switched with several consecutive ones of at most 4 MiB.
    @Test func enableSyncSplitsALargeGraphIntoSeedOperations() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory())
        // About 6 MiB of labels.
        let padding = String(repeating: "l", count: 4000)
        try await store.write { tx in
            for i in 0..<1500 {
                try tx.insertEdge(edge(NID.origin, "\(i)\(padding)", nid("n\(i % 50)z")))
            }
        }
        try await store.setData(Data("d".utf8), for: nid("n1z"))
        let before = try await (store.edges(), store.nodes(), store.allData())

        try await store.enableSync()
        #expect(try await store.edges() == before.0)
        #expect(try await store.nodes() == before.1)
        #expect(try await store.allData() == before.2)
        let ops = try await ownOperations(store)
        #expect(ops.count == 2)
        var previous: HLC?
        var actions = 0
        for (i, bytes) in ops.enumerated() {
            #expect(bytes.count <= GraphOperation.seedOperationSize)
            guard case .v1(let op, true) = try GraphOperation.decode(bytes) else {
                Issue.record("expected a fully decoded operation")
                return
            }
            #expect(op.seq == UInt64(i + 1))
            #expect(op.device == store.deviceID)
            if let previous { #expect(previous < op.hlc) }
            previous = op.hlc
            actions += op.actions.count
        }
        // 50 nodes, 1500 edges and one data value
        #expect(actions == 1551)
        // The first operation is as full as the limit lets it be.
        #expect(ops[0].count > GraphOperation.seedOperationSize - 5000)
        #expect(try await store.versionVector() == [store.deviceID: 2])
        #expect(try await store.lastOwnSeq() == 2)
        #expect(try await store.clock() == previous)
        #expect(try await store.count("edge", where: "seq NOT IN (1, 2)") == 0)

        let other = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graphID: store.graphID)
        try await other.applyRemote(ops)
        #expect(try await other.materializedSnapshot() == store.materializedSnapshot())
    }
}

@Suite struct SyncedModeTests {
    @Test func oneOperationPerTransaction() async throws {
        let time = ManualTime()
        let store = try await makeDevices(1, time: time)[0]
        let (n, m) = try await store.write { tx in
            let n = try tx.createNode()
            let m = try tx.createNode()
            try tx.insertEdge(edge(n, "to", m))
            // Only making sure: redundant within the transaction.
            #expect(try !tx.ensureEdge(edge(n, "to", m)))
            return (n, m)
        }
        try await store.write { _ in }  // changes nothing, writes nothing
        let ops = try await ownOperations(store)
        #expect(ops.count == 1)
        guard case .v1(let op, true) = try GraphOperation.decode(ops[0]) else {
            Issue.record("expected one fully decoded operation")
            return
        }
        #expect(op.actions == [.addNode(n), .addNode(m), .addEdge(edge(n, "to", m))])
        #expect(op.seq == 1)
        #expect(op.hlc == HLC(wall: time.now, counter: 0))
        // Same physical time: the counter advances.
        try await store.removeEdge(edge(n, "to", m))
        #expect(try await store.clock() == HLC(wall: time.now, counter: 1))
        #expect(try await store.versionVector() == [store.deviceID: 2])
        #expect(try await store.count("op") == 2)

        // Uploaded operations are discarded locally.
        try await store.markUploaded(device: store.deviceID, through: 1, key: nil)
        #expect(try await store.count("op") == 1)
        #expect(try await store.uploadedSeq() == 1)
    }

    /// An add the user asks for writes a fresh tag even when the fact is live,
    /// so that it survives a concurrent removal that did not see it; writes
    /// that only make sure a fact exists write nothing then.
    @Test func explicitAddsAlwaysAdd() async throws {
        let devices = try await makeDevices(2)
        let (a, b) = (devices[0], devices[1])
        let e = edge("s", "l", "o")
        try await a.insertEdge(e)
        try await a.insertEdge(e)
        try await a.addNode(nid("n"))
        try await a.addNode(nid("n"))
        #expect(try await !a.write { try $0.ensureEdge(e) })
        #expect(try await !a.write { try $0.ensureNode(nid("n")) })
        try await a.setData(Data("d".utf8), for: nid("n"))
        var actions: [[GraphAction]] = []
        for bytes in try await ownOperations(a) {
            guard case .v1(let op, true) = try GraphOperation.decode(bytes) else {
                Issue.record("expected a valid operation")
                return
            }
            actions.append(op.actions)
        }
        #expect(actions == [
            [.addNode(nid("s")), .addNode(nid("o")), .addEdge(e)],
            [.addEdge(e)],  // endpoints exist: ensured, not added
            [.addNode(nid("n"))],
            [.addNode(nid("n"))],
            [.setData(node: nid("n"), blob: BlobRef(hash: BlobHash(of: Data("d".utf8)), size: 1))],
        ])

        // B removes the edge having seen only A's first add; A's second add,
        // concurrent with the removal, survives it.
        let first = try await ownOperations(a)
        try await b.applyRemote([first[0]])
        try await b.removeEdge(e)
        try await a.applyRemote(try await ownOperations(b))
        try await b.applyRemote(Array(first.dropFirst()))
        #expect(try await a.edges() == [e])
        #expect(try await b.edges() == [e])
    }

    @Test func deleteNodeRemovesEdgesTagsAndData() async throws {
        let store = try await makeDevices(1)[0]
        let n = try await store.createNode()
        try await store.insertEdge(edge(n, "a", "x"))
        try await store.insertEdge(edge("y", "b", n))
        try await store.insertEdge(edge(n, "self", n))
        try await store.setData(Data([1, 2, 3]), for: n)
        try await store.deleteNode(n)
        let ops = try await ownOperations(store)
        guard case .v1(let op, _) = try GraphOperation.decode(ops.last!) else { return }
        #expect(op.actions.count == 5)  // 3 edges, node tag, data
        #expect(op.actions.last == .setData(node: n, blob: nil))
        #expect(try await !store.nodeExists(n))
        // Inserting the edge added its endpoint x as a node, so x stays.
        #expect(try await store.nodeExists(nid("x")))
    }

    @Test func remoteOperationsAreAppliedAndDiscarded() async throws {
        let time = ManualTime()
        let devices = try await makeDevices(2, time: time)
        let (a, b) = (devices[0], devices[1])
        try await a.insertEdge(edge("p", "q", "r"))
        try await a.setData(Data("x".utf8), for: nid("p"))
        let ops = try await ownOperations(a)
        var report = try await b.applyRemote(ops)
        #expect(report.applied == 2)
        #expect(try await b.count("op") == 0)
        #expect(try await b.edges() == [edge("p", "q", "r")])
        #expect(try await b.dataState(of: nid("p")) == .remote(try #require(try await a.data(of: nid("p")))))
        // Duplicates are skipped.
        report = try await b.applyRemote(ops + ops)
        #expect(report.duplicates == 4)
        #expect(try await b.versionVector()[a.deviceID] == 2)
        // The receiver's clock moved past the received timestamps.
        #expect(try await b.clock() > a.clock())
    }

    @Test func gapsAreDeferredUntilFilled() async throws {
        let devices = try await makeDevices(2)
        let (a, b) = (devices[0], devices[1])
        for i in 0..<3 { try await a.addNode(nid("n\(i)")) }
        let ops = try await ownOperations(a)
        var report = try await b.applyRemote([ops[2], ops[1]])
        #expect(report.deferred == 2)
        #expect(try await b.deferredSummary().reasons == ["gap": 2])
        report = try await b.applyRemote([ops[0]])
        #expect(report.applied == 3)
        #expect(try await b.count("deferred") == 0)
        #expect(try await b.materializedSnapshot() == a.materializedSnapshot())
    }

    @Test func appliedOrDeferredRangesNeverOverflow() async throws {
        let store = try await makeDevices(1)[0]
        let other = DeviceID.random()
        #expect(try await !store.hasAppliedOrDeferred(device: other, seqStart: 0, seqEnd: 5))
        #expect(try await store.hasAppliedOrDeferred(device: other, seqStart: 0, seqEnd: 0))
        #expect(try await store.hasAppliedOrDeferred(device: other, seqStart: 4, seqEnd: 3))
    }

    @Test func addWinsOverConcurrentRemove() async throws {
        let devices = try await makeDevices(2)
        let (a, b) = (devices[0], devices[1])
        try await a.insertEdge(edge("s", "l", "o"))
        try await b.applyRemote(ownOperations(a))
        // B removes the edge it saw; concurrently A removes and re-adds it.
        try await b.removeEdge(edge("s", "l", "o"))
        try await a.removeEdge(edge("s", "l", "o"))
        try await a.insertEdge(edge("s", "l", "o"))
        try await a.applyRemote(ownOperations(b))
        try await b.applyRemote(ownOperations(a))
        #expect(try await a.edges() == [edge("s", "l", "o")])
        #expect(try await a.materializedSnapshot() == b.materializedSnapshot())
    }

    @Test func concurrentEdgeAddKeepsDeletedNode() async throws {
        let devices = try await makeDevices(2)
        let (a, b) = (devices[0], devices[1])
        let n = try await a.createNode()
        try await a.insertEdge(edge(NID.origin, "c", n))
        try await b.applyRemote(ownOperations(a))
        try await a.deleteNode(n)
        try await b.insertEdge(edge(n, "new", "z"))
        try await a.applyRemote(ownOperations(b))
        try await b.applyRemote(ownOperations(a))
        for store in [a, b] {
            #expect(try await store.nodeExists(n))
            #expect(try await store.edges() == [edge(n, "new", "z")])
        }
        #expect(try await a.materializedSnapshot() == b.materializedSnapshot())
    }

    @Test func removeBeforeAddIsTombstoned() async throws {
        let devices = try await makeDevices(3)
        let (a, b, c) = (devices[0], devices[1], devices[2])
        try await a.insertEdge(edge("s", "l", "o"))
        try await a.addNode(nid("lonely"))
        try await b.applyRemote(ownOperations(a))
        try await b.removeEdge(edge("s", "l", "o"))
        try await b.deleteNode(nid("lonely"))
        // C gets B's removals first.
        try await c.applyRemote(ownOperations(b))
        #expect(try await c.count("tombstone") == 2)
        try await c.applyRemote(ownOperations(a))
        #expect(try await c.edges().isEmpty)
        #expect(try await !c.nodeExists(nid("lonely")))
        #expect(try await c.materializedSnapshot() == b.materializedSnapshot())
    }

    @Test func dataIsLastWriterWins() async throws {
        let time = ManualTime()
        let devices = try await makeDevices(2, time: time)
        let (a, b) = (devices[0], devices[1])
        try await a.setData(Data("first".utf8), for: nid("n"))
        time.advance(by: 10)
        try await b.setData(Data("second".utf8), for: nid("n"))
        let opsA = try await ownOperations(a)
        let opsB = try await ownOperations(b)
        try await a.applyRemote(opsB)
        try await b.applyRemote(opsA)
        let winner = BlobHash(of: Data("second".utf8))
        #expect(try await a.data(of: nid("n"))?.hash == winner)
        #expect(try await b.data(of: nid("n"))?.hash == winner)
        #expect(try await a.materializedSnapshot() == b.materializedSnapshot())
    }

    @Test func driftDeferralAndRetryAtTheKnownTime() async throws {
        let fast = ManualTime(1_760_000_000_000 + 90_000)  // 90 s ahead
        let slow = ManualTime(1_760_000_000_000)
        let a = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced, options: .init(now: { fast.now }))
        let b = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graphID: a.graphID,
            options: .init(now: { slow.now }))
        try await a.addNode(nid("x"))
        try await a.addNode(nid("y"))
        let report = try await b.applyRemote(ownOperations(a))
        #expect(report.deferred == 2)
        let summary = try await b.deferredSummary()
        #expect(summary.count == 2)
        #expect(summary.reasons == ["clock drift": 1, "gap": 1])
        #expect(summary.maxSkew == 90_000)
        #expect(summary.nextRetryAt == slow.now + 30_000)
        // Not yet.
        slow.advance(by: 29_999)
        #expect(try await b.retryDeferred() == 0)
        // At wall − maxDrift the operation applies, and the one behind it.
        slow.advance(by: 1)
        #expect(try await b.retryDeferred() == 2)
        #expect(try await b.nodes() == [NID.origin, nid("x"), nid("y")])
        // The receive rule moved B's clock to the remote timestamp.
        #expect(try await b.clock().wall == fast.now)
    }

    /// The carry can happen during receive or on the next local edit.
    /// See verification/lean/Clock.lean.
    @Test(arguments: [UInt32.max, UInt32.max - 1])
    func carryAtTheDriftLimitDelaysTheNextEdit(counter: UInt32) async throws {
        let time = ManualTime()
        let devices = try await makeDevices(2, time: time)
        let a = devices[0], b = devices[1]
        let limit = time.now + HLC.maxDrift
        let op = GraphOperation(
            device: .random(), seq: 1, hlc: HLC(wall: limit, counter: counter),
            actions: [.addNode(nid("x"))])
        #expect(try await a.applyRemote([op.encoded()]).applied == 1)
        let afterReceive = counter == .max
            ? HLC(wall: limit + 1, counter: 0) : HLC(wall: limit, counter: .max)
        #expect(try await a.clock() == afterReceive)
        try await a.addNode(nid("y"))
        #expect(try await a.clock().wall == limit + 1)
        #expect(try await b.applyRemote(ownOperations(a)).deferred == 1)
        #expect(try await b.deferredSummary().nextRetryAt == time.now + 1)
        time.advance(by: 1)
        #expect(try await b.retryDeferred() == 1)
        #expect(try await b.nodes() == [NID.origin, nid("y")])
    }

    /// A backlog of deferred operations costs each retry and each apply
    /// only the next operation of each device (seq = its version vector
    /// entry + 1): the rest is neither decoded nor rewritten.
    @Test func deferredBacklogCostsOnlyEachDevicesNext() async throws {
        let time = ManualTime(1_760_000_000_000)
        let store = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced, options: .init(now: { time.now }))
        // A device whose clock runs two hours ahead, one operation a second.
        let fast = DeviceID(uncheckedBytes: Data(repeating: 0xfa, count: 16))
        let start = time.now + 2 * 3600 * 1000
        let n = 2000
        let backlog = (0..<n).map { i in
            GraphOperation(
                device: fast, seq: UInt64(i + 1),
                hlc: HLC(wall: start + UInt64(i) * 1000, counter: 0),
                actions: [.addNode(nid("f\(i)"))]
            ).encoded()
        }
        #expect(try await store.applyRemote(backlog).deferred == n)

        func cost(_ body: () async throws -> Void) async throws -> (decoded: Int, written: Int64) {
            let (decoded, written) = await (store.receivedOperationsDecoded, store.rowsWritten)
            try await body()
            return await (
                store.receivedOperationsDecoded - decoded, store.rowsWritten - written)
        }
        // An unrelated operation: it and the fast device's next one.
        let other = DeviceID(uncheckedBytes: Data(repeating: 0x01, count: 16))
        let apply = try await cost {
            try await store.applyRemote([GraphOperation(
                device: other, seq: 1, hlc: HLC(wall: time.now, counter: 0),
                actions: [.addNode(nid("x"))]).encoded()])
        }
        #expect(apply.decoded <= 2)
        #expect(apply.written < 10)
        let nothingDue = try await cost { let n = try await store.retryDeferred(); #expect(n == 0) }
        #expect(nothingDue.decoded <= 1)
        #expect(nothingDue.written == 0)
        var summary = DeferredSummary()
        let summarizing = try await cost { summary = try await store.deferredSummary() }
        #expect(summarizing.decoded <= 2)
        #expect(summary.count == n)
        #expect(summary.nextRetryAt == start - 60_000)
        #expect(summary.maxSkew == start + UInt64(n - 1) * 1000 - time.now)
        // Real time reaches the first operation: one applies at each retry.
        time.set(start - 60_000)
        for _ in 0..<3 {
            let retry = try await cost { let n = try await store.retryDeferred(); #expect(n == 1) }
            #expect(retry.decoded <= 2)
            #expect(retry.written < 10)
            time.advance(by: 1000)
        }
        #expect(try await store.count("deferred") == n - 3)
    }

    /// How many transactions applying operations of these sizes takes when
    /// each transaction takes operations while its budget of
    /// `applyBatchBytes` lasts (so at most one operation beyond it).
    func boundedTransactions(_ sizes: [Int]) -> Int {
        var transactions = 0
        var budget = 0
        for size in sizes {
            if budget <= 0 {
                transactions += 1
                budget = GraphStore.applyBatchBytes
            }
            budget -= size
        }
        return transactions
    }

    /// Operations of one device, each about 4 kB.
    func largeOperations(_ device: UInt8, wall: UInt64, count: Int = 500) -> [Data] {
        let padding = String(repeating: "p", count: 4000)
        return (1...count).map { i in
            GraphOperation(
                device: DeviceID(uncheckedBytes: Data(repeating: device, count: 16)),
                seq: UInt64(i), hlc: HLC(wall: wall, counter: UInt32(i)),
                actions: [.addEdge(edge("s", "\(i)\(padding)", "o"))]
            ).encoded()
        }
    }

    /// Applying many operations, and the deferred ones they make applicable,
    /// is split into transactions of bounded work (between which another
    /// writer, the CLI, can take the write lock; this test counts the
    /// transactions); deferred heads that cannot apply count for nothing.
    @Test func largeAppliesAreSplitIntoBoundedTransactions() async throws {
        let now: UInt64 = 1_760_000_000_000
        let store = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced, options: .init(now: { now }))
        let batch = largeOperations(1, wall: now)
        let expected = boundedTransactions(batch.map(\.count))
        #expect(expected >= 3)
        var transactions = await store.writeTransactions
        #expect(try await store.applyRemote(batch).applied == 500)
        // One more if the last one used up its budget: retrying the
        // deferred operations then takes a transaction of its own.
        #expect((expected...expected + 1).contains(await store.writeTransactions - transactions))
        // The same through deferred operations: all but the first wait for
        // it, and then apply. Ahead of them (in device order) waits a head
        // larger than a transaction's budget that can't apply (clock drift).
        let stuck = GraphOperation(
            device: DeviceID(uncheckedBytes: Data(repeating: 0, count: 16)), seq: 1,
            hlc: HLC(wall: now + 3600 * 1000, counter: 0),
            actions: [.addEdge(edge("s", String(repeating: "x", count: 600 << 10), "o"))]
        ).encoded()
        #expect(stuck.count > GraphStore.applyBatchBytes)
        #expect(try await store.applyRemote([stuck]).deferred == 1)
        let deferred = largeOperations(2, wall: now)
        #expect(try await store.applyRemote(Array(deferred.dropFirst())).deferred == 499)
        transactions = await store.writeTransactions
        #expect(try await store.applyRemote([deferred[0]]).applied == 500)
        #expect(await store.writeTransactions - transactions
            == boundedTransactions(deferred.map(\.count)))
        #expect(try await store.count("deferred") == 1)
    }

    /// When the engine starts it re-applies kept operations (perhaps many,
    /// after an upgrade) and retries the deferred ones (perhaps a large
    /// backlog, if it was not running when they became applicable), each in
    /// transactions of bounded work too.
    @Test func theStartUpRetryIsSplitIntoBoundedTransactions() async throws {
        let time = ManualTime()
        let directory = temporaryGraphDirectory()
        // An "old" reader that does not know add-edge keeps a large batch
        // of operations; another device's batch, stamped an hour ahead,
        // waits: the first for clock drift, the rest behind it.
        let old = try await GraphStore.create(
            at: directory, mode: .synced,
            options: .init(now: { time.now }, knownActionKinds: [2, 3, 4, 5]))
        let kept = largeOperations(1, wall: time.now)
        #expect(try await old.applyRemote(kept).applied == 500)
        let backlog = largeOperations(2, wall: time.now + 3600 * 1000)
        #expect(try await old.applyRemote(backlog).deferred == 500)
        time.advance(by: 3600 * 1000)
        let store = try await GraphStore.open(at: directory, options: .init(now: { time.now }))
        #expect(try await store.count("op") == 500)
        #expect(try await store.count("edge") == 0)
        let transactions = await store.writeTransactions
        try await store.applyKeptAndDeferredOperations()
        #expect(try await store.count("op") == 0)
        #expect(try await store.count("deferred") == 0)
        #expect(try await store.count("edge") == 1000)
        #expect(await store.writeTransactions - transactions
            == boundedTransactions(kept.map(\.count)) + boundedTransactions(backlog.map(\.count)))
    }

    /// A deferred head larger than a transaction's budget that cannot
    /// apply, ahead of another device's head: the budget counts applied
    /// work only, so the retry tries both once and ends.
    @Test(arguments: ["clock drift", "unknown format version"])
    func headsThatCannotApplyEndTheRetry(_ reason: String) async throws {
        let t0: UInt64 = 1_760_000_000_000
        // A clock that jumps three hours ahead after 10,000 reads, so that
        // a retry that loops without end returns, and fails, in this test.
        let reads = Mutex(0)
        let store = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced,
            options: .init(now: {
                reads.withLock { n in
                    n += 1
                    return n > 10_000 ? t0 + 3 * 3600 * 1000 : t0
                }
            }))
        func op(_ device: UInt8, wall: UInt64, labelBytes: Int) -> Data {
            GraphOperation(
                device: DeviceID(uncheckedBytes: Data(repeating: device, count: 16)), seq: 1,
                hlc: HLC(wall: wall, counter: 0),
                actions: [.addEdge(edge("s", String(repeating: "x", count: labelBytes), "o"))]
            ).encoded()
        }
        let ahead = t0 + 2 * 3600 * 1000  // two hours ahead
        var big = op(0x01, wall: ahead, labelBytes: 600 << 10)
        if reason != "clock drift" {
            big = try CBOR.decode(op(0x01, wall: t0, labelBytes: 600 << 10))
                .setting(0, .unsigned(2)).encoded()
        }
        #expect(big.count > GraphStore.applyBatchBytes)
        #expect(try await store.applyRemote([big]).deferred == 1)
        var transactions = await store.writeTransactions
        let small = op(0x02, wall: ahead, labelBytes: 10)
        #expect(try await store.applyRemote([small]).deferred == 1)
        #expect(await store.writeTransactions - transactions == 1)
        transactions = await store.writeTransactions
        #expect(try await store.retryDeferred() == 0)
        #expect(await store.writeTransactions - transactions == 1)
        #expect(try await store.count("deferred") == 2)
        #expect(reads.withLock { $0 } < 10_000)
    }

    @Test func unknownActionKindIsKeptAndReappliedAfterUpgrade() async throws {
        let dir = temporaryGraphDirectory()
        let time = ManualTime()
        // An "old" reader that does not know set-data (kind 5).
        let old = try await GraphStore.create(
            at: dir, mode: .synced,
            options: .init(now: { time.now }, knownActionKinds: [1, 2, 3, 4]))
        let writer = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graphID: old.graphID,
            options: .init(now: { time.now }))
        try await writer.write { tx in
            try tx.addNode(nid("n"))
            try tx.setData(BlobRef(hash: BlobHash(of: Data()), size: 0), for: nid("n"))
            try tx.insertEdge(edge("n", "l", "m"))
        }
        let ops = try await ownOperations(writer)
        try await old.applyRemote(ops)
        #expect(try await old.nodeExists(nid("n")))
        #expect(try await old.edges() == [edge("n", "l", "m")])  // index 2 still lines up
        #expect(try await old.data(of: nid("n")) == nil)
        #expect(try await old.count("op", where: "fully_decoded = 0") == 1)
        let kept = try await old.operations(device: writer.deviceID, after: 0)
        #expect(kept.map(\.bytes) == ops)  // original bytes, never re-encoded

        // "Upgrade": reopen with every kind known. Opening does not write, even
        // while another process holds the write lock; the engine re-applies.
        let upgraded = try await whileWriteLocked(dir) {
            try await GraphStore.open(at: dir, options: .init(now: { time.now }))
        }
        #expect(try await upgraded.data(of: nid("n")) == nil)
        try await upgraded.applyKeptAndDeferredOperations()
        #expect(try await upgraded.data(of: nid("n")) == writer.data(of: nid("n")))
        #expect(try await upgraded.count("op") == 0)
        #expect(try await upgraded.materializedSnapshot() == writer.materializedSnapshot())
    }

    @Test func unknownKeysKeepTheOperation() async throws {
        let store = try await makeDevices(1)[0]
        let device = DeviceID.random()
        // add-node with an unknown key 9 in the action.
        let bytes = CBOR.map([
            0: .unsigned(1), 1: .bytes(device.bytes), 2: .unsigned(1), 3: .unsigned(5),
            4: .unsigned(0), 5: .array([.map([0: .unsigned(3), 1: .text(nid("k")), 9: .null])]),
        ]).encoded()
        try await store.applyRemote([bytes])
        #expect(try await store.nodeExists(nid("k")))
        #expect(try await store.count("op", where: "fully_decoded = 0") == 1)
        // Applying it again is idempotent, and keeps it.
        let before = try await store.materializedSnapshot()
        let reopened = try await GraphStore.open(at: store.directory)
        try await reopened.applyKeptAndDeferredOperations()
        #expect(try await reopened.materializedSnapshot() == before)
        #expect(try await reopened.count("op") == 1)
    }

    @Test func unknownFormatVersionIsDeferred() async throws {
        let store = try await makeDevices(1)[0]
        let device = DeviceID.random()
        let v2 = CBOR.map([0: .unsigned(2), 1: .bytes(device.bytes), 2: .unsigned(1)]).encoded()
        let report = try await store.applyRemote([v2])
        #expect(report.deferred == 1)
        #expect(try await store.deferredSummary().reasons == ["unknown format version 2": 1])
    }

    @Test func malformedOperationsRollBackTheBatch() async throws {
        let devices = try await makeDevices(2)
        try await devices[0].addNode(nid("a"))
        let good = try await ownOperations(devices[0])
        await #expect(throws: GraphStoreError.self) {
            try await devices[1].applyRemote(good + [Data([0x9f, 0x01, 0xff])])
        }
        #expect(try await !devices[1].nodeExists(nid("a")))
    }

    @Test func localModeRefusesRemoteOperations() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory())
        await #expect(throws: GraphStoreError.notSynced) { try await store.applyRemote([]) }
    }
}

@Suite struct ChangeNotificationTests {
    @Test func inProcessAndExternalChanges() async throws {
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(at: dir, mode: .synced)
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

    @Test func fetchTreatsADamagedFileAsAbsent() async throws {
        let store = try await makeDevices(1)[0]
        let ref = try store.blobs.write(Data("content".utf8))
        try Data("damaged".utf8).write(to: store.blobs.url(for: ref.hash))
        await #expect(throws: GraphStoreError.syncEngineNotRunning) {
            _ = try await store.fetchBlob(ref.hash)
        }
    }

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

    @Test func fetchWithoutEngineFailsAtOnce() async throws {
        let store = try await makeDevices(1)[0]
        await #expect(throws: GraphStoreError.syncEngineNotRunning) {
            _ = try await store.fetchBlob(BlobHash(of: Data("missing".utf8)))
        }
    }

    @Test func fetchWaitsForTheEngine() async throws {
        let store = try await makeDevices(1)[0]
        let lock = try #require(try await EngineLock.tryAcquire(graph: store.directory))
        #expect(try EngineLock.isHeld(graph: store.directory))
        let content = Data("remote content".utf8)
        let hash = BlobHash(of: content)
        let missing = BlobHash(of: Data("gone".utf8))
        // A stand-in engine: reconciles wants whenever the database changes.
        let engine = Task {
            for await _ in DarwinNotification.observe() {
                for want in try await store.missingWantedBlobs() where want.error == nil {
                    if want.hash == hash {
                        try await store.storeDownloadedBlob(content, hash: hash)
                    } else {
                        try await store.recordBlobFailure(
                            want.hash, error: "Not found (HTTP 404, NoSuchKey)")
                    }
                }
            }
        }
        defer { engine.cancel() }
        let url = try await store.fetchBlob(hash, timeout: .seconds(10))
        #expect(try Data(contentsOf: url) == content)
        #expect(try await store.blobWant(hash) == nil)  // unpinned want removed
        await #expect(throws: GraphStoreError.blobFetchFailed(
            missing, reason: "Not found (HTTP 404, NoSuchKey)")) {
            _ = try await store.fetchBlob(missing, timeout: .seconds(10))
        }
        withExtendedLifetime(lock) {}
    }

    /// A client waiting for a blob notices the engine stopping (without
    /// polling) and fails a moment later, not at its timeout.
    @Test func fetchFailsWhenTheEngineStops() async throws {
        let store = try await makeDevices(1)[0]
        let lock = Mutex(try await EngineLock.tryAcquire(graph: store.directory))
        let hash = BlobHash(of: Data("never".utf8))
        let fetch = Task { try await store.fetchBlob(hash, timeout: .seconds(30)) }
        try await waitUntil { try await store.blobWant(hash) != nil }
        lock.withLock { $0 = nil }  // the engine stops
        let start = ContinuousClock.now
        await #expect(throws: GraphStoreError.blobFetchFailed(
            hash, reason: "the sync service stopped before it downloaded it "
                + "(sync-service-stopped)")) { _ = try await fetch.value }
        #expect(ContinuousClock.now - start < .seconds(10))
    }

    /// A client waiting for a blob goes on waiting when another engine
    /// takes over within the hand-over time (a service that waited for the
    /// lock), and gets the blob from it.
    @Test func fetchWaitsForAnEngineThatTakesOver() async throws {
        let store = try await makeDevices(1)[0]
        let lock = Mutex(try await EngineLock.tryAcquire(graph: store.directory))
        let content = Data("from the next engine".utf8)
        let hash = BlobHash(of: content)
        let fetch = Task { try await store.fetchBlob(hash, timeout: .seconds(30)) }
        try await waitUntil { try await store.blobWant(hash) != nil }
        lock.withLock { $0 = nil }
        let next = try #require(try await EngineLock.tryAcquire(graph: store.directory))
        try await Task.sleep(for: GraphStore.engineHandOverTime * 2)
        try await store.storeDownloadedBlob(content, hash: hash)
        #expect(try Data(contentsOf: try await fetch.value) == content)
        withExtendedLifetime(next) {}
    }

    /// Waiting for the engine lock to be free ends when it is, or when the
    /// waiter is cancelled.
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

    @Test func fetchTimesOut() async throws {
        let store = try await makeDevices(1)[0]
        let lock = try #require(try await EngineLock.tryAcquire(graph: store.directory))
        await #expect(throws: GraphStoreError.self) {
            _ = try await store.fetchBlob(BlobHash(of: Data("never".utf8)), timeout: .milliseconds(200))
        }
        withExtendedLifetime(lock) {}
    }

    /// Keeping everything downloaded is a device setting in `meta`, which
    /// a client writes; turning it off keeps the blobs pinned one by one.
    @Test func pinAllOffKeepsSinglePins() async throws {
        let devices = try await makeDevices(2)
        let (writer, store) = (devices[0], devices[1])
        let single = BlobHash(of: Data("single".utf8))
        try await store.want(single, pinned: true)
        try await writer.setData(Data("a".utf8), for: nid("a"))
        try await store.applyRemote(ownOperations(writer))
        try await store.setPinAll(true)
        #expect(try await store.metaInteger("pin_all") == 1)
        #expect(try await store.count("sync_state", where: "key = 'pin_all'") == 0)
        let a = BlobHash(of: Data("a".utf8))
        #expect(try await store.blobWant(a)?.pinned == true)
        // Pinned singly as well as by the rule.
        try await store.want(a, pinned: true)
        try await store.setPinAll(false)
        #expect(try await store.metaInteger("pin_all") == 0)
        #expect(try await store.blobWant(single)?.pinned == true)
        #expect(try await store.blobWant(a)?.pinned == true)
        try await store.unpin(a)
        #expect(try await store.blobWant(a) == nil)
        // Data that arrives while the rule is off is not pinned.
        try await writer.setData(Data("b".utf8), for: nid("b"))
        try await store.applyRemote(ownOperations(writer))
        #expect(try await store.blobWant(BlobHash(of: Data("b".utf8))) == nil)
    }

    /// Whether a want is a client's (which the engine serves first) and
    /// whether it is pinned, from the bits of `pinned`.
    @Test func wantsReadTheirReasons() async throws {
        let store = try await makeDevices(1)[0]
        let cases: [(bits: Int, pinned: Bool, wanted: Bool)] = [
            (4, false, true), (1, true, false), (2, true, false), (3, true, false),
            (5, true, true), (6, true, true), (7, true, true),
        ]
        for (i, c) in cases.enumerated() {
            let hash = BlobHash(of: Data([UInt8(i)]))
            try await store.sql(
                "INSERT INTO blob_want VALUES (x'\(hash.hex)', 0, \(c.bits), NULL, NULL, 0)")
            let want = try #require(try await store.blobWant(hash))
            #expect(want.pinned == c.pinned && want.wanted == c.wanted, "\(c.bits)")
        }
    }

    /// Unpinning, or turning the rule "all" off, keeps a want that a client
    /// waits for: a client's want is recorded as one (bit 4) until the blob
    /// is stored.
    @Test func unpinningKeepsAWantAClientWaitsFor() async throws {
        let store = try await makeDevices(1)[0]
        let (single, byRule) = (Data("single".utf8), Data("by rule".utf8))
        try await store.want(BlobHash(of: single), pinned: true)
        try await store.setData(byRule, for: nid("n"))
        try FileManager.default.removeItem(at: store.blobs.url(for: BlobHash(of: byRule)))
        try await store.setPinAll(true)
        for content in [single, byRule] {
            try await store.want(BlobHash(of: content))  // a client waits for it
        }
        try await store.unpin(BlobHash(of: single))
        try await store.setPinAll(false)
        for content in [single, byRule] {
            let want = try await store.blobWant(BlobHash(of: content))
            #expect(want != nil)
            #expect(want?.pinned == false)
            // Stored: nothing is waited for or pinned any more.
            try await store.storeDownloadedBlob(content, hash: BlobHash(of: content))
            #expect(try await store.blobWant(BlobHash(of: content)) == nil)
        }
        // A pinned blob that a client waited for stays pinned once stored.
        try await store.want(BlobHash(of: single), pinned: true)
        try FileManager.default.removeItem(at: store.blobs.url(for: BlobHash(of: single)))
        try await store.want(BlobHash(of: single))
        try await store.storeDownloadedBlob(single, hash: BlobHash(of: single))
        try await store.unpin(BlobHash(of: single))
        #expect(try await store.blobWant(BlobHash(of: single)) == nil)
    }

    /// Under the rule "all", data that a kept operation sets when it is
    /// applied again after an upgrade is pinned too.
    @Test func pinAllWantsDataOfReappliedOperations() async throws {
        let dir = temporaryGraphDirectory()
        let old = try await GraphStore.create(
            at: dir, mode: .synced, options: .init(knownActionKinds: [1, 2, 3, 4]))
        let writer = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graphID: old.graphID)
        try await writer.setData(Data("pin me".utf8), for: nid("n"))
        try await old.applyRemote(ownOperations(writer))
        try await old.setPinAll(true)
        #expect(try await old.count("blob_want") == 0)
        let upgraded = try await GraphStore.open(at: dir)
        try await upgraded.applyKeptAndDeferredOperations()
        #expect(try await upgraded.blobWant(BlobHash(of: Data("pin me".utf8)))?.pinned == true)
    }

    @Test func pinAllWantsArrivingData() async throws {
        let devices = try await makeDevices(2)
        try await devices[1].setPinAll(true)
        try await devices[0].setData(Data("pin me".utf8), for: nid("n"))
        try await devices[1].applyRemote(ownOperations(devices[0]))
        let wants = try await devices[1].missingWantedBlobs()
        #expect(wants.map(\.hash) == [BlobHash(of: Data("pin me".utf8))])
        #expect(wants.first?.pinned == true)
    }
}

@Suite struct HLCLawTests {
    @Test func localEventsStrictlyIncrease() {
        var rng = SplitMix64(seed: 7)
        var clock = HLC.zero
        for _ in 0..<10_000 {
            let now = rng.next() % 1000
            let next = clock.localEvent(now: now)
            #expect(next > clock)
            #expect(next.wall >= now)
            clock = next
        }
    }

    @Test func receiveDominatesBothAndStaysNearNow() {
        var rng = SplitMix64(seed: 11)
        for _ in 0..<10_000 {
            let now = 1_000_000 + rng.next() % 1_000_000
            let local = HLC(wall: now - 500_000 + rng.next() % 1_000_000,
                            counter: UInt32(rng.next() % 3))
            let remote = HLC(wall: now - 500_000 + rng.next() % 600_000,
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
