import Foundation
import GraphStore
@testable import GraphSync
import Testing

private let fixturesOutput = ProcessInfo.processInfo.environment["GRAPHKIT_FIXTURES_OUT"]
    .map { URL(filePath: $0) }

/// Writes the fixtures of docs/storage-sync-vectors/fixtures/graphkit, which
/// the CLI's tests open (cli/src/DAL/SQLite/FixturesSpec.hs), into the
/// directory that `GRAPHKIT_FIXTURES_OUT` names: generate-graphkit.sh runs
/// it. Without that variable it is skipped.
@Suite(.enabled(if: fixturesOutput != nil))
struct GraphKitFixtureGeneration {

    /// `graphkit/synced`: the database of a device A whose engine synced
    /// with devices B, C, D and E through an in-memory remote, and
    /// `graphkit/new-identity`: a copy of it after GraphKit took a new
    /// identity in it. The labels, NIDs and contents are those that the
    /// CLI's tests look for.
    @Test func synced() async throws {
        let out = try #require(fixturesOutput)
        let time = ManualTime()
        let clock = ManualClock()
        let remote = InMemoryObjectStore()
        let graph = GraphID.random()
        func device(_ name: String, time: ManualTime) async throws -> Device {
            let store = try await GraphStore.create(
                at: temporaryGraphDirectory(name), mode: .synced, graphID: graph,
                options: .init(now: { time.now }))
            return Device(store: store, engine: try await engine(store, remote, clock: clock))
        }
        let a = try await device("a", time: time)
        let b = try await device("b", time: time)

        // B: edges (café precomposed and with a combining accent), data, a
        // value of a node that A sets later too, and a node deleted with
        // its data.
        try await b.store.write { tx in
            try tx.insertEdge(edge(NID.origin, "from-b", "nodeB"))
            try tx.insertEdge(edge(NID.origin, "caf\u{E9}", "cafeNFC"))
            try tx.insertEdge(edge(NID.origin, "cafe\u{301}", "cafeNFD"))
        }
        try await b.store.setData(Data("written by B".utf8), for: nid("nodeB"))
        try await b.store.setData(Data("B's version".utf8), for: nid("shared"))
        try await b.store.insertEdge(edge(NID.origin, "lost", "lost"))
        try await b.store.setData(Data("lost in the remote".utf8), for: nid("lost"))
        try await b.store.setData(Data("deleted by B".utf8), for: nid("deleted"))
        try await b.store.deleteNode(nid("deleted"))
        try await b.engine.flush()
        // The remote loses a blob after B uploaded it.
        try await remote.delete(b.engine.layout.blobKey(BlobHash(of: Data("lost in the remote".utf8))))

        // A: its own edits, later than B's, and the rule "all" (pin_all).
        time.advance(by: 1000)
        try await a.store.insertEdge(edge(NID.origin, "from-a", "nodeA"))
        try await a.store.setData(Data("A's version".utf8), for: nid("shared"))
        try await a.store.setPinAll(true)
        await remote.setSimulatedClockOffset(45_000)
        try await a.engine.flush()
        await a.engine.blobTransfersFinished()
        // B's blob pinned singly too; a client wants the lost one.
        try await a.store.want(BlobHash(of: Data("written by B".utf8)), pinned: true)
        try await a.store.want(BlobHash(of: Data("lost in the remote".utf8)))
        await a.engine.runDueWorkAndBlobTransfers()

        // C's clock is an hour ahead: its operation stays deferred. D's is
        // two minutes ahead: its operation is deferred, then applied.
        let c = try await device("c", time: ManualTime(time.now + 3_600_000))
        try await c.store.insertEdge(edge(NID.origin, "from-c", "nodeC"))
        try await c.engine.flush()
        let d = try await device("d", time: ManualTime(time.now + 120_000))
        try await d.store.insertEdge(edge(NID.origin, "from-d", "nodeD"))
        try await d.engine.flush()
        await a.engine.trigger()
        await a.engine.runDueWorkAndBlobTransfers()
        time.advance(by: 61_000)
        clock.advance(by: .seconds(61))
        await a.engine.runDueWorkAndBlobTransfers()

        // E, written by hand: an operation with an action kind that version
        // 1 doesn't know (kept, its known action applied), an invalid one
        // (applied as nothing, with a notice), one of format version 2
        // (deferred, with a notice), and one that waits behind it.
        let e = DeviceID.random()
        let hlc = HLC(wall: time.now, counter: 0)
        let partial = GraphOperation(
            device: e, seq: 1, hlc: hlc,
            actions: [.addNode(nid("nodeE")), .unknown(kind: 99, fields: [1: .text("later")])])
        let invalid = GraphOperation(
            device: e, seq: 2, hlc: hlc, actions: [.addNode("not a NID")])
        let newer = CBOR.map([
            0: .unsigned(2), 1: .bytes(e.bytes), 2: .unsigned(3), 3: .unsigned(hlc.wall),
            4: .unsigned(0), 5: .array([]),
        ])
        let behind = GraphOperation(
            device: e, seq: 4, hlc: hlc, actions: [.addNode(nid("behind"))])
        let segment = Segment(
            graph: graph, device: e, seqStart: 1, seqEnd: 4,
            operations: [partial.encoded(), invalid.encoded(), newer.encoded(), behind.encoded()])
        let encoded = segment.encoded()
        try await remote.put(a.engine.layout.segmentKey(segment, encoded: encoded), data: encoded)
        await a.engine.trigger()
        await a.engine.runDueWorkAndBlobTransfers()

        // A's edits that are not uploaded: a removal of B's edge, an edge
        // and data of its own.
        time.advance(by: 1000)
        try await a.store.removeEdge(edge(NID.origin, "from-b", "nodeB"))
        try await a.store.insertEdge(edge(NID.origin, "pending", "pending"))
        try await a.store.setData(Data("not uploaded".utf8), for: nid("pending"))
        await a.engine.simulateExit()

        try Fixtures.write(a.store.directory, as: "graphkit/synced", to: out)

        // A copy of it, which takes a new identity when GraphKit opens it.
        let copy = temporaryGraphDirectory("copy")
        try FileManager.default.createDirectory(
            at: copy.deletingLastPathComponent(), withIntermediateDirectories: true)
        try FileManager.default.copyItem(at: out.appending(path: "graphkit/synced"), to: copy)
        let copied = try await GraphStore.open(at: copy, options: .init(now: { time.now }))
        #expect(copied.deviceID != a.store.deviceID)
        try Fixtures.write(copy, as: "graphkit/new-identity", to: out)
    }
}
