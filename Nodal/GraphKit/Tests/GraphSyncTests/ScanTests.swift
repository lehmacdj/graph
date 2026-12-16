import Foundation
import GraphStore
@testable import GraphSync
import Synchronization
import Testing

/// A listing of one device's segments that crosses a compaction. Everything
/// on the remote is written by hand: this prototype never compacts by itself
/// and writes no device statuses. The prototype readers
/// accept overlapping segments, skip a segment ending at or below their
/// version vector, and list again after a 404.
@Suite struct ScanTests {
    /// Device D wrote add-node operations 1-16. The remote holds 1-1, 2-2,
    /// X = 3-16 and B = 2-16, all valid segments of D. When `differs`, B holds
    /// a different add-node at seq 3 (one the format accepts) and the same
    /// operations elsewhere; otherwise it is a matching control. Keys sort by
    /// last then first seq, so pages of three end at B. Before the next page,
    /// a compaction that listed 1-1, 2-2 and X before B landed puts Y = 1-16
    /// from them and deletes them.
    @Test(arguments: [true, false])
    func listingAcrossACompaction(differs: Bool) async throws {
        let time = ManualTime()
        let graph = GraphID(uncheckedBytes: Data(repeating: 0x67, count: 16))
        let d = DeviceID(uncheckedBytes: Data(repeating: 0xdd, count: 16))
        let layout = RemoteLayout(prefix: "graphs", graph: graph)
        func op(_ seq: UInt64, _ name: String) -> Data {
            GraphOperation(
                device: d, seq: seq, hlc: HLC(wall: time.now, counter: UInt32(seq)),
                actions: [.addNode(nid(name))]
            ).encoded()
        }
        func segment(_ start: UInt64, _ operations: [Data]) -> (key: String, data: Data) {
            let segment = Segment(
                graph: graph, device: d, seqStart: start,
                seqEnd: start + UInt64(operations.count) - 1, operations: operations)
            let encoded = segment.encoded()
            return (layout.segmentKey(segment, encoded: encoded), encoded)
        }
        // The suffix keeps n1 and n10 distinct when nid pads with zeros.
        let original = (1...16).map { op($0, "n\($0)x") }
        var other = original
        if differs { other[2] = op(3, "b3") }
        let remote = HookedObjectStore(InMemoryObjectStore(pageSize: 3))
        let inner = remote.inner
        func put(_ start: UInt64, _ operations: [Data]) async throws -> String {
            let (key, data) = segment(start, operations)
            try await inner.put(key, data: data)
            return key
        }
        let one = try await put(1, [original[0]])
        let two = try await put(2, [original[1]])
        let x = try await put(3, Array(original[2...]))
        let b = try await put(2, Array(other[1...]))
        let y = segment(1, original)

        // The compaction runs before the crossing reader lists D's second page.
        let devicePrefix = layout.devicePrefix(d)
        let lists = Mutex(0)
        remote.beforeList.withLock {
            $0 = { prefix in
                guard prefix == devicePrefix, lists.withLock({ $0 += 1; return $0 }) == 2
                else { return }
                try await inner.put(y.key, data: y.data)
                for key in [one, two, x] { try await inner.delete(key) }
            }
        }

        // Open each listed segment and collect its operation at seq 3.
        func operationsAt3(_ keys: [String]) async throws -> [Data] {
            var found: [Data] = []
            for key in keys {
                let name = try #require(layout.parseSegmentKey(key))
                let data = try await inner.get(key)
                let segment = try Segment.validated(data, key: key, name: name, graph: graph)
                if segment.seqStart <= 3, 3 <= segment.seqEnd {
                    found.append(segment.operations[Int(3 - segment.seqStart)])
                }
            }
            return found
        }
        func reader(_ name: String) async throws -> GraphStore {
            try await GraphStore.create(
                at: temporaryGraphDirectory(name), mode: .synced, graphID: graph,
                options: .init(now: { time.now }))
        }

        // A page-level scan from v = 0, fetching each page's segments
        // before listing the next one, as the engine does.
        let startAfter = layout.startAfter(device: d, seq: 0)
        let first = try await inner.list(
            prefix: devicePrefix, delimiter: nil, startAfter: startAfter,
            continuationToken: nil, maxKeys: nil)
        #expect(try await operationsAt3([x]) == [original[2]])
        #expect(first.objects.map(\.key) == [one, two, b])
        #expect(first.nextContinuationToken == b)
        let crossingAt3 = try await operationsAt3(first.objects.map(\.key))

        // The engine's reader, whose listing crosses the compaction too.
        let crossing = try await reader("crossing")
        try await engine(crossing, remote).runDueWork()
        #expect(await inner.segmentKeys() == [y.key, b])

        let rest = try await inner.list(
            prefix: devicePrefix, delimiter: nil, startAfter: startAfter,
            continuationToken: first.nextContinuationToken, maxKeys: nil)
        #expect(rest.objects.isEmpty)
        #expect(rest.nextContinuationToken == nil)
        // Every request succeeded, yet only B was seen at seq 3.
        #expect(crossingAt3 == [other[2]])

        // A fresh scan sees Y then B, and both operations at seq 3.
        let all = try await inner.listAll(prefix: devicePrefix, startAfter: startAfter)
        #expect(all.objects.map(\.key) == [y.key, b])
        #expect(try await operationsAt3([y.key, b]) == [original[2], other[2]])

        let fresh = try await reader("fresh")
        try await engine(fresh, inner).runDueWork()

        for store in [crossing, fresh] {
            #expect(try await store.versionVector()[d] == 16)
            #expect(try await store.syncText(SyncStateKey.lastError) == nil)
        }
        let crossingNodes = try await crossing.nodes()
        let freshNodes = try await fresh.nodes()
        let common = Set((1...16).filter { $0 != 3 }.map { nid("n\($0)x") })
            .union([NID.origin])
        let expected = common.union([nid("n3x")])
        let competing = common.union([nid("b3")])
        #expect(freshNodes == expected)
        withKnownIssue("Both readers reach 16 but disagree at seq 3") {
            #expect(crossingNodes == freshNodes)
        } when: {
            differs && crossingNodes == competing && freshNodes == expected
        }
    }
}
