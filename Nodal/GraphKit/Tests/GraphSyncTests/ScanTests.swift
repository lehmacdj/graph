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

    private struct GroupedScan: Sendable, Equatable {
        var keys: [String] = [], opsAtTarget: [Data] = []
        var stalledEnd: UInt64? = nil, pages = 0, restarts = 0
        /// The values seen at the target, or nil when the scan stalled.
        var verdict: Set<Data>? { stalledEnd == nil ? Set(opsAtTarget) : nil }
    }

    private struct ScanFixture: Sendable {
        let wall = ManualTime().now
        let graph = GraphID(uncheckedBytes: Data(repeating: 0x67, count: 16))
        let device = DeviceID(uncheckedBytes: Data(repeating: 0xdd, count: 16))
        var layout: RemoteLayout { RemoteLayout(prefix: "graphs", graph: graph) }
        func op(_ seq: UInt64, _ name: String) -> Data {
            GraphOperation(
                device: device, seq: seq,
                hlc: HLC(wall: wall, counter: UInt32(seq)),
                actions: [.addNode(nid(name))]).encoded()
        }
        func seg(_ start: UInt64, _ ops: [Data]) -> (key: String, data: Data) {
            let s = Segment(
                graph: graph, device: device, seqStart: start,
                seqEnd: start + UInt64(ops.count) - 1, operations: ops)
            let data = s.encoded()
            return (layout.segmentKey(s, encoded: data), data)
        }
        func put(
            _ start: UInt64, _ ops: [Data], in s: InMemoryObjectStore
        ) async throws -> String {
            let (key, data) = seg(start, ops)
            try await s.put(key, data: data)
            return key
        }
        /// Candidate grouped-end reader from GroupScan.tla and Scan.Grouped.
        /// Lists by startAfter, drops the trailing end group on truncation,
        /// restarts on 404, and stalls on a single-end truncated page.
        func scan(
            _ remote: any ObjectStore, targetSeq: UInt64,
            maxKeys: Int? = nil, maxPages: Int = 16
        ) async throws -> GroupedScan {
            var afterEnd: UInt64 = 0, out = GroupedScan()
            while out.pages < maxPages {
                out.pages += 1
                let page = try await remote.list(
                    prefix: layout.devicePrefix(device), delimiter: nil,
                    startAfter: layout.startAfter(device: device, seq: afterEnd),
                    continuationToken: nil, maxKeys: maxKeys)
                let truncated = page.nextContinuationToken != nil
                let items = try page.objects.map { obj in
                    (key: obj.key, name: try #require(layout.parseSegmentKey(obj.key)))
                }
                guard let lo = items.first?.name.seqEnd, let hi = items.last?.name.seqEnd
                else { try #require(!truncated); return out }
                if truncated, lo == hi { out.stalledEnd = hi; return out }
                do {
                    for item in truncated ? items.filter({ $0.name.seqEnd < hi }) : items {
                        let s = try Segment.validated(
                            try await remote.get(item.key), key: item.key,
                            name: item.name, graph: graph)
                        out.keys.append(item.key)
                        if s.seqStart <= targetSeq, targetSeq <= s.seqEnd {
                            out.opsAtTarget.append(
                                s.operations[Int(targetSeq - s.seqStart)])
                        }
                    }
                } catch ObjectStoreError.notFound {
                    out = GroupedScan(pages: out.pages, restarts: out.restarts + 1)
                    afterEnd = 0
                    continue
                }
                guard truncated else { return out }
                afterEnd = hi - 1
            }
            Issue.record("Grouped scan hit page limit \(maxPages)")
            return out
        }
    }

    /// Proposed grouped-end scan across the same compaction replacement as
    /// `listingAcrossACompaction`, using `InMemoryObjectStore` with page size 3.
    @Test(arguments: [true, false])
    func groupedScanAcrossACompaction(differs: Bool) async throws {
        let f = ScanFixture()
        let original = (1...16).map { f.op($0, "n\($0)x") }
        var other = original
        if differs { other[2] = f.op(3, "b3") }
        let remote = HookedObjectStore(InMemoryObjectStore(pageSize: 3))
        let inner = remote.inner
        let one = try await f.put(1, [original[0]], in: inner)
        let two = try await f.put(2, [original[1]], in: inner)
        let x = try await f.put(3, Array(original[2...]), in: inner)
        let b = try await f.put(2, Array(other[1...]), in: inner)
        let y = f.seg(1, original)
        let devicePrefix = f.layout.devicePrefix(f.device)
        let lists = Mutex(0)
        remote.beforeList.withLock {
            $0 = { prefix in
                guard prefix == devicePrefix, lists.withLock({ $0 += 1; return $0 }) == 2
                else { return }
                try await inner.put(y.key, data: y.data)
                for key in [one, two, x] { try await inner.delete(key) }
            }
        }
        let result = try await f.scan(remote, targetSeq: 3)
        #expect(result == GroupedScan(
            keys: [one, two, y.key, b], opsAtTarget: [original[2], other[2]], pages: 2))
        #expect(await [inner.count(.list), inner.count(.get)] == [2, 4])
        #expect(await inner.segmentKeys() == [y.key, b])
        #expect((original[2] != other[2]) == differs)
        #expect(Set(result.opsAtTarget) == (
            differs ? [original[2], other[2]] : [original[2]]))
    }

    /// Single-end truncated pages stall safely while a slightly larger limit
    /// makes progress across the same live segments.
    @Test func groupedScanStallsOnSingleEndTruncatedPage() async throws {
        let f = ScanFixture()
        let original = (1...16).map { f.op($0, "n\($0)x") }
        var other = original
        other[2] = f.op(3, "b3")
        let store = InMemoryObjectStore(pageSize: 4)
        let y = try await f.put(1, original, in: store)
        let b = try await f.put(2, Array(other[1...]), in: store)
        let x = try await f.put(3, Array(original[2...]), in: store)
        let w = try await f.put(17, [f.op(17, "n17x")], in: store)
        let z = try await f.put(18, [f.op(18, "n18x")], in: store)
        let stalled = GroupedScan(stalledEnd: 16, pages: 1)
        for (limit, lists) in [(2, 1), (3, 2)] {
            let res = try await f.scan(store, targetSeq: 3, maxKeys: limit)
            #expect(res == stalled)
            #expect(await [store.count(.list), store.count(.get)] == [lists, 0])
        }
        let progress = try await f.scan(store, targetSeq: 3, maxKeys: 4)
        #expect(progress == GroupedScan(
            keys: [y, b, x, w, z],
            opsAtTarget: [original[2], other[2], original[2]], pages: 2))
        #expect(Set(progress.opsAtTarget) == [original[2], other[2]])
        #expect(await [store.count(.list), store.count(.get)] == [4, 5])
    }

    /// A stall after earlier pages passed leaves partial results that look
    /// like one value at seq 3 yet give no verdict. Without the later end the
    /// same last page is exactly full but untruncated, so the scan completes.
    @Test func groupedScanStallsAfterPartialProgress() async throws {
        let f = ScanFixture()
        let original = (1...16).map { f.op($0, "n\($0)x") }
        var other = original
        other[2] = f.op(3, "b3")
        let store = InMemoryObjectStore(pageSize: 3)
        let a = try await f.put(1, Array(original[..<2]), in: store)
        let c = try await f.put(3, Array(original[2..<4]), in: store)
        let y = try await f.put(1, original, in: store)
        let b = try await f.put(2, Array(other[1...]), in: store)
        let x = try await f.put(3, Array(original[2...]), in: store)
        let w = try await f.put(17, [f.op(17, "n17x")], in: store)
        let stalled = try await f.scan(store, targetSeq: 3)
        #expect(stalled == GroupedScan(
            keys: [a, c], opsAtTarget: [original[2]], stalledEnd: 16, pages: 2))
        #expect(stalled.verdict == nil)
        #expect(await [store.count(.list), store.count(.get)] == [2, 2])
        try await store.delete(w)
        let done = try await f.scan(store, targetSeq: 3)
        #expect(done == GroupedScan(
            keys: [a, c, y, b, x],
            opsAtTarget: [original[2], original[2], other[2], original[2]], pages: 2))
        #expect(done.verdict == [original[2], other[2]])
    }

    /// The trailing end group has several segments on the first page, so
    /// dropping just the last name would fetch part of the group twice.
    @Test func groupedScanDropsTheWholeTrailingGroup() async throws {
        let f = ScanFixture()
        let original = (1...16).map { f.op($0, "n\($0)x") }
        var other = original
        other[2] = f.op(3, "b3")
        let store = InMemoryObjectStore(pageSize: 4)
        let a = try await f.put(1, Array(original[..<2]), in: store)
        let y = try await f.put(1, original, in: store)
        let b = try await f.put(2, Array(other[1...]), in: store)
        let x = try await f.put(3, Array(original[2...]), in: store)
        let w = try await f.put(17, [f.op(17, "n17x")], in: store)
        let result = try await f.scan(store, targetSeq: 3)
        #expect(result == GroupedScan(
            keys: [a, y, b, x, w],
            opsAtTarget: [original[2], other[2], original[2]], pages: 2))
        #expect(await [store.count(.list), store.count(.get)] == [2, 5])
    }

    /// A 404 between LIST and GET restarts the scan from the beginning and
    /// discards what the first attempt fetched. The GET of x on page two
    /// lands after a compaction put Y and deleted 2-2 and x. The surviving
    /// 1-1 is behind the first attempt's cursor, so only a restart from 0
    /// lists it again.
    @Test func groupedScanRestartsAfterANotFoundBetweenListAndGet() async throws {
        let f = ScanFixture()
        let original = (1...16).map { f.op($0, "n\($0)x") }
        var other = original
        other[2] = f.op(3, "b3")
        let remote = HookedObjectStore(InMemoryObjectStore(pageSize: 3))
        let inner = remote.inner
        let one = try await f.put(1, [original[0]], in: inner)
        let two = try await f.put(2, [original[1]], in: inner)
        let b = try await f.put(2, Array(other[1...]), in: inner)
        let x = try await f.put(3, Array(original[2...]), in: inner)
        let y = f.seg(1, original)
        remote.beforeGet.withLock {
            $0 = { key in
                guard key == x else { return }
                try await inner.put(y.key, data: y.data)
                for gone in [two, x] { try await inner.delete(gone) }
            }
        }
        let result = try await f.scan(remote, targetSeq: 3)
        #expect(result == GroupedScan(
            keys: [one, y.key, b], opsAtTarget: [original[2], other[2]],
            pages: 3, restarts: 1))
        #expect(await [inner.count(.list), inner.count(.get)] == [3, 7])
    }
}
