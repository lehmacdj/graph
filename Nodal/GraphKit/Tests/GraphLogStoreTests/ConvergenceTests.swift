import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore

/// An action of a change, on every device.
private struct Tag: Hashable {
    let change: ChangeID
    let index: UInt64
}

/// The state as docs/storage-sync-next/merge-semantics.md defines it, computed
/// from a set of changes without the tables.
private struct Model {
    var facts: [Tag: String] = [:]
    var killed: Set<Tag> = []
    var times: [NodeID: NodeTimes] = [:]

    init(_ changes: [ChangeID: LogOperation]) {
        for (id, operation) in changes {
            func tags(_ listed: [ActionTag]) -> [Tag] {
                listed.map {
                    switch $0 {
                    case .own(let index): Tag(change: id, index: index)
                    case .other(let change, let index): Tag(change: change, index: index)
                    }
                }
            }
            for (index, action) in operation.actions.enumerated() {
                let tag = Tag(change: id, index: UInt64(index))
                let time = operation.timestamp
                switch action {
                case .addEdge(let edge):
                    facts[tag] = "\(edge)"
                    touch(edge.source, time)
                    touch(edge.sink, time)
                case .removeEdge(let edge, let removed):
                    killed.formUnion(tags(removed))
                    touch(edge.source, time)
                    touch(edge.sink, time)
                case .addNode(let node, let created, _):
                    facts[tag] = "\(node)"
                    touch(node, time)
                    let created = min(created ?? time, time)
                    times[node]!.created = min(times[node]!.created ?? created, created)
                case .removeNode(let node, let removed):
                    killed.formUnion(tags(removed))
                    touch(node, time)
                case .setData(let node, let content, let replaces):
                    killed.formUnion(tags(replaces))
                    facts[tag] = "\(node) \(content)"
                    touch(node, time)
                }
            }
        }
        for tag in killed { facts[tag] = nil }
    }

    private mutating func touch(_ node: NodeID, _ time: HLC) {
        times[node, default: NodeTimes()].modified = max(times[node]?.modified ?? time, time)
    }
}

extension LogStore {
    fileprivate func facts() throws -> [Tag: String] {
        var facts: [Tag: String] = [:]
        func add(_ query: String, _ text: (SQLRow) throws -> String) throws {
            for row in try db.rows(query) {
                let tag = Tag(change: ChangeID(bytes: row.blob(0))!, index: UInt64(row.int(1)))
                facts[tag] = try text(row)
            }
        }
        try add("SELECT id, idx, s, l, o FROM edge JOIN change c ON c.n = change") {
            "\(LogEdge(source: NodeID($0.text(2))!, label: NodeID($0.text(3))!, sink: NodeID($0.text(4))!))"
        }
        try add("SELECT id, idx, node.n FROM node JOIN change c ON c.n = change") { $0.text(2) }
        try add("SELECT id, idx, data.n, change FROM data JOIN change c ON c.n = change") { row in
            let version = try dataVersions(of: NodeID(row.text(2))!).first {
                $0.tag == LocalTag(change: row.int(3), index: UInt64(row.int(1)))
            }
            return "\(row.text(2)) \(version!.content)"
        }
        return facts
    }
}

private struct SplitMix: RandomNumberGenerator {
    var state: UInt64
    mutating func next() -> UInt64 {
        state &+= 0x9e37_79b9_7f4a_7c15
        var z = state
        z = (z ^ (z >> 30)) &* 0xbf58_476d_1ce4_e5b9
        z = (z ^ (z >> 27)) &* 0x94d0_49bb_1331_11eb
        return z ^ (z >> 31)
    }
}

@Suite struct ConvergenceTests {
    /// Devices that edit a few nodes and get each other's changes late, twice
    /// and out of order all come to the state that the definition gives.
    @Test(arguments: 0..<12) func randomHistories(_ seed: UInt64) async throws {
        var random = SplitMix(state: seed)
        let scratch = try Scratch()
        // A small item cap makes most operations span rows.
        let stores = try ["a", "b", "c"].map {
            try scratch.store($0, mode: .synced, itemCap: seed.isMultiple(of: 2) ? nil : 200)
        }
        for _ in 0..<120 {
            scratch.advance(Int64.random(in: 0...3, using: &random))
            let store = stores.randomElement(using: &random)!
            if Int.random(in: 0..<3, using: &random) > 0 {
                let picks = (0..<9).map { _ in Int.random(in: 0..<5, using: &random) }
                try await store.write { change in
                    for pick in 0..<(picks[0] / 2 + 1) {
                        let e = edge(picks[1 + pick], picks[2 + pick], picks[3 + pick])
                        switch (picks[4 + pick] + pick) % 7 {
                        case 0, 1: try change.insertEdge(e)
                        case 2: try change.removeEdge(e)
                        case 3: try change.deleteNode(e.source)
                        case 4: try change.addNode(e.sink, created: HLC(wall: -5, counter: 0))
                        case 5: try change.setData(.inline(Data([UInt8(picks[8])])), of: e.sink)
                        default: try change.setData(.deleted, of: e.sink)
                        }
                    }
                }
            } else {
                let other = stores.randomElement(using: &random)!
                let changes = try await other.ownChanges()
                if other === store || changes.isEmpty { continue }
                let some = changes.shuffled(using: &random)
                    .prefix(Int.random(in: 1...changes.count, using: &random))
                try await store.receive(
                    Array(some), from: try await other.deviceID(),
                    at: UInt64.random(in: 1...1_000, using: &random))
            }
        }
        var log: [ChangeID: LogOperation] = [:]
        for store in stores {
            for bytes in try await store.ownChanges() {
                let operation = try #require(LogOperation.decode(bytes).valid)
                log[id(bytes)] = operation
            }
            for other in stores where other !== store { try await store.receiveAll(from: other) }
        }
        let model = Model(log)
        let state = try await stores[0].state()
        for store in stores {
            #expect(try await store.state() == state)
            #expect(try await store.count("tombstone") == 0)
            #expect(try await store.count("change") == log.count)
            try await store.expectRebuilds()
        }
        #expect(try await stores[0].facts() == model.facts)
        for (node, times) in model.times {
            #expect(try await stores[0].times(of: node) == times)
        }
    }

    /// Segments that arrive together leave what they leave one by one, whichever of them
    /// hold the same changes, no change, or aren't valid.
    @Test(arguments: 0..<12) func segmentsTogether(_ seed: UInt64) async throws {
        var random = SplitMix(state: seed)
        let scratch = try Scratch()
        let writers = try ["a", "b"].map { try scratch.store($0, mode: .synced) }
        for _ in 0..<60 {
            scratch.advance(1)
            let index = Int.random(in: 0..<2, using: &random)
            let picks = (0..<4).map { _ in Int.random(in: 0..<4, using: &random) }
            try await writers[index].write { change in
                let e = edge(picks[0], picks[1], picks[2])
                switch picks[3] {
                case 0: try change.removeEdge(e)
                case 1: try change.deleteNode(e.source)
                default: try change.insertEdge(e)
                }
                // So that no change is empty.
                try change.setData(.inline(Data([UInt8(picks[0])])), of: e.sink)
            }
            if picks[3] == 3 { try await writers[1 - index].receiveAll(from: writers[index]) }
        }
        var segments: [(bytes: Data, device: DeviceID, positions: ClosedRange<UInt64>)] = []
        for writer in writers {
            let (changes, device) = (try await writer.ownChanges(), try await writer.deviceID())
            for position in changes.indices {
                var some = Array(changes[position...].prefix(Int.random(in: 0...3, using: &random)))
                if Int.random(in: 0..<8, using: &random) == 0 { some.append(Data([0xa0])) }
                let first = UInt64(position * 10 + 1)
                let positions = first...(first + UInt64(max(some.count, 1)) - 1)
                var bytes = LogSegment.encode(
                    graph: testGraph, device: device, positions: positions, operations: some)
                if Int.random(in: 0..<8, using: &random) == 0 { bytes.removeLast() }
                segments.append((bytes, device, positions))
            }
        }
        segments.shuffle(using: &random)
        let alone = try scratch.store("alone", mode: .synced)
        let together = try scratch.store("together", mode: .synced)
        var expected: [String] = [], verdicts: [String] = []
        for (bytes, device, positions) in segments {
            let verdict = try await alone.receive(
                segment: ByteSource(bytes), of: device, positions: positions, tag: testTag(bytes))
            expected.append("\(verdict)")
        }
        var rest = segments[...]
        while !rest.isEmpty {
            let some = Array(rest.prefix(Int.random(in: 1...20, using: &random)))
            rest = rest.dropFirst(some.count)
            verdicts += try await together.receive(some.map { bytes, device, positions in
                LogStore.OpenedSegment(
                    ByteSource(bytes), of: device, positions: positions, tag: testTag(bytes))
            }).map { "\($0)" }
        }
        #expect(verdicts == expected)
        #expect(try await together.state() == alone.state())
        for query in [
            "SELECT * FROM segment ORDER BY n", "SELECT * FROM segment_change ORDER BY 1, 2",
        ] {
            #expect(try await together.rows(query) == alone.rows(query))
        }
        #expect(try await together.notices() == alone.notices())
        try await together.expectRebuilds()
    }

    /// Every kind of change that can arrive, in two orders. With
    /// `GRAPHS_TO_KEEP`, the graphs stay there for a check by another program.
    @Test func everyKindOfChange() async throws {
        let scratch = try Scratch("every-kind-of-change")
        let (a, b, c) = (otherDevice, testDevice(5), testDevice(6))
        let now: Int64 = 1_760_000_000_000
        func text(_ text: String) -> DataContent { .inline(Data(text.utf8)) }

        let first = try operation(device: a, [
            .addNode(node(1), created: HLC(wall: 5, counter: 0)), .addNode(node(2), created: nil),
            .addEdge(edge(1, 2, 3)), .setData(node(1), text("a"), replaces: []),
        ])
        let removal = try operation(device: b, counter: 1, [
            .removeNode(node(2), removed: [.other(id(first), 1)]),
            .removeEdge(edge(1, 2, 3), removed: [.other(id(first), 2)]),
            .setData(node(1), text("b"), replaces: [.other(id(first), 3)]),
        ])
        let concurrent = try operation(device: c, counter: 2, previous: id(first), [
            .setData(node(1), text("c"), replaces: [.other(id(first), 3)]),
            .addEdge(edge(1, 2, 3)),
        ])
        let removesItsOwn = try operation(device: b, counter: 2, previous: id(removal), [
            .addNode(node(4), created: nil), .addEdge(edge(4, 1, 1)),
            .setData(node(4), text("x"), replaces: []),
            .removeNode(node(4), removed: [.own(0)]),
            .removeEdge(edge(4, 1, 1), removed: [.own(1)]),
            .setData(node(4), text("y"), replaces: [.own(2)]),
        ])
        let invalid = rawOperation([4: .unsigned(1 << 40)])
        let invalidBefore = try operation(
            device: b, counter: 3, [.removeNode(node(5), removed: [.other(id(invalid), 0)])])
        let invalidAfter = try operation(
            device: c, counter: 3, [.removeNode(node(6), removed: [.other(id(invalid), 1)])])
        let newer = rawOperation([0: .unsigned(2)])
        let removesFromNewer = try operation(
            device: c, counter: 4, [.removeNode(node(7), removed: [.other(id(newer), 0)])])
        let ahead = try operation(
            device: a, wall: now + 60_001, [.addNode(node(8), created: nil)])
        let removesFromAhead = try operation(
            device: b, counter: 5, [.removeNode(node(8), removed: [.other(id(ahead), 0)])])
        let removesFromUnknown = try operation(
            device: a, counter: 5, [.removeNode(node(9), removed: [.other(.random(), 3)])])
        let large = try operation(
            device: a, counter: 6, (20..<60).map { .addNode(node($0), created: nil) })
        let imported = try operation(
            device: c, counter: 7, isImport: true,
            [.addNode(node(10), created: HLC(wall: 7, counter: 0)), .addEdge(edge(10, 1, 1))])
        let changes = [
            removal, large, invalidBefore, concurrent, removesFromAhead, first, invalid,
            removesFromNewer, removesItsOwn, invalidAfter, ahead, newer, removesFromUnknown,
            imported,
        ]

        var states: [[String]] = []
        for (name, order) in [("one", changes), ("reversed", changes.reversed())] {
            let store = try scratch.store(name, mode: .synced, itemCap: 200)
            for (position, change) in order.enumerated() {
                try await store.receive([change], from: a, at: UInt64(position + 1))
                // twice
                if position % 3 == 0 {
                    try await store.receive([change], from: b, at: UInt64(position + 1))
                }
            }
            #expect(try await store.change(id(large))?.count == large.count)
            #expect(try await store.count("change_part") > 1)
            let counts = try await store.rows(
                "SELECT state, count(*) FROM change GROUP BY state ORDER BY state")
            #expect(counts == [[0, 1], [2, 1], [3, 12], [4, 1]].map {
                $0.map(SQLValue.integer)
            })
            // of the newer one and the unknown one
            #expect(try await store.count("tombstone") == 2)
            #expect(try await store.nodeExists(node(4)))
            #expect(try await store.dataVersions(of: node(1)).map(\.content) == [text("b"), text("c")])
            try await store.expectRebuilds()
            states.append(try await store.state())
        }
        #expect(states[0] == states[1])
    }
}
