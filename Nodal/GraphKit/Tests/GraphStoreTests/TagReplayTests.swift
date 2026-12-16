import Foundation
@testable import GraphStore
import Testing

/// Check the node and edge tags and tombstones against `Tags.interpret`
/// in verification/lean/Tags.lean. This prototype's data has no tags.
@Suite struct TagReplayTests {
    fileprivate enum Fact: Hashable, Sendable {
        case edge(GraphEdge)
        case node(String)
    }

    fileprivate struct Row: Hashable, Sendable {
        let tag: ActionTag
        let fact: Fact
    }

    fileprivate struct TagState: Equatable, Sendable {
        var live: Set<Row>
        var dead: Set<ActionTag>
    }

    /// Take the union of all adds and subtract the union of all kills.
    fileprivate static func interpret(_ ops: [GraphOperation]) -> TagState {
        var added: Set<Row> = []
        var killed: Set<ActionTag> = []
        for op in ops {
            for (i, action) in op.actions.enumerated() {
                let tag = ActionTag(device: op.device, seq: op.seq, index: UInt64(i))
                switch action {
                case .addEdge(let e): added.insert(Row(tag: tag, fact: .edge(e)))
                case .addNode(let n): added.insert(Row(tag: tag, fact: .node(n)))
                case .removeEdge(_, let r), .removeNode(_, let r): killed.formUnion(r)
                case .setData: break
                case .unknown: Issue.record("Expected only known actions")
                }
            }
        }
        return TagState(live: added.filter { !killed.contains($0.tag) }, dead: killed)
    }

    /// Tags.fixed_kill_misses_moved_add. Fabricate a removal the format
    /// accepts. The local add has never been uploaded.
    @Test func fixedRemovalBeforeRenumberedAdd() async throws {
        let time = ManualTime()
        let devices = try await makeDevices(2, time: time)
        let store = devices[0], reader = devices[1]
        let old = store.deviceID
        let target = nid("target")
        let tag = ActionTag(device: old, seq: 1, index: 0)
        let removal = GraphOperation(
            device: DeviceID(uncheckedBytes: Data(repeating: 0xaa, count: 16)),
            seq: 1, hlc: HLC(wall: time.now, counter: 0),
            actions: [.removeNode(target, removed: [tag])])
        let fixed = removal.encoded()
        try await store.applyRemote([fixed])
        try await store.addNode(target)
        #expect(try await store.uploadedSeq() == 0)
        #expect(try await store.tagState() == TagState(live: [], dead: [tag]))

        try await store.takeNewIdentity(replacing: old)
        let renamed = try await ownOperations(store)
        let moved = ActionTag(device: store.deviceID, seq: 1, index: 0)
        try await reader.applyRemote([fixed] + renamed)
        let replayed = try await reader.tagState()
        let copied = try await store.tagState()
        #expect(replayed == TagState(
            live: [Row(tag: moved, fact: .node(target))], dead: [tag]))
        withKnownIssue("The copy moved a tombstone from a fixed removal") {
            #expect(copied == replayed)
        } when: {
            copied == TagState(live: [], dead: [moved])
        }
    }

    /// Tags.old_add. Both writers remove the same observed add. Exercise
    /// the store directly, independently of how a copy is detected.
    @Test(arguments: [false, true])
    func originalAddAfterRenumbering(removedElsewhere: Bool) async throws {
        let devices = try await makeDevices(3)
        let copy = devices[0], other = devices[1], reader = devices[2]
        let old = copy.deviceID
        let target = nid("target")
        try await copy.addNode(target)
        let original = try await ownOperations(copy)
        #expect(try await copy.deleteNode(target))
        if removedElsewhere {
            try await other.applyRemote(original)
            #expect(try await other.deleteNode(target))
        }
        let fixed = try await ownOperations(other)
        try await copy.applyRemote(fixed)
        let tag = ActionTag(device: old, seq: 1, index: 0)
        #expect(try await copy.tagState() == TagState(live: [], dead: [tag]))
        try await copy.takeNewIdentity(replacing: old)
        let renamed = try await ownOperations(copy)
        try await reader.applyRemote(fixed + renamed)
        #expect(try await !copy.nodeExists(target))
        #expect(try await !reader.nodeExists(target))

        // The original now supplies its add but never its local removal.
        try await copy.applyRemote(original)
        try await reader.applyRemote(original)
        let moved = ActionTag(device: copy.deviceID, seq: 1, index: 0)
        let copied = try await copy.tagState()
        let replayed = try await reader.tagState()
        try await reader.checkTagReplay(fixed + renamed + original)
        #expect(try await reader.nodeExists(target) == !removedElsewhere)
        let resurrected = TagState(
            live: [Row(tag: tag, fact: .node(target))], dead: [moved])
        withKnownIssue("Moving the local removal lost the other device's kill") {
            #expect(copied == replayed)
        } when: {
            removedElsewhere && copied == resurrected
                && replayed == TagState(live: [], dead: [tag, moved])
        }
    }

    /// Handoff in Tags.lean. The writer keeps tags through "boundary" and
    /// renumbers the rest. Supply an old prefix directly to each
    /// reader, as a later restore could. This exercises the tag algebra
    /// without assuming the prototype has a status or export format.
    @Test(arguments: 0...4)
    func removalAfterHandoff(boundary: Int) async throws {
        let devices = try await makeDevices(6)
        let writer = devices[0]
        let old = writer.deviceID
        let edits = 1...4
        func name(_ i: Int) -> String { nid("n\(i)") }
        for i in edits { try await writer.addNode(name(i)) }
        let original = try await ownOperations(writer)
        try #require(original.count == edits.count)
        if boundary > 0 {
            try await writer.markUploaded(
                device: old, through: UInt64(boundary), key: nil)
        }
        try await writer.takeNewIdentity(replacing: old)
        let new = writer.deviceID
        try #require(new != old)
        let suffix = try await ownOperations(writer)
        try #require(suffix.count == edits.count - boundary)

        func added(_ i: Int, under device: DeviceID) -> Row {
            let seq = device == old ? i : i - boundary
            let tag = ActionTag(device: device, seq: UInt64(seq), index: 0)
            return Row(tag: tag, fact: .node(name(i)))
        }
        let retained = Set(edits.prefix(boundary).map { added($0, under: old) })
        let moved = Set(edits.dropFirst(boundary).map { added($0, under: new) })
        let known = retained.union(moved)
        #expect(try await writer.tagState() == TagState(live: known, dead: []))

        for i in edits { #expect(try await writer.deleteNode(name(i))) }
        let log = try await ownOperations(writer)
        let kills = Set(known.map(\.tag))
        #expect(try await writer.tagState() == TagState(live: [], dead: kills))

        for (head, reader) in devices.dropFirst().enumerated() {
            let prefix = Array(original.prefix(head))
            let seen = Set(edits.prefix(head).map { added($0, under: old) })
            try await reader.applyRemote(prefix + suffix)
            #expect(try await reader.tagState() ==
                TagState(live: seen.union(moved), dead: []), "head \(head)")

            // Old tags beyond the boundary escaped every removal.
            let remaining = seen.subtracting(retained)
            let expected = TagState(live: remaining, dead: kills)
            try await reader.applyRemote(Array(log.dropFirst(suffix.count)))
            #expect(try await reader.tagState() == expected, "head \(head)")

            // Replay the whole new log first, with the old adds last.
            try await reader.beginRebuild()
            try await reader.applyRemote(log + prefix)
            try await reader.finishRebuild()
            #expect(try await reader.tagState() == expected, "head \(head)")
        }
    }

    @Test func tagTablesMatchSetSemanticsOfApplicablePrefixes() async throws {
        let time = ManualTime()
        let store = try await makeDevices(1, time: time)[0]
        let a = DeviceID(uncheckedBytes: Data(repeating: 0xaa, count: 16))
        let b = DeviceID(uncheckedBytes: Data(repeating: 0xbb, count: 16))
        func op(_ d: DeviceID, _ seq: UInt64, _ actions: GraphAction...) -> GraphOperation {
            GraphOperation(
                device: d, seq: seq, hlc: HLC(wall: time.now, counter: UInt32(seq)),
                actions: actions)
        }
        func tag(_ d: DeviceID, _ seq: UInt64, _ i: UInt64) -> ActionTag {
            ActionTag(device: d, seq: seq, index: i)
        }
        let e1 = edge("x", "l", "y"), e2 = edge("x", "m", "y"), e3 = edge("y", "l", "x")
        let n = nid("n"), m = nid("m")

        // These hand-written operations omit the endpoint tags a local
        // writer would add. The tags of edges are independent of them.
        let a1 = op(a, 1, .addEdge(e1), .addNode(n))
        // Removes only the add of e1 that A saw.
        let a2 = op(a, 2, .removeEdge(e1, removed: [tag(a, 1, 0)]))
        let a3 = op(a, 3, .addNode(m), .addEdge(e1))
        // Adds e1 concurrently with A.
        let b1 = op(b, 1, .addEdge(e1))
        // Kills A's add of n, and adds e2 and kills it in the same operation.
        let b2 = op(
            b, 2, .removeNode(n, removed: [tag(a, 1, 1)]), .addEdge(e2),
            .removeEdge(e2, removed: [tag(b, 2, 1)]))
        let b3 = op(b, 3, .removeEdge(e1, removed: [tag(a, 3, 1), tag(b, 1, 0)]))
        let b4 = op(b, 4, .addEdge(e3))
        let script = [a1, a2, a3, b1, b2, b3, b4]

        var delivered: [GraphOperation] = []
        func check(_ step: String) async throws -> TagState {
            let ids = Set(delivered.map(\.id))
            let prefix = script.filter { op in
                (1...op.seq).allSatisfy { ids.contains(OperationID(device: op.device, seq: $0)) }
            }
            let expected = Self.interpret(prefix)
            let actual = try await store.tagState()
            #expect(actual == expected, "\(step)")
            let vector = Dictionary(
                prefix.map { ($0.device, $0.seq) }, uniquingKeysWith: max)
            #expect(try await store.versionVector() == vector, "\(step)")
            return actual
        }
        func deliver(_ batch: GraphOperation...) async throws -> TagState {
            try await store.applyRemote(batch.map { $0.encoded() })
            delivered += batch
            return try await check("after delivering \(batch.map(\.id))")
        }
        func rebuild() async throws -> TagState {
            try await store.beginRebuild()
            // The engine downloads everything again, in no particular order.
            try await store.applyRemote(delivered.reversed().map { $0.encoded() })
            try await store.finishRebuild()
            return try await check("after rebuilding")
        }

        // B's second operation waits for its first: nothing applies.
        #expect(try await deliver(b2) == TagState(live: [], dead: []))
        // Closing the gap applies both; A's node is killed before it is added.
        _ = try await deliver(b1)
        // A's second arrives before its first; B's first again. A's add of
        // n stays dead, and B's concurrent add of e1 survives A's removal.
        #expect(try await deliver(a2, a1, b1).live == [Row(tag: tag(b, 1, 0), fact: .edge(e1))])
        _ = try await deliver(a3, a3)
        // B's fourth waits behind its missing third, also across a rebuild.
        let beforeGap = try await deliver(b4)
        #expect(try await rebuild() == beforeGap)
        let final = try await deliver(b3)
        #expect(final.live == [
            Row(tag: tag(a, 3, 0), fact: .node(m)), Row(tag: tag(b, 4, 0), fact: .edge(e3)),
        ])
        #expect(try await rebuild() == final)
    }
}

extension GraphStore {
    /// Also check complete histories produced by real local writers.
    func checkTagReplay(_ bytes: [Data]) throws {
        var ops: [GraphOperation] = []
        for encoded in bytes {
            guard case .v1(let op, true) = try GraphOperation.decode(encoded) else {
                Issue.record("Expected a fully decoded local write")
                return
            }
            ops.append(op)
        }
        #expect(try tagState() == TagReplayTests.interpret(ops))
    }

    /// The rows of the edge, node and tombstone tables.
    fileprivate func tagState() throws -> TagReplayTests.TagState {
        let edges = try db.rows("SELECT device, seq, idx, s, l, o FROM edge").map {
            TagReplayTests.Row(
                tag: tables.tag($0),
                fact: .edge(GraphEdge(source: $0.text(3), label: $0.text(4), sink: $0.text(5))))
        }
        let nodes = try db.rows("SELECT device, seq, idx, n FROM node").map {
            TagReplayTests.Row(tag: tables.tag($0), fact: .node($0.text(3)))
        }
        let dead = try db.rows("SELECT device, seq, idx FROM tombstone").map(tables.tag)
        return TagReplayTests.TagState(live: Set(edges + nodes), dead: Set(dead))
    }
}
