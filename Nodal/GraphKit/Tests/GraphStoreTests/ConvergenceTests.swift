import Foundation
@testable import GraphStore
import Testing

/// Merge laws, property style: devices make random concurrent edits and
/// receive each other's operations in random orders, with duplicates and
/// gaps; once everyone has everything, all materialized states are equal.
@Suite struct ConvergenceTests {
    static let labels = ["a", "b", ""]

    static func randomEdit(
        _ tx: WriteTransaction, _ rng: inout SplitMix64, known: [String]
    ) throws {
        func node() -> String { known[Int(rng.next() % UInt64(known.count))] }
        switch rng.next() % 10 {
        case 0, 1, 2:
            try tx.insertEdge(edge(node(), labels[Int(rng.next() % 3)], node()))
        case 3, 4:
            let n = node()
            let edges = try tx.outgoingEdges(of: n) + tx.incomingEdges(of: n)
            if !edges.isEmpty {
                try tx.removeEdge(edges[Int(rng.next() % UInt64(edges.count))])
            }
        case 5:
            try tx.addNode(node())
        case 6:
            _ = try tx.createNode()
        case 7:
            try tx.deleteNode(node())
        default:
            let content = rng.next() % 4 == 0 ? nil : BlobRef(
                hash: BlobHash(of: Data([UInt8(rng.next() % 5)])), size: 1)
            try tx.setData(content, for: node())
        }
    }

    @Test(arguments: 0..<24)
    func randomHistoriesConverge(seed: Int) async throws {
        var rng = SplitMix64(seed: UInt64(seed) &* 0x9E37_79B9 &+ 1)
        let time = ManualTime()
        let deviceCount = 2 + seed % 3
        let devices = try await makeDevices(deviceCount, time: time)
        let pool = ["n0", "n1", "n2", "n3"].map(nid) + [NID.origin]

        for _ in 0..<40 {
            let d = devices[Int(rng.next() % UInt64(deviceCount))]
            if rng.next() % 3 == 0 {
                // Receive a random selection of others' operations, shuffled
                // and with duplicates.
                var inbox: [Data] = []
                for other in devices where other !== d {
                    inbox += try await ownOperations(other).filter { _ in rng.next() % 2 == 0 }
                }
                inbox += inbox.filter { _ in rng.next() % 4 == 0 }
                inbox.shuffle(using: &rng)
                try await d.applyRemote(inbox)
            } else {
                let known = Array(try await d.nodes()) + pool
                let edits = 1 + Int(rng.next() % 3)
                let seedForTx = rng.next()
                try await d.write { tx in
                    var local = SplitMix64(seed: seedForTx)
                    for _ in 0..<edits {
                        try Self.randomEdit(tx, &local, known: known.sorted())
                    }
                }
            }
            // Clocks drift apart a little but stay within maxDrift.
            time.advance(by: rng.next() % 50)
        }

        // Everyone receives everything, in a random order, in random batches.
        var all: [Data] = []
        for d in devices { all += try await ownOperations(d) }
        for d in devices {
            var inbox = all.shuffled(using: &rng)
            while !inbox.isEmpty {
                let n = 1 + Int(rng.next() % UInt64(inbox.count))
                try await d.applyRemote(Array(inbox.prefix(n)))
                inbox.removeFirst(n)
            }
        }

        // Agreement alone wouldn't catch every reader losing the same tag.
        try await devices[0].checkTagReplay(all)
        let expected = try await devices[0].materializedSnapshot()
        for d in devices {
            #expect(try await d.count("deferred") == 0)
            let snapshot = try await d.materializedSnapshot()
            #expect(snapshot == expected, "seed \(seed)")
            #expect(try await d.edges() == devices[0].edges())
            #expect(try await d.nodes() == devices[0].nodes())
            #expect(try await d.allData() == devices[0].allData())
        }
    }
}
