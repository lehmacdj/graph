import Foundation
import GraphStore
import Testing
@testable import GraphLogStore

/// The app asks what of the graph's history is awaited after each change of the database
/// (docs/storage-sync-next/discovery-and-upload.md, What the bucket lacks).
@Suite struct AwaitedHistoryTests {
    /// The joined device opened the graph while it was empty, or later.
    @Test(arguments: [false, true]) func costsTheSameInAnyGraph(isOpenedFirst: Bool) async throws {
        var costs: [Int] = []
        for (nodes, changes) in [(100, 5), (3_000, 300)] {
            let scratch = try Scratch()
            let first = try scratch.store("a", mode: .synced)
            try await first.edit { graph in
                try graph.ensureSystemNodes()
                for _ in 0..<nodes { _ = try graph.createNode() }
            }
            for _ in 1..<changes { try await first.edit { _ = try $0.createNode() } }

            let joined = try scratch.store("b", mode: .synced)
            #expect(try await joined.stepsOfAwaitedHistory().awaited == nil, "not looked yet")
            try await joined.run("INSERT INTO sync_state VALUES ('listed_ms', 1)")
            let empty = try await joined.stepsOfAwaitedHistory()
            #expect(empty.awaited == .all && empty.steps < 100, "\(empty)")
            if isOpenedFirst {
                try await joined.ensureSystemNodes()
                let opened = try await joined.stepsOfAwaitedHistory()
                #expect(opened.awaited == .all && opened.steps < 1_000, "\(opened)")
            }
            try await joined.receiveAll(from: first)
            for store in [first, joined] {
                let ordinary = try await store.stepsOfAwaitedHistory()
                #expect(ordinary.awaited == nil && ordinary.steps < 150, "\(ordinary)")
                costs.append(ordinary.steps)
            }
        }
        #expect(costs[0...1] == costs[2...3])
    }

    /// The app begins each graph with a change of only the system nodes.
    @Test func costsLittleInAGraphOfTheApp() async throws {
        let store = try Scratch().store("a", mode: .synced)
        try await store.run("INSERT INTO sync_state VALUES ('listed_ms', 1)")
        try await store.ensureSystemNodes()
        for _ in 0..<20 { try await store.edit { _ = try $0.createNode() } }
        let ordinary = try await store.stepsOfAwaitedHistory()
        #expect(ordinary.awaited == nil && ordinary.steps < 150, "\(ordinary)")
    }
}

extension LogStore {
    fileprivate func stepsOfAwaitedHistory() throws -> (awaited: AwaitedHistory?, steps: Int) {
        let before = db.stepsRun
        let awaited = try awaitedHistory()
        return (awaited, db.stepsRun - before)
    }
}
