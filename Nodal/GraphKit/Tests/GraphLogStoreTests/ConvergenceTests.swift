import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore

/// The state as docs/storage-sync-next/merge-semantics.md defines it, computed
/// from a set of operations without the tables.
private struct Model {
    var facts: [ActionTag: String] = [:]
    var killed: Set<ActionTag> = []
    var times: [NodeID: NodeTimes] = [:]

    init(_ operations: [LogOperation]) {
        for operation in operations {
            for (index, action) in operation.actions.enumerated() {
                let tag = ActionTag(
                    device: operation.id.device, seq: operation.id.seq, index: UInt64(index))
                let time = operation.timestamp
                switch action {
                case .addEdge(let edge):
                    facts[tag] = "\(edge)"
                    touch(edge.source, time)
                    touch(edge.sink, time)
                case .removeEdge(let edge, let removed):
                    killed.formUnion(removed)
                    touch(edge.source, time)
                    touch(edge.sink, time)
                case .addNode(let node, let created, _):
                    facts[tag] = "\(node)"
                    touch(node, time)
                    let created = min(created ?? time, time)
                    times[node]!.created = min(times[node]!.created ?? created, created)
                case .removeNode(let node, let removed):
                    killed.formUnion(removed)
                    touch(node, time)
                case .setData(let node, let content, let replaces):
                    killed.formUnion(replaces)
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
    fileprivate func facts() throws -> [ActionTag: String] {
        var facts: [ActionTag: String] = [:]
        for row in try db.rows("SELECT device, seq, idx, s, l, o FROM edge") {
            facts[LogTables.tag(row)] = "\(LogEdge(source: NodeID(row.text(3))!, label: NodeID(row.text(4))!, sink: NodeID(row.text(5))!))"
        }
        for row in try db.rows("SELECT device, seq, idx, n FROM node") {
            facts[LogTables.tag(row)] = row.text(3)
        }
        for row in try db.rows("SELECT DISTINCT n FROM data") {
            for version in try dataVersions(of: NodeID(row.text(0))!) {
                facts[version.tag] = "\(row.text(0)) \(version.content)"
            }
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
                let operations = try await other.ownOperations()
                if other === store || operations.isEmpty { continue }
                let start = operations.indices.randomElement(using: &random)!
                let end = (start..<operations.count).randomElement(using: &random)!
                try await store.receive(
                    Array(operations[start...end]), from: try await other.deviceID(),
                    at: UInt64(start + 1), head: UInt64(operations.count))
                if Bool.random(using: &random) { try await store.applyWaitingChanges() }
            }
        }
        var log: [LogOperation] = []
        for store in stores {
            for bytes in try await store.ownOperations() {
                log.append(try #require(LogOperation.decode(bytes).valid))
            }
            for other in stores where other !== store { try await store.receiveAll(from: other) }
        }
        let model = Model(log)
        let state = try await stores[0].state()
        for store in stores {
            #expect(try await store.state() == state)
            #expect(try await store.count("deferred") == 0)
            #expect(try await store.count("deferred_chunk") == 0)
            #expect(try await store.count("op") == log.count)
            // A synced store's changes all have an announced head here.
            try await store.run("UPDATE meta SET value = 'local' WHERE key = 'mode'")
            try await store.expectRebuilds()
        }
        #expect(try await stores[0].facts() == model.facts)
        for (node, times) in model.times {
            #expect(try await stores[0].times(of: node) == times)
        }
    }
}
