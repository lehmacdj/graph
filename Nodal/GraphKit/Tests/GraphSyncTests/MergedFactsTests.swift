import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

extension LogStore {
    fileprivate func plainLabels(_ text: String) throws -> [NodeID] {
        try labelReader.labels(withText: text).plain
    }
}

/// What becomes of the facts of both graphs in a merge
/// (docs/storage-sync/rebuilding-and-recovery.md, Merging graphs).
@Suite(.removingGraphs) struct MergedFactsTests {
    /// A graph was copied while it was local. The original was synced, both went on, and now
    /// the copy is merged into the original.
    @Test func ofAGraphAndItsCopy() async throws {
        let world = World()
        let original = try await world.local(targetGraph)
        try await original.store.ensureSystemNodes()
        let (note, page) = try await original.store.edit { graph in
            let (note, page) = (try graph.createNode(), try graph.createNode())
            try graph.setData(.inline(Data("old".utf8)), of: note)
            try graph.insertEdge(from: note, .text("shared"), to: page)
            return (note, page)
        }
        let copy = try original.copied()
        let shared = try await original.store.changeIDs()
        try await original.add(to: newOptions)
        try await original.cycle()
        for (machine, text) in [(original, "one"), (copy, "two")] {
            try await machine.store.edit { graph in
                try graph.setData(.inline(Data(text.utf8)), of: note)
                try graph.insertEdge(from: note, .text("colour"), to: page)
            }
        }
        #expect(try await original.store.changeIDs().count == shared.count + 1)
        try await copy.leave(into: targetGraph)
        try await world.settle([original, copy])

        for machine in [original, copy, try await world.joined(targetGraph, newOptions)] {
            let store = machine.store
            guard case .conflict(let versions) = try await store.data(of: note) else {
                Issue.record("the texts aren't in conflict")
                continue
            }
            #expect(Set(versions.map(\.content))
                == [.inline(Data("one".utf8)), .inline(Data("two".utf8))])

            let twins = try await store.plainLabels("colour")
            let once = try await store.plainLabels("shared")
            #expect(twins.count == 2)
            #expect(once.count == 1)
            #expect(try await store.edges(.source, note).count == 3)
            #expect(try await store.changeIDs().count == shared.count + 2)
            for fact in [
                "node WHERE n = '\(note)'", "node WHERE n = '\(page)'",
                "edge WHERE s = '\(note)' AND l = '\(once[0])'",
            ] {
                #expect(try await store.count(fact) == 1)
            }
        }
    }
}
