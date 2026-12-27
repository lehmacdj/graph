import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore

/// What a writer checks at the end
/// (docs/storage-sync-next/writing-and-applying-changes.md, Writing a change).
@Suite struct WrittenChangeTests {
    /// A program that takes the zone for seconds writes a change that every reader
    /// would refuse. The edit fails, and the graph is as it was before.
    @Test func writesNoInvalidChange() async throws {
        let scratch = try Scratch()
        let store = try scratch.store("g")
        try await store.write { try $0.insertEdge(edge(1, 2, 3)) }
        let state = try await store.state(), clock = try await store.clock()

        var options = scratch.options
        options.zone = { _ in 32_400 }
        let faulty = try LogStore(at: store.directory, options: options)
        await #expect {
            try await faulty.write {
                try $0.deleteNode(node(1))
                try $0.addNode(node(4))
            }
        } throws: {
            guard case LogStoreError.wroteInvalidChange = $0 else { return false }
            return "\($0)".contains("(wrote-invalid-change)")
        }
        #expect(try await store.state() == state)
        #expect(try await store.clock() == clock)

        // The next change follows the last one that is in the log.
        try await store.write { try $0.addNode(node(5)) }
        let changes = try await store.ownChanges()
        #expect(changes.count == 2)
        #expect(LogOperation.decode(changes[1]).valid?.previous == id(changes[0]))
    }
}
