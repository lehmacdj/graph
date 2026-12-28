import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore

/// What others see while a large change is applied
/// (docs/storage-sync-next/writing-and-applying-changes.md, Receiving).
@Suite struct LargeChangeReadersTests {
    /// The clock is read once the change's actions are applied. At that moment
    /// another program reads the graph.
    @Test func readersSeeTheGraphBefore() async throws {
        let scratch = try Scratch()
        let writer = try scratch.store("g", mode: .synced)
        let first = try operation([.addNode(node(1), created: nil)])
        try await writer.receive([first])

        let seen = Mutex<[[String]]>([])
        var options = scratch.options
        options.itemCap = 100
        options.now = { [scratch, directory = writer.directory] in
            #expect(throws: Never.self) {
                let reader = try LogStore.openDatabase(in: directory, create: false)
                #expect(Announcement.isMade(.longWrite, in: directory))
                let nodes = try reader.rows(
                    "SELECT n FROM node UNION ALL SELECT n FROM data ORDER BY 1")
                seen.withLock { $0.append(nodes.map { $0.text(0) }) }
            }
            return scratch.time.withLock { $0 }
        }
        let engine = try LogStore(at: writer.directory, options: options)
        try await engine.receive([
            try operation(counter: 1, [.removeNode(node(1), removed: [.other(id(first), 0)])]
                + (2...50).map { .addNode(node($0), created: nil) }
                + [.setData(node(2), .inline(Data("a".utf8)), replaces: [])])
        ], at: 2)
        #expect(seen.withLock { $0 } == [[node(1).text]])
        #expect(try await writer.nodes() == Set([.origin] + (2...50).map(node)))
    }
}
