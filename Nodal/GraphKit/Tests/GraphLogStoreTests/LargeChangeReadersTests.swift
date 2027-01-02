import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore

/// What others see while a large change is applied
/// (docs/storage-sync/writing-and-applying-changes.md, Receiving).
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

    /// What a killed program had written by then is in the files, and counts for nothing.
    @Test(arguments: [true, false]) func killedDuringALargeChange(isOwn: Bool) async throws {
        let scratch = try Scratch()
        let made = try scratch.store("g", mode: .synced)
        try await made.write { try $0.addNode(node(1)) }
        let before = try await made.state()
        let (directory, copy) = (made.directory, scratch.root.appending(path: "copy"))
        func size(in directory: URL) throws -> UInt64 {
            let log = directory.appending(path: "\(LogStore.databaseFileName)-wal")
            return try FileManager.default.attributesOfItem(atPath: log.path)[.size] as! UInt64
        }
        let committed = try size(in: directory)
        let kill: @Sendable () throws -> Void = {
            try FileManager.default.copyItem(at: directory, to: copy)
            // The kernel lets go of what a process held, which SQLite keeps in there.
            try FileManager.default.removeItem(
                at: copy.appending(path: "\(LogStore.databaseFileName)-shm"))
        }
        var options = scratch.options
        options.itemCap = 100
        let again = options
        // The clock is read once a received change's actions are applied.
        if !isOwn {
            options.now = {
                #expect(throws: Never.self) { try kill() }
                return scratch.time.withLock { $0 }
            }
        }
        let change = try operation((2...50).map { .addNode(node($0), created: nil) })
        @Sendable func make(in store: LogStore, _ end: @Sendable () throws -> Void) async throws {
            if isOwn {
                try await store.write { change in
                    for n in 2...50 { try change.addNode(node(n)) }
                    try end()
                }
            } else {
                try await store.receive([change])
            }
        }
        let store = try LogStore(at: directory, options: options)
        // So that SQLite writes pages to the files before the end.
        try await store.run("PRAGMA cache_size = 1")
        try await make(in: store, kill)
        #expect(try size(in: copy) > committed)

        let next = try LogStore(at: copy, options: again)
        #expect(try await next.state() == before)
        #expect(try await next.count("change_part") == 0)
        try await make(in: next) {}
        #expect(try await next.nodes() == store.nodes())
        #expect(try await next.states() == [3, 3])
    }
}
