import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore

/// The numbers of changes, which tags are made of
/// (docs/storage-sync-next/local-database.md, Schema).
@Suite struct ChangeNumberTests {
    /// Changes of every kind keep their numbers through whatever empties other
    /// tables, and later ones get new numbers.
    @Test func numbersStay() async throws {
        let scratch = try Scratch()
        let store = try scratch.store("g", mode: .synced)
        var known: [[SQLValue]] = []
        func check(_ step: Comment, _ location: SourceLocation = #_sourceLocation) async throws {
            let rows = try await store.rows("SELECT n, hex(id) FROM change ORDER BY n")
            #expect(Array(rows.prefix(known.count)) == known, step, sourceLocation: location)
            known = rows
            #expect(try await !store.lacksNumbers(), step, sourceLocation: location)
        }

        try await store.write { try $0.insertEdge(edge(1, 2, 3)) }
        try await store.write { _ = try $0.deleteNode(node(1)) }
        let late = try operation([.addNode(node(8), created: nil)])
        // The last number is that of a change that is only named.
        try await store.receive([
            rawOperation([10: .null]), rawOperation([4: .unsigned(1 << 40)]),
            try operation(counter: 1, [.removeNode(node(8), removed: [.other(id(late), 0)])]),
        ])
        #expect(try await store.states() == [3, 3, 2, 4, 3, 0])
        try await check("writing and receiving")

        try await store.expectRebuilds()
        await store.applyChangesThatWaitedForAnUpdate()
        try await check("a rebuild")

        try await store.prepareListings()
        #expect(try await store.finishListing(1))
        try await check("a listing without the segments")

        let remote = SyncRemote(endpoint: "https://other.example", bucket: "new", prefix: "")
        let before = try await store.syncState()
        try await store.go(
            to: remote, of: before.graph, key: nil, from: before.place, as: before.device)
        #expect(try await store.syncState().remote == remote)
        try await store.beginRepair()
        #expect(try await store.markWhatTheBucketLacks(isAllKnown: true, needsUpgrade: false))
        try await check("a move and its repair")

        try await store.write { try $0.addNode(node(9)) }
        try await store.receive([late], at: 9)
        try await check("later changes")
        #expect(try await store.states() == [3, 3, 2, 4, 3, 3, 3])
        #expect(try await !store.nodeExists(node(8)))
    }
}
