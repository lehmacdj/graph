import Foundation
import GraphEncryption
import GraphStore
import Testing
@testable import GraphLogStore

@Suite struct UnsentChangesTests {
    let scratch: Scratch
    let store: LogStore

    init() throws {
        scratch = try Scratch()
        store = try scratch.store("a", mode: .synced)
    }

    /// It is counted once for each time that the database can have changed.
    @Test func countsOnlyAfterAWrite() async throws {
        #expect(try await store.unsentChanges() == UnsentChanges(count: 0, size: 0, newest: 0))
        for number in 1...3 {
            try await store.write { try $0.addNode(node(number)) }
            let before = await store.unsentCounts
            for _ in 0..<5 { #expect(try await store.unsentChanges().count == number) }
            #expect(await store.unsentCounts == before + 1)
        }
        // What the engine notes in its own tables for each file is no reason.
        try await store.beginBlobListing()
        await store.finishBlobListing()
        let before = await store.unsentCounts
        for number in 0..<5 {
            try await store.addUploadedBlob(
                BlobTag(uncheckedBytes: Data(repeating: UInt8(number), count: 32)))
            #expect(try await store.unsentChanges().count == 3)
        }
        #expect(await store.unsentCounts == before)
    }

    /// Another program writes with a connection of its own.
    @Test func seesOtherPrograms() async throws {
        let other = try LogStore(at: store.directory, options: scratch.options)
        for number in 1...3 {
            try await other.write { try $0.addNode(node(number)) }
            #expect(try await store.unsentChanges().count == number)
            #expect(try await other.unsentChanges() == store.unsentChanges())
        }
        #expect(try await store.unsentChanges().newest == 3)
    }

    struct Refused: Error {}

    /// What a transaction wrote and took back never counts.
    @Test func forgetsWhatWasTakenBack() async throws {
        try await store.write { try $0.addNode(node(1)) }
        let known = try await store.unsentChanges()
        await #expect(throws: Refused.self) { try await store.countInATransactionThatFails() }
        #expect(try await store.unsentChanges() == known)
        try await store.markAsSent()
        #expect(try await store.unsentChanges().count == 0)
        try await store.markAsNotSent([1])
        #expect(try await store.unsentChanges() == known)
    }
}

extension LogStore {
    fileprivate func countInATransactionThatFails() async throws {
        _ = try unsentChanges()
        try await transaction(by: .engine) {
            try db.run("UPDATE change SET not_sent = 0")
            #expect(try unsentChanges().count == 0)
            throw UnsentChangesTests.Refused()
        }
    }

    fileprivate func markAsSent() async throws {
        try await transaction(by: .engine) {
            try db.run("UPDATE change SET not_sent = 0")
            #expect(try unsentChanges().count == 0)
        }
    }
}
