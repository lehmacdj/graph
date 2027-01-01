import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore

/// An engine goes on where the last one in the process stopped pinning the files that the log names
/// (docs/storage-sync-next/blobs.md, Wants and pins).
@Suite struct PinnedFilesTests {
    let scratch: Scratch
    let store: LogStore
    let memory = PinnedFilesMemory()

    init() async throws {
        scratch = try Scratch()
        store = try scratch.store("g", mode: .synced)
        try await store.keepAllFiles(true)
    }

    func content(_ n: Int) -> DataContent {
        .content(hash: ContentHash(of: Data("\(n)".utf8)), size: 2_000, inline: nil)
    }

    /// A change that names the file of this number.
    func change(_ n: Int, previous: ChangeID? = nil) throws -> Data {
        try operation(
            counter: UInt32(n), previous: previous, [.setData(node(n), content(n), replaces: [])])
    }

    func hashes(_ numbers: some Sequence<Int>) -> Set<ContentHash> {
        Set(numbers.map { content($0).hash! })
    }

    /// - Returns: how many statements it took.
    @discardableResult
    func runEngine(_ other: LogStore? = nil, in memory: PinnedFilesMemory? = nil) async throws -> Int {
        let (store, memory) = (other ?? store, memory ?? self.memory)
        let before = await store.statementsRun()
        memory[store] = try await store.pinArrivals(since: memory[store])
        return await store.statementsRun() - before
    }

    @Test func nextEngineReadsNothingAgain() async throws {
        func add(_ numbers: ClosedRange<Int>) async throws {
            try await store.receive(numbers.map { try change($0) }, at: UInt64(numbers.lowerBound))
            for _ in 0..<20 { try await store.write { _ = try $0.createNode() } }
        }
        try await add(1...20)
        let first = try await runEngine()
        #expect(try await store.pinned() == hashes(1...20))
        let transactions = await store.transactions
        let second = try await runEngine()
        #expect(first > second + 40)
        #expect(await store.transactions == transactions)

        try await add(21...60)
        try await runEngine()
        #expect(try await store.pinned() == hashes(1...60))
        #expect(try await runEngine() == second)
        #expect(try await runEngine(in: PinnedFilesMemory()) > second + 100)
    }

    /// Another program has turned the setting off and on, maybe with an engine that has pinned some
    /// again.
    @Test(arguments: [[], [1], [1, 2, 3, 4]]) func takenAway(others: [Int]) async throws {
        try await store.receive((1...3).map { try change($0) })
        try await runEngine()
        try await store.keepAllFiles(false)
        #expect(try await store.pinned() == [])
        try await store.keepAllFiles(true)
        for hash in hashes(others) {
            try await store.run(
                """
                INSERT INTO blob_want (hash, wanted_at, pinned, attempts)
                VALUES (x'\(hash.hex)', 1, 2, 0)
                """)
        }
        try await runEngine()
        #expect(try await store.pinned() == hashes(Array(1...3) + others))
    }

    @Test func offForAnEngine() async throws {
        try await store.receive((1...3).map { try change($0) })
        try await runEngine()
        try await store.keepAllFiles(false)
        try await runEngine()
        #expect(try await store.pinned() == [])
        try await store.keepAllFiles(true)
        try await runEngine()
        #expect(try await store.pinned() == hashes(1...3))
    }

    /// It is missed like those that disappear while no process runs.
    @Test func fileDisappears() async throws {
        let data = Data(repeating: 1, count: 2_000)
        let hash = try #require(
            try await store.write {
                let content = try store.content(data)
                try $0.setData(content, of: $0.createNode())
                return content.hash
            })
        try await runEngine()
        #expect(try await store.wants() == [])
        try FileManager.default.removeItem(at: store.blobs.url(for: hash))
        try await runEngine()
        #expect(try await store.wants().map(\.hash) == [hash])
    }

    /// The good copy of a damaged change has the same number.
    @Test func damageIsRepaired() async throws {
        let good = try change(1)
        try await store.receive([good, change(2)])
        func replace(with bytes: Data) async throws {
            try await store.run(
                "UPDATE change SET bytes = x'\(bytes.hexString)' WHERE n = 1; DELETE FROM data")
        }
        try await replace(with: Data(count: good.count))
        for _ in 0..<2 { try await runEngine() }
        #expect(try await store.pinned() == hashes([2]))
        try await replace(with: good)
        try await runEngine()
        #expect(try await store.pinned() == hashes(1...2))
    }

    /// Its numbers can be lower, and the changes after them others.
    @Test func anotherDatabaseAtTheSamePlace() async throws {
        let (place, backup) = (store.directory, scratch.root.appending(path: "backup"))
        try await store.receive([change(1)])
        try await runEngine()
        try await store.run("PRAGMA wal_checkpoint(TRUNCATE)")
        try FileManager.default.copyItem(at: place, to: backup)
        for _ in 0..<5 { try await store.write { _ = try $0.createNode() } }
        try await runEngine()
        try FileManager.default.moveItem(at: place, to: scratch.root.appending(path: "old"))
        try FileManager.default.moveItem(at: backup, to: place)
        let restored = try LogStore(at: place, options: scratch.options)
        try await restored.receive([change(2)], at: 2)
        try await runEngine(restored)
        #expect(try await restored.pinned() == hashes(1...2))
    }

    /// It has a number from when it was only named, which lies before what was read already.
    @Test func arrivesLate() async throws {
        let late = try change(1)
        try await store.receive([change(2, previous: id(late)), change(3)], at: 2)
        try await runEngine()
        #expect(try await store.pinned() == hashes(2...3))
        let number = try await store.column("SELECT n FROM change WHERE state = 0")
        try await store.receive([late])
        #expect(
            try await store.column("SELECT n FROM change WHERE id = x'\(id(late).hex)'") == number)
        try await runEngine()
        #expect(try await store.pinned() == hashes(1...3))
    }

    @Test func afterARebuild() async throws {
        try await store.receive((1...3).map { try change($0) })
        try await runEngine()
        try await store.rebuildFromLog()
        try await store.receive([change(4)], at: 4)
        try await runEngine()
        #expect(try await store.pinned() == hashes(1...4))
    }
}

extension LogStore {
    fileprivate func statementsRun() -> Int { db.statementsRun }

    fileprivate func pinned() throws -> Set<ContentHash> {
        Set(
            try column("SELECT hash FROM blob_want WHERE pinned & 2")
                .map { ContentHash(uncheckedBytes: $0.blob!) })
    }
}