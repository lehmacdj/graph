import Foundation
import GraphEncryption
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// The power fails after each commit of a device that edits, sends and reads
/// (docs/storage-sync-next/implementation-plan.md). Commits that aren't flushed
/// can then be lost, but no later one without those before it, since SQLite reads its
/// log up to the first frame that isn't whole.
///
/// Files count as flushed once they have their names. That they are is tested with
/// the store of files.
@Suite struct PowerFailureTests {
    @Test(arguments: [false, true]) func afterEachCommit(losesWhatIsNotFlushed: Bool) async throws {
        var commits = 0
        var lost = 0, withSegments = 0
        while let result = try await failure(after: commits, losesWhatIsNotFlushed) {
            commits += 1
            if result.hasLost { lost += 1 }
            if result.segmentsRead > 0 { withSegments += 1 }
        }
        // Otherwise it would have tested nothing.
        #expect(commits > 15 && withSegments > 5)
        #expect(lost > 5 || !losesWhatIsNotFlushed)
    }

    /// - Returns: whether the failure lost anything that was written, and how many segments count as
    ///   read after it, or nil if the device was done before it.
    private func failure(
        after last: Int, _ losesWhatIsNotFlushed: Bool
    ) async throws -> (hasLost: Bool, segmentsRead: Int)? {
        let bucket = InMemoryObjectStore(pageSize: 3), front = HookedStore(bucket)
        let clock = TimeBox()
        let other = try await TestDevice(bucket, clock)
        let device = try await TestDevice(front, clock)

        let log = device.store.directory.appending(path: "\(LogStore.databaseFileName)-wal").path
        let commits = Shared(0), flushed = Shared(try size(of: log)), hasLost = Shared(false)
        let copy = Shared<URL?>(nil)
        device.didCommit.change { [store = device.store] in
            $0 = {
                if copy.value != nil { throw Stopped() }
                let now = try size(of: log)
                // SQLite begins the log anew only after much more than this writes.
                #expect(now >= flushed.value)
                if try store.assumeIsolated({ try $0.flushesCommits() }) {
                    flushed.change { $0 = now }
                }
                if commits.change({ $0 += 1; return $0 }) <= last { return }
                let directory = try device.copy()
                let database = directory.appending(path: LogStore.databaseFileName).path
                // Shared memory doesn't outlast a restart.
                unlink(database + "-shm")
                if losesWhatIsNotFlushed {
                    hasLost.change { $0 = flushed.value < now }
                    truncate(database + "-wal", off_t(flushed.value))
                }
                copy.change { $0 = directory }
                throw Stopped()
            }
        }
        front.before { _, _ in if copy.value != nil { throw Stopped() } }
        front.after { _, _ in if copy.value != nil { throw Stopped() } }

        // What the user was told is written.
        var returned: Set<Data> = []
        func edit(_ byte: UInt8) async throws {
            let content = try device.store.content(Data(repeating: byte, count: 3_000))
            try await device.store.write { try $0.setData(content, of: try $0.createNode()) }
            returned = try await device.store.ownChangeIDs()
        }
        do {
            for round in UInt8(1)...3 {
                try await edit(round)
                try await other.addNode()
                let file = try other.store.content(Data(repeating: 100 + round, count: 3_000))
                try await other.store.write { try $0.setData(file, of: try $0.createNode()) }
                #expect(try await other.engine.completeCycle().error == nil)
                try await device.addNode()
                try await device.store.want(file.hash!)
                _ = try await device.engine.completeCycle()
                _ = try await device.engine.serveWants()
                if copy.value != nil { break }
                clock.advance(by: .seconds(60))
            }
        } catch is Stopped {}
        guard let directory = copy.value else { return nil }

        let comment = Comment(rawValue: "after commit \(last + 1)")
        let again = try await TestDevice(bucket, clock, at: directory)
        #expect(try await again.store.isIntact(), comment)
        #expect(try await again.store.ownChangeIDs().isSuperset(of: returned), comment)
        #expect(try await again.store.incompleteSegments() == 0, comment)
        let segmentsRead = try await again.store.syncStatus().segmentsRead
        for _ in 0..<2 {
            clock.advance(by: .seconds(86_400))
            for device in [again, other] {
                #expect(try await device.engine.completeCycle().error == nil, comment)
            }
        }
        #expect(try await again.store.incompleteSegments() == 0, comment)
        #expect(try await again.store.contents() == other.store.contents(), comment)
        #expect(try await other.store.changeIDs().isSuperset(of: returned), comment)
        for device in [again, other] {
            #expect(try await device.store.unsentIDs() == [], comment)
            #expect(try await device.store.missingIDs() == [], comment)
            #expect(try await device.store.notices() == [], comment)
        }
        return (hasLost.value, segmentsRead)
    }
}

private func size(of file: String) throws -> Int {
    var status = stat()
    guard stat(file, &status) == 0 else {
        throw GraphStoreError.fileSystem(path: file, errno: errno)
    }
    return Int(status.st_size)
}

extension LogStore {
    /// Whether the last commit reached stable storage, and with it those before it.
    fileprivate func flushesCommits() throws -> Bool {
        try ["synchronous", "fullfsync"].map { try db.row("PRAGMA \($0)")!.int(0) } == [2, 1]
    }

    fileprivate func isIntact() throws -> Bool {
        try db.row("PRAGMA integrity_check")!.text(0) == "ok"
    }

    fileprivate func ownChangeIDs() throws -> Set<Data> {
        Set(try db.rows(
            """
            SELECT id FROM change WHERE state <> 0
              AND device = (SELECT value FROM meta WHERE key = 'device_id')
            """).map { $0.blob(0) })
    }

    /// Those that count as read while a change of theirs isn't here.
    fileprivate func incompleteSegments() throws -> Int {
        Int(try db.row(
            """
            SELECT count(*) FROM segment WHERE last - first + 1 <> (
              SELECT count(*) FROM segment_change JOIN change ON n = change
              WHERE segment = segment.n AND state <> 0)
            """)!.int(0))
    }
}
