import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Synchronization

/// The files that this device would have to download to have every one that the log
/// names.
public struct FilesToDownload: Sendable, Equatable {
    public struct Total: Sendable, Equatable {
        public var files = 0
        public var bytes: UInt64 = 0
    }
    public var all = Total()
    /// Those of them that only replaced versions have.
    public var replaced = Total()
    /// Changes that wait for an update of this program, which can't tell which files
    /// they name.
    public var waitingChanges = 0
}

/// How far the wants of a device that keeps every file go.
package struct PinnedFiles: Sendable {
    fileprivate var mark = LogMark()
    /// How many there have to be. Nil before the first.
    fileprivate var count: Int64?
    /// Whether a change was damaged. A good copy can come later, and gets the same number.
    fileprivate var hasDamaged = false
    fileprivate var isOfEarlierEngine = false

    package init() {}
}

/// Where the last engine of each graph in this process stopped, so that the next one, such as that of
/// an app that is open again, needn't read the whole log. It isn't kept for longer: what it can't
/// notice, such as damage that gives numbers again, a new process corrects.
public final class PinnedFilesMemory: Sendable {
    private let last = Mutex<[FileID: PinnedFiles]>([:])

    public init() {}

    package subscript(_ store: LogStore) -> PinnedFiles {
        get {
            guard let file = Self.file(of: store), var pinned = last.withLock({ $0[file] }),
                !pinned.hasDamaged
            else { return PinnedFiles() }
            pinned.isOfEarlierEngine = true
            return pinned
        }
        set {
            guard let file = Self.file(of: store) else { return }
            last.withLock { $0[file] = newValue }
        }
    }

    /// Another database at the same place, such as one from a backup, has other numbers.
    private static func file(of store: LogStore) -> FileID? {
        FileID(store.directory.appending(path: LogStore.databaseFileName).path)
    }
}

/// Keeping every file on this device (docs/storage-sync/blobs.md, Wants and pins).
extension LogStore {
    /// How much of the disk stays free of files that no program waits for, in bytes. The database
    /// grows too, and an iPhone without space stops saving in every app.
    public static let spaceLeftFree: Int64 = 1_000_000_000

    /// How much of the disk is free, in bytes, if it says.
    public nonisolated func freeSpace() -> Int64? { options.availableSpace(directory) }

    /// With less free than this, in bytes, the disk counts as full, by the same number in `ge`
    /// (DAL/Log/SyncWarnings.hs). APFS refuses to write while it still shows 34 MB as free. The
    /// rest is for the WAL, which grows to 4 MB before a checkpoint, and for what the engine writes
    /// at once.
    static let leastFreeSpace: Int64 = 50_000_000

    /// Whether the engine may be unable to write the database, so that it can't say so there.
    /// - Parameter temporary: how many bytes of the disk will be free again without anybody's help.
    public nonisolated func isDiskFull(besides temporary: Int64 = 0) -> Bool {
        freeSpace().map { $0 + temporary < Self.leastFreeSpace } ?? false
    }

    public func keepsAllFiles() throws -> Bool { try read { try tables.keepsAllFiles() } }

    /// The engine downloads them, replaced versions included. Turning it off deletes no
    /// file.
    /// - Parameter anywhere: whether those that are still to be downloaded wait neither for Wi-Fi nor
    ///   for power.
    public func keepAllFiles(_ isOn: Bool, anywhere: Bool = false) async throws {
        // Before the transaction, which would keep others from writing meanwhile.
        let gone = isOn ? try disappearedFiles() : []
        try await transaction {
            guard try tables.mode() == .synced else { throw LogStoreError.notSynced }
            try tables.setMeta("pin_all", isOn ? 1 : 0)
            try db.run("DELETE FROM meta WHERE key = 'load_anywhere'")
            if isOn, anywhere { try tables.setMeta("load_anywhere", options.now()) }
            if !isOn {
                let bit = BlobWant.Reasons.pinnedByAll.rawValue
                try db.run("DELETE FROM blob_want WHERE pinned = ?", [bit])
                try db.run("UPDATE blob_want SET pinned = pinned & ~?1 WHERE pinned & ?1", [bit])
                let wanted = try db.rows("SELECT hash FROM blob_want")
                    .map { ContentHash(uncheckedBytes: $0.blob(0)).hex }
                try tables.changeUnusableFiles { $0 = $0.filter { wanted.contains($0.key) } }
            }
            try tables.wantAgain(gone)
        }
        announceChange()
    }

    /// Since when the files that this device keeps may load over any connection, and in Low Power Mode.
    /// Nil if they wait for Wi-Fi and for power.
    package func loadingAnywhere() throws -> Int64? {
        try read { try db.row("SELECT value FROM meta WHERE key = 'load_anywhere'")?.int(0) }
    }

    /// Ends that, unless a client has allowed it again since.
    package func endLoadingAnywhere(_ since: Int64) async throws {
        try await transaction(by: .engine) {
            try db.run("DELETE FROM meta WHERE key = 'load_anywhere' AND value = ?", [since])
        }
    }

    /// How many files aren't here yet that only the setting wants, without those of which the bucket
    /// has no usable copy.
    package func pinnedFilesToDownload() throws -> Int {
        try read {
            let condition = "pinned = \(BlobWant.Reasons.pinnedByAll.rawValue) AND present_at IS NULL"
            let all = try db.row("SELECT count(*) FROM blob_want WHERE \(condition)")!.int(0)
            let unusable: [String: String] = try tables.json(SyncStateKey.unusableFiles) ?? [:]
            let useless = try tables.missingFiles().union(unusable.keys.compactMap(ContentHash.init(hex:)))
            return try Int(all) - useless.count {
                try db.row("SELECT 1 FROM blob_want WHERE hash = ? AND \(condition)", [$0]) != nil
            }
        }
    }

    /// Those that had arrived and aren't there any more.
    private func disappearedFiles() throws -> [ContentHash] {
        try read {
            try db.rows("SELECT hash FROM blob_want WHERE present_at IS NOT NULL")
                .map { ContentHash(uncheckedBytes: $0.blob(0)) }
        }.filter { !blobs.contains($0) }
    }

    public func filesToDownload() async throws -> FilesToDownload {
        var result = FilesToDownload()
        var seen: Set<ContentHash> = []
        try await forEachPage(of: arrivals(since: LogMark()).0) { page in
            for (hash, size) in page.sizes
            where seen.insert(hash).inserted && !blobs.contains(hash) {
                result.all.add(size)
                let isCurrent = try read {
                    try db.row("SELECT 1 FROM data WHERE hash = ? LIMIT 1", [hash]) != nil
                }
                if !isCurrent { result.replaced.add(size) }
            }
        }
        result.waitingChanges = try read {
            Int(try db.row(
                "SELECT count(*) FROM change WHERE state = ?",
                [ChangeState.waiting.rawValue])!.int(0))
        }
        return result
    }

    /// If every file is kept, adds the wants of those that the changes since `last`
    /// name.
    /// - Returns: what to call this with next.
    package func pinArrivals(since last: PinnedFiles) async throws -> PinnedFiles {
        if last.count == nil || last.isOfEarlierEngine {
            let gone = try disappearedFiles()
            if !gone.isEmpty { try await transaction(by: .engine) { try tables.wantAgain(gone) } }
        }
        // Turned off, and maybe on again, the setting has taken wants with it.
        var result = try read {
            let count = try tables.pinnedByAll()
            if try tables.keepsAllFiles(), let known = last.count,
                last.isOfEarlierEngine ? count == known : count >= known
            {
                var same = last
                same.isOfEarlierEngine = false
                return same
            }
            var fromTheStart = PinnedFiles()
            // Those of an engine before this one can be taken away too.
            fromTheStart.count = count
            return fromTheStart
        }
        guard try keepsAllFiles() else { return result }
        let (spans, now) = try arrivals(since: result.mark)
        result.mark = now
        var wasOff = false
        try await forEachPage(of: spans) { page in
            if !page.damaged.isEmpty { result.hasDamaged = true }
            if page.sizes.isEmpty { return }
            // Only rows that aren't in `blob_want` yet can get `present_at` here; make their
            // names durable first, as another program may have been killed before flushing them.
            let toFlush = try read { () -> [ContentHash] in
                guard try tables.keepsAllFiles() else { return [] }
                return try page.sizes.keys.filter { hash in
                    try db.row("SELECT 1 FROM blob_want WHERE hash = ?", [hash]) == nil
                        && blobs.contains(hash)
                }
            }
            var present: Set<ContentHash> = []
            if !toFlush.isEmpty {
                pinFlushes += 1
                let failures = blobs.store(toFlush.map { ($0, nil) })
                present = Set(toFlush.filter { failures[$0] == nil })
            }
            try await transaction(by: .engine) {
                guard try tables.keepsAllFiles() else {
                    wasOff = true
                    return
                }
                let time = options.now()
                let before = try tables.pinnedByAll()
                for hash in page.sizes.keys {
                    try db.run(
                        """
                        INSERT INTO blob_want (hash, wanted_at, pinned, present_at, attempts)
                        VALUES (?1, ?2, ?3, ?4, 0)
                        ON CONFLICT (hash) DO UPDATE SET pinned = pinned | ?3
                        WHERE pinned & ?3 = 0
                        """, [
                            hash, time, BlobWant.Reasons.pinnedByAll.rawValue,
                            present.contains(hash) ? SQLValue.integer(time) : .null,
                        ])
                }
                result.count! += try tables.pinnedByAll() - before
            }
        }
        return wasOff ? PinnedFiles() : result
    }

    private func forEachPage(
        of spans: [LogMark.Span], _ body: (FilesInLog) async throws -> Void
    ) async throws {
        for span in spans {
            var next: Int64? = span.last
            while let from = next {
                try Task.checkCancellation()
                let page = try filesInLog(after: from, through: span.newest)
                try await body(page)
                next = page.next
            }
        }
    }
}

extension FilesToDownload.Total {
    fileprivate mutating func add(_ size: UInt64) {
        files += 1
        bytes += size
    }
}

extension LogTables {
    fileprivate func keepsAllFiles() throws -> Bool { try meta("pin_all") == .integer(1) }

    /// The engine downloads them again.
    fileprivate func wantAgain(_ hashes: [ContentHash]) throws {
        for hash in hashes {
            try db.run("UPDATE blob_want SET present_at = NULL WHERE hash = ?", [hash])
        }
    }

    fileprivate func pinnedByAll() throws -> Int64 {
        try db.row(
            "SELECT count(*) FROM blob_want WHERE pinned & ?",
            [BlobWant.Reasons.pinnedByAll.rawValue])!.int(0)
    }
}
