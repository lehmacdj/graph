import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// A blob that this device should have: a row of `blob_want`.
public struct BlobWant: Sendable, Equatable {
    public var hash: ContentHash
    /// Why it should.
    public var reasons: Reasons
    /// Why the last attempt failed.
    public var error: String?
    /// Failed attempts since a client asked last.
    public var attempts: Int

    public struct Reasons: OptionSet, Sendable {
        public let rawValue: Int64
        public init(rawValue: Int64) { self.rawValue = rawValue }

        public static let pinnedByAll = Reasons(rawValue: 2)
        /// A client wants it until it is stored.
        public static let client = Reasons(rawValue: 4)
    }
}

/// Wants (docs/storage-sync-next/blobs.md, Wants and pins).
extension LogStore {
    /// Asks the engine to download a blob, also again after an error. On a local
    /// graph, which has no engine, a missing blob is damage. A caller
    /// that waits for it must listen for changes of the graph before it calls
    /// this.
    public func want(_ hash: ContentHash) async throws { try await want([hash]) }

    /// The same for several.
    public func want(_ hashes: Set<ContentHash>) async throws {
        try await transaction {
            for hash in hashes {
                guard try tables.mode() == .synced else { throw LogStoreError.blobMissing(hash) }
                try db.run(
                    """
                    INSERT INTO blob_want (hash, wanted_at, pinned, attempts)
                    VALUES (?1, ?2, ?3, 0)
                    ON CONFLICT (hash) DO UPDATE SET
                      pinned = pinned | ?3, wanted_at = ?2, error = NULL, attempts = 0
                    """, [hash, options.now(), BlobWant.Reasons.client.rawValue])
            }
        }
        wantsAsked += 1
        announceChange()
    }

    /// Differs from before if a client may have asked for a blob meanwhile, in any program. To find
    /// out what clients ask for takes reading the wants of all pinned files too.
    package func versionOfClientWants() throws -> [Int64] {
        [wantsAsked, try db.row("PRAGMA data_version")!.int(0)]
    }

    /// The blobs to download, in the order in which to do that: what clients
    /// wait for, newest first, and then what is pinned, oldest first.
    /// - Parameter ofClients: only what clients wait for.
    public func wants(ofClients: Bool = false) throws -> [BlobWant] {
        try read {
            try db.rows(
                """
                SELECT hash, pinned, error, attempts FROM blob_want
                WHERE pinned & 4 \(ofClients ? "" : "OR present_at IS NULL")
                ORDER BY pinned & 4 DESC,
                  CASE WHEN pinned & 4 THEN -wanted_at ELSE wanted_at END, hash
                """
            ).map(Self.want)
        }
    }

    /// Deletes what has arrived of large files whose download was stopped, if nobody wants them any
    /// more. With less of the disk free than is left alone, those that no client waits for go too,
    /// since they can be what fills it. Only for an engine, while it downloads nothing.
    package func freeDownloads() throws {
        let files = blobs.downloads()
        if files.isEmpty { return }
        let isShort = freeSpace().map { $0 < Self.spaceLeftFree } ?? false
        let wanted = try syncState().isRetired ? [] : Set(wants(ofClients: isShort).map(\.hash))
        for file in files where file.hash.map(wanted.contains) != true { unlink(file.path) }
    }

    public func want(for hash: ContentHash) throws -> BlobWant? {
        try read {
            try db.row(
                "SELECT hash, pinned, error, attempts FROM blob_want WHERE hash = ?", [hash]
            ).map(Self.want)
        }
    }

    private static func want(_ row: SQLRow) -> BlobWant {
        BlobWant(
            hash: ContentHash(uncheckedBytes: row.blob(0)),
            reasons: .init(rawValue: row.int(1)), error: row[2].text, attempts: Int(row.int(3)))
    }

    /// Records that the blobs are stored.
    public func fulfil(_ hashes: [ContentHash]) async throws {
        try await transaction(by: .engine) {
            for hash in hashes {
                try db.run("DELETE FROM blob_want WHERE hash = ? AND pinned & 2 = 0", [hash])
                try db.run(
                    """
                    UPDATE blob_want SET pinned = pinned & 2, present_at = ?, error = NULL
                    WHERE hash = ?
                    """, [options.now(), hash])
            }
            try tables.changeUnusableFiles { for hash in hashes { $0[hash.hex] = nil } }
        }
        announceChange()
    }

    /// Records with each want why nothing is downloaded now.
    /// - Parameter ofClients: only with what clients wait for.
    public func refuseWants(_ error: String, ofClients: Bool = false) async throws {
        guard try wants(ofClients: ofClients).contains(where: { $0.error != error }) else { return }
        try await transaction(by: .engine) {
            try db.run(
                """
                UPDATE blob_want SET error = ?
                WHERE pinned & 4 \(ofClients ? "" : "OR present_at IS NULL")
                """, [error])
        }
        announceChange()
    }

    /// - Parameter isMissing: whether the bucket turned out to lack the blob.
    /// - Parameter isUnusable: whether the bucket has the blob, or a file is here, and neither helps.
    /// - Parameter isAttempt: false if the bucket couldn't even be asked for it.
    public func recordFailure(
        of hash: ContentHash, _ error: String, isMissing: Bool = false, isUnusable: Bool = false,
        isAttempt: Bool = true
    ) async throws {
        // The file can be here and only unreadable.
        if isMissing { try? blobs.markAsInBucket(hash, false) }
        try await transaction(by: .engine) {
            if isMissing { try tables.setMissingFiles(try tables.missingFiles().union([hash])) }
            try db.run(
                "UPDATE blob_want SET error = ?, attempts = attempts + ? WHERE hash = ?",
                [error, isAttempt ? 1 : 0, hash])
            let isWanted = db.changes > 0
            try tables.changeUnusableFiles {
                if isUnusable, isWanted, $0.count < Self.mostUnusableFiles || $0[hash.hex] != nil {
                    $0[hash.hex] = error
                }
                if isMissing { $0[hash.hex] = nil }
            }
        }
        announceChange()
    }
}

extension LogStore {
    /// More aren't kept, as each failure reads them all, and after a restore with a wrong owner, say,
    /// all files can fail.
    fileprivate static let mostUnusableFiles = 100
}

extension LogTables {
    /// Also makes the notice, one for all files. One that the user has dismissed comes back only for
    /// another file. Without any, it goes.
    func changeUnusableFiles(_ change: (inout [String: String]) throws -> Void) throws {
        let old: [String: String] = try json(SyncStateKey.unusableFiles) ?? [:]
        var files = old
        try change(&files)
        if files == old { return }
        guard let first = files.min(by: { $0.key < $1.key }) else {
            try dropSyncState(SyncStateKey.unusableFiles)
            return try dropNotices(.fileUnusable)
        }
        try setJSON(SyncStateKey.unusableFiles, files)
        if try files.keys.allSatisfy({ old[$0] != nil }) && notices(.fileUnusable).isEmpty { return }
        let place = try nodes(with: Set(files.keys.compactMap(ContentHash.init(hex:))))
        let isOne = files.count == 1
        let count = (files.count < LogStore.mostUnusableFiles ? "" : "at least ") + "\(files.count) files"
        try setNotices(.fileUnusable, [
            "this device has no usable copy of \(isOne ? "a file" : count) that changes "
                + "name\(place), and can't get \(isOne ? "it" : "them") from the remote. "
                + "\(isOne ? "" : "The first: ")\(first.value)"
        ])
    }
}
