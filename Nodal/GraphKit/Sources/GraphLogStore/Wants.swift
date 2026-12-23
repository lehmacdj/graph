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

        public static let pinned = Reasons(rawValue: 1)
        public static let pinnedByAll = Reasons(rawValue: 2)
        /// A client wants it until it is stored.
        public static let client = Reasons(rawValue: 4)
    }
}

/// Wants (docs/storage-sync-next/blobs.md, Wants and pins).
extension LogStore {
    /// Asks the engine to download a blob, also again after an error. A caller
    /// that waits for it must listen for changes of the graph before it calls
    /// this.
    public func want(_ hash: ContentHash) async throws {
        try await transaction {
            try db.run(
                """
                INSERT INTO blob_want (hash, wanted_at, pinned, attempts) VALUES (?1, ?2, ?3, 0)
                ON CONFLICT (hash) DO UPDATE SET
                  pinned = pinned | ?3, wanted_at = ?2, error = NULL, attempts = 0
                """, [hash, options.now(), BlobWant.Reasons.client.rawValue])
        }
        announceChange()
    }

    /// The blobs to download, in the order in which to do that: what clients
    /// wait for, newest first, and then what is pinned, oldest first.
    public func wants() throws -> [BlobWant] {
        try db.rows(
            """
            SELECT hash, pinned, error, attempts FROM blob_want
            WHERE pinned & 4 OR present_at IS NULL
            ORDER BY pinned & 4 DESC, CASE WHEN pinned & 4 THEN -wanted_at ELSE wanted_at END, hash
            """
        ).map(Self.want)
    }

    public func want(for hash: ContentHash) throws -> BlobWant? {
        try db.row(
            "SELECT hash, pinned, error, attempts FROM blob_want WHERE hash = ?", [hash]
        ).map(Self.want)
    }

    private static func want(_ row: SQLRow) -> BlobWant {
        BlobWant(
            hash: ContentHash(uncheckedBytes: row.blob(0)),
            reasons: .init(rawValue: row.int(1)), error: row[2].text, attempts: Int(row.int(3)))
    }

    /// Records that the blob is stored.
    public func fulfil(_ hash: ContentHash) async throws {
        try await transaction {
            try db.run("DELETE FROM blob_want WHERE hash = ? AND pinned & 3 = 0", [hash])
            try db.run(
                """
                UPDATE blob_want SET pinned = pinned & 3, present_at = ?, error = NULL
                WHERE hash = ?
                """, [options.now(), hash])
        }
        announceChange()
    }

    public func recordFailure(of hash: ContentHash, _ error: String) async throws {
        try await transaction {
            try db.run(
                "UPDATE blob_want SET error = ?, attempts = attempts + 1 WHERE hash = ?",
                [error, hash])
        }
        announceChange()
    }

    // MARK: Blobs that the bucket lacks

    /// Whether the engine is to look for blobs that the bucket lacks.
    public func needsBlobRepair() throws -> Bool {
        try tables.syncState(SyncStateKey.blobRepair)?.int64 == 1
    }

    public func setNeedsBlobRepair(_ isNeeded: Bool) async throws {
        try await transaction {
            if isNeeded {
                try tables.setSyncState(SyncStateKey.blobRepair, 1)
            } else {
                try db.run("DELETE FROM sync_state WHERE key = ?", [SyncStateKey.blobRepair])
            }
        }
        announceChange()
    }

    /// The blobs of the versions that the tables hold.
    public func blobsOfVersions() throws -> Set<ContentHash> {
        Set(try db.rows(
            "SELECT DISTINCT hash FROM data WHERE hash IS NOT NULL AND inline IS NULL"
        ).map { ContentHash(uncheckedBytes: $0.blob(0)) })
    }

    /// The blobs that some of the changes in the log refer to, and where to go
    /// on: call it with nil first, and then with `next` until that is nil.
    public func blobsInLog(
        after last: OperationID?
    ) throws -> (blobs: Set<ContentHash>, next: OperationID?) {
        try db.readTransaction {
            let ids = try db.rows(
                "SELECT device, seq FROM op WHERE (device, seq) > (?, ?) ORDER BY device, seq LIMIT 1000",
                [last.map { SQLValue.blob($0.device.bytes) } ?? .blob(Data()), last?.seq ?? 0]
            ).map { OperationID(device: DeviceID(uncheckedBytes: $0.blob(0)), seq: $0.uint(1)) }
            var blobs: Set<ContentHash> = []
            for id in ids {
                guard let bytes = try tables.operation(id, in: .op) else { continue }
                blobs.formUnion(try Self.checkOwn(bytes, id).blobs)
            }
            return (blobs, ids.last)
        }
    }
}
