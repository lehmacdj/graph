/// Schema version 2 of docs/storage-sync-next/local-database.md, without its
/// comments (a test compares the two).
enum LogSchema {
    static let version: Int64 = 2

    static let v1 = """
        CREATE TABLE meta (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
        CREATE TABLE op (
          device BLOB NOT NULL, seq INTEGER NOT NULL,
          hlc_wall INTEGER, hlc_counter INTEGER,
          length INTEGER NOT NULL,
          bytes BLOB,
          PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;
        CREATE TABLE op_chunk (
          device BLOB NOT NULL,
          seq INTEGER NOT NULL,
          n INTEGER NOT NULL,
          bytes BLOB NOT NULL,
          PRIMARY KEY (device, seq, n)) STRICT, WITHOUT ROWID;
        CREATE TABLE version_vector (
          device BLOB PRIMARY KEY, seq INTEGER NOT NULL) STRICT, WITHOUT ROWID;
        CREATE TABLE edge (
          device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
          s TEXT NOT NULL, l TEXT NOT NULL, o TEXT NOT NULL,
          PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
        CREATE INDEX edge_slo ON edge (s, l, o);
        CREATE INDEX edge_los ON edge (l, o, s);
        CREATE INDEX edge_ols ON edge (o, l, s);
        CREATE TABLE node (
          device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
          n TEXT NOT NULL,
          PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
        CREATE INDEX node_n ON node (n);
        CREATE TABLE node_time (
          n TEXT PRIMARY KEY,
          created_wall INTEGER, created_counter INTEGER,
          modified_wall INTEGER, modified_counter INTEGER
        ) STRICT, WITHOUT ROWID;
        CREATE TABLE tombstone (
          device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
          PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
        CREATE TABLE data (
          device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
          n TEXT NOT NULL,
          hash BLOB,
          size INTEGER,
          inline BLOB,
          hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
          PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
        CREATE INDEX data_n ON data (n, hash);
        CREATE INDEX data_hash ON data (hash);
        CREATE TABLE deferred (
          device BLOB NOT NULL, seq INTEGER NOT NULL,
          length INTEGER NOT NULL,
          bytes BLOB,
          reason TEXT NOT NULL,
          hlc_wall INTEGER, hlc_counter INTEGER,
          PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;
        CREATE TABLE deferred_chunk (
          device BLOB NOT NULL, seq INTEGER NOT NULL, n INTEGER NOT NULL,
          bytes BLOB NOT NULL,
          PRIMARY KEY (device, seq, n)) STRICT, WITHOUT ROWID;
        CREATE TABLE device (
          device BLOB PRIMARY KEY,
          name TEXT, program TEXT,
          head INTEGER NOT NULL,
          vector BLOB,
          seen_ms INTEGER,
          retired_ms INTEGER, retired_by BLOB,
          retire_requested_ms INTEGER,
          retire_error TEXT
        ) STRICT, WITHOUT ROWID;
        CREATE TABLE blob_want (
          hash BLOB PRIMARY KEY,
          wanted_at INTEGER NOT NULL,
          pinned INTEGER NOT NULL,
          present_at INTEGER,
          error TEXT,
          attempts INTEGER NOT NULL) STRICT, WITHOUT ROWID;
        CREATE TABLE sync_state (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
        """
}

/// Keys of `sync_state`.
enum SyncStateKey {
    static let uploadedSeq = "uploaded_seq"
    static let cutSeq = "cut_seq"
    /// The name of the segment that ends at `uploaded_seq`, and its ETag.
    static let uploadedKey = "uploaded_key"
    static let uploadedETag = "uploaded_etag"
    /// JSON: earlier ids of this device in hex, each with the last seq of its
    /// changes that wait to be announced.
    static let waitingIDs = "waiting_ids"
    /// JSON: earlier ids of this device in hex, each with the last seq that it
    /// had announced under them. Nothing deletes an entry.
    static let formerIDs = "former_ids"
    /// What an unfinished rebuild is made from: `log`, `snapshot` or `remote`.
    static let rebuildSource = "rebuild_source"
    /// 1 if an unfinished rebuild has emptied the tables and only has to apply
    /// changes.
    static let rebuildReady = "rebuild_ready"
    /// 1 while the engine looks for blobs that the bucket lacks.
    static let blobRepair = "blob_repair"
    static let lastError = "last_error"
    static let invalidOperations = "invalid_ops"
    /// One-off diagnostics, kept until a user dismisses them (see
    /// `NoticeKind`).
    static let notices = "notices"
}

/// The kinds of `sync_state.notices`: one-off diagnostics that `last_error`
/// would lose. Each notice is one line, `<kind>: <text>`.
public enum NoticeKind: String, Sendable {
    case upgradeNeeded = "upgrade needed"
    case invalidOperation = "invalid operation"
    case invalidSegment = "invalid segment"
    case invalidDeviceStatus = "invalid device status"
    case copyDiverged = "copy diverged"
    /// It stays until the uploads go on.
    case uploadBlocked = "upload blocked"
    case dataLost = "data lost before upload"
    case remoteRepaired = "remote repaired"
    /// The bucket lost changes that this device no longer holds.
    case changesLost = "changes lost"
    /// The bucket shows a device as live that this one had seen retired.
    case retirementLost = "retirement lost"
}
