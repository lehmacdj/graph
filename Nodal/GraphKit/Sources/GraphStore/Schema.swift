/// Schema version 1 of docs/storage-sync.md, verbatim.
enum Schema {
    static let version: Int64 = 1

    static let v1 = """
        CREATE TABLE meta (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;

        CREATE TABLE op (
          device BLOB NOT NULL, seq INTEGER NOT NULL,
          hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
          bytes BLOB NOT NULL,
          fully_decoded INTEGER NOT NULL,
          PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;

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

        CREATE TABLE tombstone (
          device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
          PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;

        CREATE TABLE data (
          n TEXT PRIMARY KEY, hash BLOB, size INTEGER,
          hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
          device BLOB NOT NULL, idx INTEGER NOT NULL) STRICT, WITHOUT ROWID;
        CREATE INDEX data_hash ON data (hash);

        CREATE TABLE deferred (
          device BLOB NOT NULL, seq INTEGER NOT NULL, bytes BLOB NOT NULL,
          reason TEXT NOT NULL,
          PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;

        CREATE TABLE sync_state (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;

        """ + blobWant

    /// `blob_want`, part of schema version 1 (ge creates it too). The
    /// databases that ge made before it had synced mode don't have it:
    /// switching a graph to synced creates it if it is missing.
    static let blobWant = """
        CREATE TABLE IF NOT EXISTS blob_want (
          hash BLOB PRIMARY KEY,
          wanted_at INTEGER NOT NULL,
          pinned INTEGER NOT NULL,
          present_at INTEGER,
          error TEXT,
          attempts INTEGER NOT NULL) STRICT, WITHOUT ROWID;
        """
}

/// Values of `meta.maintenance`: while one is set, clients refuse to write.
public enum Maintenance: String, Sendable, Equatable {
    /// The engine rebuilds the materialized tables from the remote.
    case rebuilding
    /// A binary migrates the schema.
    case migrating
    /// The database takes a new device id (a copy, or joining a re-seeded
    /// remote).
    case newIdentity = "new-identity"
}

/// Keys of `meta` that are settings of this device.
enum MetaKey {
    /// 1 to keep every blob downloaded for offline use.
    static let pinAll = "pin_all"
}

/// Why a `blob_want` row exists: bits of `blob_want.pinned`. Removing a
/// reason deletes the row only when no other bit is left.
enum PinReason {
    /// The device pinned this blob.
    static let single: Int64 = 1
    /// The rule "all" (`meta.pin_all`).
    static let all: Int64 = 2
    /// The reasons that keep a blob downloaded for offline use.
    static let pins: Int64 = 3
    /// A client asked for the blob (and may be waiting for it); the engine
    /// clears it when the blob is stored. A row without pin reasons is a
    /// client's too (older writers recorded one as 0).
    static let wanted: Int64 = 4
}

/// Keys of `sync_state`, which the sync engine owns.
public enum SyncStateKey {
    public static let uploadedSeq = "uploaded_seq"
    public static let cutSeq = "cut_seq"
    /// The key of the segment this engine uploaded that ends at
    /// `uploaded_seq`, recorded with it (so it may name another device id
    /// after a new identity, and then matches no key of this one).
    public static let uploadedKey = "uploaded_key"
    public static let lastError = "last_error"
    public static let clockOffset = "clock_offset_ms"
    public static let invalidOperations = "invalid_ops"
    /// One-off diagnostics, kept until a user dismisses them (see
    /// `NoticeKind`).
    public static let notices = "notices"
    /// While joining a re-seeded remote: the state from before joining.
    public static let joinSavedState = "join_saved_state"
    /// 1 from a join's merge until the engine has uploaded the referenced
    /// blobs it holds that the re-seeded remote lacks.
    public static let joinUploadingBlobs = "join_uploading_blobs"
}

/// The kinds of `sync_state.notices`: one-off diagnostics that `last_error`
/// (cleared after every clean pass) would lose. Each notice is one line,
/// `<kind>: <text>`.
public enum NoticeKind: String, Sendable, CaseIterable {
    case copyDetected = "copy detected"
    case dataLost = "data lost before upload"
    case upgradeNeeded = "upgrade needed"
    case joinConflict = "join conflict"
    case joinIncomplete = "join incomplete"
    case invalidOperation = "invalid operation"
    case invalidSegment = "invalid segment"
    case uploadBlocked = "upload blocked"
}

/// Reasons stored in `deferred.reason`.
enum DeferReason {
    static let gap = "gap"
    static let drift = "clock drift"
    static func version(_ v: UInt64) -> String { "unknown format version \(v)" }
}
