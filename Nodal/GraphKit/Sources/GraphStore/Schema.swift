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

        CREATE TABLE blob_want (
          hash BLOB PRIMARY KEY, wanted_at INTEGER NOT NULL,
          pinned INTEGER NOT NULL,
          error TEXT,
          attempts INTEGER NOT NULL) STRICT, WITHOUT ROWID;
        """
}

/// Reasons stored in `deferred.reason`.
enum DeferReason {
    static let gap = "gap"
    static let drift = "clock drift"
    static func version(_ v: UInt64) -> String { "unknown format version \(v)" }
}
