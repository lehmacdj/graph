/// Schema version 4 of docs/storage-sync-next/local-database.md, without its
/// comments (a test compares the two).
enum LogSchema {
    static let version: Int64 = 4

    /// The statement that makes the index of the changes that aren't sent.
    static let unsentIndex = String(
        sql.split(separator: ";").first { $0.contains("INDEX change_not_sent ") }!
            .drop { $0.isWhitespace })

    static let sql = """
        CREATE TABLE meta (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
        CREATE TABLE change (
          n INTEGER PRIMARY KEY AUTOINCREMENT,
          id BLOB UNIQUE,
          state INTEGER NOT NULL,
          not_sent INTEGER NOT NULL,
          previous INTEGER,
          device BLOB,
          hlc_wall INTEGER, hlc_counter INTEGER,
          length INTEGER,
          bytes BLOB
        ) STRICT;
        CREATE INDEX change_open ON change (state) WHERE state IN (1, 2);
        CREATE INDEX change_not_sent ON change (n) WHERE not_sent = 1;
        CREATE TABLE change_part (
          change INTEGER NOT NULL,
          part INTEGER NOT NULL,
          bytes BLOB NOT NULL,
          PRIMARY KEY (change, part)) STRICT, WITHOUT ROWID;
        CREATE TABLE edge (
          change INTEGER NOT NULL, idx INTEGER NOT NULL,
          s TEXT NOT NULL, l TEXT NOT NULL, o TEXT NOT NULL,
          PRIMARY KEY (change, idx)) STRICT, WITHOUT ROWID;
        CREATE INDEX edge_slo ON edge (s, l, o);
        CREATE INDEX edge_los ON edge (l, o, s);
        CREATE INDEX edge_ols ON edge (o, l, s);
        CREATE TABLE node (
          change INTEGER NOT NULL, idx INTEGER NOT NULL,
          n TEXT NOT NULL,
          PRIMARY KEY (change, idx)) STRICT, WITHOUT ROWID;
        CREATE INDEX node_n ON node (n);
        CREATE TABLE node_time (
          n TEXT PRIMARY KEY,
          created_wall INTEGER, created_counter INTEGER,
          modified_wall INTEGER, modified_counter INTEGER
        ) STRICT, WITHOUT ROWID;
        CREATE TABLE tombstone (
          change INTEGER NOT NULL, idx INTEGER NOT NULL,
          PRIMARY KEY (change, idx)) STRICT, WITHOUT ROWID;
        CREATE TABLE data (
          change INTEGER NOT NULL, idx INTEGER NOT NULL,
          n TEXT NOT NULL,
          hash BLOB,
          size INTEGER,
          inline BLOB,
          PRIMARY KEY (change, idx)) STRICT, WITHOUT ROWID;
        CREATE INDEX data_n ON data (n, hash);
        CREATE INDEX data_hash ON data (hash);
        CREATE TABLE segment (
          n INTEGER PRIMARY KEY AUTOINCREMENT,
          device BLOB NOT NULL,
          first INTEGER NOT NULL, last INTEGER NOT NULL,
          tag BLOB NOT NULL,
          UNIQUE (device, last, first, tag)) STRICT;
        CREATE TABLE segment_change (
          segment INTEGER NOT NULL, change INTEGER NOT NULL,
          PRIMARY KEY (segment, change)) STRICT, WITHOUT ROWID;
        CREATE TABLE device (
          device BLOB PRIMARY KEY,
          name TEXT, program TEXT,
          count INTEGER NOT NULL,
          last_ids BLOB,
          read_to INTEGER NOT NULL,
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

/// Values of `change.state`.
enum ChangeState: Int64 {
    /// Something names the change, and this device doesn't hold it.
    case named = 0
    /// It is to be applied: during a rebuild, or once there is enough free space.
    case pending = 1
    /// It waits for an update of the program.
    case waiting = 2
    case applied = 3
    /// It is applied as nothing.
    case invalid = 4
}

/// Keys of `sync_state`.
enum SyncStateKey {
    /// One-off diagnostics, kept until a user dismisses them (see
    /// `NoticeKind`).
    static let notices = "notices"
    /// `LogTables.setLastError` and `dropLastError` keep these four together.
    static let lastError = "last_error"
    /// A word for each line of it.
    static let lastErrorKinds = "last_error_kinds"
    static let failingSince = "failing_since_ms"
    /// Until when the time since then is known to have been one of tries (see `LogStore.noteTry`).
    static let failingUntil = "failing_until_ms"
    /// 1 until the engine knows what the bucket lacks, and then 2.
    static let repair = "repair"
    /// What the last repair found (see `RepairNumbers`). Absent from a request
    /// until the engine begins with it.
    static let repairReport = "repair_report"
    /// 1 if a repair couldn't tell which files some changes need.
    static let repairUnread = "repair_unread"
    /// The bucket that this database syncs with.
    static let remote = "remote"
    static let key = "key_id"
    static let firstSyncPending = "first_sync_pending"
    /// When a client that asked for a new device id last said that it waits.
    static let rejoinRequested = "rejoin_requested"
    /// The device whose retired status the engine is writing.
    static let retiring = "retiring"
    /// How many segments the history has that this device reads.
    static let joiningTotal = "joining_total"
    static let lastListing = "listed_ms"
    /// When the last complete look into the bucket began.
    static let lastLook = "looked_ms"
    /// The number of the last request for a look.
    static let lookRequested = "look_requested"
    /// The number of the last such request that a person made.
    static let lookOfPerson = "look_of_person"
    /// See `LookAnswer`.
    static let lookAnswer = "look_answer"
    /// See `EngineActivity`.
    static let activity = "activity"
    /// See `UnusableObjects`.
    static let unusableObjects = "unusable_objects"
    /// Changes, as ranges of their numbers in JSON.
    static let missingChanges = "missing_changes"
    /// The missing changes whose notice the user dismissed.
    static let missingDismissed = "missing_dismissed"
    /// Blobs, as hashes in JSON.
    static let missingFiles = "missing_files"
    /// For each blob of `NoticeKind.fileUnusable`, by its hash, why, as JSON.
    static let unusableFiles = "unusable_files"
    /// When a part of an upload or a page of a complete listing last got through, noted at most
    /// every 30 seconds.
    static let uploadProgress = "upload_progress_ms"
    /// This clock minus the object storage's, in milliseconds.
    static let clockOffset = "clock_offset_ms"
    /// Only inside of a transaction (see `LogStore.go`).
    static let flush = "flush"
}

/// The kinds of `sync_state.notices`: one-off diagnostics that `last_error`
/// would lose. Each notice is one line, `<kind>: <text>`.
public enum NoticeKind: String, Sendable {
    /// The bucket lacks changes that something names.
    case changesMissing = "changes missing"
    /// A rebuild found that damage took changes out of the log.
    case changesLost = "changes lost"
    /// Neither this device nor the bucket has files that changes name.
    case fileMissing = "file missing"
    /// Neither the copy here of a wanted file nor the one in the bucket is of use.
    case fileUnusable = "file unusable"
    case upgradeNeeded = "upgrade needed"
    case invalidChange = "invalid change"
    case invalidSegment = "invalid segment"
    case invalidDeviceStatus = "invalid device status"
    /// It stays until the uploads go on.
    case uploadBlocked = "upload blocked"
    case retired = "retired"
    /// The bucket shows a device as live that this one had seen retired.
    case retirementLost = "retirement lost"
    /// The last repair couldn't read changes that waited for an update.
    case repairAgain = "repair again"
    /// Changes that waited for an update of this program have applied.
    case appliedAfterUpdate = "applied after update"
    case keyNeeded = "key needed"
}
