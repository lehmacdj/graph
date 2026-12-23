# Local database

Each device keeps one copy of each graph, as a directory. It can be moved as one thing and given on the command line.

```
<name>/
  graph.sqlite3        the database (plus -wal and -shm while open)
  sync.lock            the engine lock (see Processes on one device)
  long-write.lock      held during long writes (see Processes on one device)
  blobs/<aa>/<hash>    content-addressed blobs; <hash> is 64 lowercase hex digits, <aa> its first two
```

A directory that contains `graph.sqlite3` is a SQLite graph. Any other directory is a node-file graph. The database must not live in iCloud Drive or on a network file system, because WAL needs shared memory on a local disk.

## Connections and transactions

- The database is in WAL mode, with `foreign_keys` off and `synchronous = NORMAL`, except for transactions that write own operations (see Durability).
- Every connection sets `PRAGMA checkpoint_fullfsync = 1`, so that a checkpoint that any process runs moves committed operations into `graph.sqlite3` with `F_FULLFSYNC`. Otherwise a client's automatic checkpoint could move operations out of the WAL with a plain `fsync` before the engine's barrier below, which then flushes only the WAL.
- Every connection sets a busy timeout of 5 seconds and `PRAGMA journal_size_limit = 67108864` (64 MiB). The size limit truncates the WAL after the checkpoint that follows a long transaction, since SQLite otherwise reuses the file without shrinking it. [AGENT CHOICE: long-write-lock]
- Every write transaction starts with `BEGIN IMMEDIATE`. A transaction that only reads starts with a deferred `BEGIN`. Concurrent writers therefore wait, and none fails while upgrading a read lock.
- A writer that outwaits the busy timeout behaves as described under Waiting writers (see Writing and applying changes: Waiting writers).

**Every write transaction checks the database first.** After `BEGIN IMMEDIATE`, a writer reads `user_version`, `meta.mode` and `meta.maintenance`. It refuses to write, with a readable message, if the version is newer than it knows or if maintenance is in progress. Checking only on opening isn't enough, because another process may migrate the database or start a rebuild while a client has it open. The mode tells it whether an engine syncs the graph, for example before it asks for blobs (see Modes). The writer also reads the device id, the clock and `next_seq` inside the transaction, since another process may have changed them.

**A write refuses tags that may have changed their meaning.** `meta.tag_generation` rises in every transaction that renumbers changes, and in every one with which a rebuild empties the tables. [AGENT CHOICE: tag-generation] A program that reads tags in one transaction and writes them in a later one, as `vi` and the app do, remembers the number. If it has changed, the write refuses with a readable message, and the program keeps the edited text. [AGENT CHOICE: tag-generation]

A program refuses to open a database whose `user_version` is newer than it knows. **A program raises `user_version` before older ones would misread its edits.** It does so in the transaction in which it first stores an own operation that programs of the current version can't read, or would encode differently. So no program ever has to upload, judge, renumber or replay an own operation that it can't read. `ge` warns before it writes such an operation, since the older programs on that device then refuse the graph until they are updated. If one of them is the sync service, the device doesn't sync until then. An engine that is running stops when it sees the newer version. Newer programs can open both versions. Going back to an older program means setting the device up again from the bucket, which loses edits that weren't sent, and a local graph can't go back.

Apart from that, only the program that creates or migrates a database changes its schema. A migration in the middle of a rebuild sets `maintenance` back to `rebuilding` afterwards.

**No transaction stays open** across user input, network I/O, waiting for a blob, or writing output that may block (such as a pipe whose reader is slow).

- A command collects what it prints and writes it after its transaction ends.
- It fetches URLs and asks questions before its transaction.
- A command that needs a blob it doesn't have, or that edits data in an editor, does that before its write transaction. Otherwise it rolls back, fetches or edits, and runs again. It then commits in one short transaction.

A transaction holds the write lock for at most about a second, except for the long transactions listed under Long transactions (see Writing and applying changes: Long transactions).

## Durability

**Every edit is flushed before its command returns.** Each transaction that writes own operations commits with `synchronous = FULL` and `fullfsync = 1`, in local and in synced graphs. On Apple platforms, plain `fsync` doesn't reach stable storage. So a power loss or a kernel panic doesn't undo an edit that the user saw succeed, as long as the disk keeps what it reported as written. This matters most for an edit that another database, an export or the bucket already holds: the device would reuse its seq for a different operation. The device's other commits use `synchronous = NORMAL` and can roll back, which costs only work.

- The engine records each cut (`cut_seq`) in a transaction committed in the same way. This commit makes itself and every earlier commit durable before any operation of the cut is uploaded.
- The same barrier comes before any other upload of own operations, uploads of history included.
- `uploaded_seq` means **announced**. It is recorded only after the status write that announces the cut (see Discovery and upload). On a device that doesn't keep the full log, the same transaction deletes the announced operations from `op`, as far as they are applied in the tables (see Discovery and upload: Upload). A device that keeps the full log deletes nothing.
- **Flush before relying on it.** A program flushes a commit in the same way before it does anything outside the database that relies on it. This covers a merge's local step before the configuration entry changes, and a new identity before its directory entry and status are written. In the other direction, it flushes a changed configuration file before it commits anything that relies on it, such as deleting `merge_remote`. [AGENT CHOICE: flush-before-relying]
- An export needs no flush of its own for own operations, since each was flushed when it was written.
- A file copy of a graph directory can catch an edit in the milliseconds before its flush ends (see Copies and device identity: Copies of a local graph).

## Schema

This is schema version 2 (`PRAGMA user_version = 2`). Version 1 is the prototype's, which programs for this schema refuse. [AGENT CHOICE: schema-version-two] Local tables are not permanent, but both implementations use the same ones, because several programs open one database.

```sql
CREATE TABLE meta (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
-- graph_id (blob), device_id (blob),
-- mode ('local' | 'synced': whether an engine syncs the graph; every
--   write produces operations in both modes),
-- hlc_wall, hlc_counter, next_seq (integers),
-- tag_generation (integer, 0 if absent; see Connections and
--   transactions),
-- maintenance (NULL | 'rebuilding' | 'migrating' | 'new-identity'),
-- copy_marker (blob; see Copies and device identity),
-- pin_all (INTEGER 0/1: keep every blob downloaded for offline use; a
--   setting of this device, which clients write),
-- full_log (INTEGER 0/1: this device keeps the full log; a setting of
--   this device, which clients write; a local graph keeps every
--   operation whatever it says)

CREATE TABLE op (                   -- the log (see The log)
  device BLOB NOT NULL, seq INTEGER NOT NULL,
  hlc_wall INTEGER, hlc_counter INTEGER,  -- NULL unless this is a valid
                                          --   version-1 operation
  length INTEGER NOT NULL,          -- of the operation, in bytes
  bytes BLOB,                       -- as written or received;
                                    --   NULL when it is in op_chunk
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;

CREATE TABLE op_chunk (             -- an operation of op larger than
  device BLOB NOT NULL,             --   the item cap, in rows of at most
  seq INTEGER NOT NULL,             --   the item cap each
  n INTEGER NOT NULL,               -- the row's place, from 0
  bytes BLOB NOT NULL,
  PRIMARY KEY (device, seq, n)) STRICT, WITHOUT ROWID;

CREATE TABLE version_vector (
  device BLOB PRIMARY KEY, seq INTEGER NOT NULL) STRICT, WITHOUT ROWID;

CREATE TABLE edge (                 -- live add-edge tags; s, l and o are
                                    --   node ids
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  s TEXT NOT NULL, l TEXT NOT NULL, o TEXT NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX edge_slo ON edge (s, l, o);
CREATE INDEX edge_los ON edge (l, o, s);
CREATE INDEX edge_ols ON edge (o, l, s);

CREATE TABLE node (                 -- live add-node tags
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX node_n ON node (n);

CREATE TABLE node_time (            -- cached node times
  n TEXT PRIMARY KEY,
  created_wall INTEGER, created_counter INTEGER,    -- NULL when unknown
  modified_wall INTEGER, modified_counter INTEGER   -- NULL when unknown
) STRICT, WITHOUT ROWID;

CREATE TABLE tombstone (            -- killed edge, node and data tags
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;

CREATE TABLE data (                 -- current data versions (live
                                    --   set-data tags)
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL,
  hash BLOB,                        -- NULL: the version is a deletion
  size INTEGER,                     -- NULL exactly when hash is
  inline BLOB,                      -- the content when it came inline
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
                                    -- of the operation
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX data_n ON data (n, hash);
CREATE INDEX data_hash ON data (hash);

CREATE TABLE deferred (             -- received but not yet applicable
  device BLOB NOT NULL, seq INTEGER NOT NULL,
  length INTEGER NOT NULL,
  bytes BLOB,                       -- NULL when it is in deferred_chunk
  reason TEXT NOT NULL,             -- see Writing and applying changes
  hlc_wall INTEGER, hlc_counter INTEGER,  -- NULL unless this is a valid
                                          --   version-1 operation
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;

CREATE TABLE deferred_chunk (       -- as op_chunk, for deferred
  device BLOB NOT NULL, seq INTEGER NOT NULL, n INTEGER NOT NULL,
  bytes BLOB NOT NULL,
  PRIMARY KEY (device, seq, n)) STRICT, WITHOUT ROWID;

CREATE TABLE device (               -- what the bucket says about each device
  device BLOB PRIMARY KEY,
  name TEXT, program TEXT,          -- from its status (NULL until one was
                                    --   read)
  head INTEGER NOT NULL,            -- its announced seq
  vector BLOB,                      -- its version vector, as encoded in
                                    --   its status
  seen_ms INTEGER,                  -- LastModified of its status
  retired_ms INTEGER, retired_by BLOB,  -- NULL while not retired
  retire_requested_ms INTEGER,      -- a client asked to retire it (the
                                    --   engine clears it)
  retire_error TEXT                 -- why the last request failed,
                                    --   readable with the code
) STRICT, WITHOUT ROWID;

CREATE TABLE blob_want (
  hash BLOB PRIMARY KEY,
  wanted_at INTEGER NOT NULL,       -- ms since the Unix epoch
  pinned INTEGER NOT NULL,          -- why the row exists, as bits: 1 pinned
                                    --   singly, 2 by the rule "all", 4 a
                                    --   client is waiting for it, until
                                    --   stored; at least one bit is set
  present_at INTEGER,               -- ms; set when a pinned blob is stored
  error TEXT,                       -- last failure, readable with the code
  attempts INTEGER NOT NULL) STRICT, WITHOUT ROWID;

CREATE TABLE sync_state (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
```

Notes on the tables:

- **Edges and nodes.** `edge` and `node` hold live tags. The set of triples is `SELECT DISTINCT s, l, o FROM edge`. The indexes serve a node's outgoing edges, the edges with a label (its uses, or those to one sink), and a node's incoming edges. Whether a node exists also depends on whether it is the label of a live edge and on its data versions (see Merge semantics: Node existence).
- **Data.** `data` has one row per current version, keyed by its tag. Reading a node's versions is one probe of `data_n`. `data_hash` finds nodes by content, including labels by the hash of their text. A deletion that is a node's only current version keeps its row. [AGENT CHOICE: lone-deletion-versions]
- **Node times.** The tables cache each node's creation and modification times, so that listings need no history. `node_time` holds them, one row per node, with no index for searching by date until such searches are designed. [AGENT CHOICE: node-times-table] Its values use the shape of the add-node time field, `(wall, counter)`. It keeps a row for every node that an applied action touched, whether or not the node still exists.
- **Clock columns of `op` and `deferred`.** They hold the operation's timestamp only when it is a valid version-1 operation, and are NULL otherwise: for an invalid operation, whose timestamp can't be trusted, and for an operation the program can't fully decode, such as one of an unknown format version that backfill or a downgrade left in the log. Nothing in version 1 reads them for such an operation. [AGENT CHOICE: op-clock-columns]
- **Large operations.** An operation larger than the item cap (see Operations: Limits) has `bytes` NULL, and its bytes in `op_chunk` or `deferred_chunk` rows of at most the item cap each. So `(device, seq)` names one stored operation in each table. Its chunk rows are written, replaced and deleted only in the transaction that writes, replaces or deletes its row (see the [SQLite rollback checks](../storage-sync-verification.md#moving-chunked-rows)). A fetch never writes them: a fetched segment stays in the engine's cache until it is stored or compared (see Object storage: Segments). Every BLOB value in the database is at most the item cap.
- **Devices.** The engine owns every column of `device` except the two request columns. It fills the table at each discovery from the statuses it reads, including its own row. A client writes `retire_requested_ms`. The engine clears it and records the result, or `retire_error`. Once the row of the device's own id is retired, its retirement is never cleared, whatever the bucket says later (see Devices and the directory). `ge` can't read the bucket, so it takes every device's name from this table.

Engine caches are not part of the schema. Examples are the retry schedules, how far compaction has got in each prefix, downloaded snapshots and the scratch database for snapshots. Losing one costs only work. The scratch database uses this schema too (see Compaction and snapshots).

### Sync state

`sync_state` belongs to the engine. Clients only read it, apart from these writes:

- deleting `notices`, when the user dismisses them;
- setting `rejoin_requested`;
- what taking a new identity records and resets, when a client takes one.

A recovery's local step also writes `sync_state`, but it runs as the engine does.

| Key | Value |
|---|---|
| `uploaded_seq` | INTEGER: the last announced seq of the own device; 0 when nothing is |
| `cut_seq` | INTEGER: the last seq of the latest recorded cut, which can be ahead of the [upload in progress](discovery-and-upload.md#upload); 0 when there is none |
| `uploaded_key` | TEXT: the object name of the segment that the engine uploaded and that ends at `uploaded_seq`, recorded together with it. It names the device id of its time, so after a new identity it matches no name of the new id |
| `uploaded_etag` | TEXT: the ETag of that segment as the upload's response gave it, recorded together with it [AGENT CHOICE: uploaded-segment-etag] |
| `waiting_ids` | TEXT: JSON object from each earlier id of this device, in hex, to the last seq of its changes that wait to be announced (see Copies and device identity) [AGENT CHOICE: waiting-ids-key] |
| `former_ids` | TEXT: JSON object from each earlier id of this device under which it had announced changes, in hex, to the last seq that it had announced. Nothing deletes an entry (see Copies and device identity: Two histories in the bucket) [AGENT CHOICE: keep-the-announced-history] |
| `last_error` | TEXT: readable, with the raw code |
| `clock_offset_ms` | INTEGER: this clock minus object storage's |
| `invalid_ops` | INTEGER: a count of invalid operations |
| `notices` | TEXT: see below |
| `rejoin_requested` | INTEGER 1: a client asked a retired device to rejoin |
| `rebuild_source` | TEXT: `log`, `snapshot` or `remote` (see Rebuilding and recovery) |
| `rebuild_ready` | INTEGER 1: an unfinished rebuild has gone back to its earlier point and is catching up (see Rebuilding and recovery) [AGENT CHOICE: rebuild-ready-mark] |
| `rebuild_needed` | INTEGER 1: the tables need a rebuild, which the engine starts as soon as a rebuild from its source is allowed (see Copies and device identity: When the bucket holds a different change) [AGENT CHOICE: rebuild-after-renumbering] |
| `history_upload` | TEXT: `restore`, `restore <export directory>`, `union` or `switch`, while the engine uploads the history that one of these covers. A recovery's local step writes it, or the transaction that switches a graph to synced. [AGENT CHOICE: switch-as-history-upload] [Resuming uploads of history](rebuilding-and-recovery.md#resuming-uploads-of-history) says when the engine clears it |
| `retired_repair` | INTEGER 1: this device's own id is retired, and the engine has not yet found every own operation that it holds through the retired head in a valid segment ending at or below that head, or has not yet raised the head as far as the rule allows (see Retiring, pausing and rejoining) [AGENT CHOICE: retired-repair-after-crash] |
| `merge_remote` | TEXT: the target's remote options, as JSON, between a merge's local step and the change of the configuration entry (see Rebuilding and recovery: Merging graphs) [AGENT CHOICE: merge-configuration-crash] |
| `key_id` | TEXT: the 16-byte key id of the graph's key, in lowercase hex, used to look up the graph's Keychain item (see Encryption) [AGENT CHOICE: local-key-lookup] |
| `first_sync_pending` | INTEGER 1: set by `ge sync add` until the engine creates `devices/v1/directory` or confirms it already created it; forces the engine through the [first-sync check](encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged) after a crash [AGENT CHOICE: first-sync-pending] |
| `blob_repair` | Set while the engine must upload the blobs that it holds and the remote lacks (see Blobs: Blobs the remote lacks). |

**Notices** are one-off diagnostics that `last_error` would lose at the next clean pass. There is one per line: `<kind>: <readable text with the raw code>`.

- The kinds are `data lost before upload`, `upgrade needed`, `invalid operation`, `invalid segment`, `invalid device status`, `upload blocked`, `copy diverged`, `remote repaired`, `retired`, `retirement lost` and `key needed`. Other chapters describe further notices without naming their kinds.
- A database that takes a new identity because it is a copy adds no notice. Nothing is lost, and the user has nothing to do. The sync status shows its earlier ids. [AGENT CHOICE: new-identity-notice]
- The engine adds each notice once and keeps the latest 50.
- It drops `upgrade needed` notices when its format check finds no newer format, it skipped no segment of an unknown format version, and no change waits for an upgrade.

## The log

A graph is its set of operations, and the operation log is its definitive copy. Each device materializes the operations it has applied into the other tables, for reading. Those tables are a function of the operations and can be rebuilt from them. The log is definitive for metadata only. It names each blob by hash and size and carries inline content, but the contents of blobs are not part of it.

Every graph keeps a log, and local graphs do too. The `op` table is this device's copy of it, and there are no log files. A fact is stored twice locally: as a row of the tables, which are indexed for queries, and in its operation in `op`, which is indexed only by `(device, seq)`. No query of the current state reads `op`. The log is stored unencrypted, like the tables.

What `op` holds depends on the mode and on a setting of the device:

- **A device that keeps the full log** keeps every operation it writes and every operation it applies, from every device. It keeps invalid operations too, and deletes none. An invalid operation keeps its bytes, because the log keeps bytes and not interpretations.
- **A device that doesn't keep the full log** keeps only operations in transit. These are its own operations until they are announced, changes that wait under an earlier id of this device, and operations of other device ids that a switch to synced or a merge still has to upload. Newly received operations that can't apply yet are in `deferred`, not in `op`. They include changes that wait for an upgrade or behind a gap.
- **A local graph keeps every operation**, whatever the setting, because its log has no other copy.

Renumbering after a difference in the bucket (see Copies and device identity) and a rebuild from the remote that finds another device's operation different there (see Rebuilding and recovery) are the only cases in which a device stores an operation with other bytes than it first had.

### The full-log setting

Each device chooses whether it keeps the full log. A database is created with the setting on when `ge`, `graph-syncd` or the Mac app creates it on macOS, and with it off on iOS.

The setting is `meta.full_log`. The command is `ge sync full-log <dir> on|off`, and the sync page has a switch, "Keep the full history on this device". [AGENT CHOICE: full-log-setting] The engine acts on a change of the setting:

- **Turned on**, the device backfills (see Compaction and snapshots: Backfill). Its log is **complete** once `op` holds every operation that its version vector covers. Until then, it counts as not keeping the full log for restores, unions and rebuilds. Before it turns on, the client states the size of the download ("downloads about 180 MB of history"). [AGENT CHOICE: full-log-setting]
- **Turned off**, the engine deletes every row that a device without the full log doesn't keep, outside maintenance. [OPEN: full-log-off-deletes] Later writes reuse the space, but the file shrinks only when it is vacuumed. Turning it off asks for confirmation first. [AGENT CHOICE: full-log-setting]
- Turning it off is refused while `sync_state.history_upload` is set, since a restore, a union or a switch is reading the log.

Statuses do not publish whether a device keeps the full log, and neither `ge sync status` nor the app warns when no device keeps it.

## Modes

`meta.mode` says whether an engine syncs the graph (`synced`) or not (`local`). It belongs to the database, not to a command-line flag, so that every program agrees on it.

Every write produces operations in both modes (see Writing and applying changes). The writer posts the change notification in both modes too, since another program may have the graph open. In synced mode, clients may also want blobs.

**Switching a local graph to synced** sets `mode`, stores or reuses the graph's key in the Keychain, records `sync_state.key_id` [AGENT CHOICE: local-key-lookup], and sets `sync_state.first_sync_pending = 1` (see Encryption). [AGENT CHOICE: first-sync-pending] It also sets `history_upload = 'switch'`. [AGENT CHOICE: switch-as-history-upload] It commits in one short transaction, and the upload is background work.

1. While `first_sync_pending` is set, the engine checks that `<prefix>/<graph id hex>/` is empty, creates `devices/v1/directory` with `If-None-Match: *`, and clears `first_sync_pending` only once that succeeds or an existing directory is confirmed to be its own create (see Encryption: Keys when a graph is first synced, joined or merged). [AGENT CHOICE: first-sync-pending] A directory is its own create only if it lists this device's id and no other. If anything else is already there, it stops durably with `graph-already-exists`. [OPEN: add-existing-graph]
2. It then writes its own status (`If-None-Match: *`) and uploads the log from seq 1, as uploads of history (see Discovery and upload).

- Nothing is rewritten: no tag changes, `next_seq` continues, and every fact keeps the operation that created it.
- The log may hold operations of other device ids. For example, the copy of a local graph holds the original's operations as shared history. The engine uploads these too, and writes statuses for their ids, as a union into an empty remote does (see Rebuilding and recovery: Merging graphs). The order, and what a restart does, are in [Resuming uploads of history](rebuilding-and-recovery.md#resuming-uploads-of-history).
- What `ge sync add` does when the remote already holds a graph of this id is not settled. In particular, nothing says what an original can do when its copy synced first. [OPEN: add-existing-graph]

Importing node files makes a new local graph. The whole import is the first change of its log (see Imports, types and migration). Nothing else re-adds a graph's worth of facts.
