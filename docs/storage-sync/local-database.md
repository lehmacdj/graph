# Local database

Each device keeps one copy of each graph, as a directory. It can be moved as one thing and given on the command line.

**A directory is moved only while no program has its graph open.** A program that closes a graph removes the `-wal` and `-shm` files by their path. If the directory was moved away before that and another graph is at the path, such as a backup that was put back, that graph's files go: what was committed there can be lost, or a program that has it open fails with a disk I/O error. So the user pauses the graph's syncing and quits the programs that use it before moving its directory. The sync service opens a graph's database only once it holds the engine lock, and the lock is free only once that database is closed. Until then a pause gives up with `sync-service-busy`, and the service waits before it syncs the graph again.

```
<name>/
  graph.sqlite3        the database (plus -wal and -shm while open)
  sync.lock            the engine lock (see Processes on one device)
  long-write.lock      held during long writes (see Processes on one device)
  waiting-edit.lock    held by edits that wait for the database (likewise)
  blobs/<aa>/<hash>    content-addressed blobs; <hash> is 64 lowercase hex digits, <aa> its first two
```

A directory that contains `graph.sqlite3` is a SQLite graph. Any other directory is a node-file graph, unless its database is gone. **The database is gone** if a directory has no node files, but something that only a SQLite graph has beside its database: a `-wal`, `-shm` or `-journal` of it, one of the lock files, or a blob under its hash. Then every program refuses the directory without writing (`database-missing`), since new system nodes would make it a node-file graph and hide the loss. [AGENT CHOICE: missing-database] The database must not live in iCloud Drive or on a network file system, because WAL needs shared memory on a local disk. So nothing creates, joins, adds or restores a graph in iCloud Drive: `ge`, `ge sync` and the app refuse it with `target-in-icloud`, and a network drive with `target-on-network-drive`. `ge backup` refuses both too: a backup for such a place is made on a local disk and copied there.

## Connections and transactions

**SQLite itself.** `ge`, the sync service and the app hold the same SQLite, compiled from the source that sqlite.org releases, which is never patched. It is built with the options that the release has by default, never with options of our own. Each program sets what it needs when it opens a graph. No program opens a graph through the system's library: Apple's flushes with `F_BARRIERFSYNC` where `fullfsync = 1` asks for `F_FULLFSYNC`, so a power failure can undo edits that a user saw succeed. And versions before 3.51.3, but for the backports 3.44.6 and 3.50.7, can lose committed pages if two processes write at the same instant ([WAL-reset bug](https://sqlite.org/wal.html)). A program has only one copy, since closing a file through a second one would drop the first one's locks.

**Only SQLite opens the files of an open database.** While a program has a graph open, it opens `graph.sqlite3` and its `-wal` and `-shm` files in no other way, not even to read, copy or hash them. When a process closes any handle of a file, POSIX drops all of that process's locks on the file, those of SQLite too, which goes on believing that it holds them. Another program can then write at the same time, and an edit that was reported as saved is gone.

- The database is in WAL mode, with `foreign_keys` off and `synchronous = NORMAL`, except for transactions that write changes of this device (see Durability).
- Every connection that can write sets `PRAGMA checkpoint_fullfsync = 1`, so that a checkpoint that any process runs moves commits into `graph.sqlite3` with `F_FULLFSYNC`. Otherwise a checkpoint could move an edit out of the WAL, where it was flushed, with only a plain `fsync`. Both flush settings come before the first statement that reads the database, since that one can already recover what an interrupted program left.
- Every connection sets a busy timeout of 5 seconds for what doesn't wait by the rules of Waiting writers, and every one that can write also `PRAGMA journal_size_limit = 67108864` (64 MiB). The size limit truncates the WAL after the checkpoint that follows a long transaction, since SQLite otherwise reuses the file without shrinking it. [AGENT CHOICE: long-write-lock]
- No connection changes SQLite's checkpoint threshold of 1,000 pages. With a larger one for the engine alone, receiving is faster, but an edit that commits between two of its transactions does the checkpoint that the engine put off, and takes up to seconds on a busy disk. [AGENT CHOICE: long-write-lock]
- Every write transaction starts with `BEGIN IMMEDIATE`. A transaction that only reads starts with a deferred `BEGIN`. Concurrent writers therefore wait, and none fails while upgrading a read lock.
- A writer that finds the database busy waits as described in Writing and applying changes: Waiting writers.

**Every write transaction checks the database first.** After `BEGIN IMMEDIATE`, a writer reads `user_version`, `meta.mode` and `meta.maintenance`. It refuses to write, with a readable message, if the version is newer than it knows or if maintenance is in progress. Checking only on opening isn't enough, because another process may migrate the database or start a rebuild while a client has it open. A transaction that only reads checks `user_version` in the same way, so that a program that has been open for long doesn't misread what a newer one wrote. The mode tells it whether an engine syncs the graph, for example before it asks for blobs (see Modes). The writer also reads the device id, the clock and its previous change inside the transaction, since another process may have changed them.

**Tags keep their meaning.** The local number of a change never changes and is never used again. So a program may read tags in one transaction and write them in a later one, as `vi` and the app do.

A program refuses to open a database whose `user_version` is newer than it knows. **A program raises `user_version` before older ones would misread its edits.** It does so in the transaction in which it first writes a change that programs of the current version can't read. So no program ever has to upload or judge a change of its own device that it can't read. `ge` warns before it writes such a change, since the older programs on that device then refuse the graph until they are updated. If one of them is the sync service, the device doesn't sync until then. An engine that is running stops when it sees the newer version. Newer programs can open both versions. Going back to an older program means setting the device up again from the bucket, which loses edits that weren't sent, and a local graph can't go back.

Apart from that, only the program that creates or migrates a database changes its schema. The one exception is the index of the changes that aren't sent: the service makes it again if it is missing or damaged, since it would hide edits from the upload (see Discovery and upload).

**No transaction stays open** across user input, network I/O, waiting for a blob, or writing output that may block (such as a pipe whose reader is slow).

- A command collects what it prints and writes it after its transaction ends.
- It fetches URLs and asks questions before its transaction.
- A command that needs a blob it doesn't have, or that edits data in an editor, does that before its write transaction. Otherwise it rolls back, fetches or edits, and runs again. It then commits in one short transaction.

A transaction holds the write lock for at most about a second, except for the long transactions listed under Long transactions (see Writing and applying changes: Long transactions).

## Durability

**Every edit is flushed before its command returns.** Each transaction that writes a change of this device commits with `synchronous = FULL` and `fullfsync = 1`, in local and in synced graphs. On Apple platforms, plain `fsync` doesn't reach stable storage. So a power loss or a kernel panic doesn't undo an edit that the user saw succeed, as long as the disk keeps what it reported as written. The cost is accepted: a small commit takes about 3.6 ms instead of 0.1 ms on an M5 Max. The device's other commits use `synchronous = NORMAL` and can roll back, which costs only work: what came from the bucket is read again, and what was sent is sent again.

- **Flush before relying on it.** A program flushes a commit in the same way before it does anything outside the database that relies on it. This covers the step to a new place before the origin is removed from the configuration entry, and a new device id before its directory entry and status are written. In the other direction, it flushes a changed configuration file before it commits anything that relies on it, such as that step, or a new graph that `ge sync join` creates. [AGENT CHOICE: flush-before-relying]
- **A new graph lasts as long as its edits.** After the first commit, the program that creates a graph flushes the graph's directory, and then the parent of each directory that it made. A program that makes `blobs/` again flushes the graph's directory too. Otherwise a power loss could take the name of the graph or of `blobs/`, and with it edits that were flushed. The parent of a directory that was there isn't flushed: the user may have let the app open only that directory. [AGENT CHOICE: flush-new-graph]
- A file copy of a graph directory can catch an edit in the milliseconds before its flush ends. That is harmless (see Copies and device identity).

## Schema

This is schema version 4 (`PRAGMA user_version = 4`). Programs for it refuse databases of versions 1 to 3, which held only test data, all with the code `prototype-database`. [AGENT CHOICE: schema-version-four] A `graph.sqlite3` with `user_version` 0 and no tables is an interrupted creation and counts as no graph. Its directory is still that of a SQLite graph, so no program takes it for node files. The app doesn't list it. Creating a graph there goes on with it, in one transaction that writes all tables and `user_version`. A program that fails to create a graph deletes only files that it made itself. Local tables are not permanent, but both implementations use the same ones, because several programs open one database.

```sql
CREATE TABLE meta (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
-- graph_id (blob), device_id (blob),
-- mode ('local' | 'synced': whether an engine syncs the graph),
-- hlc_wall, hlc_counter (integers),
-- previous (integer: change.n of the last change that this database
--   wrote, under whatever device id; absent when it wrote none),
-- maintenance ('joining' | 'rebuilding' | 'migrating' | 'removing'; the row is absent
--   when there is none: programs delete it, and never write NULL),
-- given_up (integer: how many rows of change were missing at the last
--   rebuild; absent for none),
-- pin_all (INTEGER 0/1: keep every blob downloaded for offline use; a
--   setting of this device, which clients write),
-- load_anywhere (integer: the time in ms at which the user let these
--   blobs load over any connection and in Low Power Mode; absent while
--   they wait for Wi-Fi and for power),
-- send_anywhere (integer: change.n of the last change whose large files
--   the user let go up over any connection; absent while they wait for
--   Wi-Fi),
-- keep (text: the ids of the nodes that this device keeps, as a JSON
--   array, ascending, which clients write; without it, the device keeps
--   the system node offline)

CREATE TABLE change (               -- the log (see The log), and every
                                    --   change that something names
  n INTEGER PRIMARY KEY AUTOINCREMENT,
                                    -- the change's number in this database,
                                    --   which no other change gets later
  id BLOB UNIQUE,                   -- 16 bytes; NULL only inside the
                                    --   transaction that writes the change
  state INTEGER NOT NULL,           -- 0 only named, 1 to be applied,
                                    --   2 waits for an update, 3 applied,
                                    --   4 invalid, applied as nothing
  not_sent INTEGER NOT NULL,        -- 1 from the writing of a change, in local
                                    --   graphs too, until a status that
                                    --   announces it was accepted or a repair
                                    --   finds it in the bucket; also set by a
                                    --   repair, a merge and a move; 0 for a
                                    --   received change and in state 0
  previous INTEGER,                 -- change.n of the change that it names
                                    --   as its previous one
  device BLOB,                      -- key 1
  hlc_wall INTEGER, hlc_counter INTEGER,
  length INTEGER,                   -- of the change, in bytes
  bytes BLOB                        -- as written or received; NULL when it
                                    --   is in change_part, or in state 0
) STRICT;
CREATE INDEX change_open ON change (state) WHERE state IN (1, 2);
CREATE INDEX change_not_sent ON change (n) WHERE not_sent = 1;

CREATE TABLE change_part (          -- a change larger than the item cap, in
  change INTEGER NOT NULL,          --   rows of at most the item cap each
  part INTEGER NOT NULL,            -- the row's place, from 0
  bytes BLOB NOT NULL,
  PRIMARY KEY (change, part)) STRICT, WITHOUT ROWID;

CREATE TABLE edge (                 -- live add-edge tags; s, l and o are
                                    --   node ids
  change INTEGER NOT NULL, idx INTEGER NOT NULL,
  s TEXT NOT NULL, l TEXT NOT NULL, o TEXT NOT NULL,
  PRIMARY KEY (change, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX edge_slo ON edge (s, l, o);
CREATE INDEX edge_los ON edge (l, o, s);
CREATE INDEX edge_ols ON edge (o, l, s);

CREATE TABLE node (                 -- live add-node tags
  change INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL,
  PRIMARY KEY (change, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX node_n ON node (n);

CREATE TABLE node_time (            -- cached node times
  n TEXT PRIMARY KEY,
  created_wall INTEGER, created_counter INTEGER,    -- NULL when unknown
  modified_wall INTEGER, modified_counter INTEGER   -- NULL when unknown
) STRICT, WITHOUT ROWID;

CREATE TABLE tombstone (            -- killed tags of changes that aren't
                                    --   applied yet
  change INTEGER NOT NULL, idx INTEGER NOT NULL,
  PRIMARY KEY (change, idx)) STRICT, WITHOUT ROWID;

CREATE TABLE data (                 -- current data versions (live
                                    --   set-data tags)
  change INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL,
  hash BLOB,                        -- NULL: the version is a deletion
  size INTEGER,                     -- NULL exactly when hash is
  inline BLOB,                      -- the content when it came inline
  PRIMARY KEY (change, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX data_n ON data (n, hash);
CREATE INDEX data_hash ON data (hash);

CREATE TABLE segment (              -- the listed segments that this device
                                    --   has read
  n INTEGER PRIMARY KEY AUTOINCREMENT,
  device BLOB NOT NULL,             -- whose log it is in
  first INTEGER NOT NULL, last INTEGER NOT NULL,
  tag BLOB NOT NULL,                -- the 16-byte tag prefix of its name
  UNIQUE (device, last, first, tag)) STRICT;

CREATE TABLE segment_change (       -- which changes each segment holds
  segment INTEGER NOT NULL, change INTEGER NOT NULL,
  PRIMARY KEY (segment, change)) STRICT, WITHOUT ROWID;

CREATE TABLE device (               -- what the bucket says about each device
  device BLOB PRIMARY KEY,
  name TEXT, program TEXT,          -- from its status (NULL until one was
                                    --   read)
  count INTEGER NOT NULL,           -- the positions that its status
                                    --   announces
  last_ids BLOB,                    -- as encoded in its status
  read_to INTEGER NOT NULL,         -- the position up to which this device
                                    --   has read its log
  seen_ms INTEGER,                  -- LastModified of its status
  retired_ms INTEGER, retired_by BLOB,  -- NULL while not retired
  retire_requested_ms INTEGER,      -- when a client that asked to retire it
                                    --   last said that it waits (the engine
                                    --   clears it)
  retire_error TEXT                 -- why the last request failed,
                                    --   readable with the code
) STRICT, WITHOUT ROWID;

CREATE TABLE blob_want (
  hash BLOB PRIMARY KEY,
  wanted_at INTEGER NOT NULL,       -- ms since the Unix epoch
  pinned INTEGER NOT NULL,          -- why the row exists, as bits: 2 pinned,
                                    --   4 a client is waiting for it, until
                                    --   stored; at least one bit is set
  present_at INTEGER,               -- ms; set when a pinned blob is stored
  error TEXT,                       -- last failure, readable with the code
  attempts INTEGER NOT NULL) STRICT, WITHOUT ROWID;

CREATE TABLE sync_state (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
```

Notes on the tables:

- **Changes and their numbers.** `n` stands for the change in every other table, so a tag is `(change, idx)` and takes a few bytes. A program translates between numbers and ids only where tags enter or leave the database: when it encodes or decodes a change. A transaction that writes a change first inserts its row, with `id` NULL and `state` 3, and uses the number in the tables. At commit it fills in that one row, so a large import rewrites nothing. A received change's id is computed before its transaction.
- **Rows that are only named** (state 0) stand for changes that this device doesn't hold but that a removal, a replaces list, a `previous` field or a status names. When the change arrives, it fills in the row. No program deletes a row of `change` or gives its number to another change.
- **Lost changes.** Damage can take rows out of `change`. The highest number that `sqlite_sequence` holds for it says how many rows there have to be, also if the newest is gone. If the number of missing rows isn't `given_up`, the log has lost changes since the last rebuild. [AGENT CHOICE: lost-changes] A list of the lost numbers instead would tell programs nothing more that they need. `AUTOINCREMENT` also keeps an edit from getting the number of a lost change, which a segment may still name, so that it would count as sent. So programs write into `change` with a plain `INSERT` only: with `OR IGNORE`, or as an upsert, one can use up a number without a row, which looks like a loss. In a graph whose definition of `change` doesn't say `AUTOINCREMENT`, as older programs made it, nobody compares these numbers. [AGENT CHOICE: lost-changes] There, and if damage took the row of `sqlite_sequence` too, an edit can still get the number of a lost change.
- **Columns that a change doesn't fill.** `previous`, `device`, `hlc_wall` and `hlc_counter` are NULL in the states 0, 2 and 4, since the program can't read or trust them. There is one exception: an invalid change (state 4) has its `device` if its key 1 is 16 bytes, so that a device knows an invalid change of its own.
- **Edges and nodes.** `edge` and `node` hold live tags. The set of triples is `SELECT DISTINCT s, l, o FROM edge`. The indexes serve a node's outgoing edges, the edges with a label (its uses, or those to one sink), and a node's incoming edges. Whether a node exists also depends on whether it is the label of a live edge and on its data versions (see Merge semantics: Node existence).
- **Data.** `data` has one row per current version, keyed by its tag. Reading a node's versions is one probe of `data_n`, and one of `change` for the time and device of each. `data_hash` finds nodes by content, including labels by the hash of their text. A deletion that is a node's only current version keeps its row. [AGENT CHOICE: lone-deletion-versions]
- **Node times.** The tables cache each node's creation and modification times, so that listings need no history. `node_time` holds them, one row per node, with no index for searching by date until such searches are designed. [AGENT CHOICE: node-times-table] Its values use the shape of the add-node time field, `(wall, counter)`. It keeps a row for every node that an applied action touched, whether or not the node still exists.
- **Large changes.** A change larger than the item cap (see Operations: Limits) has `bytes` NULL, and its bytes in `change_part` rows of at most the item cap each, which are written in the transaction that writes its row. [AGENT CHOICE: storing-large-changes] A program may divide the bytes into rows as it likes, and every reader joins rows of any size (see the [comparison of both stores](../storage-sync-formalization.md#checking-both-stores)). Every BLOB value in the database is at most the item cap.
- **Segments.** A row of `segment` means that the device has read this segment. It is written in the transaction that stores the last of the segment's changes. An invalid segment, and one of an unknown format version, gets no row. When a complete listing no longer holds a segment, its row goes, with its `segment_change` rows.
- **Devices.** The engine owns every column of `device` except the request column. It fills the table at each discovery from the statuses it reads, including its own row. A client writes `retire_requested_ms`, in the device's own row to retire this device, renews it while it waits, and clears it when it stops waiting (see Retiring, pausing and rejoining: Requests end with their command). The engine clears it and records the result, or `retire_error`. Once the row of the device's own id is retired, its retirement is never cleared, whatever the bucket says later (see Devices and the directory). `ge` can't read the bucket, so it takes every device's name from this table.

Engine caches are not part of the schema. Examples are the retry schedules and ETags. Losing one costs only work.

### Sync state

`sync_state` belongs to the engine. Clients only read it, apart from raising `look_requested`, writing `look_of_person`, deleting `notices` and writing `missing_dismissed`, when the user dismisses them, setting, renewing and deleting `rejoin_requested`, and setting `repair`, which also deletes `repair_report`.

| Key | Value |
|---|---|
| `listed_ms` | INTEGER: when the engine last finished a complete listing and had read every segment in it. Absent until the first one |
| `looked_ms` | INTEGER: when the last complete look into the bucket began, by this device's clock. The beginning, since what came into the bucket after it can be missing here. A device that finds itself retired doesn't write it. Only for display, so the engine goes on if it can't write it [AGENT CHOICE: look-now] |
| `look_requested` | INTEGER: the number of the last request for a look before the next one is due. A client raises it, and nothing deletes it [AGENT CHOICE: look-now] |
| `look_of_person` | INTEGER: the number of the last such request that a person made, written with it. A program that doesn't know this key makes requests that count as a program's own, and an engine that doesn't know it only looks [AGENT CHOICE: look-now] |
| `look_answer` | TEXT: the request that the engine had read before its last look began, and why that look isn't complete, if so. It answers that request and all before it. Numbers, not times, since a clock can jump [AGENT CHOICE: look-now] |
| `activity` | TEXT: the files that the engine sends and receives, and when it tries again after a failure, how many files wait for Wi-Fi and how many for power before they are downloaded, and how many changes, with how many nodes, wait for how many large files of what size before they are sent, as JSON, with the id of the process that wrote it. While files are under way it is written at most every 10 seconds, since each write wakes the programs that show it. An engine leaves it at its end, killed or not, and the next one replaces it, so readers believe it only while that process lives and the engine lock is held. Only for display, like `looked_ms` [AGENT CHOICE: engine-activity] |
| `repair` | INTEGER. 1: the bucket is to be repaired, and the engine doesn't know yet what it lacks, so it uploads nothing and writes no status of its own. [AGENT CHOICE: nothing-sent-before-the-mark] A client sets it, and so does everything that uses the repair (see Rebuilding and recovery). 2: the engine has marked what the bucket lacks. The engine deletes the key when the repair is done |
| `repair_report` | TEXT: what the last repair found, as a JSON object. `changes` is the number of changes that were marked as not sent in step 2, and is written with the marks. `files` is the number of files that this device holds and the bucket lacked, and is written after the first listing of files that succeeds, once for each request. At the end, those that turned out to be damaged here are taken off it. `files_missing` is the number of files of current versions that the bucket still lacks at the end, whether this device lacks them too or can't read them, `unsent` is the number of changes that are still not sent at the end, and `finished_ms` the time when the repair ended. These three are written in its last transaction. The report calls something uploaded only by these numbers, never because no notice is there, since the user can dismiss a notice. The client that asks for a repair deletes the key in the same transaction. Programs show the report from it, with `missing_changes`, `repair_unread` and the notices, among them `upgrade needed` for a newer format [AGENT CHOICE: repair-report] |
| `remote` | TEXT: the endpoint, bucket and prefix that this database syncs with, as JSON. With `meta.graph_id`, it is the database's [place](rebuilding-and-recovery.md#the-place-of-a-graph). The step that joins, merges, switches to synced or moves writes it [AGENT CHOICE: remote-changed] |
| `repair_unread` | INTEGER 1: a repair met changes that wait for an update, so the user is asked for another one after it |
| `free_space` | INTEGER: the time in ms at which the user asked this device to remove downloaded files. A client sets it, and the engine deletes it at the end, or if it is more than a day from its clock (see [Removing downloaded files](blobs.md#removing-downloaded-files)) [AGENT CHOICE: request-to-remove] |
| `free_space_report` | TEXT: what the last such request did, as a JSON object: `files` and `bytes` are what was removed, `not_in_bucket` counts the files here that the listing lacks or has with another length, `kept` those that stay for another reason, `finished_ms` is the time of the end, and `error` is there if the listing failed. The client that asks deletes it in the same transaction [AGENT CHOICE: request-to-remove] |
| `missing_changes` | TEXT: the changes that the last complete listing showed as missing, without those that a segment from the bucket has brought since, as a JSON array of ranges `[first, last]` of `change.n`, ascending and not adjacent. Absent if there are none. `ge sync status` takes its numbers from it: this device holds those that aren't in state 0 |
| `missing_files` | TEXT: the hashes of the files that the `file missing` notice covers, as a JSON array of lowercase hex. The engine adds one when it sends a change whose file neither it nor the bucket has, or when a wanted file turns out to be missing in the bucket. It removes one once the bucket has it, which it checks at each complete listing. At each discovery, and before this device retires, it looks whether it holds one of them by now, and uploads it. The notice is made from it [AGENT CHOICE: missing-file-notice] |
| `missing_dismissed` | TEXT: the missing changes whose notice the user dismissed, in the same form. The client that dismisses the notice copies `missing_changes` here. After each complete listing, the engine takes out those that are no longer missing, and deletes the key when none is left [AGENT CHOICE: dismissing-loss-notices] |
| `last_error` | TEXT: one error per line, each readable and with its raw code |
| `failing_since_ms` | INTEGER: when `last_error` was first set. It stays while any error lasts, and is deleted when `last_error` is. It isn't set while the only errors are of `downloads`. [AGENT CHOICE: errors-of-downloads] After a pause or a mark, it is moved on by the time that this lasted. When the iOS app is opened again, it is moved on by the time that doesn't count of the one in which it wasn't open (see [Settings in the app](commands-and-configuration.md#settings-in-the-app)) [AGENT CHOICE: failures-of-a-closed-app] On a Mac, the engine moves it on by the time in which nothing was tried [AGENT CHOICE: failures-of-a-sleeping-mac] |
| `failing_until_ms` | INTEGER: while `failing_since_ms` is set, when the service of a Mac last began or ended a try, written at most once a minute. Whatever moves `failing_since_ms` on sets it to that moment, so that no time is left out twice. It is deleted with `failing_since_ms` [AGENT CHOICE: failures-of-a-sleeping-mac] |
| `last_error_kinds` | TEXT: one word for each line of `last_error` that says which kind of work failed, such as `discovery`, `upload`, `files` or `downloads`. It is written and deleted together with `last_error`. A line goes when work of its own kind succeeds, and a new failure of that kind replaces it. The line of a file stays until that file has been tried again. If the value is missing or doesn't fit the lines, they count as `discovery` |
| `upload_progress_ms` | INTEGER: when the engine last got a part of an upload or a page of a complete listing through, written at most every 30 seconds. A command that waits counts it as progress [AGENT CHOICE: files-beside-changes] |
| `clock_offset_ms` | INTEGER: this clock minus object storage's |
| `notices` | TEXT: see below |
| `rejoin_requested` | INTEGER: the time in ms at which a client that asked this device to rejoin last said that it waits [AGENT CHOICE: requests-expire] |
| `retiring` | TEXT: the id, in lowercase hex, of the device whose retired status the engine is writing, from right before the write until its outcome is known [AGENT CHOICE: requests-expire] |
| `joining_total` | INTEGER: the number of segments in the listing that a device reads the history from, when it joins or after a rebuild that gave up changes. It is written after each such listing. The rows of `segment` say how many are read. The engine deletes the key when the join ends, or that reading [AGENT CHOICE: joining-total] |
| `unusable_objects` | TEXT: the names of the objects that the last complete listing found and that can't be read or need an update, as a JSON object, at most 1,000 of each kind. The report before a graph leaves a bucket counts them, also if their notices were dismissed. Each complete listing replaces the key [AGENT CHOICE: look-before-leaving] |
| `unusable_files` | TEXT: the files that the `file unusable` notice covers, as a JSON object of why each can't be used, by its hash in lowercase hex. At most 100 are kept, since each failure reads them all. It outlives the notice, so that a dismissed one stays away: the error of a want doesn't, since a client that asks again clears it. A file goes when it is here, when nobody wants it any more, or when the bucket turns out to lack it and nothing of it is here [AGENT CHOICE: unusable-file-notice] |
| `key_id` | TEXT: the 16-byte key id of the graph's key, in lowercase hex, used to look up the graph's Keychain item (see Encryption) [AGENT CHOICE: local-key-lookup] |
| `first_sync_pending` | INTEGER 1: set by `ge sync add` until the engine creates `devices/v1/directory` or confirms it already created it, or until the graph is merged; forces the engine through the [first-sync check](encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged) after a crash [AGENT CHOICE: first-sync-pending] |

**Notices** are one-off diagnostics that `last_error` would lose at the next clean pass. There is one per line: `<kind>: <readable text with the raw code>`.

- The kinds are `changes missing`, `file missing`, `upgrade needed`, `invalid change`, `invalid segment`, `invalid device status`, `changes lost`, `upload blocked`, `retired`, `retirement lost`, `repair again`, `applied after update`, `key needed` and `file unusable`. Other chapters describe further notices without naming their kinds.
- The engine adds each notice once and keeps the latest 50.
- When it drops `upgrade needed` notices is in [The occasional format check](discovery-and-upload.md#the-occasional-format-check).

## The log

The log is the definitive copy of a graph's metadata, and the other tables are made from it, for reading (see Data model: The graph and its log).

The `change` table is this device's copy of the log, and there are no log files. A fact is stored twice locally: as a row of the tables, which are indexed for queries, and in its change.

**Every device keeps the full log,** iPhones and iPads included. It keeps every change it writes and every change it receives, from every device, and deletes none. It keeps invalid changes and those that wait too, with their bytes. So any device, and any copy of its directory, can bring back what the bucket loses.

## Modes

`meta.mode` says whether an engine syncs the graph (`synced`) or not (`local`). It belongs to the database, not to a command-line flag, so that every program agrees on it. Every write makes a change in both modes, and the writer posts the change notification in both, since another program may have the graph open. In synced mode, clients may also want blobs.

**Switching a local graph to synced** (`ge sync add`) sets `mode`, stores or reuses the graph's key in the Keychain, records `sync_state.key_id` [AGENT CHOICE: local-key-lookup], and sets `first_sync_pending = 1`. [AGENT CHOICE: first-sync-pending] It also gives the database a new device id [AGENT CHOICE: new-id-when-added], and forgets any earlier bucket, which sets `repair = 1` (see Rebuilding and recovery: Moving a graph). It commits in one short transaction, and the upload is background work. `ge sync add` refuses before any of this if the bucket already holds the graph (see Commands and configuration).

1. While `first_sync_pending` is set, the engine makes the [first-sync check](encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged), for two copies that are added at the same time, and for an `add` that couldn't look into the bucket. [AGENT CHOICE: first-sync-pending] If the graph is there already and isn't this device's own create, the engine stops with `graph-already-exists`, and `ge sync join --merge` is the way on.
2. The repair then sends whatever the bucket lacks, which is the whole log if the bucket is empty (see Rebuilding and recovery: The repair). [AGENT CHOICE: repair-details]

Nothing is rewritten: no tag changes, and every fact keeps the change that created it. The log may hold changes of other device ids, for example in a copy of a local graph. They are sent like the others.

Importing node files makes a new local graph. The whole import is the first change of its log (see Imports, types and migration). Nothing else re-adds a graph's worth of facts.
