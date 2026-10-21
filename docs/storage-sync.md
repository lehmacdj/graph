# SQLite storage and sync

This is the specification for the second storage backend of a graph: metadata in a SQLite triple store materialized from an operation log, blobs in a content-addressed store, and multi-device sync through S3-compatible object storage (Cloudflare R2 is the primary target). The node-file backend (a directory of `<nid>.json` and `<nid>.data` files) stays; this backend sits beside it and a one-way import moves a graph from node files into SQLite.

Both implementations follow this document: the Haskell CLI (`cli/`) and the Swift package shared by the iOS app and the macOS sync service (`Nodal/GraphKit/`). Anything here marked **permanent** is embedded in every operation or object and can only change by adding a new format version that old readers refuse.

## Scope

- Single user, several devices. No multi-user permissions, no sharing.
- All structure and metadata replicate to every device. Only blob payloads are partial: a device downloads a blob when it is needed, or on request for offline use (everything, or everything near a set of nodes).
- No embedded graph database and no off-the-shelf sync engine: none expose a change feed that fits, and the sync engines assume a canonical server database.
- No client-side encryption yet. Every object format and key layout is versioned so that encryption can be added as a new version without migrating old data.

## Data model

A graph is a set of nodes and a set of labeled edges `(source, label, sink)`, exactly as in the node-file backend. A node may have one data blob. Nodes are identified by the existing NIDs: 12 base62 characters, random, with the origin `000000000000` and the fixed system-node NIDs.

Each edge is stored once, as a triple. Incoming edges of a node come from an index on the sink, not from a second copy, so the damage that the node-file backend checks for (records of one edge that disagree) cannot exist here. Per-node records, if useful, are a view of the triples.

Schema validation (for example, that a node reached through `tags` has the expected shape) is eventual: violations are reported, never used to refuse a write that came from another device.

## Identifiers and clocks

**Device id** (permanent): 16 random bytes, generated once per device and stored in the database. The CLI and the sync service on one Mac share the device id of the database they both open; the iOS app has its own.

**Graph id** (permanent): 16 random bytes generated when the graph is created. It names the graph's prefix in object storage and guards against syncing a database with the wrong remote.

**Operation id** (permanent): `(device, seq)`, where `seq` is a per-device counter starting at 1 with no gaps. Because a device's operations are applied in `seq` order, what a device has applied from another is one integer, and the set of everything it has applied is a version vector `device → highest seq`.

**Hybrid logical clock** (permanent): every operation carries an HLC timestamp `(wall, counter)`, where `wall` is milliseconds since the Unix epoch (unsigned 64-bit) and `counter` is unsigned 32-bit. Timestamps compare by `(wall, counter, device)`, the device bytes compared lexicographically, which makes the order total.

The clock state `(wall, counter)` is stored in the database and advanced inside the same transaction that writes the operation, so the CLI and the service cannot hand out the same timestamp.

- **Local event**, with `now` the physical clock: if `now > wall` then `(now, 0)`, else `(wall, counter + 1)`. If the counter would overflow, use `(wall + 1, 0)` instead.
- **Receiving** a remote timestamp `(rw, rc)`: if `rw > now + maxDrift` the operation is deferred (below). Otherwise the new state is the largest of `(now, 0)`, `(wall, counter + 1)` and `(rw, rc + 1)`, with the same overflow rule.

This keeps the guarantee of a Lamport clock (an operation that could have seen another has a larger timestamp) while keeping timestamps within `maxDrift` of real time, so last-writer-wins agrees with the wall clock across devices that never talked.

**maxDrift** is 60 seconds. It is receiver policy, not part of any stored format, and can change without migrating anything.

Without a bound, one device with a clock set far in the future would pull every device's clock there for good, and the wall part of every timestamp stored from then on would mean nothing. The bound caps how far ahead of real time timestamps can be pulled. Its costs pull in opposite directions:

- A larger bound lets one fast device push every device's timestamps ahead by up to the bound, permanently recorded in the operations. While that lasts, last-writer-wins can pick the older of two edits to one node's data if the edits had not seen each other and were made within that skew; edits that saw each other are ordered correctly whatever the clocks say, and edges never use the clock.
- A smaller bound delays more operations: an operation stamped `d` ahead of the receiver's clock waits `d − maxDrift`. The delay grows smoothly with the skew rather than cutting off at the bound. The device wakes at the known time the operation becomes applicable, so this needs no polling, and later operations from the same device wait behind it.

The skew that counts is between two devices, so a receiver whose clock is slow defers operations from correct devices. A device whose clock ran fast keeps stamping ahead after its clock is corrected, because its clock never goes backwards: its later edits must stay ordered after its earlier ones. Its operations wait until real time reaches them. Apple devices with automatic time stay well under a second apart. Large skews come from clocks set by hand, VMs resuming, dead clock batteries, or timezone bugs that are whole hours off. All of those deserve a warning anyway. Because the distortion is shared and permanent while the delay affects only the misconfigured device, the bound is small. The service reports any skew it detects and the number of deferred operations; operations are deferred, never dropped.

Applying an operation that is too far ahead without advancing the local clock past `now + maxDrift` is not allowed. The next local edit could then get a smaller timestamp than the value it replaces, and the edit would appear to revert.

## Operations

An **operation** is one transaction: everything a single CLI command or app action changed. Applying operations atomically means a remote device never sees half a command.

### Encoding

Operations are CBOR (RFC 8949) using only: unsigned integers, byte strings, text strings, arrays, maps with unsigned-integer keys, and `null`. Encoders use the deterministic encoding of RFC 8949 section 4.2.1 (shortest form, definite lengths, map keys in ascending order) so both implementations produce identical bytes for the same operation; the shared test vectors in `docs/storage-sync-vectors/` pin this. Decoders accept only such encodings and reject anything else (indefinite lengths, arguments not in shortest form, unsorted or duplicate map keys, other types, invalid UTF-8, trailing bytes), so a disagreement between implementations shows up as an error rather than as two encodings of one operation.

An operation is a map:

| Key | Field | Type |
|---|---|---|
| 0 | format version, currently `1` | uint |
| 1 | device | bytes(16) |
| 2 | seq | uint |
| 3 | HLC wall | uint |
| 4 | HLC counter | uint |
| 5 | actions | array of action |

An action is a map whose key `0` is its kind:

| Kind | Action | Fields |
|---|---|---|
| 1 | add edge | 1: source (text), 2: label (text), 3: sink (text) |
| 2 | remove edge | 1: source, 2: label, 3: sink, 4: removed tags (array of tag) |
| 3 | add node | 1: node (text) |
| 4 | remove node | 1: node, 4: removed tags (array of tag) |
| 5 | set data | 1: node, 2: blob hash (bytes(32)) or `null` to remove the data, 3: size in bytes (uint, absent when the hash is null) |

A **tag** identifies one add action: `[device (bytes16), seq (uint), index (uint)]`, the index being the action's position in its operation's action array.

**Unknown data is preserved.** A device never re-encodes an operation it received: segments carry each operation's original bytes, and compaction copies them, so fields and action kinds added by newer versions survive passing through older devices. A reader ignores map keys it does not know when applying. An operation with an action kind the reader does not know, or any map key the reader does not know (in the operation or in an action), is kept locally and marked partially decoded: the known actions are applied, and the whole operation is applied again from its kept bytes after an upgrade (applying is idempotent). An operation with an unknown format version is not applied at all, since its keys may mean something else: the reader reads only its device (key 1) and seq (key 2) and keeps it in `deferred`, so the device's later operations wait behind it until an upgrade. **A device never compacts an operation it could not fully decode.**

**Evolving the format.** A new field may only add information that a reader can ignore without applying the action differently. A change to what an action does is a new action kind, never a new field on an existing kind. Together with keeping every operation that has an unknown key, this means a device that applied an operation before an upgrade either applied it correctly or still has it to apply again; it never needs the full history to catch up.

Ordered data (if a future feature needs a list order) needs a list CRDT; set union and last-writer-wins cannot express it, so it is out of scope for format version 1.

### Merge semantics

The state of a graph is a function of the set of operations, independent of the order they were applied in.

**Edges are an add-wins observed-remove set.** Each add-edge action creates a tag. An edge `(s, l, o)` exists while at least one of its tags is live. A remove-edge action lists the tags of that edge it observed and kills exactly those. A concurrent add on another device creates a tag the remover never saw, so the edge survives: when in doubt, keep the edge.

**Node existence** is the same: an add-node action creates a tag, a remove-node action kills the node tags it observed. A node exists if it is the origin, has a live node tag, or is an endpoint of a live edge. Deleting a node is one operation with a remove-edge action for every live incident edge, a remove-node action for its live node tags, and a set-data action with `null` if it had data. If another device concurrently adds an edge to the node, the node survives with that edge.

**Node data is a last-writer-wins register** per node, ordered by `(HLC of the operation, device, action index)`. A `null` hash means the node has no data.

**Removals before adds.** Operations from different devices may arrive in any order, so a remove may arrive before the add it kills. Every killed tag is recorded as a tombstone, and an add whose tag is tombstoned is not made live.

**Redundant operations are not written.** Inserting an edge that already has a live tag, or adding a node that already exists, writes nothing.

## Local database

One SQLite database per graph, in WAL mode, with `foreign_keys` off and `synchronous = NORMAL`. Every write transaction starts with `BEGIN IMMEDIATE` and every connection sets a busy timeout (5 seconds), so concurrent writers (the CLI and the service) wait instead of failing on lock upgrades. No transaction may stay open across user input or network I/O.

A SQLite graph is a directory, so it can be moved as one thing and given on the command line like a node-file graph:

```
<name>/
  graph.sqlite3        the database (plus -wal and -shm while open)
  blobs/<aa>/<hash>    content-addressed blobs; <hash> is 64 lowercase hex digits, <aa> its first two
```

A directory containing `graph.sqlite3` is a SQLite graph; any other directory is a node-file graph. The database must not live in iCloud Drive or on a network file system (WAL needs shared memory on a local disk).

### Schema (version 1, `PRAGMA user_version = 1`)

```sql
CREATE TABLE meta (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
-- graph_id (blob), device_id (blob), mode ('local' | 'synced'),
-- hlc_wall, hlc_counter, next_seq

CREATE TABLE op (                   -- operations in transit only (see below)
  device BLOB NOT NULL, seq INTEGER NOT NULL,
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
  bytes BLOB NOT NULL,              -- the original encoding, never re-encoded
  fully_decoded INTEGER NOT NULL,
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;

CREATE TABLE version_vector (
  device BLOB PRIMARY KEY, seq INTEGER NOT NULL) STRICT, WITHOUT ROWID;

CREATE TABLE edge (                 -- live add-edge tags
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

CREATE TABLE tombstone (
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;

CREATE TABLE data (                 -- last-writer-wins winners; hash NULL = no data
  n TEXT PRIMARY KEY, hash BLOB, size INTEGER,
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
  device BLOB NOT NULL, idx INTEGER NOT NULL) STRICT, WITHOUT ROWID;
CREATE INDEX data_hash ON data (hash);

CREATE TABLE deferred (             -- received but not yet applicable
  device BLOB NOT NULL, seq INTEGER NOT NULL, bytes BLOB NOT NULL,
  reason TEXT NOT NULL,
  PRIMARY KEY (device, seq)) STRICT, WITHOUT ROWID;

CREATE TABLE sync_state (key TEXT PRIMARY KEY, value ANY) STRICT, WITHOUT ROWID;
-- uploaded_seq, cut_seq, per-device listing cursors (cursor:<device hex>),
-- last_error, pin_all; owned by the sync engine
```

`blob_want` (see Processes on one device) is also part of schema version 1.

**The materialized tables are the local truth; operations are kept only in transit.** The `op` table holds the device's own operations until they are uploaded (the engine deletes them once `uploaded_seq` covers them) and received operations that were not fully decoded (until an upgrade applies them). Received operations that apply are applied and discarded; those that cannot apply yet wait in `deferred`. The permanent history is the log in object storage, so a fact is stored once locally, as a tag row that records which operation created it.

The edge and node tables hold live tags; the set of triples is `SELECT DISTINCT s, l, o FROM edge`. Indexes cover the three access orders: outgoing edges of a node, edges with a label to a sink (for example `tags/foo`), and incoming edges of a node.

A binary refuses to open a database whose `user_version` is newer than it knows. Only the binary that creates or migrates a database changes its schema.

### Modes

`meta.mode` says whether the graph is synced. It belongs to the database, not to a command-line flag, so that a CLI cannot write changes that the service would never upload.

- **local**: single-device. Commands update the edge, node and data tables directly and write no `op` rows. Tags are still allocated from `next_seq` with the database's device id, so the tables have one meaning in both modes.
- **synced**: every write transaction also appends one `op` row with the operation's encoding, advances the clock and `next_seq`, and updates `version_vector` for the own device. After the transaction commits the writer posts the Darwin notification `io.github.lehmacdj.graph.changed` (`notify_post`) so the service learns of it without polling; the service also scans on startup.

Switching a local graph to synced writes one operation that re-adds every live edge, node and data value under new tags and removes the local tags, in a single transaction; afterwards every fact in the database is backed by an operation. The local tags are deleted, not tombstoned and not listed in the operation (no other device ever saw them), the local tombstones are dropped, and `next_seq` restarts at 1: the switching operation is seq 1, so other devices see the device's operations from 1 without a gap.

### Applying an operation

In one transaction: check the format version and that `seq` is exactly one more than the version vector's entry for its device (otherwise store it in `deferred`); check the HLC against `maxDrift` (otherwise defer it); if it was not fully decoded, keep it in `op`; apply each known action:

- add edge or add node: insert the tag unless it is tombstoned;
- remove edge or remove node: delete each listed tag from `edge`/`node` and insert it into `tombstone`;
- set data: replace the `data` row for the node if the new `(hlc, device, idx)` is larger;

then advance the version vector and the clock (receive rule). After applying, retry deferred operations that may now apply.

An operation that is not valid (malformed CBOR, or a known field with the wrong type) is refused, not deferred: the engine records the error and does not move its listing cursor past that segment, so the device's operations stop there until the writer is fixed.

Rebuilding: the materialized tables are a function of the operations in object storage plus the own operations not yet uploaded. To rebuild (after a bug damaged the tables, or an upgrade that changes how existing actions apply) the engine empties the materialized tables, the version vector and the listing cursors in one transaction, keeping the `op` rows, then downloads and applies every segment as a new device would, and finally applies the kept `op` rows. Rebuilding needs the network. After an upgrade, applying the kept partially decoded operations is enough.

The complete history of operations exists only in object storage; every device holds the complete current state. If the remote is lost, a device re-seeds a new prefix (or bucket) from its state the way a local graph is switched to synced: one operation that re-adds every live fact under new tags, uploaded under a new graph id. Other devices are then pointed at the new remote and start from it, keeping nothing of their old state except operations they had not uploaded, which are re-issued as new operations. History before the re-seed is lost; current data is not.

## Blobs

A blob's name is the BLAKE3 hash (32 bytes) of its content. It is written to `blobs/<aa>/<hash>` through a temporary file in `blobs/` and a rename, so a blob file is either absent or complete; a reader may verify the hash. A set-data action refers to a blob by hash, so the same content stored on two nodes is one blob.

In synced mode a blob referenced by an operation must be uploaded before the segment containing that operation, so a device that sees an operation can always fetch its blobs.

A blob the local device does not have is a normal state on a synced device: reading the node's data asks the sync engine for it (see Processes on one device). The app shows it as available remotely until it arrives.

Garbage collection of blobs no longer referenced by any `data` row is not part of version 1; a later version will add it together with compaction, since an old operation may still refer to a blob.

## Object storage

Everything for a graph lives under a prefix chosen in the sync configuration, `<prefix>/<graph id hex>/`:

```
ops/v1/<device hex>/<seq start>-<seq end>-<content hash>.seg
blobs/v1/<blob hash hex>
```

Sequence numbers in keys are zero-padded to 20 digits so keys sort in sequence order; `<content hash>` is the first 16 bytes (32 hex digits) of the BLAKE3 hash of the segment, so a retried upload writes the same key with the same content. Object keys are immutable: an object is written once and never rewritten in place. The `v1` path component is the object format version; encrypted objects will use a new version.

A **segment** is a CBOR array `[ 1 (format version), graph id (bytes16), device (bytes16), seq start, seq end, [ op bytes ... ] ]`, where each operation is embedded as a CBOR byte string holding its original encoding. A blob object holds the raw content.

### Discovery

There is no manifest on the hot path. A device lists `ops/v1/` with delimiter `/` to find devices, then for each device lists `ops/v1/<device>/` with `start-after` set to the last key it has loaded (kept in `sync_state`). Segments may overlap after compaction; operations at or below the version vector are skipped.

Remote changes have no push channel, so discovery lists on these occasions: when the app comes to the foreground or the service starts, after the device uploads, and periodically while the app is in the foreground or the service runs (every 30 seconds on macOS while the graph was recently changed anywhere, backing off to 5 minutes when idle: after a discovery the interval is 30 seconds if the graph changed here or remotely since the previous discovery, and otherwise doubles, up to 5 minutes). At R2 prices a 30-second listing per device costs well inside the free allowance.

### Upload

Operations commit locally at once; only uploads are batched. The sync engine cuts a segment from the own operations above `uploaded_seq` when any of these holds: no new operation for 3 seconds, the oldest unuploaded operation is 45 seconds old, the pending operations exceed 4 MiB, or the app goes to the background or the service is asked to stop. The cut is recorded (`cut_seq`), and the operations up to it are uploaded as segments of at most 4 MiB each (a larger single operation is a segment of its own), split greedily from `uploaded_seq`, so a retry writes the same keys with the same content. For each segment it first uploads every referenced blob that is missing remotely (checking with HEAD), then the segment, then records `uploaded_seq` and deletes the uploaded operations from `op`. While offline, segments keep being cut and queue up for upload.

### Compaction (not in version 1 of the implementation)

Compaction will be tiered: a device merges a run of small segments into one larger segment, uploads it, and deletes only the segments whose content it loaded into the merged one. Since a deleted segment's operations are in the new one, devices can compact concurrently without coordination. A device never compacts an operation it could not fully decode. Snapshots (a materialized state plus a version vector, to let a new device start without replaying everything) come with compaction.

## Processes on one device

**The database is the only channel between processes.** Everything one process tells another is a row in the database: edits are `op` rows (or direct table writes in local mode), wanted blobs are `blob_want` rows, and the engine's progress shows as state (`uploaded_seq`, blob files, errors recorded on wants). There is no other message format and no socket or XPC interface. The one signal besides the database is the Darwin notification `io.github.lehmacdj.graph.changed`, which means only "the database changed, look again": any process posts it after committing something another process may care about, and it carries no data. A process that receives it compares `PRAGMA data_version` (which changes only when another connection commits) and rereads what it watches. The notification only saves waiting; nothing is lost if one is missed, because the state it announces is in the database, and every process reads the database when it starts. The engine lock below is not a channel either: it only answers whether an engine is running, and is a lock file rather than a row because the kernel releases it when the engine crashes.

Each device has one copy of each graph's database, and every program on the device opens that copy: on a Mac the CLI, the sync service and the app (the iPad build running on the Mac) all use the same graph directory.

**One sync engine per database.** The process holding an exclusive `flock` on `<graph>/sync.lock` runs the sync engine (upload, download, blob fetches). Every other process that opens the graph is a client: it reads and writes the database directly, posts the change notification, and asks the engine for blobs. Two engines on one database would share a device id and race over `uploaded_seq`, so the lock is what makes the engine unique. A process that cannot take the lock does not wait for it, except the service, which waits so that it takes over when another engine exits.

| Process | Role |
|---|---|
| `graph-syncd` (macOS) | engine; waits for the lock |
| Nodal on iOS/iPadOS | engine, embedded, while the app runs |
| Nodal on a Mac (Mac Catalyst build) | client only; it never runs an engine, and it reports when the service is not running |
| CLI | client only; it has no credentials |

The app on a Mac gets access to the graph directory the way it gets a folder today: the user picks it once and the app keeps a security-scoped bookmark.

**Installing the service.** The service comes with the app, and can also be installed without it:

- The Mac Catalyst build of Nodal embeds `graph-syncd` and its LaunchAgent plist (`Contents/Library/LaunchAgents/io.github.lehmacdj.graph-syncd.plist`) and registers it on launch with `SMAppService.agent(plistName:)`; macOS asks the user to allow it under Login Items. `SMAppService` is available on macOS and Mac Catalyst but not on iOS, which is why the Mac build is Catalyst rather than the iPad build running on the Mac. The iOS build does not contain the agent.
- Standalone, `graph-syncd install` writes `~/Library/LaunchAgents/io.github.lehmacdj.graph-syncd.plist` pointing at its own executable and loads it with `launchctl bootstrap gui/<uid>`; `graph-syncd uninstall` reverses it.
- Both use the launchd label `io.github.lehmacdj.graph-syncd`. The app does not register its embedded agent when the standalone plist exists; the engine lock keeps two running copies from both syncing one database regardless.

The app, the embedded agent and the standalone agent are signed by the same team and share the R2 credentials through one Keychain access group. On iOS the graph directory is in the app's own Application Support, never in iCloud Drive.

**Is the engine running?** A client tests the lock without blocking. If it can take the lock, no engine is running: it releases the lock at once, and a CLI in synced mode warns that its changes are not being uploaded and how many are pending (own operations above `uploaded_seq`). This check reads state that exists only while the engine runs, so it needs no heartbeat.

**The engine reconciles state; it does not answer requests.** It keeps two facts true: every own operation is uploaded (`uploaded_seq` reaches `next_seq − 1`), and every wanted blob is in `blobs/`. Whenever it wakes (on start, on the change notification, on its own timers) it closes whatever gap it finds. Clients only change state: writing an operation and wanting a blob are the same move, a commit followed by the change notification, and a client that cares about the result watches the database until the state it wants holds.

The blobs a device wants are rows of `blob_want`:

```sql
CREATE TABLE blob_want (
  hash BLOB PRIMARY KEY, wanted_at INTEGER NOT NULL,
  pinned INTEGER NOT NULL,          -- kept downloaded for offline use
  error TEXT,                       -- last failure, readable with the raw code
  attempts INTEGER NOT NULL) STRICT, WITHOUT ROWID;
```

A client reading data it does not have inserts an unpinned want, posts the notification, and waits up to 30 seconds, after each change notification checking whether the blob file exists or the want records an error (the CLI registers with `notify_register_file_descriptor`, so it can wait in GHC's IO manager). The engine removes an unpinned want once its blob is stored. If no engine is running the client fails at once ("can't download the data: the sync service isn't running"); a timeout or a recorded error fails with a readable message that keeps the underlying error. Keeping blobs downloaded for offline use (all of them, or those near a set of nodes) is the same table: the device pins wants for those blobs, and the engine adds pinned wants for blobs that later arrive under the same rule (the rule "all" is `sync_state.pin_all`).

**Uploading after the iOS app leaves the foreground.** iOS runs the embedded engine only while the app runs. On going to the background the engine cuts a segment and finishes uploading inside a `beginBackgroundTask` extension of runtime, and a `BGAppRefreshTask` lets it upload anything still pending and look for remote changes later.

## Sync configuration

The sync service keeps its configuration outside the graph: a list of graph directories, each with an endpoint URL, bucket, region (`auto` for R2) and prefix. Credentials (access key id and secret) are in the Keychain. Only engines need credentials. The CLI and the app on a Mac never run an engine, so they need none: in synced mode they write the database and blobs, notify the service, and request blobs from it.

## Command-line behavior

- `ge <dir>` opens a SQLite graph when `<dir>/graph.sqlite3` exists.
- Creating and importing: `ge --new --sqlite <dir>` creates an empty SQLite graph in local mode; `ge --import-node-files <src.g> <dir>` creates a SQLite graph containing the node-file graph `<src.g>` (its edges, nodes and data).
- Each command is one transaction (the scope the CLI already uses for one command) and, in synced mode, one operation.
- `fsck` and `fix` concern damage between node files, which cannot occur in a SQLite graph; on a SQLite graph they say so.

## Implementation plan

1. This specification and the shared test vectors.
2. CLI: SQLite interpreter of `GraphMetadataEditing` and `GraphDataEditing` in local mode, backend selection, import from node files.
3. CLI: synced mode (operation encoding, clock, op log, notification).
4. Swift package `GraphKit`: BLAKE3, CBOR, store (schema, apply, materialize), object-storage client (SigV4) with an in-memory fake, sync engine, tests against the same vectors and against databases written by the CLI.
5. `graph-syncd`: macOS launchd agent target in `Nodal.xcodeproj` using `GraphKit`, with `install`/`uninstall`; then the Mac Catalyst destination for Nodal, embedding the agent and registering it with `SMAppService`.
6. Nodal: a `GraphRepository` on the SQLite store with the embedded sync engine, including `insertEdge`, `deleteEdge` and `deleteNode`.
