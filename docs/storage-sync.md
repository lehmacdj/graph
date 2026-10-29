# SQLite storage and sync

This is the specification for the second storage backend of a graph: metadata in a SQLite triple store materialized from an operation log, blobs in a content-addressed store, and multi-device sync through S3-compatible object storage (Cloudflare R2 is the primary target). The node-file backend (a directory of `<nid>.json` and `<nid>.data` files) stays; this backend sits beside it and a one-way import moves a graph from node files into SQLite.

Both implementations follow this document: the Haskell CLI (`cli/`) and the Swift package shared by the iOS app and the macOS sync service (`Nodal/GraphKit/`). Anything here marked **permanent** is embedded in every operation or object and can only change by adding a new format version, which old readers keep but do not apply until they are upgraded.

**Decided, not yet in this text or the code.** This document describes what both implementations do today. The format is not frozen, and these changes are decided ([storage-sync-decisions.md](storage-sync-decisions.md)) and will be built together, after which this document is rewritten:

- labels are normalized to NFC when written, and compared exactly after that (decision 1.2);
- node data becomes a multi-value register: a set-data lists the data versions it replaces, and concurrent edits are all kept and shown, never resolved by last-writer-wins (batch 2);
- seed operations carry original creation times (batch 4);
- everything stored in object storage is encrypted and authenticated in version 1, using only CryptoKit's primitives (the encryption section; this replaces "encryption as a later version").

Still being designed, and expected to change this text: labels as nodes, atomic groups for changes larger than one operation, and batch 3 (rename, move, merge).

## Scope

- Single user, several devices. No multi-user permissions, no sharing.
- All structure and metadata replicate to every device. Only blob payloads are partial: a device downloads a blob when it is needed, or on request for offline use (everything, or everything near a set of nodes).
- No embedded graph database and no off-the-shelf sync engine: none expose a change feed that fits, and the sync engines assume a canonical server database.
- No client-side encryption yet in this text; it is decided for version 1 (see above). Every object format and key layout is versioned.

## Data model

A graph is a set of nodes and a set of labeled edges `(source, label, sink)`, exactly as in the node-file backend. A node may have one data blob. Nodes are identified by the existing NIDs: 12 base62 characters, random, with the origin `000000000000` and the fixed system-node NIDs. Every node field in an operation (source, sink, node) must be a NID; an operation with any other text there is invalid.

**Text is compared exactly.** Labels are any Unicode text except U+0000, and they and NIDs are compared as sequences of code points (equivalently, as UTF-8 bytes), never normalized: `café` written with a combining accent and `café` written precomposed are two different labels. Implementations must not use comparisons that apply canonical equivalence (Swift's `String ==` and `Hashable` do; compare `unicodeScalars` or `utf8` instead) and must bind text to SQLite with its explicit byte length. (Decided, not built: labels are normalized to NFC when written; see the note at the top.)

Each edge is stored once, as a triple. Incoming edges of a node come from an index on the sink, not from a second copy, so the damage that the node-file backend checks for (records of one edge that disagree) cannot exist here. Per-node records, if useful, are a view of the triples.

Schema validation (for example, that a node reached through `tags` has the expected shape) is eventual: violations are reported, never used to refuse a write that came from another device.

## Identifiers and clocks

**Device id** (permanent): 16 random bytes, generated once per database copy and stored in the database. The CLI and the sync service on one Mac share the device id of the database they both open; the iOS app has its own. A device id identifies one sequence of operations, so no two databases may ever write under the same device id; see "Copies of a database" below.

**Graph id** (permanent): 16 random bytes generated when the graph is created. It names the graph's prefix in object storage and guards against syncing a database with the wrong remote.

**Operation id** (permanent): `(device, seq)`, where `seq` is a per-device counter starting at 1 with no gaps. Because a device's operations are applied in `seq` order, what a device has applied from another is one integer, and the set of everything it has applied is a version vector `device → highest seq`.

**Integers** (permanent): every unsigned integer in format version 1 (seq, wall time, sizes, action indexes, segment ranges) is below 2^63, so that it fits SQLite's signed 64-bit `INTEGER` exactly; an operation or segment with a larger value is invalid. The HLC counter is below 2^32.

**Hybrid logical clock** (permanent): every operation carries an HLC timestamp `(wall, counter)`, where `wall` is milliseconds since the Unix epoch and `counter` is a 32-bit unsigned integer. Timestamps compare by `(wall, counter, device)`, the device bytes compared lexicographically, which makes the order total.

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

Skew spreads: a correct device that applied an operation from a fast device stamps its own next operations at the fast device's time, so receivers whose clocks are slower defer those too until real time catches up. One bad clock thus delays every edit that causally followed it, by at most the bound once the bad device's own operations are being deferred.

To make skew visible, the engine records the offset between its clock and the `Date` header of object-storage responses (`sync_state.clock_offset_ms`). The engine and the CLI warn when the offset exceeds half of `maxDrift`. The offset is only reported, never used to stamp or to judge operations.

## Operations

An **operation** is one transaction: everything a single CLI command or app action changed. Applying operations atomically means a remote device never sees half a command.

### Encoding

Operations are CBOR (RFC 8949) using only: unsigned integers, byte strings, text strings, arrays, maps with unsigned-integer keys, and `null`. Encoders use the deterministic encoding of RFC 8949 section 4.2.1 (shortest form, definite lengths, map keys in ascending order) so both implementations produce identical bytes for the same operation; the shared test vectors in `docs/storage-sync-vectors/` pin this. Decoding has two phases, so that a future version can use types that version 1 does not:

1. **Well-formed CBOR.** The bytes must be one deterministically encoded CBOR item (RFC 8949 section 4.2.1: definite lengths, shortest-form arguments, map keys sorted and unique, valid UTF-8, no trailing bytes), nested at most 16 levels deep, of any CBOR type. Depth counts arrays, maps and tags (map keys and values, array elements and tagged items are one level inside their container; scalars add no level), so 16 nested arrays around an integer are allowed and 17 nested arrays are not; an operation itself nests five levels. Whether a float has a shorter form is decided without converting a NaN, since hardware conversion quiets a signalling NaN: a NaN has a shorter form when the mantissa bits the shorter width drops are all zero (29 bits from float64 to float32, 13 from float32 to float16), keeping its sign and the remaining payload bits; any other float has one when it converts to the shorter width and back to the same value. Bytes that fail this are invalid.
2. **Version 1.** Keys 0, 1 and 2 are **permanent**: in every format version, an operation is a map whose key 0 is its format version (uint), key 1 its device (bytes(16)) and key 2 its seq (uint). A reader reads those three first; an operation with an unknown version is deferred (below). In every version the seq is in 1 ..< 2^63, since it is stored in SQLite; an operation whose keys 0, 1 and 2 cannot be read this way has no identity, and the segment holding it is invalid. For version 1, every known field must have the type in the tables below (action kinds are uints below 2^63 too), or the operation is invalid. Values under unknown keys may have any type, and a map key that is not an unsigned integer, in the operation or in an action, is a key the reader does not know.

Encoders produce only version-1 types and the deterministic encoding, so a disagreement between implementations shows up as an error rather than as two encodings of one operation.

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

A **tag** identifies one add action: `[device (bytes16), seq (uint), index (uint)]`, the index being the action's position in its operation's action array. A list of removed tags is sorted ascending by (device bytes, seq, index) with no duplicates; a list that is not is invalid.

Actions apply in array order, so an operation may remove a tag that an earlier action of the same operation added. An operation is at most 64 MiB encoded; the writes that re-add a whole graph, which may need more, are split (see Seed operations).

**Invalid operations.** Validity depends only on an operation's bytes, so every conforming reader agrees on it. A reader applies an invalid operation as if it had no actions: the version vector advances past it (its timestamp is not checked against `maxDrift` and does not move the clock, since it cannot be trusted) and the reader records the error for display in `sync_state.last_error`. This keeps one bad writer from stopping every device forever, since uploaded bytes can never be corrected. To keep bad operations from being uploaded at all, the engine decodes and validates every own operation before uploading it, including those written by the CLI; an invalid own operation is not uploaded, the engine records the error, and uploads stop until it is fixed (no other device has seen it, so its writer may still replace it under the same seq).

**Unknown data is preserved.** A device never re-encodes an operation it received: segments carry each operation's original bytes, and compaction copies them, so fields and action kinds added by newer versions survive passing through older devices. A reader ignores map keys it does not know when applying. An operation with an action kind the reader does not know, or any map key the reader does not know (in the operation or in an action), is kept locally and marked partially decoded: the known actions are applied, and the whole operation is applied again from its kept bytes after an upgrade (see Applying an operation). An operation with an unknown format version is not applied at all, since its keys may mean something else: the reader reads only its device (key 1) and seq (key 2) and keeps it in `deferred`, so the device's later operations wait behind it until an upgrade; this is deliberate, since later operations may depend on it. **A device never compacts an operation it could not fully decode.**

**Evolving the format.** A new field may only add information that a reader can ignore without applying the action differently. A change to what an action does is a new action kind, never a new field on an existing kind. Together with keeping every operation that has an unknown key, this means a device that applied an operation before an upgrade either applied it correctly or still has it to apply again; it never needs the full history to catch up.

Ordered data (if a future feature needs a list order) needs a list CRDT; set union and last-writer-wins cannot express it, so it is out of scope for format version 1.

### Merge semantics

The state of a graph is a function of the set of operations, independent of the order they were applied in.

**Edges are an add-wins observed-remove set.** Each add-edge action creates a tag. An edge `(s, l, o)` exists while at least one of its tags is live. A remove-edge action lists the tags of that edge it observed and kills exactly those. A concurrent add on another device creates a tag the remover never saw, so the edge survives: when in doubt, keep the edge.

**Node existence** is the same: an add-node action creates a tag, a remove-node action kills the node tags it observed. A node exists if it is the origin, has a live node tag, is an endpoint of a live edge, or has data (a non-null data value). Writers keep nodes the way node files do, which the CLI's effect API relies on: inserting an edge writes an add-node action for each endpoint that does not exist yet, so the endpoints stay when the edge is later removed; touching a node or setting data on a node that does not exist writes an add-node action.

Deleting a node is one operation with a remove-edge action for every live incident edge, a remove-node action for its live node tags, and a set-data action with `null` if it had data. If another device concurrently adds an edge to the node, the node survives with that edge. If another device concurrently sets its data, the node survives with that data exactly when that set-data wins last-writer-wins against the delete's `null`.

The fixed system nodes are ordinary nodes: the CLI creates any that are missing when it creates or opens a graph (writing an operation in synced mode), so deleting one from the app is repaired the next time the CLI opens the graph.

**Node data is a last-writer-wins register** per node, ordered by `(HLC of the operation, device, action index)`. A `null` hash means the node has no data. (Decided, not built: a multi-value register that keeps concurrent edits; see the note at the top.)

**Removals before adds.** Operations from different devices may arrive in any order, so a remove may arrive before the add it kills. Every killed tag is recorded as a tombstone, and an add whose tag is tombstoned is not made live. A removal kills each listed tag wherever it is (edge or node table). Tombstones are never pruned in format version 1.

Every action's effect is idempotent and independent of the order in which operations are applied, including relative to operations that causally follow it; this is what makes re-applying kept operations after an upgrade safe.

**Explicit adds always add.** An add the user asks for (inserting an edge, adding a node) writes an add action with a fresh tag even when the fact already has a live tag, so that it survives a concurrent removal that did not see it: add-wins covers every add the user makes, not only adds of facts new to the device. Writes that only make sure a fact exists write nothing when it already exists: the system nodes and edges the CLI creates when opening a graph, and the add-node actions for the endpoints of an inserted edge or for a node whose data is set.

**Commands change only what changes.** A command that rearranges facts (merging nodes, renaming, moving, deduplicating) writes removals and adds only for the facts that end up different; it never removes and re-adds a fact that stays, and never sets a node's data to the value it already has. A re-add under a new tag and a new timestamp would undo concurrent edits of that fact on other devices: a concurrent removal of the edge, or a concurrent change of the data.

## Local database

One SQLite database per graph, in WAL mode, with `foreign_keys` off and `synchronous = NORMAL`. Every write transaction starts with `BEGIN IMMEDIATE`, a transaction that only reads starts with a deferred `BEGIN`, and every connection sets a busy timeout (5 seconds), so concurrent writers (the CLI and the service) wait instead of failing on lock upgrades. No transaction may stay open across user input, network I/O, writing output that may block (a pipe whose reader is slow) or waiting for a blob: a command collects what it prints and writes it after its transaction ends, fetches URLs and asks questions before it; a command that needs a blob it does not have, or that edits data in an editor, does that before its write transaction (or rolls back, fetches or edits, and runs again) and then commits in one short transaction. Long transactions (applying a large segment, switching to synced, re-seeding) are split so that no single transaction holds the write lock for more than about a second, except the switch and re-seed, which are one transaction by definition.

**Durability before upload.** With `synchronous = NORMAL` a committed transaction can roll back after a power loss or kernel panic. That is harmless for an operation no other device has seen, and fatal for one that was uploaded: the device would reuse its seq for a different operation, and devices that had the first one would skip the second. So the engine records each cut (`cut_seq`) in a transaction committed with `synchronous = FULL` and `fullfsync = 1` (on Apple platforms plain `fsync` does not reach stable storage), which makes that commit and every earlier one durable before any of their operations is uploaded. Recording `uploaded_seq` and deleting the uploaded operations from `op` is one transaction.

**Every write transaction checks the database first.** After `BEGIN IMMEDIATE`, a writer reads `user_version`, `meta.mode` and `meta.maintenance` and refuses to write (with a readable message) if the version is newer than it knows or maintenance is in progress. Checking only when opening is not enough, since another process may migrate or start a rebuild while a client is open.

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
-- hlc_wall, hlc_counter, next_seq (integers),
-- maintenance (NULL | 'rebuilding' | 'migrating' | 'new-identity'),
-- copy_marker (blob; see Copies of a database),
-- pin_all (INTEGER 0/1: keep every blob downloaded for offline use; a
--   setting of this device, which clients write)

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
-- owned by the sync engine; clients only read it:
-- uploaded_seq, cut_seq (INTEGER; 0 when nothing yet),
-- uploaded_key (TEXT: the key of the segment the engine uploaded that ends
--   at uploaded_seq, recorded with it; it names the device id of its time,
--   so after a new identity it matches no key of the new one),
-- last_error (TEXT, readable with the raw code),
-- clock_offset_ms (INTEGER: this clock minus object storage's),
-- invalid_ops (INTEGER count),
-- notices (TEXT: one-off diagnostics that last_error would lose at the
--   next clean pass, one per line, "<kind>: <readable text with the raw
--   code>"; kinds: copy detected, data lost before upload, upgrade needed,
--   join conflict, join incomplete, invalid operation, invalid segment,
--   upload blocked;
--   the engine adds each once, keeps the latest 50, drops upgrade notices
--   when its format check finds no newer format and it skipped no segment
--   of an unknown format version, and a user dismissing them deletes the
--   key, a client write),
-- join_saved_state (BLOB, while joining a re-seeded remote),
-- join_uploading_blobs (INTEGER 1, from a join's merge until the engine
--   has uploaded the blobs the re-seeded remote lacks)
```

`blob_want` (see Processes on one device) is also part of schema version 1.

**The materialized tables are the local truth; operations are kept only in transit.** The `op` table holds the device's own operations until they are uploaded (the engine deletes them once `uploaded_seq` covers them) and received operations that were not fully decoded (until an upgrade applies them). Received operations that apply are applied and discarded; those that cannot apply yet wait in `deferred`. The permanent history is the log in object storage, so a fact is stored once locally, as a tag row that records which operation created it.

The edge and node tables hold live tags; the set of triples is `SELECT DISTINCT s, l, o FROM edge`. Indexes cover the three access orders: outgoing edges of a node, edges with a label to a sink (for example `tags/foo`), and incoming edges of a node.

A binary refuses to open a database whose `user_version` is newer than it knows. Only the binary that creates or migrates a database changes its schema.

### Copies of a database

Restoring a backup (iOS backs up Application Support; Time Machine), migrating to a new phone, or copying a graph directory produces a second database with the same device id. Both copies would then write different operations under the same `(device, seq)`, and every other device would keep whichever it saw first, diverging for good. So a database detects that it is a copy and takes a fresh device id before writing.

**Copy marker.** `meta.copy_marker` holds an identifier of the machine (macOS, including the Mac Catalyst build of the app, so that every program on a Mac computes the same marker: `gethostuuid()`; iOS: the value of a Keychain item with `kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly`, created on first use, which backups and migration do not carry) together with the inode number of `graph.sqlite3`, encoded as a 24-byte blob: the 16-byte machine identifier (all zeros if it cannot be read) followed by the inode as an 8-byte big-endian unsigned integer. On iOS the machine identifier is the Keychain item's 16 random bytes; if the Keychain cannot be read (before the first unlock), opening fails rather than taking a new identity for nothing. Every process compares it with the current values when it opens the database, before any write, except while `maintenance` is set: then the check waits until maintenance is clear, so that a copy taken during a rebuild or join is not given a version vector entry that would skip operations the rebuild has yet to download. A database with no recorded marker (made before markers existed) records the current one. A mismatch means the database was copied, restored or moved; a move to another volume is a false alarm whose only cost is a new device id.

**Taking a new identity**, in one transaction with `maintenance = 'new-identity'`:

- generate a fresh device id and record the new copy marker;
- the own operations above `uploaded_seq` that are in `op` have not been uploaded from this copy: re-number them by position, in seq order, as seq 1, 2, … under the new device id (their old seqs need not be contiguous, nor start at `uploaded_seq + 1`); rewrite every reference to a tag one of them created (in their own encodings and in the `edge`, `node` and `tombstone` tables) to the new identity, and no other tag, since tags of the old device id that these operations did not create belong to operations other devices may have; and rewrite the device of the `data` rows they set (a `data` row identifies its operation by the operation's timestamp, which is unique per device). Re-encoding is allowed here because no other device has seen these bytes. The new device id's version vector entry is the number of re-numbered operations, and `next_seq` follows it;
- set the version vector entry of the old device id to `uploaded_seq`, so the engine downloads whatever the other copy uploaded after that under the old id;
- set `sync_state.uploaded_seq` and `cut_seq` to 0 where they are recorded: they counted the old device id's operations, and none of the new one's are uploaded (besides deleting `notices` when the user dismisses them, this is the only write to `sync_state` that a client makes);
- clear `maintenance`.

A local graph has no operations: it only takes the fresh device id and the new marker, and keeps its tags (switching to synced replaces them). It still needs the new id, or two copies switched to synced would write seq 1 under the same device id.

**The engine double-checks against the remote.** When it starts, before its first discovery and its first upload, whether or not anything is pending, the engine lists its own device's segments ending at or above `uploaded_seq`; discovery and upload wait until this check has succeeded once. If a segment there holds exactly the local operations (a crash between uploading and recording `uploaded_seq`), it advances `uploaded_seq`. If it holds different bytes, or operations this database does not have, the database is a copy the marker missed: the engine takes a new identity as above before downloading or uploading anything. If the remote's highest own seq is below `uploaded_seq`, the remote has lost data or is the wrong one: the engine stops syncing and reports it, since uploading would leave a gap no device can fill (re-seeding, `ge sync reseed`, is the recovery). A segment there of a format version the engine does not know was written by a newer program holding this device id: a copy, or this database itself before a crash (between uploading and recording `uploaded_seq`) and a downgrade. The engine takes a new identity, which is right for a copy and costs this database only a new device id and its unrecorded operations arriving twice (under each id, adding and removing the same facts); stopping until an upgrade would hold back every edit of the device meanwhile. Any other object there that fails the segment checks (see Object storage) cannot be one of this device's uploads, since keys are content-hashed: the engine skips it, adds an `invalid segment` notice, and judges the copy, and whether the remote is behind, by the valid segments alone, so that junk does not hide a remote that lost the device's segments: when no valid segment is above `uploaded_seq`, the remote is behind unless it holds a valid segment ending at `uploaded_seq`. The segment under `sync_state.uploaded_key` is that: keys are content-hashed and objects immutable, so the object under the key the engine uploaded is that upload, and it is not fetched (so a normal start fetches no segment). Any other key ending at `uploaded_seq` the engine fetches to check, since junk may sit under such a key.

### Modes

`meta.mode` says whether the graph is synced. It belongs to the database, not to a command-line flag, so that a CLI cannot write changes that the service would never upload.

- **local**: single-device. Commands update the edge, node and data tables directly and write no `op` rows. Tags are still allocated from `next_seq` with the database's device id, so the tables have one meaning in both modes.
- **synced**: every write transaction also appends one `op` row with the operation's encoding, advances the clock and `next_seq`, and sets the own device's `version_vector` entry to the new seq if it was the seq before (it always is outside maintenance; the check keeps a write from ever hiding the own operations a rebuild has yet to download). After the transaction commits the writer posts the Darwin notification `io.github.lehmacdj.graph.changed` (`notify_post`) so the service learns of it without polling; the service also scans on startup.

Switching a local graph to synced writes seed operations (below) that re-add every live edge, node and data value under new tags and remove the local tags, in a single transaction; afterwards every fact in the database is backed by an operation. The local tags are deleted, not tombstoned and not listed in any operation (no other device ever saw them), the local tombstones are dropped, and `next_seq` restarts at 1: the switching operations are seq 1 onwards, so other devices see the device's operations from 1 without a gap.

**Seed operations.** Three writes re-add a whole graph's worth of facts, as many as the graph has: switching to synced, re-seeding a lost remote, and the re-adds of joining a re-seeded remote. One operation could exceed the 64 MiB limit, which no engine would upload. So such a write is a run of consecutive operations of the device (seq `n`, `n + 1`, …), all written in its one local transaction: its actions, in the order the write produces them, are cut greedily into operations, each operation taking the next actions as long as its encoding stays within 4 MiB (4,194,304 bytes; the target size of a segment). An action that does not fit in an empty operation by that measure goes in an operation of its own, which is valid up to the 64 MiB limit. Each operation of the run is a local event of the clock (the clock advances between them), and tags refer to the operation that holds the action. Nothing else marks seed operations: other devices apply them like any operations and only need each to be valid, so implementations need not cut a run at the same places (nor order the actions the same way), and a reader must not assume where the cuts are. Locally the run commits at once; another device may apply its operations in different segment downloads, and so see part of a switch or re-seed for a moment, which is harmless since each operation only re-adds facts or re-issues whole actions.

### Applying an operation

In one transaction: skip it if its seq is at or below the version vector's entry for its device (a duplicate); check the format version and that `seq` is exactly one more than that entry (otherwise store it in `deferred`); check the HLC against `maxDrift` (otherwise defer it); if it was not fully decoded, keep it in `op`; apply each known action:

- add edge or add node: insert the tag unless it is tombstoned;
- remove edge or remove node: delete each listed tag from `edge`/`node` and insert it into `tombstone`;
- set data: replace the `data` row for the node if the new `(hlc, device, idx)` is larger (or equal, so that re-applying fills in fields an older version ignored);

then advance the version vector and the clock (receive rule). After applying, retry deferred operations that may now apply.

An invalid operation is applied as an empty operation (see Invalid operations) and counted in `sync_state.invalid_ops`.

**Re-applying kept operations after an upgrade** bypasses the seq check: each kept partially decoded operation is applied again from its bytes, upserting rows (inserting tags unless tombstoned, killing listed tags, replacing data on an equal or larger timestamp), without changing the version vector. Only the engine re-applies kept operations and retries deferred ones; clients never do, so opening a graph to read it never writes. Operations that are now fully decoded are then removed from `op`, unless they are own operations not yet uploaded; one that the newer reader finds invalid (it knows an action kind whose fields have the wrong types) applies as nothing and is removed too.

**Rebuilding**: the materialized tables are a function of the operations in object storage plus the own operations not yet uploaded. To rebuild (after a bug damaged the tables) the engine, in one transaction, sets `meta.maintenance = 'rebuilding'` and empties the materialized tables and the version vector, keeping the `op` rows; then it downloads and applies every segment as a new device would; then it applies the kept `op` rows and clears `maintenance` in one transaction. While `maintenance` is set, clients refuse to write ("the graph is being rebuilt from the remote; try again shortly") and readers go on reading and say the graph is incomplete (the CLI skips creating missing system nodes then), and an engine that starts and finds it set resumes the rebuild. An engine that cannot finish maintenance (offline, or a step fails) retries it with the same backoff as downloads, and while another program migrates the database (`maintenance = 'migrating'`) it waits for the change notification rather than retrying. Rebuilding needs the network. After an upgrade, re-applying the kept partially decoded operations is enough; a rebuild is only for damage.

**Re-seeding a lost remote.** The complete history of operations exists only in object storage; every device holds its current state. If the remote is lost, and only when the user asks for it (never automatically), one device re-seeds a new prefix (or bucket): under a new graph id and a fresh device id, it writes seed operations that re-add every live edge, node and data value, the way a local graph is switched to synced, and uploads them with every referenced blob it has. It may lack blobs (blobs are partially replicated); the re-seed operations are uploaded without them, and any engine that later joins uploads referenced blobs it holds that are missing remotely. The re-seeding device makes the new graph id known (shows it to the user, who gives it to the other devices) only after all of its seed operations are uploaded. The id is the only way to find the new prefix, and listings are strongly consistent, so a device that has the id and downloads the new remote has the whole re-seed; no marker object is needed.

Every other device then joins the new remote rather than starting from it blindly, so that facts only it had survive:

1. In one transaction with `maintenance = 'new-identity'`, it takes a fresh device id and the new graph id, keeps its materialized state aside (its edges, the nodes with node tags, its data, and its operations above `uploaded_seq`, as one CBOR value in `sync_state.join_saved_state`), and empties the live tables, version vector, tombstones, `op`, `deferred` and the rest of `sync_state`.
2. It downloads the new remote (a failed download is retried with the maintenance backoff). While a downloaded operation waits for clock drift, the join waits until it applies, at the known time (`wall − maxDrift`, so the other device's skew minus `maxDrift`): the re-issued removals of step 4 remove only the tags live then, so an add applied later would bring back a fact the device removed. Since clients cannot write meanwhile, the join waits so only up to a bound, 10 minutes after it first waits for such an operation (in each run of the engine): skews of a few minutes (a VM resuming, a clock drifting without network time) are waited out, while a clock set by hand or whole hours off would otherwise refuse writes for as long as the skew lasts. Operations that apply after the bound are left out, like those that waiting cannot make applicable (those of an unknown format version, those in a skipped segment of an unknown format version, and those behind a gap that no listed segment fills, such as one left by an invalid segment): the join goes on and adds a `join incomplete` notice saying what was left out and that removals it re-issued may not cover facts arriving later with those operations (after an upgrade, or once real time reaches them), which then come back. Waiting for an upgrade would refuse every write on the device until it is upgraded, perhaps for weeks, while a device that is not joining goes on writing as it defers such operations; going on only risks keeping a fact the device removed, the safe side of add-wins. The operations left out stay in `deferred` like any others.
3. Under its new device id, it re-adds every edge and node it had that the new state lacks, and sets data for nodes that have data in its old state and none in the new state. Nodes whose data differs between the two are reported, not merged: last-writer-wins order did not survive the re-seed.
4. It re-issues its operations that were not uploaded to the old remote, by intent: an add re-adds its fact, a removal removes whatever tags of that fact are live now, a set-data sets the same value. Steps 3 and 4 are one run of seed operations (the re-adds first, then the re-issued actions in order), written in the transaction that deletes `join_saved_state`, clears `maintenance` and sets `sync_state.join_uploading_blobs`; the data reported in step 3 is compared after step 4, so that the device's own unuploaded edits are not reported as conflicts.
5. While `join_uploading_blobs` is set, the engine uploads referenced blobs it holds that are missing remotely, and then deletes it. It lists `blobs/v1/` once rather than checking each blob with HEAD, and does this beside its other work, as it downloads wanted blobs, so that discovery, the device's own uploads, a flush and stopping never wait for it; a failure is retried with a backoff of its own (the same schedule as the upload backoff), so that it never delays the device's own uploads.

A device that restarts during the join resumes it: with `join_saved_state` present from step 2, with `join_uploading_blobs` from step 5.

Clients refuse to write until the merge (steps 1 to 4), while `maintenance` is set; step 5 needs the network and may take long, so it does not hold writes. Until the merge, the live tables hold only what has been downloaded, without the device's own state: an edit would act on a partial graph (a removal would miss tags that are not back yet, a write that only makes sure a fact exists would add it again), and step 3 would take the edit for part of the new remote's state. This is also why the join waits only for what ends at a known time, and only for 10 minutes.

History before the re-seed is lost. Facts survive if any device that joins still had them; differing data values need the user's attention.

**Running a recovery.** Rebuilding, re-seeding and joining change what an engine works on (its tables, or its graph id and with it the remote prefix), so the program that runs one holds the graph's engine lock for its local step, as an engine would, and the engine that runs afterwards finishes the work as it finishes interrupted maintenance. A host first lets go of the graph: on a Mac the program running the recovery pauses that graph's configuration entry, and `graph-syncd` stops syncing it while other graphs keep syncing (see Sync configuration); the iOS app stops its embedded engine. The local step refuses while other maintenance is in progress. The entry points are `ge sync rebuild <dir>`, `ge sync reseed <dir>` and `ge sync join --merge <dir> <graph id>` on a Mac, and the Recovery section of a graph's sync settings in the app on iOS and on a Mac. Each checks first that the remote can be listed (for a join, that the new graph id has segments), and waits for the outcome, showing progress: a re-seed shows the new graph id only once every seed operation is uploaded. Afterwards the entry is unpaused; an entry left paused by a recovery that did not finish is resumed with `ge sync add <dir>`.

## Blobs

A blob's name is the BLAKE3 hash (32 bytes) of its content. It is written to `blobs/<aa>/<hash>` through a temporary file in `blobs/`, flushed to stable storage (`F_FULLFSYNC` on Apple platforms) before it is renamed into place, and the rename is made durable (by flushing `blobs/<aa>/`, and `blobs/` when `<aa>` was just created) before the transaction that refers to the blob commits; so a blob file that a committed operation refers to is complete even after a power loss. Blob files are immutable: editing data (the CLI's `vi` editing) edits a copy and stores the result as a new blob. A set-data action refers to a blob by hash, so the same content stored on two nodes is one blob.

The engine verifies a blob's hash before uploading it and after downloading it; a file whose content does not match its name counts as absent everywhere (for uploads, for wants and for readers) and is replaced.

In synced mode a blob referenced by an operation must be uploaded before the segment containing that operation, so a device that sees an operation can always fetch its blobs. If a referenced blob is missing both locally and remotely (it was lost before upload), the engine records the error and uploads the segment anyway rather than blocking every later operation of the device; readers that want that blob get a readable error that the data was lost before it was uploaded. A blob file that is there but cannot be read (no permission, an I/O error) is not lost: the upload fails and is retried with backoff, and the engine adds an `upload blocked` notice naming the file and the error. It does not go on without the blob, since the cause may pass or be fixed and nothing uploads a blob once the operations that refer to it are uploaded; deleting the file is how a user lets the operations go without it. The re-seed operations are the other exception (see Re-seeding a lost remote).

A blob the local device does not have is a normal state on a synced device: reading the node's data asks the sync engine for it (see Processes on one device). The app shows it as available remotely until it arrives.

Garbage collection of blobs no longer referenced by any `data` row is not part of version 1; a later version will add it together with compaction, since an old operation may still refer to a blob. Evicting downloaded, unpinned blobs locally (which iOS will need, since storage otherwise grows with every viewed blob) is also later work; it is safe at any time, since an evicted blob is just wanted again.

## Object storage

Everything for a graph lives under `<prefix>/<graph id hex>/`, where the prefix is chosen in the sync configuration, has no leading or trailing `/`, and may be empty (then keys start with the graph id). All hex is lowercase.

```
ops/v1/<device hex>/<seq end>-<seq start>-<content hash>.seg
blobs/v1/<blob hash hex>
```

Segment keys start with the last seq they contain, zero-padded to 20 digits, so that every segment holding operations above some seq sorts after that seq. This is what lets discovery find a merged segment after compaction, whose range starts below what a reader already has, and segments that were uploaded out of order; `<content hash>` is the first 16 bytes (32 hex digits) of the BLAKE3 hash of the segment, so a retried upload writes the same key with the same content. Segment and blob keys are immutable: such an object is written once and never rewritten in place. (Objects the protocol keeps for its own bookkeeping, such as a device's status, may be overwritten.) The `v1` path component is the object format version. (Encryption is decided for version 1 itself, not a later version; see the note at the top.)

A **segment** is a CBOR array `[ 1 (format version), graph id (bytes16), device (bytes16), seq start, seq end, [ op bytes ... ] ]`, deterministically encoded, where each operation is embedded as a CBOR byte string holding its original encoding. A blob object holds the raw content.

A reader checks a segment before applying anything from it: its graph id is the remote's, its device and range match its key, its content hash matches its key, and it holds exactly the operations from seq start to seq end of that device, in order, each with that device and seq (read from keys 1 and 2). A segment that fails is not applied, and the engine adds an `invalid segment` notice; a segment with an unknown format version is not applied and the engine reports that an upgrade is needed. Since object keys are immutable, an engine fetches such a segment once while it runs, not at every discovery. The exception is a content hash that does not match: the bytes may have been damaged in transit, so the fetch counts as a failed download (retried with the download backoff, after the other devices' segments of that discovery are applied; in the own-remote check, with the check's backoff, and when discovery runs that check for a segment of the device's own id, the discovery fails before anything is applied, since a copy must take its new identity first), and the segment is invalid as above only once a second fetch in the same run fails the hash check too. A bound is needed because an object that is not a segment at all (junk under a segment key) also fails the hash check, and must not keep the own-remote check, which discovery and upload wait for, from ever passing.

### Discovery

There is no manifest on the hot path and no listing cursor. A device lists `ops/v1/` with delimiter `/` to find devices, then for each device lists `ops/v1/<device>/` with `start-after` set to `ops/v1/<device>/<v>.`, where `<v>` is its version-vector entry for that device padded to 20 digits. Since `.` sorts after `-` and before every digit, that returns exactly the segments whose last seq is above what it has. Listings are paginated (continuation tokens; 1,000 keys a page). Outside a rebuild or join, discovery never applies segments of the device's own id: its own operations come from its own database, so an own segment holding operations above the device's last own seq is evidence of a copy (see The engine double-checks against the remote), handled by taking a new identity before anything is applied. A key whose seq start is 0 or greater than its seq end is not a segment: it is skipped, never fetched, and reported once with an `invalid segment` notice. Segments may overlap; operations at or below the version vector are skipped. A segment that disappears between listing and fetching (a 404, after compaction) means listing that device again, not failure. Because the version vector only advances when operations are applied, a failed download or apply is simply retried at the next discovery. A segment whose operations are all already in `deferred` is not fetched again.

The engine also lists `ops/` with delimiter `/` occasionally; a format directory newer than `v1` means other devices run a newer version, and the engine reports that an upgrade is needed. Every device id that ever wrote stays in the listing (each reinstall adds one); compaction will be able to fold old devices' segments into snapshots.

Remote changes have no push channel, so discovery lists on these occasions: when the app comes to the foreground or the service starts, after the device uploads, and periodically while the app is in the foreground or the service runs (every 30 seconds on macOS while the graph was recently changed anywhere, backing off to 5 minutes when idle: after a discovery the interval is 30 seconds if the graph changed here or remotely since the previous discovery, and otherwise doubles, up to 5 minutes). At R2 prices a 30-second listing per device costs well inside the free allowance.

### Upload

Operations commit locally at once; only uploads are batched. The sync engine cuts a segment from the own operations above `uploaded_seq` when any of these holds: no new operation for 3 seconds, the oldest unuploaded operation is 45 seconds old, the pending operations exceed 4 MiB, or the app goes to the background or the service is asked to stop. The cut is recorded (`cut_seq`), and the operations up to it are uploaded as segments of at most 4 MiB each (a larger single operation is a segment of its own), split greedily from `uploaded_seq`, so a retry writes the same keys with the same content. Segments are uploaded strictly in seq order, each only after the previous one succeeded, so a crash never leaves a gap in the remote. For each segment it first uploads every referenced blob that is missing remotely (checking with HEAD), then the segment, then records `uploaded_seq` and deletes the uploaded operations from `op` in one transaction. While offline, segments keep being cut and queue up for upload.

### Compaction (not in version 1 of the implementation)

Compaction will be tiered: a device merges a run of small segments into one larger segment, uploads it, and deletes only the segments whose content it loaded into the merged one. Since a deleted segment's operations are in the new one, devices can compact concurrently without coordination. A device never compacts an operation it could not fully decode. Snapshots (a materialized state plus a version vector, to let a new device start without replaying everything) come with compaction.

## Processes on one device

**The database is the only channel between processes.** Everything one process tells another is a row in the database: edits are `op` rows (or direct table writes in local mode), wanted blobs are `blob_want` rows, and the engine's progress shows as state (`uploaded_seq`, blob files, errors recorded on wants). There is no other message format and no socket or XPC interface. The one signal besides the database is the Darwin notification `io.github.lehmacdj.graph.changed`, which means only "the database changed, look again": any process posts it after committing something another process may care about, and it carries no data. A process that receives it compares `PRAGMA data_version` (which changes only when another connection commits) and rereads what it watches. The notification only saves waiting; nothing is lost if one is missed, because the state it announces is in the database, and every process reads the database when it starts. The engine changes the database whenever it changes what a client may be waiting for (an applied operation, a stored blob, a recorded error), so that `data_version` moves. A client that waits registers for the notification before it commits what it is waiting on and checks the state once after registering, so a notification posted in between is not missed. The engine lock below is not a channel either: it only answers whether an engine is running, and is a lock file rather than a row because the kernel releases it when the engine crashes.

Each device has one copy of each graph's database, and every program on the device opens that copy: on a Mac the CLI, the sync service and the app (its Mac Catalyst build) all use the same graph directory.

**One sync engine per database.** The process holding an exclusive `flock` on `<graph>/sync.lock` runs the sync engine (upload, download, blob fetches). Every other process that opens the graph is a client: it reads and writes the database directly, posts the change notification, and asks the engine for blobs. Two engines on one database would share a device id and race over `uploaded_seq`, so the lock is what makes the engine unique. A process that cannot take the lock does not wait to take it over, except the service, which waits so that it takes over when another engine exits. A client may wait for a shared lock to learn that the engine has stopped (every client does while it waits for a blob); it lets that lock go as soon as it has it, so it holds it only for an instant, as the test below does, and an engine that takes the lock without waiting retries briefly for such an instant. Having it does not yet mean that no engine runs: a service waiting for the lock takes it as soon as the kernel lets it go, within milliseconds, but the client may be let have it first. So once the engine has stopped, a client waits a moment, the hand-over time of one second, for another engine to take over before it takes the engine to have stopped.

| Process | Role |
|---|---|
| `graph-syncd` (macOS) | engine; waits for the lock; the only program on a Mac that reads the credentials |
| Nodal on iOS/iPadOS | engine, embedded, while the app runs |
| Nodal on a Mac (Mac Catalyst build) | client only; it never runs an engine. It sets the credentials and the service's configuration, and reports when the service is not running |
| CLI | client only; it never reads credentials. `ge sync` runs `graph-syncd` to set up syncing |

The app on a Mac gets access to the graph directory the way it gets a folder today: the user picks it once and the app keeps a security-scoped bookmark. The service is a separate program and does not share that bookmark, and macOS protects some folders (Documents, Desktop, iCloud Drive) from programs the user has not approved; so on a Mac graphs live outside those folders (for example `~/Graphs`), where the CLI, the service and, through its bookmark, the app can all reach them.

**Installing the service.** `graph-syncd` is an app-like bundle, `graph-syncd.app`, with its own App ID `io.github.lehmacdj.graph-syncd` and provisioning profile, Hardened Runtime and no App Sandbox. It needs the profile because the data protection keychain honours the keychain access group that it shares with the app only when a profile authorizes it. The service ships only with the app; there is no standalone install:

- The Mac Catalyst build of Nodal embeds `graph-syncd.app` at `Contents/Helpers/graph-syncd.app` and its LaunchAgent plist at `Contents/Library/LaunchAgents/io.github.lehmacdj.graph-syncd.plist` (launchd label `io.github.lehmacdj.graph-syncd`, `BundleProgram` `Contents/Helpers/graph-syncd.app/Contents/MacOS/graph-syncd`). The app registers it on launch with `SMAppService.agent(plistName:)`, and macOS asks the user to allow it under Login Items. `SMAppService` is available on macOS and Mac Catalyst but not on iOS, which is why the Mac build is Catalyst rather than the iPad build running on the Mac. The iOS build does not contain the agent.
- The app points the symbolic link `~/Library/Application Support/graph-syncd/program` at its embedded copy's executable (`Nodal.app/Contents/Helpers/graph-syncd.app/Contents/MacOS/graph-syncd`), which `ge sync` runs for every command (see Command-line behavior). So `ge` syncs only while the app's service is installed.

**Credentials.** The access key id and secret are one generic password item in the data protection keychain (`kSecUseDataProtectionKeychain`), in the access group `YJTZ9H869C.io.github.lehmacdj.graph` (the team id as prefix), with service `io.github.lehmacdj.graph-syncd`, the access key id as the account and the secret as the data, accessible after first unlock on this device only (`kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly`). Nodal (iOS and Mac Catalyst) and `graph-syncd.app` list the group in their `keychain-access-groups` entitlement, authorized by their provisioning profiles; the group is the only way to share an item between them, since a Mac Catalyst app can use no other keychain. Only engines read the secret: on iOS the app's engine, on a Mac `graph-syncd`. The Mac app writes the item and reads only its account, to show it. `ge` is unsigned and cannot use the data protection keychain, so `ge sync set-credentials` runs `graph-syncd`, which stores them. On iOS the graph directory is in the app's own Application Support, never in iCloud Drive.

**Is the engine running?** A client tests the lock without blocking, with a shared lock (`LOCK_SH | LOCK_NB`), so that two clients testing at once do not take each other for an engine. If it gets the shared lock, no engine is running: it releases it at once, and a CLI in synced mode warns that its changes are not being uploaded and how many are pending (own operations above `uploaded_seq`). This check reads state that exists only while the engine runs, so it needs no heartbeat.

**The engine reconciles state; it does not answer requests.** It keeps two facts true: every own operation is uploaded (`uploaded_seq` reaches `next_seq − 1`), and every wanted blob is in `blobs/`. Whenever it wakes (on start, on the change notification, on its own timers) it closes whatever gap it finds. Clients only change state: writing an operation and wanting a blob are the same move, a commit followed by the change notification, and a client that cares about the result watches the database until the state it wants holds.

The blobs a device wants are rows of `blob_want`:

```sql
CREATE TABLE blob_want (
  hash BLOB PRIMARY KEY,
  wanted_at INTEGER NOT NULL,       -- ms since the Unix epoch
  pinned INTEGER NOT NULL,          -- why the row exists, as bits: 1 pinned
                                    -- singly, 2 by the rule "all" (kept
                                    -- downloaded for offline use), 4 a
                                    -- client asked for it, until stored
                                    -- (0, as older writers wrote a client's
                                    -- want, means 4)
  present_at INTEGER,               -- ms; set when a pinned blob is stored
  error TEXT,                       -- last failure, readable with the raw code
  attempts INTEGER NOT NULL) STRICT, WITHOUT ROWID;
```

A client reading data it does not have wants it: it upserts the row with bit 4 set (`pinned = pinned | 4`), posts the notification, and waits up to 30 seconds, after each change notification checking whether the blob file exists or the want records an error (the CLI registers with `notify_register_file_descriptor`, so it can wait in GHC's IO manager). The engine removes a want with no pin reason (neither bit 1 nor 2) once its blob is stored, and on a pinned one sets `present_at` and clears bit 4. It serves the wants a client may be waiting for (bit 4 set, pinned or not, or a row of 0) first, the newest first, and then the other pinned ones, the oldest first, so that a client never waits behind a backlog of pins (keeping everything downloaded can be thousands). Wanting a blob again (an upsert that sets `wanted_at`, clears `error` and resets `attempts` to 0) is how a client retries after an error; the engine retries a want with an error itself only with backoff (doubling from 30 seconds to an hour; the schedule is the engine's memory, so a restarted engine tries once at once). Wanting is a write, so clients cannot want blobs while `maintenance` is set. If no engine is running the client fails at once ("can't download the data: the sync service isn't running"). If the engine stops while the client waits, the client waits on for the hand-over time (see One sync engine per database) and then, unless the blob has come or another engine holds the lock, fails ("the sync service stopped before it downloaded it", code `sync-service-stopped`); otherwise it goes on waiting, for that engine. A timeout or a recorded error fails with a readable message that keeps the underlying error. Keeping blobs downloaded for offline use (all of them, or those near a set of nodes) is the same table: the device pins wants for those blobs, and the engine adds pinned wants for blobs that later arrive under the same rule (the rule "all" is `meta.pin_all`). A pin records why it was made (the bits of `pinned`), so that turning a rule off or unpinning a blob removes only that reason, and a blob stays pinned while any reason remains. Removing a reason deletes the row only when no bit is left, so a want that a client waits for (bit 4) survives an unpin of the same blob.

**Uploading after the iOS app leaves the foreground.** iOS runs the embedded engine only while the app runs. On going to the background the engine cuts a segment and finishes uploading inside a `beginBackgroundTask` extension of runtime, and a `BGAppRefreshTask` lets it upload anything still pending and look for remote changes later.

## Sync configuration

The sync service keeps its configuration outside the graph: a list of graph directories, each with an endpoint URL, bucket, region (`auto` for R2), prefix, and a `paused` flag (set while a recovery runs; see Running a recovery). Credentials (access key id and secret) are in the Keychain (see Credentials under Processes on one device). Only engines read credentials. The CLI and the app on a Mac never run an engine: in synced mode they write the database and blobs, notify the service, and request blobs from it.

`graph-syncd` keeps the list in `~/Library/Application Support/graph-syncd/config.json`. It reads the list and the credentials when it starts and again whenever the Darwin notification `io.github.lehmacdj.graph-syncd.configuration-changed` is posted, which every program that changes either posts after the change; it registers for the notification before it first reads them. It then starts and stops engines to match: an entry that is gone, paused or changed stops its engine (flushing it first), a new, changed or unpaused one starts an engine, which waits for the graph's lock, and a change of credentials restarts the engines whose endpoint needs them. It keeps running when nothing is configured. On a Mac the commands are `ge sync set-credentials`, `add`, `remove`, `join` (with `--merge`), `status`, `dismiss`, `rebuild` and `reseed`, which `ge sync help` lists; `run` and `print-plist` exist for launchd and tests and are not listed. The app's sync settings on a Mac do the same as the commands (credentials, object storage and Recovery), as they do on iOS. Adding a graph is also how a graph becomes synced: `ge sync add` switches a local graph to synced (see Modes), and `ge sync join` creates the directory as a new device of an existing graph (an empty synced store with that graph id, which downloads everything) or, with `--merge`, merges a graph already there into it, local or synced (as a join of a re-seeded remote). `ge sync status` shows whether the app's service is installed and loaded, whose credentials are stored (the access key id, never the secret), and each graph's id, whether it is paused, whether its engine is running, the own operations not yet uploaded, deferred and invalid operations, the clock offset and the last error. An endpoint may also be a `file:` URL of a local directory holding buckets, with the same semantics as object storage; tests use it to sync processes on one machine without a network, and give `graph-syncd` the hidden options `--config <file>`, `--credentials-file <file>` (credentials in a file instead of the Keychain) and `--no-launchctl`.

## Command-line behavior

- `ge <dir>` opens a SQLite graph when `<dir>/graph.sqlite3` exists.
- Creating and importing: `ge --new --sqlite <dir>` creates an empty SQLite graph in local mode; `ge --import-node-files <src.g> <dir>` creates a SQLite graph containing the node-file graph `<src.g>` (its edges, nodes and data).
- Each command is one transaction (the scope the CLI already uses for one command) and, in synced mode, one operation.
- `ge sync <command>` runs the `graph-syncd` executable with the command, for everything about syncing on a Mac (see Sync configuration): `$GRAPH_SYNCD` if it is set, otherwise the target of the `program` link the app maintains (see Installing the service). When neither exists it fails with an error that points to the Nodal app (`sync-service-not-found`). A graph directory named `sync` is written `./sync`.
- `fsck` and `fix` concern damage between node files, which cannot occur in a SQLite graph; on a SQLite graph they say so.

## Implementation plan

1. This specification and the shared test vectors.
2. CLI: SQLite interpreter of `GraphMetadataEditing` and `GraphDataEditing` in local mode, backend selection, import from node files.
3. CLI: synced mode (operation encoding, clock, op log, notification).
4. Swift package `GraphKit`: BLAKE3, CBOR, store (schema, apply, materialize), object-storage client (SigV4) with an in-memory fake, sync engine, tests against the same vectors and against databases written by the CLI.
5. `graph-syncd`: macOS launchd agent in `Nodal.xcodeproj`, built as an app-like bundle with its own provisioning profile and the shared keychain access group, using `GraphKit`; `ge sync` commands; then the Mac Catalyst destination for Nodal, embedding the bundle and registering the agent with `SMAppService`.
6. Nodal: a `GraphRepository` on the SQLite store with the embedded sync engine, including `insertEdge`, `deleteEdge` and `deleteNode`.
