# Compaction and snapshots: design (opus)

This is a proposed replacement for the section "Compaction (not in version 1 of the implementation)" of `docs/storage-sync.md`, with the amendments it needs elsewhere in that document. Part 1 is written to drop into the specification. Parts 2 to 6 are the case for it: how it meets the owner's requirements (with numbers), failure and concurrency analysis, behavior of version-1 devices, open questions and problems found in the existing specification.

The design in one paragraph: the operation log stays complete and stays where version 1 put it, under `ops/v1/`, forever. Compaction only replaces many small segments of a device with fewer larger ones, aligned to fixed blocks of 16, 256 and 4,096 sequence numbers, so that the replacement of any block is the same object whoever makes it; version-1 devices read the merged segments as ordinary segments. Snapshots are a separate, derived object under `snapshots/v1/`: the materialized state at a version vector, computed from remote objects only, used to start a rebuild (and so a new device) without replaying the log. Because every operation stays in the hot log, a device catches up after any offline period; compaction makes that cheap (a week offline is about 54 requests instead of 1,543 for the reference workload). Tombstones of tags the version vector covers turn out to be unnecessary and can be pruned locally without any knowledge of other devices; snapshots carry only the others. Blob garbage collection stays separate.

## Part 1: specification text

### Compaction

Compaction reduces the number of objects a device must list and fetch. It never removes an operation from object storage and never changes an operation's bytes: **every operation ever uploaded stays, byte for byte, in at least one segment under `ops/v1/<device>/`**, which version-1 readers rely on (a device whose highest remote seq drops below its `uploaded_seq` stops syncing; a reader that finds a gap waits forever). Compaction writes only version-1 segments with version-1 keys, so version-1 readers need nothing new.

Only sync engines compact (the CLI never talks to object storage). Any engine may compact any device's segments, including its own and those of devices that no longer exist; compaction needs no coordination.

**Blocks.** For each level `k ≥ 1`, the sequence numbers of a device are divided into blocks of `16^k`: the level-`k` block `j` (`j ≥ 0`) holds seqs `j·16^k + 1` through `(j + 1)·16^k`. Level 1 blocks hold 16 operations, level 2 blocks 256, level 3 blocks 4,096. The **merged segment** of a block is the version-1 segment of that device whose seq start and seq end are the block's, holding the block's operations in order with their original bytes; its key is formed like any segment's. Since an operation's bytes are fixed by its `(device, seq)`, the merged segment of a block is the same bytes, so the same key, whichever device writes it. The **span** of a segment is the number of operations it holds (`seq end − seq start + 1`).

**Building a block.** A compactor may write the merged segment of a level-`k` block of device `d` when all of these hold:

1. the segments of `d` that it listed and that overlap the block together hold every seq of the block, and each of them has a span below `16^k` (a segment at least as large as the block already serves its range, and merging around it would only copy it);
2. it has downloaded each of those segments in this compaction and each passed the checks a reader makes before applying a segment;
3. wherever two of them hold the same seq, they hold the same bytes (different bytes for one `(device, seq)` means two copies of a database wrote under one device id; the compactor writes nothing for the block and records the error, leaving the divergence visible rather than choosing a side);
4. the merged segment's encoding is at most 4 MiB (the segment target size); a block that would be larger is never merged, and neither is any block containing it, so the at most 15 smaller objects of each level around an oversized operation (a seed operation, typically) stay as they are.

The merged segment is a function of the block alone, so listed sizes can rule out condition 4 before anything is downloaded: if the segments lying entirely inside the block already exceed 4 MiB, the block cannot fit.

**Deleting segments.** A compactor may delete a segment `X` of device `d` only when, for every operation of `X`, it has in this compaction written, or downloaded and checked, a segment of `d` that holds that operation with the same bytes and has a larger span than `X`. Nothing else under `ops/` is ever deleted, and nothing new other than merged segments is ever written there.

This rule alone makes concurrent compaction safe. Every justification points to a segment of strictly larger span that existed when it was used: written by the deleter (its PUT succeeded) or downloaded by it. If that segment was itself deleted later, its deleter in turn had one of strictly larger span holding the same operation. Spans are bounded, so the chain ends at a segment that still exists; hence some segment holds every operation at all times. A compactor never deletes what it just wrote (a segment's span is not larger than its own), and the rule covers the cleanup of redundant segments too: a segment left behind by a crash, by a race, or by a version-1 upload that straddles a block boundary is deleted once segments of larger span holding its operations have been checked.

**Operations a compactor cannot decode.** Merging copies bytes and needs only each operation's device and seq (the permanent keys 1 and 2) and the segment checks, so a compactor merges every operation whose identity it can read, including operations it cannot fully decode, operations of unknown format versions and invalid operations. Unknown fields thus survive compaction by older devices, as "Unknown data is preserved" intends. Snapshots are different: they hold state, and are only built from operations the builder fully decodes (see Snapshots). (This replaces the sentence "A device never compacts an operation it could not fully decode", which now applies to snapshots only; see open question 1.)

**Running compaction.** An engine compacts a device by listing all of its segments, building every block it may from level 1 upwards, and deleting every segment the deletion rule allows. Each block is an independent step (list, download its inputs, write it, delete its inputs), so stopping anywhere, crashing or being suspended leaves a valid log, and the next run carries on. The service compacts every device at most once an hour, after a discovery that applied operations or found new segments. The iOS app compacts in a `BGProcessingTask` that requires network connectivity (and may do so in the foreground when idle); background refresh time is for uploading and discovering. An engine does not compact while `meta.maintenance` is set. Two engines compacting at once write the same merged segments (the same keys and bytes) and delete the same inputs; deleting an object that is already gone succeeds. A reader that lists a segment that is deleted before it fetches it lists that device again, as in version 1.

Compaction never touches `blobs/` and never needs the local database, except to know which devices exist (from the listing of `ops/v1/`).

### Snapshots

A **snapshot** is the materialized state of the graph at a version vector `V`: the state that applying exactly the operations `V` covers (operation `(d, s)` is covered when `s ≤ V[d]`) to an empty database gives under the rules of Applying an operation, invalid operations applying as empty. It is derived data: it can always be rebuilt from the log, and deleting one loses nothing. Snapshots let a rebuild, and so a new device, start from the state at `V` and download only the segments above it.

A snapshot holds the live node tags, the live edge tags, every `data` row (including rows whose hash is null, which matter to last-writer-wins), and only the **uncovered tombstones**: those of tags whose operation `V` does not cover (removals that the snapshot's operations made of adds it does not hold). A tag that `V` covers and that is not live in the snapshot was removed, so covered tombstones carry no information (see Tombstones). Snapshot format 1 holds exactly the state that version-1 materialization keeps; a later version that materializes more (a new action kind with its own state, for example) uses a new snapshot format under `snapshots/v<N>/`, which older readers never list.

#### Object layout

```
snapshots/v1/<total>-<vv hash>/manifest-<content hash>.snap
snapshots/v1/<total>-<vv hash>/<part>-<content hash>.part
```

under the graph's `<prefix>/<graph id hex>/`, beside `ops/` and `blobs/`. `<total>` is the sum of the seqs in `V`, zero-padded to 20 digits, so that listing order puts the snapshots that cover the most last. `<vv hash>` is the first 16 bytes (32 hex digits) of the BLAKE3 hash of the encoded version vector (below). `<part>` is the part's index, zero-padded to 6 digits. `<content hash>` is the first 16 bytes of the BLAKE3 hash of the object, so an interrupted upload, resumed or repeated by another builder, writes the same keys with the same bytes. A snapshot is **complete** when its directory holds a manifest whose parts are all present.

#### Format

Like segments, every snapshot object is one deterministically encoded CBOR item using only version-1 types, checked with the two-phase decoding of Operations (well-formed CBOR first). Integers are below 2^63 and `<total>` below 10^20.

The **version vector** is an array of `[device (bytes16), seq (uint ≥ 1)]`, ascending by device bytes, one entry per device with a covered operation.

The **manifest** is an array:

| Index | Field | Type |
|---|---|---|
| 0 | snapshot format version, `1` | uint |
| 1 | graph id | bytes(16) |
| 2 | version vector `V` | as above |
| 3 | largest timestamp of the valid covered operations, `[wall, counter]` (`[0, 0]` if none) | array |
| 4 | device table: every device any row refers to, ascending, no duplicates | array of bytes(16) |
| 5 | parts, in order: `[BLAKE3 hash (bytes32), size in bytes, row count]` | array |
| 6 | row counts: `[tombstones, node tags, edge tags, data rows]` | array of uint |

A **part** is an array `[1 (format version), graph id (bytes16), vv hash (bytes16), part index (uint), rows]`. A row is an array whose first element is its kind; devices are indexes into the manifest's device table:

| Kind | Row |
|---|---|
| 0 | uncovered tombstone: `[0, device, seq, index]` |
| 1 | live node tag: `[1, device, seq, index, node (text)]` |
| 2 | live edge tag: `[2, device, seq, index, source (text), label (text), sink (text)]` |
| 3 | data: `[3, node (text), hash (bytes32) or null, size (uint) or null when the hash is null, HLC wall, HLC counter, device, action index]` |

The rows of all parts together are in strictly ascending order of kind, then of the remaining fields left to right (device indexes compare as numbers, which is the order of device bytes; text compares by its UTF-8 bytes, exactly as elsewhere). Tag rows are unique by `(device, seq, index)` and data rows by node. Parts are cut greedily: each part takes the next rows as long as its encoding stays within 4 MiB; a row that does not fit in an empty part is a part of its own. So the snapshot at a given `V` is the same bytes whoever builds it.

**Checks.** A reader checks a snapshot before loading anything from it: the manifest's content hash matches its key, its graph id is the remote's, the vv hash and total of its `V` match the directory name, every part listed in it exists and matches its hash and size, each part names the same graph and vv hash and its own index, rows are of known kinds, well typed, in strict order and with device indexes in range, node fields are NIDs and labels contain no U+0000, tombstone rows are uncovered by `V` and node and edge rows are covered, and the row counts match. A snapshot that fails is not used; the reader records the error and tries the next one. A snapshot whose largest timestamp is more than `maxDrift` ahead of the reader's clock is not used either (its operations would be deferred).

#### Building a snapshot

A builder computes a snapshot from remote objects only, never from the database it syncs: its own database holds operations not yet uploaded, and in synced mode the CLI writes the tables directly, so only a computation from the log guarantees that the snapshot is what a device replaying the log would get. It works in a **scratch database**: a temporary database with the version-1 schema outside the graph directory (in Caches on iOS), never synced and never written by any client.

1. **Base.** The scratch database starts from the newest complete snapshot the builder can read (loaded as in Starting from a snapshot), or from a scratch database it kept from an earlier build, or empty.
2. **Target.** For each device the builder lists the segments above the base's version vector and applies their operations in order with the ordinary rules, stopping that device before the first operation it cannot fully decode, the first that the drift rule would defer at its clock, a gap, or a seq for which listed segments disagree. Invalid operations apply as empty. `V` is the scratch database's version vector when it stops.
3. **Export.** In one read transaction it encodes the rows described above, the largest timestamp of the valid operations applied (tracked while applying, together with the base's), and the manifest.
4. **Upload.** If the snapshot's directory already holds a complete snapshot, it is done. Otherwise it uploads every part that is not present (checking with HEAD), then the manifest. Before writing the manifest it lists `snapshots/v1/`; if a complete snapshot with a larger total exists, it abandons the build (its parts are pruned later).

**When to build.** An engine checks at most once a day, outside maintenance: a snapshot is due when there is no complete snapshot and the segments hold at least 1 MiB, or when the segments above the newest complete snapshot's `V` (by listed size, counting every segment whose seq end is above it) hold at least the larger of 1 MiB and a quarter of that snapshot's size. So a new device downloads at most about a quarter more than the snapshot, and a builder uploads one snapshot each time the log grows by a quarter of the state. The service builds; the iOS app builds only in a `BGProcessingTask` requiring network connectivity. Every step can be interrupted: parts are content-addressed and the manifest comes last.

**Pruning.** For each snapshot format version, an engine keeps the two complete snapshots with the largest totals (ties broken by directory name) and deletes the other complete ones, manifest first and then its parts; it deletes a directory without a complete manifest once a complete snapshot with a larger total exists. Keeping two means a reader downloading the second newest is not disturbed by the next build; a reader that does meet a deleted part starts over. Builders prune after uploading, and the compaction pass may prune. Pruning needs no clock.

#### Starting from a snapshot

A rebuild may start from a snapshot instead of an empty state. A device joining an existing graph (`add-graph --join`, or the app's first sync of a graph) is created as an empty synced store with `meta.maintenance = 'rebuilding'`, so its first sync is a rebuild and starts from a snapshot. A rebuild asked to repair damage starts from a snapshot unless asked to replay the whole log (see open question 7).

1. After the first step of a rebuild (the materialized tables and version vector emptied, `op` kept), the engine lists `snapshots/v1/` and picks the complete snapshot with the largest total that passes its checks. If none does, the rebuild replays the log exactly as in version 1.
2. It records the snapshot in `sync_state.rebuild_snapshot` (the directory name, and the part and row to continue from) and loads the parts in order, in transactions of about a second at most, each of which also advances the record. A tombstone row is inserted and its tag deleted from `edge` and `node`; a node or edge row is inserted unless its tag is tombstoned; a data row replaces the local row if its `(timestamp, device, index)` is at least as large. (The tables start empty, so this is a load; the rules only make a repeated row harmless.)
3. The transaction that loads the last rows also checks the row counts, sets the version vector to `V`, advances the clock by the receive rule with the snapshot's largest timestamp, deletes from `op` every operation of another device that `V` covers (kept because this version could not fully decode it; the builder could, so the snapshot holds its whole effect, and applying it again would resurrect tags whose removal the snapshot does not record), adds pinned wants for the snapshot's blobs if `pin_all` is set, and marks the record done.
4. The rebuild continues as in version 1: it downloads the segments above `V`, applies the kept operations, and clears `maintenance` and the record.

If the engine restarts during step 2, it continues with the recorded snapshot. If that snapshot is gone or fails its checks, it empties the materialized tables again and starts over, skipping snapshots that failed: rows of two different snapshots must never be combined, because a snapshot does not record the removal of tags it covers, so rows of an older one could survive a newer one's removals. (Replaying the whole log over the rows of a partly loaded snapshot is correct, since the log holds every removal; that is what a version-1 engine resuming such a rebuild does.)

### Tombstones

This replaces "Tombstones are never pruned in format version 1".

A tombstone matters only while the add it blocks can still be applied. The add of tag `(d, s, i)` is applied only when operation `(d, s)` is, and an operation is never applied again once the version vector covers it, with one exception: re-applying a kept, partially decoded operation after an upgrade. (Rebuilds and joining a re-seeded remote empty the tables first, and taking a new identity rewrites the tags it renumbers.) So a tombstone whose tag the version vector covers and whose operation is not in `op` is never read again. An engine may delete such tombstones (outside maintenance, for example after applying a batch of operations):

```sql
DELETE FROM tombstone
WHERE seq <= (SELECT v.seq FROM version_vector v WHERE v.device = tombstone.device)
  AND NOT EXISTS (SELECT 1 FROM op WHERE op.device = tombstone.device AND op.seq = tombstone.seq);
```

What remains are tombstones of removals that arrived before their adds (another device's removal applied before the add it observed), each deletable once the add's operation is applied, plus those of kept operations. The table then holds only operations in flight, without any knowledge of other devices. Equivalently: a tag whose operation the version vector covers and that is not live was removed. Snapshots rely on this reading. Version-1 binaries keep writing tombstones for covered tags; they are harmless and go at the next pruning. Comparisons of two devices' state (tests) compare uncovered tombstones only.

### History, cold storage and devices

The complete history is the set of segments under `ops/v1/`, kept forever. Moving it to colder storage means changing the storage class of those objects in place (for R2, a lifecycle rule to Infrequent Access on objects older than 90 days), never moving them to other keys or to a class that needs a restore before GET: version-1 readers, the remote check of `uploaded_seq`, rebuilds that replay the log and builders all read them where they are. Merged segments of levels 1 and 2 are replaced within days to months, so a transition should only apply to old objects (R2 charges Infrequent Access objects for at least 30 days).

Every device id that ever wrote keeps its prefix under `ops/v1/`, so discovery's cost grows with the number of device ids; compaction does not change that (see Part 2, requirement 4).

### Blobs

This replaces the sentence on garbage collection in Blobs.

Garbage collection of blobs is not part of compaction. Compaction never touches `blobs/`. A later design will decide which blobs may go (since operations are kept forever, every blob an operation ever referred to is part of the history unless the owner decides otherwise), and will use the `data` rows of snapshots as the set of blobs the current state refers to.

### Discovery and format checks

The occasional format check also lists `snapshots/` with delimiter `/`: a snapshot format newer than the engine knows means newer versions are running, which the engine reports as an available upgrade (nothing is lost: the engine still starts from older snapshots or the log).

## Part 2: how the requirements are met

### Reference graph and workload

The numbers below come from two scripts in this directory (`calc/sizes.py`, `calc/workload.py`), which encode operations, segments and snapshot rows with the deterministic CBOR of the specification.

- **Graph**: shaped like `scripts/generate-node-files.py` makes it (a spanning tree plus random edges, half as many nodes as edges), at 100,000 edges, 50,000 nodes and data on every fifth node (10,000 data values; the generator puts data on every hundredth, which only makes snapshots smaller), with about 100 distinct labels of 3 to 11 bytes.
- **Operations** (exact encodings): add node plus add edge (`mk`) 96 B, add edge 78 B, remove edge with one tag 105 B, set data 97 B, delete a node with three edges and data 287 B; a segment of one such operation is 127 to 337 B. The shared test vectors agree (add-edge 74 B, set-data 91 B with smaller seqs).
- **Seed**: switching this graph to synced writes 160,000 actions, 5.38 MB, as two seed operations (4 MiB and 1.2 MB). The end-to-end run of `scripts/sync-e2e.sh --large 50000` on 2026-10-21 uploaded its 50,000-edge seed as one 2.2 MB segment, consistent with this, and its SQLite database was 15 to 17 MB.
- **Workload**, one simulated year, three devices: the Mac (CLI and service) about 200 operations a day plus a weekly burst of 100 to 600 operations (a script), the iPhone about 60 a day, the iPad about 20. 70% of operations come more than 3 s after the previous one, so they are their own segment, as the version-1 upload cut makes them. Totals: 124,243 operations, 20.0 MB of operations including the seed (about 40 KB a day besides it), 72,926 segments.
- **Network**: 80 ms per request, requests made one after another as the version-1 engine does; 50 Mbit/s down and 10 Mbit/s up.

### Requirement 1: the complete history is kept forever

Every operation stays in `ops/v1/`, byte for byte (the compaction invariant). Compaction shrinks the object count, not the bytes: after the year, 145 objects instead of 72,926 (Mac 98, iPhone 26, iPad 21), holding the same 20 MB. Per device the count is bounded by at most 16 segments in the newest level-1 block, 15 merged segments each at levels 1 and 2, one level-3 segment per 4,096 operations (about 500 KB each at the workload's average of 120 B an operation), and at most 15 per level around each oversized operation. Over ten years of this workload that is about 300 objects for the Mac.

Cold storage is not worth it at this size. The history grows by about 15 to 20 MB a year; ten years is 0.2 GB, inside R2's free 10 GB-month, and would cost $0.003 a month at the standard rate if it were not. Infrequent Access would save a third of that while doubling request prices and adding $0.01/GB to every read. The design leaves cold storage possible (in place, by lifecycle rule) and needs it for nothing. Moving history out of `ops/v1/` would break version-1 readers, the check that stops an engine whose remote lost data, and rebuilds; it would need device tracking first and is not proposed.

### Requirement 2: any device compacts and snapshots

Merging and building are pure functions of remote objects with content-addressed outputs, so any engine may run them, concurrently, and stop anywhere.

- **Merging cost**: for the whole fleet, 6,785 merged segments a year (about 19 a day), reading 81,432 segments and deleting 79,566: about 460 requests a day, 37 s of requests if made one after another. Per step: a level-1 block is about 16 GETs of 150 B, one PUT and 16 DELETEs (about 2.7 s); a level-3 block is 16 GETs of about 30 KB and a PUT of about 500 KB. Each step fits easily in any iOS background window; if a Mac runs, it does nearly all of it, and the iPhone finds nothing to do.
- **Snapshot cost**: 6.0 MB in 2 parts for the reference graph (with zlib it would be 3.3 MB; see open question 4). Building on an iPhone: download the base snapshot (1 s), apply the operations since (at most about a quarter of the state), export 160,000 rows, upload 6 MB (5 s at 10 Mbit/s): tens of seconds in a `BGProcessingTask`, resumable. With the build rule, the reference fleet builds a snapshot about every 5 weeks (1.5 MB of operations at 40 KB a day).
- **Requests**: compaction adds about 600 PUTs and 2,200 listings a month (Class A) and 7,000 GETs (Class B), against roughly 100,000 Class A a month that discovery already makes; DELETE is free on R2. Snapshots add a few requests a month.

### Requirement 3: catching up after being offline

Because the log is complete and stays hot, a device catches up after any offline period, by the version-1 mechanism; there is no window after which it must start over, and no trade-off is needed to guarantee 24 hours or a week. What the offline time changes is the cost, and compaction is what keeps it low:

| Offline | Operations needed | v1 log: requests, time | Compacted: requests, time, MB |
|---|---|---|---|
| 1 day | 0.06 MB | 342, 27 s | 27, 2 s, 0.10 |
| 7 days | 0.33 MB | 1,543, 2 min | 54, 4 s, 0.73 |
| 30 days | 1.2 MB | 5,783, 8 min | 62, 5 s, 1.9 |
| 90 days | 3.9 MB | 18,536, 25 min | 72, 7 s, 4.5 |
| 1 year | 20 MB | 72,926, 97 min | 145, 15 s, 20.4 |

(Requests are segment GETs for all three devices; listings add one request per device, plus one per 1,000 keys. Time is requests at 80 ms plus transfer.) The compacted route downloads somewhat more than it needs, because the merged segment that straddles the device's version vector comes whole: at most one block per device, at most 4 MiB, and in practice a few hundred KB. A week offline fits in one background refresh (about 30 s on iOS) with room to spare; without compaction it takes four or five.

The trade-off that remains is the fan-in. With 64 instead of 16 (blocks of 64 and 4,096) the year ends with 322 objects instead of 145 and a week's catch-up takes 104 requests instead of 54, for a quarter of the PUTs (1,573 a year instead of 6,785). Both are cheap; 16 makes catch-up and new devices faster.

A device far behind could also catch up from a snapshot rather than the log, but it does not need to: only past about five months offline (40 KB of operations a day) is the snapshot (6 MB) smaller than the operations it would replace, and even then the log route takes seconds. Catching up from a snapshot into a non-empty database is sound only with a careful merge (local tags the snapshot covers but does not hold must be removed), which the design avoids by loading snapshots into empty tables only.

**A new device.** Replaying the log after a year: 72,926 requests (97 min) and 23.6 MB without compaction; 145 requests (15 s) and 20 MB with it, plus applying 124,243 operations and the 160,000 seed actions. From a snapshot: one listing, the manifest and 2 parts (6 MB, 1 s), then the segments above it (at most about a quarter of the snapshot, in the reference fleet about 65 requests), and loading 160,000 rows. The snapshot's advantage grows with the history: after five years the log is about 80 MB and 600,000 operations, the snapshot still about 6 MB.

### Requirement 4: devices and tombstones

Tombstone cleanup turned out to be exceptionally easy, and needs no device tracking: a tombstone of a tag the version vector covers is never read again (see Tombstones), which is the observed-remove set without tombstones (ORSWOT) of the CRDT literature, applied to this log. Locally the tombstone table shrinks to removals whose adds have not arrived yet; snapshots carry only those. The one exception, re-applying kept partially decoded operations, is covered by keeping the tombstones of every operation in `op`.

What the later device-tracking design will need from this one:

- **Listing cost.** Discovery makes one listing for the devices plus one per device id, and device ids only accumulate (reinstalls, copies, new identities). With the Mac service at about 720 discoveries a day and the two iOS devices at about 180, discovery makes about 27,000 a month: 108,000 Class A requests at 3 device ids, 300,000 at 10, 840,000 at 30 (near the free million), about $1.70 a month above the free tier at 50. Each listing is also a round trip per discovery (2.4 s at 30 device ids). A retired device's final seq, once recorded, lets a reader that has applied it stop listing its prefix; its segments must stay (history, version-1 readers). Until then, a reader could list devices that have been silent for a month less often (open question 8).
- **Snapshot formats.** Pruning keeps the two newest snapshots of each format forever, for readers that know no newer format; device tracking can tell when none remain.
- **Archiving.** If history should ever leave `ops/v1/`, device tracking must first show that no version-1 device remains and that every device has applied what is moved.
- Nothing for tombstones.

### Requirement 5: blob garbage collection

It should stay separate, for four reasons:

1. **It is a policy question first.** Operations are kept forever, and every blob an operation referred to is part of that history (the old contents of an edited note, the data of a deleted node). Whether those may be deleted is the owner's decision (open question 2); if history includes contents, almost nothing is garbage (only blobs uploaded by a device that never uploaded the operation referring to them).
2. **Its hard part is in the upload path, not in compaction.** Deleting a blob races with a device that sets data to the same content: the version-1 engine skips uploading a blob it once saw remotely (`SyncEngine.remoteBlobs` lives as long as the engine, days on a Mac) or found with HEAD just before uploading the segment. A safe collector needs uploaders to bound that cache, to check again after uploading the segment and re-upload if the blob vanished, and a grace period between condemning a blob and deleting it. None of that touches segments or snapshots.
3. **It needs what this design provides.** The `data` rows of a snapshot are the blobs the state at `V` refers to; the segments above `V` are the references since. A collector can be a later step that reads both.
4. **It is not urgent.** R2 charges $0.015 per GB-month above 10 GB free. Metadata is a few MB; garbage blobs cost something only once replaced or deleted data reaches gigabytes.

Local eviction of downloaded blobs is unaffected and can come at any time, as the specification says.

### Requirement 6: object storage only

The design uses PUT, GET, HEAD, DELETE and ListObjectsV2 with prefix, delimiter and start-after, like version 1; it needs no conditional writes, no object timestamps, no lifecycle rules and no other service. Its safety argument rests on PUT and GET succeeding, not on listings being current: a deletion is justified only by segments the compactor wrote or downloaded, so a stale listing can only make it do less.

## Part 3: failure and concurrency analysis

**Crash while merging.** After writing a merged segment but before deleting its inputs, both exist; readers handle overlapping segments already (operations at or below the version vector are skipped, and listing order lets small segments that end earlier be applied first), and the next compaction deletes the inputs by the same rule. A crash among the deletes is the same. Nothing written is ever partial: a PUT either completes or is absent.

**Crash while building a snapshot.** Parts without a manifest are invisible to readers (not complete) and are deleted once a complete snapshot with a larger total exists. A builder that resumes recomputes `V` and may write a different directory; its earlier parts are pruned the same way.

**Crash while loading a snapshot.** The rebuild is recorded in `meta.maintenance` and `sync_state.rebuild_snapshot`; a restarted engine resumes the recorded snapshot, or empties the tables and starts over if that snapshot is gone. Clients refuse to write during a rebuild (version-1 rule), so no own operation mixes with half a snapshot.

**Two devices merging at once.** They write identical merged segments (same block, same bytes, same key; the second PUT rewrites identical content) and delete the same inputs (the second DELETE succeeds on a missing key in R2, S3 and the `file:` store). A compactor whose input was deleted under it gets a 404 and abandons that block for this pass. A compactor that writes a level-1 block after another already merged it into a level-2 block leaves a redundant level-1 segment, deleted by the next pass (it lies inside a checked segment of larger span). No interleaving loses an operation (the chain argument in Deleting segments).

**Two devices building snapshots at once.** At the same `V` they write the same objects. At different `V` they write two valid snapshots; readers take the one with the larger total and pruning keeps both until two newer exist. The cost is one redundant upload. If one builder passes its last check just before another's larger snapshot completes and a pruner deletes its parts, its manifest names missing parts: readers' checks reject it, and pruning deletes it as incomplete.

**A snapshot pruned while a device loads it.** The loader gets a 404, empties its tables and starts over from the newest snapshot. Only the two newest are kept, so this needs two builds during one load, at most one a day.

**A device offline across a compaction.** It lists from its version vector as before. If its next operations were merged, it fetches the merged segment and skips what it has. If the listing it made before going offline is stale, a 404 makes it list again. Its own operations not yet uploaded are unaffected: compaction only reads uploaded segments, and a device's own uploads are always above everything compacted of it. If it crashed between uploading a segment and recording `uploaded_seq`, and the segment was merged meanwhile, its check against the remote finds the merged segment above `uploaded_seq` holding exactly its local operations (merges copy bytes) and advances `uploaded_seq`, as in version 1.

**A device offline across a snapshot.** Nothing changes for it; it catches up from the log. If it rebuilds, it may start from the snapshot.

**Copies of a database.** If two copies uploaded different operations under one `(device, seq)` before either noticed, the conflicting segments stay, and compaction refuses to merge any block where its inputs disagree (condition 3), and reports it; a builder stops that device at the conflict. Compaction never hides which bytes a device wrote.

**Clock skew.** Compaction uses no clock. A builder does not cover operations the drift rule would defer at its clock, and a reader does not load a snapshot whose largest timestamp is beyond its `maxDrift`. Loading advances the clock past every covered operation, keeping the guarantee that an edit made after seeing a value gets a larger timestamp.

**Model checks.** Two randomized models in `calc/` back the two claims everything else rests on. `calc/compactors.py` runs an uploader and one to three compactors interleaved request by request, with stale listings, straddling and oversized uploads, at fan-in 4: in 400 runs no operation was ever without a segment, and after quiescing no segment was nested in another; a variant that justifies deletions by listed segments of any span, without downloading them, loses operations within a few runs. `calc/tombstones.py` generates histories of three devices that sync partially and remove only what they observed, and delivers them in random per-device-ordered interleavings: in 3,000 histories, pruning covered tombstones, loading a snapshot with only uncovered tombstones then applying the rest, and replaying the whole log over a partly loaded snapshot all give the state of a plain replay, while loading one snapshot over the rows of another went wrong in 372. The models cover edge tags (node tags behave the same; data needs no tombstones) and not kept partially decoded operations, whose exception is argued above.

**Invalid and undecodable operations.** Merging copies them. A builder covers invalid operations (as empty, which every reader agrees on) but stops a device before an operation it cannot fully decode; a newer builder covers it later, in a format older readers can read only if the state it adds fits that format.

## Part 4: version-1 devices

A version-1 engine (the macOS service or the iOS app at version 1) meets the new objects as follows:

- **Merged segments**: ordinary segments. It lists those whose seq end is above its version vector, fetches, checks and applies them, skipping operations it has; it may download up to one block it mostly has per device. A version-1 device joining a graph replays the merged log, with far fewer requests than before.
- **Deleted segments**: a segment deleted between listing and fetching is a 404, after which it lists that device again (up to three times per discovery, then it records that the listing was unstable and tries at the next discovery). Compaction runs at most hourly, so this is rare.
- **Its own segments merged**: its check before the first upload compares bytes, which merges preserve; the highest seq end of its segments never drops, so it never decides that the remote lost data.
- **Snapshots**: never seen. Version 1 lists only `ops/` and `ops/v1/…` and fetches blobs by key.
- **A database a newer engine pruned tombstones in** (after a downgrade): correct, since only kept operations' tombstones are ever read again, and those are kept.
- **A rebuild a newer engine started from a snapshot** (after a downgrade, or a version-1 engine opening a newly joined database): it resumes the rebuild by downloading the whole log over the partly loaded rows, which is correct because the log holds every removal; it ignores `sync_state.rebuild_snapshot`.

A version-1 CLI sees only the database: it keeps writing tombstones (harmless), refuses to write while a joined device's first rebuild runs (as for any rebuild), and is otherwise unaffected.

What must never happen to a version-1 device, and why it cannot:

1. **An operation disappearing from `ops/v1/`**: readers behind it would wait at the gap forever. The deletion rule keeps every operation in a segment at all times.
2. **A device's highest seq end dropping below its `uploaded_seq`**: its engine would stop syncing. A corollary of 1.
3. **Different bytes for an existing `(device, seq)`**: the owner would take a new identity for nothing and other devices could diverge. Merges copy bytes and refuse inconsistent inputs.
4. **New object kinds or key formats under `ops/`**: a `v<N>` directory would make version 1 report that an upgrade is needed; unknown keys are ignored but have no place there. Compaction writes only version-1 segments; snapshots live outside `ops/`.
5. **Segments too large to hold**: version 1 loads whole segments into memory; merged segments are at most 4 MiB.
6. **A new `meta.maintenance` value or schema change**: the version-1 Swift engine fails on an unknown maintenance value and the CLI refuses to write. The design reuses `'rebuilding'` and adds only an engine-owned `sync_state` key; `user_version` stays 1.

## Part 5: open questions for the owner

1. **May compaction merge operations it cannot fully decode?** The specification says a device never compacts such an operation, but also that compaction copies unknown data so it survives older devices. Merging copies bytes and needs only identity, so the design merges them (and invalid operations, which the strict reading would leave unmergeable forever). Keeping the strict rule costs blocks holding newer operations staying unmerged until an upgraded device compacts, and leaves every block with an invalid operation unmergeable; snapshots keep the strict rule either way.
2. **Does "the complete history" include old data contents?** If yes, blob garbage collection may only delete blobs no operation ever referred to (nearly nothing), and storage grows with every edit of data. If no, a later collector deletes blobs the current state does not refer to, after a grace period, at the cost of the protocol changes in the upload path described under requirement 5, and old operations then point to lost data.
3. **Snapshot cadence.** The rule (build when the log above the newest snapshot exceeds a quarter of its size, at least 1 MiB) bounds a new device's download at about 1.25 times the snapshot and costs one 6 MB upload every five weeks for the reference fleet. A smaller fraction makes new devices faster and costs more uploads; a fixed interval (weekly) is simpler to explain but uploads 6 MB a week whether or not anything changed.
4. **Compress snapshot parts?** zlib takes the reference snapshot from 6.0 to 3.3 MB. Apple platforms have zlib in Compression; a future engine elsewhere would need a codec. Segments are small and gain little. Without compression the format stays plain CBOR like everything else.
5. **Should iOS compact and build?** The requirement says any device may, and outputs are identical so duplicates are harmless, but without device tracking an iPhone cannot know whether a Mac is doing the work. The design limits iOS to `BGProcessingTask` (usually on power and Wi-Fi). Alternatives: iOS only in the foreground (faster progress, battery and cellular use while the user waits), or iOS only when the merged state lags (needs a remote notion of time the design otherwise avoids).
6. **Prune tombstones locally now?** It is optional: snapshots omit covered tombstones regardless. Pruning keeps the table small (the reference workload with 30 removals a day would otherwise add about 11,000 rows a year, around 0.5 MB locally) and replaces a sentence of the specification; tests that compare tombstones across devices must compare uncovered ones only.
7. **Rebuild from a snapshot by default?** A rebuild repairs damage. Starting from a snapshot is much faster; replaying the log is independent of builders' code (a bug in materialization would be in the snapshot too). The design makes snapshots the default and keeps a log-only rebuild on request; the opposite default makes repairs slow but self-contained.
8. **List dormant devices less often?** Discovery's cost grows with device ids (requirement 4). A reader could list a device whose prefix showed nothing new for 30 days only once an hour, cutting most of the cost now, at the price of seeing a long-silent device's edits up to an hour late. Or wait for device retirement.
9. **Fan-in 16 or 64.** Both are cheap; 16 halves catch-up and new-device requests (54 instead of 104 for a week, 145 instead of 322 objects after a year) for four times as many merge PUTs (6,785 instead of 1,573 a year).

## Part 6: problems found in the existing specification

1. **"A device never compacts an operation it could not fully decode"** (Unknown data is preserved) conflicts with the same paragraph's "compaction copies them, so fields and action kinds added by newer versions survive passing through older devices", and is ambiguous for invalid operations (decoded as invalid, or not decoded?). The design depends on a precise rule: merging needs identity only, snapshots need full decoding (open question 1).
2. **"Tombstones are never pruned in format version 1"** is stronger than the semantics needs: covered tombstones are never read again except by re-applying kept operations. Snapshot correctness depends on this reading (a snapshot does not record removals of tags it covers), so the specification should state it; it also explains why rows of two snapshots must never be combined and why loading a snapshot must drop kept operations it covers.
3. **Rebuilding "downloads and applies every segment as a new device would"** becomes ambiguous once new devices start from snapshots. The design says which (snapshot by default, log on request).
4. **"Compaction will be able to fold old devices' segments into snapshots"** (Discovery) cannot reduce listings: segments must stay under `ops/v1/<device>/` for the history, for version-1 readers and for the check that stops an engine whose remote lost data. The growing listing cost needs device retirement (requirement 4).
5. **The claim that "a 30-second listing per device costs well inside the free allowance"** holds for few device ids; a discovery costs one Class A request per device id plus one, and ids only accumulate (840,000 a month at 30 ids for the reference fleet).
6. **The invariant that every uploaded operation stays in object storage** is only implicit (in the check of `uploaded_seq` against the remote). Compaction and any future archiving depend on it; the specification should state it.
7. **No maximum segment size that readers must accept** is stated. Version 1 loads whole segments into memory; merged segments rely on the 4 MiB target (a single larger operation alone, up to 64 MiB), which the specification should make a reader requirement.
8. **Blob presence is cached for the engine's lifetime** (an implementation detail the specification's "checking with HEAD" permits). It is harmless while blobs are never deleted, and is the first thing a blob garbage collector must change.
9. **The placeholder's argument for uncoordinated compaction** ("a deleted segment's operations are in the new one") is right but incomplete: with several compactors, merged segments become inputs of other merges, a merge can produce a segment identical to an input, and version-1 uploads straddle any block boundary. The deletion rule (strictly larger span, written or checked) covers all three.
