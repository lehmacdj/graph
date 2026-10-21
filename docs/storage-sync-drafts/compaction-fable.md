# Compaction and snapshots

Design for the section that replaces "Compaction (not in version 1 of the implementation)" in `docs/storage-sync.md`. Sections 1 to 7 are written as spec text (normative, one source line per paragraph) and are meant to be pasted; sections 8 to 12 are the analysis the brief asked for and are not spec text.

## 0. Summary

Nothing is ever removed from the history: compaction only re-packs a device's segments into larger ones and deletes the small segments whose bytes it has copied. Merged segments are ordinary version-1 segments under `ops/v1/<device>/`, so version-1 devices read them as they read any segment, and the discovery rule that was designed for this (`start-after` by last seq, overlap tolerated, 404 means relist) does the rest.

Merging follows fixed, aligned blocks of sequence numbers (64 operations, then 4,096, then 262,144), so that two devices that compact at once produce byte-identical objects under identical keys and never need to coordinate. Blocks that would exceed 16 MiB are left as they are.

Snapshots live under a new prefix, `snapshots/v1/`, which version-1 devices never list. A snapshot is the materialized state plus the version vector of a device that holds no undecoded operation; a new device loads the newest one and then catches up from segments. Snapshots are disposable (the history is the truth), so their format is not permanent and old ones are deleted.

A device that has been offline catches up for any length of absence, because the history stays complete; the only cost of compaction to it is downloading at most one merged block per level per device beyond what it needs (about 600 KB per device in practice). No time-based rule is needed to meet the one-week target.

Tombstones turn out to be prunable locally without any coordination: a tombstone matters only until the operation that created the tag has been applied. The rule is three lines in the apply path and makes the tombstone table transient; it also makes snapshots small. Blob garbage collection stays separate, for reasons given in section 6.

## 1. Invariants

Everything in this design maintains these, at every instant, whatever crashes or concurrency occur:

- **History is complete.** For every device `D` and every seq `s` from 1 to the highest seq of `D` in object storage, some object under `ops/v1/<D>/` holds operation `(D, s)` with its original bytes. Nothing in this design deletes an operation's bytes from object storage; compaction deletes only objects whose every operation is also held, byte for byte, by another object that already exists.
- **Objects are immutable and keys are content-named.** A merged segment is a segment: the same format, key shape and validation rules as an uploaded one. A retried or concurrent write of the same content writes the same key with the same bytes.
- **No new object format version under `ops/`.** Version-1 devices list only `ops/v1/` and report an upgrade whenever another directory appears under `ops/`; this design adds none. Its new objects live under `snapshots/`, which version-1 devices never list.
- **The local tables remain the local truth** and remain a function of the operations in object storage plus the own operations not yet uploaded; a snapshot is a cached value of that function, never a new source of facts.

The constants in this section are policy, not format: block base 64, merged-segment cap 16 MiB, snapshot cadence 7 days or 4,096 operations, two snapshots retained. Changing them later needs no migration; a different block base only yields merged segments that overlap older ones, which readers tolerate.

## 2. Compaction of segments

### Blocks

Seqs of one device are grouped into **blocks**: the level-`k` block with index `n` (for `k ≥ 1`, `n ≥ 0`) covers seqs `n·64^k + 1` through `(n + 1)·64^k`. Level 1 is 64 operations, level 2 is 4,096, level 3 is 262,144; levels above 3 are defined the same way but never merge in practice (see the cap). Every block of level `k` is the union of 64 blocks of level `k − 1`.

A block is **complete** when the device's segments in object storage cover every seq in it (since uploads are strictly in seq order, this means its last seq is at most the device's highest seq in the listing). A complete block is **merged** when one segment holds exactly its range.

**Merged segment.** The merged segment of a block is the version-1 segment `[1, graph id, device, first seq, last seq, [op bytes ...]]` holding the block's operations in seq order, each with the bytes it has in object storage, encoded deterministically; its key is the ordinary segment key, so it is `ops/v1/<device>/<last seq>-<first seq>-<content hash>.seg`. Two devices that merge the same block produce the same key and the same bytes.

**The cap.** A block whose merged segment would exceed 16 MiB (16,777,216 bytes) is never merged; its lower-level blocks and raw segments stay. The cap bounds what any reader (including a version-1 iOS device, which decodes a whole segment in memory) must hold at once, and bounds the download a device wastes when its version-vector entry falls inside a merged block. Seed operations (up to 4 MiB each) make the first blocks of a large graph exceed the cap; they stay as uploaded, which costs a few objects.

**Which seqs a segment may cover.** The engine cuts upload segments at block boundaries as well as at 4 MiB: a segment never holds both seq `64·n` and `64·n + 1`. This is a change to the upload policy for upgraded engines, not to the format; segments written by version-1 engines may straddle a boundary and are handled below.

### A compaction pass

A device runs a compaction pass at most once per 24 hours, after a successful discovery, with a random offset per device so that devices do not run in step; a pass needs network and object-storage credentials and is therefore engine work (the service or the embedded engine). A pass has a time budget (10 minutes for the service, 20 seconds in the iOS foreground, the task's remaining time in a `BGProcessingTask`) and stops between steps when it is spent; it resumes in a later pass from a fresh listing. A pass is skipped on a constrained network (iOS Low Data Mode or an expensive network).

The pass lists `ops/v1/` with delimiter `/` and then, for each device, every key under `ops/v1/<device>/` (no `start-after`); keys that are not segment keys are ignored. For each device it then takes the levels in ascending order and, for each complete block that is not merged, or that is merged while other listed segments still hold seqs inside it (leftovers of an interrupted pass), performs a **merge step**:

1. Fetch every listed segment that holds any seq of the block and validate each as a reader does (content hash, graph id, device, range, operation ids). A step fetches at most 128 objects; a block that needs more waits until the lower levels have been merged (which the same pass does first, because levels ascend). If a fetch returns 404, the pass relists the device and starts the step again; after 30 seconds of relisting it gives the device up for this pass.
2. If two fetched segments disagree on the bytes of one operation, record the error ("two databases wrote as device `D`; operation `s` exists in two versions") and skip every block containing that seq, now and in later passes, until the user resolves it. If a fetched segment is invalid, record the error, skip the blocks it touches, and never delete it.
3. If the block's merged content would exceed the cap, skip the block.
4. Build the merged segment and upload it (one `PutObject`; a retried upload writes the same key with the same content). If the listing already holds the merged segment (another device wrote it, or this device crashed after writing it), fetch it instead and compare it with the sources operation by operation.
5. Record the sources as **redundant**: every fetched segment whose operations all lie inside the block, since the pass has compared each of their operations with the merged segment's bytes. A segment that straddles the block's boundary (written by a version-1 engine) is redundant only once the pass has also fetched the merged segment of the neighbouring block and compared the straddling operations with it; it fetches that segment for the purpose (one object of at most 16 MiB, in practice some kilobytes).

After the last merge step for a device, the pass deletes that device's redundant segments in as few `DeleteObjects` requests as possible (1,000 keys each). Deleting after all of a device's merges, in a batch, keeps the window in which a reader of that device sees a listed key disappear to one moment per device per pass. A delete of a key that another compactor already deleted succeeds.

A pass never deletes a segment that it has not fetched and compared in that pass; never deletes the only object holding any operation; never deletes or rewrites an invalid segment; and never touches `blobs/`.

**What a compactor needs locally: nothing.** Merging copies bytes and needs no decoding beyond reading each operation's device and seq (keys 1 and 2, which are permanent), so a device may merge operations it cannot apply, including operations of an unknown format version; this refines "a device never compacts an operation it could not fully decode", which from here on is a rule about snapshots.

### Reading after compaction

Discovery is unchanged for version-1 devices. Upgraded engines change the retry rule: when a listed segment answers 404, the engine relists the device and continues; it gives up the device for that discovery only after 30 seconds of relisting (version 1 gives up after three relists, which a long compaction pass can exhaust).

For a device whose version-vector entry `v` falls inside a merged block, discovery lists that block's merged segment (its last seq is above `v`) and the device downloads it whole and skips the operations up to `v`. Since blocks of one level are disjoint and aligned, at most one block per level per device contains `v`, so the wasted download is at most one merged segment per level per device, at most the cap each.

## 3. Snapshots

### Layout

```
snapshots/v1/<sum of version vector>-<content hash>.snap
```

`<sum of version vector>` is the sum of the entries of the snapshot's version vector, zero-padded to 20 digits (it is below 2^63; a writer whose sum is not writes no snapshot); `<content hash>` is the first 16 bytes of the BLAKE3 hash of the object, 32 hex digits. The sum orders snapshots well enough to choose one: a snapshot whose version vector dominates another's has the larger sum, and two snapshots of the same state have the same key. The `v1` component is the snapshot format version. **Snapshot formats are not permanent:** a snapshot is derivable from the history and is deleted by later writers, so a new format simply uses a new directory, which readers that do not know it ignore (they replay instead).

### Content

A snapshot is one deterministically encoded CBOR array, using only the types that operations use (unsigned integers, byte strings, text strings, arrays, maps with unsigned-integer or byte-string keys, `null`):

```
[ 1,                              format version
  graph id (bytes16),
  version vector:                 map device (bytes16) → seq (uint)
  clock: [wall, counter],         the writer's HLC state
  edges:      map device → array of [seq, idx, s, l, o]
  nodes:      map device → array of [seq, idx, n]
  tombstones: map device → array of [seq, idx]
  data:       array of [n, hash (bytes32) or null, size (uint) or null,
                        hlc wall, hlc counter, device (bytes16), idx] ]
```

Rows are grouped by device to avoid repeating 16 device bytes per row, sorted ascending by `(seq, idx)` within a device (data rows by `n`), without duplicates. The maps have an entry for every device that has rows. A snapshot's `tombstones` hold only the tombstones that matter (section 4): tags `(A, s, i)` with `s` above the version vector's entry for `A`.

The snapshot is the writer's materialized tables at a single instant, together with the version vector at that instant: the state obtained by applying exactly the operations the version vector names. Its `clock` is the writer's `(hlc_wall, hlc_counter)` at that instant.

A reader validates a snapshot before using anything from it: content hash against the key, format version, graph id, sum against the version vector, every integer below 2^63 (counters below 2^32), every node field a NID, text without U+0000, every device of a row present in the version vector, every tombstone seq above its device's entry, rows sorted and unique, and a size present exactly when the hash is. A snapshot that fails is not used and the error is recorded.

### Writing a snapshot

A device may write a snapshot only from a state in which it holds no operation that it could not fully apply: in one read transaction it checks that `meta.mode` is `synced`, `meta.maintenance` is `NULL` and `op` is empty (no own operation above `uploaded_seq`, so every operation the state reflects is in object storage; no kept partially decoded operation, so the state is exactly what the operations mean), and reads the tables, the version vector and the clock. Operations in `deferred` do not prevent a snapshot: they are not applied, and the version vector says so, so a device that loads the snapshot defers them itself.

The engine writes a snapshot after a successful discovery when it is eligible and one of these holds: there is no valid snapshot; the newest snapshot (by sum) was uploaded more than 7 days ago (the listing's `LastModified`) and the device's version vector is above it in some entry; or the device's version vector exceeds the newest snapshot's by 4,096 or more operations in total. It checks at most once per 24 hours, with the same per-device random offset as compaction. The user can also ask for one (`graph-syncd snapshot`, surfaced through `ge`).

The write is one `PutObject`. After it succeeds the writer lists `snapshots/v1/` and deletes every snapshot except the two with the largest sums (keeping the previous one is insurance against a writer bug). A writer that crashes between the two steps leaves extra snapshots, which the next writer removes.

Writing a snapshot reads every live row, which must not hold a write lock: WAL gives the read transaction a consistent view while clients keep writing. Encoding and uploading the model graph's snapshot (section 9) takes a few seconds.

### Loading a snapshot

A device loads a snapshot in exactly two situations: when it is new (`add-graph --join` created an empty synced store and its version vector has no entry for any device but its own) and when it rebuilds. Both are the rebuild procedure with a new first phase; version 1's join becomes a rebuild of an empty store.

1. In one transaction, set `meta.maintenance = 'rebuilding'` and empty the materialized tables, the version vector and `deferred`, keeping `op` (this is `beginRebuild`; it reuses the existing maintenance value, which both current binaries accept, and the CLI's message for it is close enough: "the graph is being rebuilt from the remote; try again shortly").
2. List `snapshots/v1/` and take the snapshots in descending order of sum. Fetch and validate the first; on 404 relist; on failure record the error and try the next; with none valid, go to step 5 (a full replay, as version 1 does).
3. If the snapshot's `clock` is more than `maxDrift` ahead of the local clock, do not load it (applying its state without advancing the clock past the bound is exactly what the clock rules forbid); record the skew and go to step 5, which defers the offending operations individually and applies the rest. If the snapshot's version vector has an entry for the own device above `next_seq − 1`, this database is a copy that the marker missed: take a new identity first, as the engine's double-check does.
4. Insert the snapshot's rows in transactions of about a second each (`maintenance` stays set throughout, so readers know the state is incomplete): edge and node tags (`INSERT OR IGNORE`), tombstones (`INSERT OR IGNORE`, also deleting any live tag they name), data rows (the last-writer-wins comparison of "Applying an operation", so that an own row written before the load wins or loses correctly). If `sync_state.pin_all` is set, insert a pinned want for every data hash. In the last of these transactions, set the version vector to the snapshot's (for the own device, the larger of the snapshot's entry and the current one) and advance the clock by the receive rule from the snapshot's `clock`.
5. Download as a new device would (discovery from the version vector, which now skips everything the snapshot covers) and finish as `finishRebuild` does: apply the kept `op` rows and clear `maintenance`.

An engine that starts and finds `maintenance = 'rebuilding'` resumes from step 1, not from step 5 as version 1 does: emptying again is cheap and makes a load interrupted in step 4 safe. (Version 1 resumed from step 5 because applying segments is idempotent against the version vector; a half-loaded snapshot with an empty version vector is not.)

A rebuild forced by the user may skip snapshots (`graph-syncd rebuild --from-history`), which is how a suspected snapshot is checked: rebuild one device from history and compare its tables with another device's.

A snapshot written by a newer program version is loadable by an older one as long as the state fits the schema the older one knows; a state that needs new tables or columns must be written under a new snapshot format version, which older readers ignore. The writer's format version therefore says which schema the snapshot's state needs, not which program wrote it.

## 4. Tombstones

**Retention rule.** In synced mode a tombstone for tag `(A, s, i)` is kept exactly while `s` is above the version vector's entry for `A` or operation `(A, s)` has a row in `op`. Concretely: a removal that kills tag `(A, s, i)` inserts a tombstone only if that condition holds (it still deletes the live tag); applying operation `(A, s)` deletes the tombstones `(A, s, *)` unless the operation is kept in `op`; deleting an operation from `op` (an own operation once uploaded; a kept operation once an upgrade has re-applied it) deletes its tombstones. Version-1 devices keep every tombstone; the rule is local and the two behaviours mix freely.

**Why this is safe.** A tombstone changes the state only when an add action with its tag is applied later. An add with tag `(A, s, i)` is applied only (a) by applying operation `(A, s)` on the normal path, which requires the version vector's entry for `A` to be `s − 1`; (b) by re-applying operation `(A, s)` from `op` after an upgrade; or (c) during a rebuild or a snapshot load, which start from empty tables and an empty version vector and recreate tombstones as they go. Once the entry for `A` is at least `s` and `(A, s)` is not in `op`, none of these can happen again, so the tombstone can never matter; while either holds, the tombstone is kept. Taking a new identity re-numbers own operations above `uploaded_seq`, which are in `op`, so their tombstones are still present to be re-numbered. Invalid operations never add. Copies that wrote different operations under one `(A, s)` are skipped as duplicates once the entry passes `s`, whichever version a device applied.

**Effect.** Tombstones no longer grow with the history. What remains at any time is the set of removals that arrived before their adds, which empties as the adds arrive; two devices that have applied the same operations have the same tombstone set, so the end-to-end dumps still compare equal. Snapshots carry only this set. Device retirement therefore needs nothing from tombstones; requirement 4's "tombstones may grow indefinitely for now" is no longer needed.

The `MaterializedSnapshot` used by the GraphKit tests compares tombstone rows; under this rule it compares the retained set, which is the same on devices that applied the same operations, so the tests need no change in principle, but fixtures that count tombstones will.

## 5. History, cold storage and device prefixes

The history stays under `ops/v1/` forever and nothing in this design moves it. Colder storage is a bucket lifecycle rule on `<root>ops/v1/` (R2: transition to Infrequent Access after an age), which changes an object's storage class and not its key, so readers are unaffected except for retrieval fees on old segments that a rebuild from history or a long-offline device reads. The rule's age should exceed 90 days: Infrequent Access bills a 30-day minimum, and segments younger than about 60 days are the ones compaction deletes (raw segments within a day, level-1 segments when their level-2 block completes, about 40 days at the model graph's rate). At the model graph's size (13 MB of history a year) the saving is well under a cent a year, so the owner can leave it unconfigured; the design permits it.

Every device id that ever wrote keeps its prefix (requirement 1 forbids folding it away), and every discovery lists every prefix. Retirement of devices (later) should add a marker that lets engines stop listing a retired device's prefix; until then the engine may list a device's prefix less often when the device has not written for a long time (for example once an hour after 30 days without a new segment), at the cost of up to that interval of latency when such a device writes again. See section 11 on the cost of per-prefix listings.

## 6. Blobs

Blob garbage collection stays out of this design. The reasons:

- Under requirement 1 the history keeps every set-data action, and every such action refers to a blob. Deleting any blob that an operation refers to therefore loses part of the history's meaning (the content a node had at some time), which is a product decision, not a storage one; and keeping all of them costs little: a note edited 100 times a day at 5 KB a version is 180 MB a year, about 3 cents a year at R2's storage price. Large blobs are rarely re-edited.
- The blobs that can be deleted without losing anything are orphans: blobs that no uploaded operation refers to (an upload that crashed between the blob and its segment). They are rare and small, and finding them needs the set of every blob the whole history refers to, which only a replay or an index maintained from the first operation on provides. Neither exists yet and compaction does not need either.
- The hazards of deleting blobs are independent of compaction: the window between a blob's upload and its segment's; a new set-data that refers to an old blob the writer found present (so did not re-upload) and a collector deleted in between; an offline device whose unuploaded operation refers to a blob only it has. They need a grace period, a re-check (`HEAD` and `LastModified`) just before each delete, and a repair rule.

What a later collector will take from this design: the newest snapshot's `data` rows are the set of blobs the current state refers to, which is the reference set for "delete blobs the current state no longer refers to, older than a grace period" if the owner chooses that policy; and the engine should get a **blob audit** (weekly: list `blobs/v1/`, re-upload any blob that its `data` rows refer to, that it holds, and that is missing remotely; join step 5 does this once already), which makes any deletion mistake self-healing wherever a device still holds the blob. Local eviction of downloaded blobs (iOS) remains safe at any time with one addition: never evict a blob referred to by an own operation above `uploaded_seq`.

## 7. Version-1 devices

A device running version 1 meets these new things:

- **Merged segments.** Ordinary version-1 segments; it applies them and skips the operations it has. When its entry for a device falls inside a merged block it downloads that block whole, at most 16 MiB; it decodes segments in memory, which the cap keeps within what it already tolerates (a single operation may be 64 MiB).
- **Deleted segments.** A listed key that answers 404 makes it relist the device, up to three times per discovery, then record `listingUnstable` and retry at its next discovery (2 seconds, doubling to 5 minutes). It loses nothing: the version vector advances only for applied segments. Batched deletes (one moment of churn per device per pass) make exhausting three relists unlikely; a device catching up on a long backlog during a pass may see the error once.
- **`snapshots/`.** Never listed, so invisible.
- **Pruned tombstones, boundary-aligned uploads.** Local, or ordinary segments.

What must not happen to it, and why it cannot:

- **A gap in a device's history or a drop in a device's highest seq.** Its own-remote check stops syncing for good if its highest own seq in object storage is below `uploaded_seq`, and every device defers forever behind a missing seq. Compaction uploads before it deletes, deletes only segments whose every operation is held by an object that already exists, and never deletes a whole prefix.
- **Different bytes for an own seq above its `uploaded_seq`.** Its own-remote check would take a new identity. Merged segments copy bytes verbatim, and conflicting duplicates are left alone and reported, never resolved.
- **A newer directory under `ops/`.** It would report an upgrade every hour while continuing to sync from `ops/v1/` only, silently missing anything written elsewhere. This design writes nothing new under `ops/`.
- **An object it cannot hold in memory.** The 16 MiB cap.
- **Being told it is a copy because of a merged segment.** Its own-remote check lists own segments above `uploaded_seq` and compares only seqs above the confirmed point with its local operations; a merged segment that includes those seqs holds exactly the bytes it uploaded (it is the only writer of its device id), so the check confirms rather than rejects, including after a crash between an upload and recording it.

## 8. Failure and concurrency analysis

**Crash or kill mid-pass.** Every intermediate state is valid: after a merged `PutObject` and before the deletes, the block is held twice (any later pass, on any device, fetches, compares and deletes the sources); during a `DeleteObjects`, some sources are gone and some remain, which is the same state; before a `PutObject`, nothing changed. A pass holds no local state that needs recovery: each pass starts from a fresh listing. On iOS a pass ends between steps when its time is spent, which is the same as a crash after a step.

**Crash during snapshot work.** `PutObject` is atomic: the object exists whole or not at all. A crash before pruning old snapshots leaves extra ones; the next writer prunes to two. A load interrupted in step 4 leaves partial tables with `maintenance` set and an empty version vector; the engine resumes from step 1.

**Two devices compacting at once.** Aligned blocks and verbatim bytes make their merged segments identical in key and content; a second `PutObject` of the same key is harmless, and a delete of a key the other already deleted succeeds. Where their listings differ (one lists a block as complete that the other does not yet, or one finds the merged segment the other just wrote), each either merges or finds the merged segment and verifies against it; where one deletes a source the other is about to fetch, the other sees 404, relists, and finds the block merged. No overlap between merged segments arises, because block ranges are fixed; the only overlaps in the bucket are version-1 straddlers, which merge away.

**A compactor and a reader (version 1 or 2).** Covered in section 7: 404 means relist, and the reader always finds every operation it needs, since coverage holds at every instant.

**A compactor and the device being compacted.** A block is complete only after the device has uploaded every seq in it, so the compactor never races an in-flight upload for the same seqs; the device's own-remote check accepts merged segments (section 7); a merged segment never changes the device's highest seq.

**A compactor and a copy that slipped through.** Two databases writing different bytes as the same `(device, seq)` is the one case the format cannot repair; version 1 keeps whichever a reader saw first. The compactor refuses to merge any block containing such a seq and reports it, so both versions stay in the bucket for the user to look at. The snapshot writer is unaffected (it writes what it applied).

**Two devices writing snapshots at once.** Same state, same key; different states, two snapshots of which the two largest sums survive; a loader that picked one that a writer then deleted sees 404 and relists. Incomparable version vectors (each device ahead of the other in some entry) are fine: a loader catches up from either.

**A device offline across a compaction.** It is the catch-up case: it lists each device above its entry, downloads what it lacks plus at most one merged segment per level per device that straddles its entry, and skips the duplicates. There is no deadline after which it cannot catch up. Numbers in section 9.

**A device offline across a snapshot.** Snapshots are loaded only by new or rebuilding devices, so an existing device never notices one.

**A version-1 device throughout.** Section 7.

**Object storage semantics relied on.** Listings reflect completed `PutObject` and `DeleteObjects` calls (S3 and R2 are strongly consistent for both); a `PutObject` is atomic; `DeleteObjects` takes up to 1,000 keys; `LastModified` is returned in listings. No conditional requests, versioning or locks are needed.

**Credentials now include delete.** Version 1 never deleted an object; compaction and snapshot pruning do, so the token must allow `DeleteObject(s)`. A buggy or compromised compactor could then delete history, which the bucket alone cannot undo (R2 has no object versioning). The design's own guards are that a pass deletes only keys it fetched and compared in that pass and never the only holder of an operation; beyond that the owner may want a periodic copy of the bucket elsewhere (an `rclone sync` from the Mac, or a second bucket), which is also the only protection the history has against the bucket being lost, as the re-seeding section already assumes.

## 9. Requirements, with numbers

**Model graph G**, taken from `scripts/generate-node-files.py`'s shape at a realistic size: 50,000 nodes, 100,000 edges, data on 1,000 nodes (1 in 50); three devices (a Mac, an iPhone, an iPad); 100 operations per device per day, 300 a day in all, which is heavy daily use of the CLI (each command is one operation). Encoded sizes from the operation format: an add-edge action about 41 bytes (two 12-character NIDs, an 8-character label), add-node 17, remove-edge with one tag 65, set-data 55, operation envelope 41, so a typical operation (add-node plus add-edge) is about 100 bytes and the average is taken as 120; a segment envelope adds about 45 bytes plus 2 per operation, so a raw single-operation segment is about 170 bytes. A year is 110,000 operations, 13 MB of operation bytes, 19 MB as raw segments.

Request latency from a phone to R2 is taken as 60 ms with 8 downloads in flight; SQLite inserts at about 100,000 rows a second inside a transaction. Prices are R2's published ones at the time of writing: class A requests (`PutObject`, `ListObjects`) $4.50 per million after 1 million free a month, class B (`GetObject`, `HeadObject`) $0.36 per million after 10 million free, deletes free, storage $0.015 per GB-month, egress free.

| Quantity | Version 1 today | With compaction | With compaction and snapshots |
|---|---|---|---|
| Objects under `ops/v1/` after one year | 110,000 | at most 63 raw + 63 level-1 + 9 level-2 per device, about 400 | same |
| Objects after ten years | 1,100,000 | about 650 | same |
| New device joining after one year: requests | 110 list pages + 110,000 `GET` | 4 lists + about 400 `GET` | 5 lists + 1 `GET` of 5 MB + about 220 `GET` |
| New device: bytes | 19 MB | 19 MB | about 5.5 MB |
| New device: time (phone) | about 15 minutes of `GET`s plus applying 110,000 operations (about 20 s) | about 5 s of `GET`s plus 20 s applying | about 3 s of `GET`s, about 3 s inserting 150,000 rows, plus applying at most a week of operations (about 1 s) |
| Device offline 1 day: requests, bytes | 4 lists + up to 300 `GET`, 50 KB | 4 lists + up to 100 raw + 2 level-1 `GET` per device, under 100 KB | same (existing devices never load snapshots) |
| Device offline 7 days: requests, bytes | 4 lists + up to 2,100 `GET`, 360 KB | 4 lists + at most 63 raw + 11 level-1 per device (about 220 `GET`), plus at most one level-2 segment per device (600 KB) if one was merged across its entry | same |
| Device offline 30 days: requests, bytes | 4 lists + 9,000 `GET`, 1.5 MB | at most 63 + 47 + 1 per device (about 330 `GET`), 1.5 MB + at most 1.8 MB waste | same |
| Device offline 1 year | 110 list pages + 110,000 `GET` | about 400 `GET`, 19 MB + at most 1.8 MB waste | same |
| Compaction cost per day (3 devices) | — | 4 list pages, about 5 level-1 merges (320 `GET`, 5 `PUT`, 5 `DeleteObjects`); a level-2 merge every 41 days per device (64 `GET` of 10 KB, one 600 KB `PUT`) | plus one 5 MB `PUT` and a few deletes a week |
| First pass over a year of version-1 history (the Mac) | — | 110 list pages, 110,000 `GET` (about 15 minutes at 8 in flight), 1,700 level-1 + 27 level-2 `PUT`, 110 `DeleteObjects`; within the 10 million free class-B requests | — |
| Snapshot of G | — | — | about 5.1 MB: edges 4.1 MB (41 bytes a row), nodes 0.95 MB, data 78 KB, tombstones and header negligible |
| Snapshot of 10×G (1,000,000 edges) | — | — | about 51 MB; see open question 1 |

Requirement by requirement:

1. **History preserved forever.** No operation's bytes are ever deleted (section 1); the history stays under `ops/v1/` and may be moved to a colder storage class in place (section 5). Cost of keeping it: 13 MB a year for G, about 0.2 cents a year.
2. **Any device compacts and snapshots.** Every step is bounded (a merge step fetches at most 128 objects and writes at most 16 MiB; in practice a level-1 merge is 64 small `GET`s, a 10 KB `PUT` and a `DeleteObjects`, about 3 to 5 seconds on a phone; a level-2 merge is 64 `GET`s of 10 KB and a 600 KB `PUT`, 5 to 10 seconds; a snapshot of G is a 5 MB `PUT`, 2 to 10 seconds). A pass stops between steps and needs no cleanup, which is what iOS background time requires; the Mac service does the bulk of the work because it runs all day and runs first after a discovery, but nothing depends on it.
3. **Offline catch-up.** Unconditional: a device catches up after any absence, because the history is complete. The cost compaction adds is at most one merged segment per level per device that straddles its entry: at most about 10 KB (level 1) + 600 KB (level 2) per device for G, and at most the 16 MiB cap per level in the worst case. For the one-week target this means about 220 requests and under 2 MB in all, which is seconds; for 24 hours, under 100 KB. There is no trade-off to decide: a time-based "do not merge recent segments" rule was considered and dropped, because it would only save that bounded waste at the price of more small objects lingering.
4. **Tombstones.** Section 4 makes the table transient with a local rule; retirement needs nothing from tombstones. What retirement will need from this design: a marker per retired device so that engines stop listing its prefix (section 5); a retired device's segments stay, and its version-vector entry stays in snapshots (about 20 bytes each).
5. **Blob garbage collection.** Stays separate; section 6 says why and what a later collector takes from here (the snapshot's `data` rows as the reference set, the blob audit, the eviction caveat).
6. **S3-compatible storage only.** Coordination comes from content-named, deterministic objects and idempotent requests; the design uses `PutObject`, `GetObject`, `HeadObject`, `ListObjectsV2` (with `LastModified`) and `DeleteObjects`, and no conditional headers, versioning, locks or lifecycle features (the optional cold-storage rule is bucket configuration, not part of the protocol).

## 10. Open questions for the owner

1. **Snapshot as one object, or in parts.** One object is simplest and is 5 MB for G, but a reader decodes it in memory: at about 300,000 edges a snapshot passes 16 MiB, and 10×G is 51 MB (perhaps 150 MB of memory on iOS while decoding). The alternative is a manifest object naming content-addressed part objects of at most 16 MiB (which also makes unchanged parts, such as a retired device's rows, reusable between snapshots). Trade-off: implementation and an extra layout now versus a format change later, which is cheap because snapshot formats are not permanent (a new `snapshots/v2/`). Recommendation: one object now; parts when a graph approaches 300,000 edges.
2. **Adopt tombstone pruning now.** Section 4 is a local change with a short safety argument, but it changes a rule the spec stated as "never pruned" and asks the reviewers to check the argument against both implementations (including `takeNewIdentity`, upgrade re-apply and the tests' tombstone comparisons). Trade-off: a small reviewed change now and small snapshots, versus unbounded tombstone tables and snapshots that carry every removal ever made. Recommendation: adopt.
3. **Blob policy.** Keep every blob any operation ever referred to (recommended; costs cents) or, later, delete blobs the current state no longer refers to after a grace period (loses the content of past versions; needs the audit and re-check rules of section 6). This decides whether "history forever" includes data contents.
4. **Who runs passes.** All devices, as required, with iOS limited to the foreground or a `BGProcessingTask` and never on constrained networks; or the Mac service only, with iOS merely eligible. Trade-off: with the Mac only, a household without a running Mac never compacts; with all devices, iOS spends a few seconds and under a megabyte of data a day. Recommendation: all devices with the iOS limits.
5. **Cadences.** Compaction once a day per device; snapshots when the newest is 7 days old or 4,096 operations behind; two snapshots kept. Faster snapshots cost a 5 MB upload each and save a new device at most 4,096 operations of catch-up (about 1 s); slower ones the reverse.
6. **Block base and cap.** 64 and 16 MiB. A base of 256 halves the long-term object count but leaves up to 255 raw segments per device at any time and makes level 2 (65,536 operations, about 8 MB) the catch-up waste unit; a cap of 32 MiB would let larger blocks merge at the price of larger reader memory. Changing either later needs no migration.
7. **Boundary-aligned upload cuts.** A one-line change to the upload policy that keeps new segments from straddling blocks, so that the straddler handling in merge steps is exercised only on version-1 history. Recommendation: yes.
8. **Delete rights.** The token gains `DeleteObject(s)`; the owner may want a periodic copy of the bucket (also the only protection against losing the bucket). Trade-off: a cron job or second bucket versus accepting that a compactor bug can destroy history.
9. **Listing cadence for idle device prefixes** (section 5): list prefixes idle for 30 days only hourly, saving one class-A request per idle prefix per discovery, at the cost of up to an hour's latency when such a device writes again. Reinstalls make idle prefixes accumulate.
10. **Rollout order.** Deploying the version-2 reader (30-second relisting, boundary cuts, tombstone rule, snapshot loading) everywhere before enabling passes avoids the version-1 `listingUnstable` noise during the first large pass; or enable passes at once and accept a few recorded errors on version-1 devices.

## 11. Problems found in the existing specification

- **"Compaction will be able to fold old devices' segments into snapshots"** (Discovery) contradicts requirement 1; the sentence should go. Dead prefixes stay and need the retirement marker of section 5.
- **Per-discovery listing cost scales with prefixes, in the expensive class.** Each discovery lists `ops/v1/` plus one request per device prefix ever created, and `ListObjectsV2` is a class-A request on R2. Three live devices at the 30-second interval are about 350,000 listings a month per device, about 1 million for three, which is the whole free class-A allowance; the spec's "well inside the free allowance" assumed one request per discovery and the idle back-off. Reinstalls add prefixes. Section 5's idle-prefix rule and the retirement marker address it.
- **No rule for two segments that disagree on an operation's bytes** (two copies passing the double-check at once). Readers keep whichever they saw first and the spec says the copies diverge for good, but nothing says what any later process does with the second segment. Section 2 refuses to merge and reports; the spec should say the same for readers (record it) rather than leave it implicit.
- **No maximum segment size for readers.** The 4 MiB figure is an upload target and the 64 MiB figure is a per-operation limit; a reader's memory bound is unstated. The cap in section 2 fills this for merged segments; the spec should state what a reader must be able to hold (at least one 64 MiB operation in a segment of its own).
- **Discovery's relist limit of three** is a count, not a time, so a long compaction pass can exhaust it; section 2 changes it to 30 seconds for upgraded engines.
- **"A device never compacts an operation it could not fully decode"** conflates merging (byte copying, always safe) with summarizing (snapshots). Section 2 and 3 split it.
- **Joining has no maintenance phase.** `add-graph --join` creates an empty synced store that downloads everything while clients may write and readers see a growing partial state; that was tolerable with segment replay but a batched snapshot load needs `maintenance` set, so joining becomes a rebuild (section 3). Both binaries accept `'rebuilding'`; the CLI's message for it fits joining loosely, and the Swift `Maintenance` enum throws on any value it does not know, so no new value should be added.
- **Resuming a rebuild** continues from the download in version 1; with a snapshot load it must restart from emptying the tables (section 3).
- **The clock rule for state that arrives other than as operations** (a snapshot) is undefined; section 3 defines it as the receive rule on the writer's clock, with fallback to replay when it is beyond `maxDrift`.
- **`checkFormats` reports but keeps syncing.** A version-1 device that sees `ops/v2/` records an upgrade error every hour while still applying only `ops/v1/`, so it would silently fall behind devices writing under the newer directory. This design avoids the situation, but the spec should decide whether a device that has seen a newer directory keeps uploading (its writes are still visible to newer devices, so probably yes) and say so.
- **"Tombstones are never pruned in format version 1"** is stated under merge semantics as if it were a format property; it is local policy (section 4).
- **`ObjectInfo` lacks `LastModified`** and `ObjectStore` lacks a batch delete; both are needed (implementation, not spec).

## 12. Implementation notes (not spec text)

- `ObjectStore`: add `lastModified` to `ObjectInfo` (file: endpoints use the file's modification time), and `delete(keys:)` backed by `DeleteObjects` (quiet mode), falling back to one `DeleteObject` per key for stores without it.
- `SyncEngine`: a `compactIfDue` and a `snapshotIfDue` after a successful discovery, with per-graph `sync_state` keys `last_compaction_ms`, `last_snapshot_ms` and `snapshot_loaded` (the key of the snapshot a rebuild started from) for `status`; the 30-second relist rule in `download(_:)`; boundary cuts in `upload(through:)`; `rebuild(fromHistory:)`.
- `GraphStore`: the tombstone rule in `apply`, `markUploaded` and the upgrade re-apply; `loadSnapshot` in batches under `maintenance = 'rebuilding'`; `snapshotEligible()` and `encodeSnapshot()` from one read transaction.
- CLI: the tombstone rule in its apply path (it writes removals in synced mode) and `markUploaded` is engine-side only; `ge` surfaces `graph-syncd snapshot`, `compact` and `rebuild --from-history`.
- Tests: shared vectors for a snapshot's encoding, key and validation failures, and for merged segments (a block merged from raw segments including a straddler); engine tests with the in-memory store for two concurrent compactors, a crash after `PutObject`, a reader during deletion, a version-1 own-remote check against a merged segment, and a join from a snapshot with own operations written before the load.
