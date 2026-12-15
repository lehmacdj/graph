# Compaction and snapshots

Compaction merges small segments, so that devices list and fetch fewer objects. A snapshot lets a device start from a state instead of replaying the whole log. Neither adds facts to the graph. The bucket holds the complete log, and a snapshot is only a cached state at a version vector, so deleting one loses nothing. The order in which reading, merging and building snapshots are built is under Implementation plan. [OPEN: rollout]

## History is complete

For every device `D` with announced head `h`, and every seq `s` from 1 to `h`, some segment under `ops/v1/<D>/` holds operation `(D, s)`, as the same operation that was uploaded (see Operations). **(permanent)** [OPEN: head-across-object-formats] Nothing ever deletes the last segment that holds an announced operation. **(permanent)** This is what writers must keep true. Objects can still be lost through a failure or a deletion, and the repairs for that are under Copies and device identity, and Rebuilding and recovery.

For readers that skip segments ending above `h`, every seq through `h` needs a segment ending at or below `h`. When `h` is positive this implies that some segment ends exactly there. The converse need not hold, and a [restored head can strand a reader](../storage-sync-verification.md#a-restored-head-inside-a-block). [OPEN: restored-head-inside-segment] No reader applies an operation above the head.

## Merging segments

The rules for building blocks and deleting segments are the main choices of the compaction design. They are open as a whole. [OPEN: compaction-design-base]

**Blocks.** For each level `k ≥ 1`, a device's seqs are divided into blocks of `16^k` seqs: 16, 256, 4,096 and so on. Block `j` of level `k` (`j ≥ 0`) holds seqs `j·16^k + 1` through `(j + 1)·16^k`. [AGENT CHOICE: compaction-fan-in]

- The **merged segment** of a block is the segment of that device whose range is the block's. It holds the block's operations in seq order. It is sealed with the compactor's current key, and named as every segment is.
- The **span** of a segment is `seq end − seq start + 1`.
- Compactors with different fan-ins can work beside each other, because the rule for deleting goes by spans and forms, not by levels.

### Building a block

A compactor may write the merged segment of a level-`k` block of device `D` only when all of these hold: [OPEN: compaction-design-base]

1. **Announced.** The block's last seq is at or below `D`'s head, as the compactor last read it. No writer lowers a head, so a head read earlier is normally not above the true one.
2. **Covered by small enough segments.** The listed segments of `D` that overlap the block together hold every seq of the block, and each has a span of at most `16^k`. A segment with the block's own range is an earlier merged segment of it, and is an input like the others. A larger segment that overlaps the block stops the merge, so no block is built underneath a larger one.
3. **Opened.** In this pass, it has fetched and opened each of them, and each passed the checks that a reader makes before it applies a segment (see Object storage: Segments).
4. **The same operations.** Wherever two of them hold the same seq, they hold the same operation (see Operations). Inline content is left out of the comparison only when it agrees with its action's hash and size. If they hold different operations, two databases wrote under one device id. The compactor then writes nothing for the block, deletes none of those segments, and adds a `copy diverged` notice that names the device and the seq.
5. **Small enough.** The merged segment's plaintext, framing included, is at most 4 MiB. [OPEN: segment-cap] A block that would be larger is never merged, and neither is any block that contains it. A compactor may skip a block before fetching only when the plaintext sizes implied by the listed envelope sizes already exceed the limit.
6. **Something new.** The merged segment differs from every input. Either it holds more operations than each input, or it holds some operation in a strictly more reduced form than an input of the block's own range does. A change of key alone is never a reason to write a block again.

A compactor may build a block of any level straight from smaller segments, without building the levels between.

For each seq, the merged segment holds the most reduced form of the inputs that hold it, action by action, which may be none of them. A compactor that keeps the full log includes its own `op` row in that form. Apart from that, operations are copied byte for byte. Building from the local log would save no fetches, because deleting an input requires it to have been opened.

**Keys.** A compactor needs the key of every input, and finds it as any reader does (see Encryption). [OPEN: compaction-design-base]

- If it lacks the key of an input, it leaves that block alone.
- It writes only while it has a current key. A device that is rotated out compacts nothing.
- When an object names a key it cannot read with, it finds the keys again before it goes on. So it never opens an object sealed with a key newer than its current key without first making that key current, and a merge never moves operations back under a replaced key. [OPEN: rotation-confirmation]
- Two compactors with the same block and inputs write the same name and plaintext, even if their keys differ, as long as both keys have the same name key. The bytes may differ, and nothing needs cleaning up.

**Unknown and invalid operations.** Merging uses the operation's identity and the same-operation comparison. The proposal includes operations with unknown fields, kinds or versions. [OPEN: undecodable-operations] It also includes operations known to be invalid. [OPEN: merging-invalid-operations]

- Applying the same-operation rule to unknown versions would make [the fields it reads](operations.md#forms-of-an-operation) **(permanent)** across versions. [OPEN: cross-version-comparison] Even for a version the compactor knows, a new field could [distinguish an input from the combined result](../storage-sync-verification.md#combining-operation-forms). [OPEN: meaning-across-forms]
- If that structure cannot be read, two encodings are the same operation only if their bytes are equal (see Operations: Forms of an operation).
- A compactor never trims an operation that it cannot decode fully. A snapshot never covers one.

**Changes.** Each operation is one change, so a merged segment holds whole changes, and compaction needs to know nothing about where changes end. An operation too large for the cap stays alone in its segment (condition 5).

### Deleting segments

A compactor may delete a segment `X` of device `D` only when, for every operation of `X`, there is a segment `Y` of `D` that the compactor wrote, or fetched, opened and checked, in this pass, and that meets all four conditions below. Different operations of `X` may have different `Y`s. [OPEN: compaction-design-base]

- `Y` holds the operation in a form at least as reduced as `X`'s.
- `Y`'s object name differs from `X`'s. Otherwise the deletion could remove `Y` itself.
- `Y` ends at or below `D`'s head as the compactor read it in this pass. A segment above the head, such as one of an interrupted upload of history, is never fetched by readers, so it can't stand in for a segment they read.
- `Y` **outranks** `X`, in one of these ways:
  - `Y`'s span is larger than `X`'s;
  - `Y` has the same seq range, holds every operation in a form at least as reduced as `X`'s, and some operation in a strictly more reduced form;
  - `Y` has the same seq range and the same forms, and is sealed with a key that replaces `X`'s key, directly or through other keys (see Encryption: Key records). [OPEN: rotation-confirmation, stable-segment-rank]

A compactor never deletes a segment that it cannot open. It also never deletes one just because an object exists under a name it expects: it must have written or opened the `Y`. Under `ops/`, compaction deletes only the segments it has justified this way, and writes only merged segments.

**When a stale witness is safe.** Fix one operation and a minimum reduced form. If every allowed witness outranks its target in a single strict order on object names, then every segment that held the operation in at least that form either survives or has a higher surviving replacement. A deletion preserves this property even if its witness has since been deleted. The witness then has a higher replacement, which also outranks the target and cannot be the target itself. The [proof](../storage-sync-verification.md#compaction-with-delayed-writes) assumes the head does not fall and no outside deletion removes a witness. Under these conditions the passes need no coordination and a crash simply ends a pass after some of its atomic writes or deletions. [OPEN: compaction-design-base]

Span and form depend only on plaintext, but the key that sealed it can change under the same name. Two compactors can therefore justify opposite deletions even when key replacement has no cycles. The [checked example](../storage-sync-verification.md#compaction-with-delayed-writes) loses both objects under the proposed key-only rule. [OPEN: stable-segment-rank]

**Why the form matters.** Suppose a later program with trimming on replaces segment `A` (seqs 33 to 48) with a trimmed segment `A'` of the same range, and deletes `A`. An older compactor had already fetched `A`, and writes its merged segment for seqs 1 to 256 with the untrimmed operation. If only spans counted, it could then delete `A'`, the only trimmed copy, and undo the trim. Instead `A'` stays. A later pass that opens both writes the block for seqs 1 to 256 again, with the trimmed operation, and then deletes both. Until then, readers may fetch the untrimmed form, which costs only space.

**When the replaced-key case matters.** While one name key serves a whole chain of keys, segments with the same range and the same plaintext have the same name, so the name condition already excludes them. The case matters only after a restore that started a new name key, if a compactor later holds a lost key that has been found again and can open segments from both sides of the restore. [OPEN: restore-under-new-key]

**Example.** Seqs 1 to 16 are in segments 1 to 5, 6 to 12 and 13 to 16. A pass fetches the three, writes the merged segment for seqs 1 to 16, and deletes them, since the new segment holds every operation and has a larger span. A second compactor, which had fetched the three a moment earlier, writes the same name and plaintext. It finds the three already gone, which counts as success.

### When compaction runs

Only engines compact. Any engine may compact any device's segments: its own, and those of other devices, retired and paused ones included. The rules in this section are policy, except that a prefix without a status is never compacted. [OPEN: compaction-design-base]

A **pass** reads the directory and the statuses, as discovery does. Then it goes through the devices whose head has moved since this engine last finished their prefix, meaning that nothing was left there that it could merge or delete. (It keeps that head locally, as a cache.) For each device, it:

1. lists every name under the device's prefix, from the start of the prefix, and ignores names that are not segment names;
2. builds the blocks that the conditions allow;
3. after those merges, deletes every segment of that device that the rule allows. Where the provider has a batch delete, it uses it, so that readers see the names disappear close together. Elsewhere it deletes them one at a time.

- **Budget.** A pass has a time budget. When it runs out, the pass stops between steps, and first deletes what it has already justified.
- **Uploads of history.** An engine that uploads history into a prefix (a restore, a union or a repair) forgets the head it recorded for that prefix, so its next pass lists it.
- **Leftovers.** Other engines find segments added below an unchanged head only when that head next moves. For a retired device that may be never. Such segments come from uploads of history, or from a compactor that worked from an old listing. They cost a few objects, and once trimming is enabled they can also delay a trim.

An engine does not compact:

- while `meta.maintenance` is set;
- while it is paused or retired;
- while it lacks the graph's current key;
- on a constrained network (iOS Low Data Mode, or an expensive network).

The Mac service runs a pass at most once an hour, after a discovery that applied operations or after an upload of its own. Without the second case, a graph with only one device would never be compacted. The iOS app runs a pass only in a `BGProcessingTask` that requires network connectivity, usually overnight while charging. Compaction never touches `blobs/`. No compaction rule deletes blobs. (Blobs covers later blob collection, and Writing and applying changes covers tombstone pruning.)

## Trimming

**Trimming** removes inline content (key 4) that agrees with the rest of a set-data action from a stored operation. The trimmed form is the same operation (see Operations). The format allows trimming in every version **(permanent)**, so a later program can enable it without a new format version. **It is off in version 1.** Data is kept forever for now, and the inline content of past versions is part of the history. Trimming an operation larger than the item cap rewrites its whole segment, which is left to be designed with trimming. Version 1 already compares and keeps trimmed forms of such operations (see Operations: Forms of an operation).

A compactor may trim when it writes a merged segment, and a device may trim its own `op` row. Either may trim only the content of a version that no device will need again, which means that all of these hold:

- The operation is valid, its format version is one the trimmer knows, and the trimmer has decoded it fully. In particular, dropping inconsistent inline bytes could hide the very error that makes an operation invalid. That removal would not meet the [definition of a trimmed form](operations.md#forms-of-an-operation).
- A valid operation in object storage that the trimmer has opened replaces that version.
- Every device in the directory that is not retired publishes a version vector that covers the replacing operation. Paused devices count, since they are not retired.

Trimming needs no blob: the trimmer doesn't need to hold or upload the version's blob, though it may upload one. Removing key 4 from a version that is still current is not trimming. It is allowed only once that version's blob is in the bucket, because a current set-data without key 4 promises that (see Blobs).

Purging history on purpose is left for later. Version 1 has no redacted form, and fixes nothing about one except that action kind 0 is reserved (see Unknown and invalid operations). A purge must leave every device with the same state and the same node times. It can run only once every device that is not retired reports, in its status, a program that supports it.

## Snapshots

A **snapshot** is the state at a version vector `V`. It is what an empty database holds after exactly the operations that `V` covers have been applied, with invalid operations applied as empty. For every device, `V` stands at or below the device's announced head. The builder's own entry is also at or below its `uploaded_seq`. Capping it there keeps out operations that are not announced and may still be renumbered.

A snapshot holds only state, never operations, so a device can use one whether or not it keeps the full log. It holds:

- the live node tags and edge tags;
- the live data versions of every node. Each has its tag, its hash and size, its inline content if the version came with it, and the timestamp of its operation;
- the node times that the local tables cache (creation and modification time), for every node that a covered operation touched, whether or not the node still exists; [OPEN: deleted-node-times]
- only the **uncovered tombstones**: those of tags whose operation `V` does not cover. This includes the tags of data versions that were replaced before they arrived.

If `V` covers a tag and the tag is not live, the tag was removed or never added. A device that starts from the snapshot never applies that tag's operation again, so the snapshot doesn't need the tombstone.

**What a format-1 snapshot may cover.** A device that loads a snapshot treats every operation that `V` covers as fully applied. So a snapshot must hold the whole effect of the operations it covers:

- A builder never covers an operation that it cannot decode fully.
- A later program may know action kinds or fields whose effect format 1 cannot hold. It builds a format-1 snapshot only at a `V` that covers no operation that uses them. Above that, it builds its own format. Otherwise a device with an older program would load the snapshot, and would never learn the effect of those operations, even after an upgrade.

Snapshots are built from a log, and only by devices whose log is complete. [OPEN: snapshot-builders]

### Snapshot layout

The `snapshots/` prefix is **(permanent)**, and so is the rule that readers ignore snapshot format directories they don't know. Snapshot formats themselves are not permanent, format 1 included. A format that holds more state goes under `snapshots/v<N>/`, which readers that don't know it never list.

```
snapshots/v1/<total>-<vv name>/manifest-<tag prefix>.snap
snapshots/v1/<total>-<vv name>/<part>-<tag prefix>.part
```

- `<total>` is the sum of `V`'s entries, zero-padded to 20 digits.
- `<vv name>` is the first 16 bytes (32 hex digits) of the vv tag of `V` (see Encryption: Names).
- `<part>` is the part's index, starting at 0, zero-padded to 6 digits.
- `<tag prefix>` is the first 16 bytes (32 hex digits) of the object's content tag.

Manifests and parts are envelopes of kinds 7 and 8. A part's plaintext names its snapshot's version vector, so no part is shared between snapshots at different version vectors. Builders of the same `V` that hold the same forms of the operations, or one build that is retried, make the same parts (see Snapshot format 1). A snapshot is a manifest and parts of at most 4 MiB each, without compression. [AGENT CHOICE: snapshot-shape] Whether that shape may be an agent's choice is not settled, since changing it takes a new snapshot format. [OPEN: snapshot-shape-classification]

A snapshot is **complete** when its directory holds a manifest whose parts are all present. An engine can **use** a snapshot when:

- the snapshot is complete, and the engine can open its manifest;
- the manifest passes the checks that need no part: its graph id, its `V` against the directory name, and its `V` against the heads.

Building and pruning go by whether the engine can use a snapshot, not only by whether it is complete. A complete snapshot that no engine can use would otherwise stop every later build and push usable ones out. One whose `V` is above heads that a restore wrote too low is an example, and so is one sealed with a lost key. If two builders disagree about the state at `V`, the directory may hold two manifests, or two objects for one part index. A reader then tries each manifest, and for each index uses the object with the hash that the manifest lists. Neither check sees a part that is present but fails to open, which a load rejects. What building and pruning do about such a snapshot is not settled. [OPEN: damaged-snapshot-part]

### Snapshot format 1

Each object is one deterministically encoded CBOR item, and its integers are below 2^63. `V` is an array of `[device (bytes16), seq (uint ≥ 1)]`, ascending by device bytes. It is encoded the same way when its vv tag is computed.

The **manifest** is this array:

```
[ 1 (format version), graph id (bytes16), V,
  largest timestamp of the valid covered operations as [wall, counter]
    ([0, 0] if there are none),
  device table (every device a row refers to, ascending),
  parts ([SHA-256 hash of the part's plaintext (bytes32),
    plaintext size, row count] each, in order),
  row counts ([tombstones, node tags, edge tags, data versions,
    node times]) ]
```

A **part** is the array `[1, graph id, vv name (bytes16), part index, rows]`. In rows, a device is its index in the manifest's device table. Each row is an array whose first element is its kind:

| Kind | Row |
|---|---|
| 0 | uncovered tombstone: `[0, device, seq, index]` |
| 1 | node tag: `[1, device, seq, index, node]` |
| 2 | edge tag: `[2, device, seq, index, source, label, sink]` |
| 3 | data version: `[3, node, device, seq, index, hash (bytes32) or null, size or null, inline content (bytes) or null, wall, counter]` |
| 4 | node times: `[4, node, created, modified]`, each time in the same shape as an add-node time (see Operations), or null when unknown |

- `node`, `source`, `label` and `sink` are node ids. A deletion is a data version with a null hash.
- The rows of all parts together are in strictly ascending order: by kind, then by the remaining fields from left to right. Device indexes compare as numbers, and text compares by its UTF-8 bytes.
- Tag rows are unique by `(device, seq, index)`, and so are data-version rows. Node-times rows are unique by node.
- Parts are cut greedily. Each takes the next rows for as long as its encoding stays within 4 MiB. Builders that hold the same forms of the operations therefore make the same plaintexts for a given `V`.

### Checking a snapshot

A reader makes these checks before it loads anything from a snapshot:

- Every object opens.
- The manifest's graph id is the remote's, and its `V` gives the directory's total and vv name.
- Every listed part exists, opens, and has the listed hash and size. It names the same graph and vv name, and its own index.
- Rows are of known kinds, well typed and strictly ordered. Device indexes are in range, and node fields are node ids.
- `V` does not cover any tombstone row, and covers every tag row and data-version row.
- A row has a size exactly when it has a hash. Inline content appears only with a hash, and must match its hash and size. It may have any size that fits.
- The row counts match.
- For every device, `V`'s entry is at or below the head the reader has read. If an entry is above, the reader reads that device's status again before it decides.

If a snapshot fails a check, the reader records the error and tries the next one. A reader also doesn't use a snapshot whose largest timestamp is more than `maxDrift` ahead of its clock.

### Building a snapshot

A builder never copies the tables of the database that it syncs. Any damage there would spread to every new device. Instead, it replays its log into a **scratch database**, which has the same schema and is outside every graph directory, in the engine's caches. No client opens it, and nothing syncs it. The builder may keep it between builds, and discards it when its program changes, so that a fixed bug in the materialization doesn't live on in it. [OPEN: compaction-design-base]

Only a device whose log is complete builds snapshots (see Backfill). It needs no download and no earlier snapshot. [OPEN: snapshot-builders]

1. **Base.** The scratch database starts from what it held after this builder's last build, or else empty. It never starts from another builder's snapshot, so it can't take over that builder's mistakes. [OPEN: snapshot-builders]
2. **Catch up.** It applies the `op` rows above its version vector by the ordinary rules, up to each device's announced head (and up to `uploaded_seq` for its own device). For each device, it stops before the first change that it cannot apply. That may be because it can't decode the operation fully, or because the drift rule would defer it, or because of a gap. `V` is the scratch database's version vector when it stops. If it meets a seq in two forms that are not the same operation, it stops before that change too.
3. **Export.** In one read transaction, it encodes the rows, the largest covered timestamp and the manifest.
4. **Upload.** If the directory for `V` already holds a snapshot the builder can use, the build is done. Otherwise it uploads every part that isn't there yet, checking each with `HEAD`, and then lists `snapshots/v1/`. If it can use a snapshot there with a larger total, it abandons the build. Otherwise it uploads the manifest last.

Engines that build the same snapshot at the same time write the same names.

**When to build.** An engine whose log is complete [OPEN: snapshot-builders] checks whether a snapshot is due, at most once a day, after a successful discovery and outside maintenance. An engine that isn't paused or retired, and that can upload, builds one when either holds: [AGENT CHOICE: snapshot-cadence]

- there is no snapshot it can use, and the log holds at least 1 MiB;
- the operations above the `V` of the newest snapshot it can use amount to at least 1 MiB, and at least a quarter of that snapshot's size. [AGENT CHOICE: snapshot-cadence]

It measures from its `op` rows. [OPEN: snapshot-builders] The user can also ask for one with `ge sync snapshot`. On a device whose log is not complete, that fails with a readable error that keeps its code and names the devices whose logs are complete. [OPEN: snapshot-builders] iOS builds only in a `BGProcessingTask`, usually overnight while charging. It builds only if its log is complete, so not with its default setting. [OPEN: snapshot-builders] Otherwise when and how often to build is policy.

A union can make a snapshot due at once, because the newest snapshot covers none of the device ids it added. Until a new one exists, a new device loads the old snapshot and then applies the whole log that the union brought in. Until a graph's first snapshot exists, a new device applies the whole log, including an import as one change.

### Pruning snapshots

For each snapshot format version it knows, an engine keeps the two snapshots it can use that have the largest totals. Ties are broken by directory name. It deletes every other directory whose total is smaller than the larger of those two totals, with the manifest first and then its parts.

- That removes older snapshots, abandoned builds, and snapshots it cannot use that a usable one has passed. A directory with a larger total stays, since it may be a build in progress.
- A builder prunes after it uploads, and a compaction pass may prune too.
- Keeping two makes it rare that a snapshot is deleted while a device loads it, because the newest is pruned only after two more builds. A device whose snapshot is deleted starts its load again.
- How many are kept, and when pruning runs, is policy.

### Starting from a snapshot

These devices start from a snapshot:

- a new device, whether or not it will keep the full log. A joining device's store is created empty, as a synced store with `meta.maintenance = 'rebuilding'`, so its first sync is this procedure;
- a device that does not keep the full log, when it rebuilds;
- a device that keeps the full log, when it rebuilds before its log is complete.

A device with a complete log rebuilds by replaying its own `op` rows. With `ge sync rebuild --from-remote`, any device can rebuild from the remote's segments, without a snapshot. Rebuilding and recovery says how the source is chosen and recorded. The steps are:

1. **Empty the tables.** In one transaction, set `maintenance = 'rebuilding'`. Empty the materialized tables (the node times included) and the version vector. Keep `op` and `deferred`; step 4 deletes the deferred rows that `V` covers.
2. **Choose a snapshot.** Read the directory and the statuses, and complete the directory from a listing of `devices/v1/` (see Devices and the directory: The directory). List `snapshots/v1/`. Of the snapshots the engine can use, take the one with the largest total that passes every check. If none does, replay the log from the segments.
3. **Load the parts** in order, in transactions of about a second each.
   - For a tombstone row, insert it and delete its tag from the tag tables.
   - Insert each tag row and each data-version row, unless it is tombstoned. Insert each node-times row.
   - If `meta.pin_all` is set, add pinned wants for the versions that need a blob.
4. **Finish the load.** The transaction that loads the last rows also sets the version vector to `V`, and advances the clock by the receive rule from the snapshot's largest timestamp. It deletes the `deferred` rows that `V` covers, even on a full-log device that holds the last copy of their bytes. [OPEN: snapshot-deferred-history] On a device that does not keep the full log, it also deletes the `op` rows that `V` covers. The snapshot holds their whole effect, and they are never applied again. A device that keeps the full log keeps those rows as history.
5. **Catch up.** Download and apply the segments above `V` through the heads, including those of its own device. Other devices' operations that wait in `deferred`, for an upgrade, for clock drift or at a gap, don't hold the rebuild back: they wait as after any discovery. Whether a retained `op` row of another device fills a gap in the remote is unsettled. [OPEN: rebuild-retained-operations] Retry the `deferred` rows that step 4 kept. Its own announced operations are applied from the segments, or from `op` where the remote lacks them. Then apply from `op` the device's own operations that are not announced yet, and clear `maintenance`. A rebuild from the remote also replaces rows of other devices that differ from the remote (see Rebuilding and recovery). What a rebuild does when an own announced operation is in neither the remote nor `op` is not settled. [OPEN: rebuild-missing-own-operations]

An engine that finds `maintenance = 'rebuilding'` with a snapshot as the source when it starts begins again at step 1. So does an engine that finds a part gone in the middle of a load. Rows from two snapshots must never be combined. An engine may keep downloaded parts in its caches, by name.

**Example for step 4.** Device A adds an edge in its operation 7 and removes it in operation 9. A phone with an older program didn't know one of operation 7's fields, so it deferred 7 and everything that A wrote after it. Then the phone loads a snapshot that covers both operations. The snapshot holds neither the edge nor a tombstone for it. The phone's version vector now covers both, so its next upgrade applies neither of them, and the edge stays gone.

After the load, a device that keeps the full log backfills the history below the snapshot (see Backfill).

## Backfill

A device that keeps the full log is **backfilling** while its `op` table lacks operations that its version vector covers. This happens to a new device that started from a snapshot, and to a device that has just been switched to keeping the full log. Its log is **complete** once `op` holds every operation that the version vector covers.

- Backfill runs beside discovery, at low priority. It lists each device's prefix from the start and fetches the segments that hold covered operations that `op` lacks. It checks them as any reader does.
- It inserts each operation's most reduced form into `op`, in short transactions, a large one in a transaction of its own, and never applies it. The operation's effect is already in the tables, through the snapshot or because it was applied before. While the vector covers it, an upgrade doesn't apply it either. A [local rebuild](rebuilding-and-recovery.md#rebuilding) clears that vector and can meet an operation the reader still doesn't understand. [OPEN: replay-unknown]
- If a segment disappears during backfill, the engine lists that prefix again.
- Backfill never blocks uploads, wants or discovery.
- Until its log is complete, the device rebuilds from a snapshot, doesn't build snapshots [OPEN: snapshot-builders], and doesn't count as having the full log for restores and unions (see Rebuilding and recovery).

## Cold storage

The history stays under `ops/v1/` and never moves to other names. It may be moved in place to a colder storage class, but never to one that needs a restore or rehydration before a `GET`, such as Azure's Archive tier. At the size expected, this isn't worth configuring.

## What is permanent

This list adds nothing new. It collects the rules of the chapters on the remote that all readers rely on.

- **Object storage:** the object names, except for the parts of the names inside a snapshot format; that a name of a content-named object or record never holds two different plaintexts; the segment's plaintext, its size limit and the rule that merged segments are ordinary segments. [OPEN: segment-cap]
- **Encryption:** the primitives; every `info` string and derivation, including the tags and domain byte 9; the rule for where name keys and salts come from; the envelope with its header, chunks, nonces, associated data, framing and padding; kinds 1 to 8; the key record and supersession record formats; and the key code. [OPEN: rotation-confirmation]
- **Devices:** the status and directory names and kinds; status elements 0 to 7 and their meanings; the directory's contents [OPEN: directory-contents, directory-retirements, directory-id-removal]; that readers apply a device's operations only through its head; that writers never lower a head; who may write a status, always with a conditional write; that a retired status stays retired, although its head may still be raised.
- **Compaction and snapshots:** complete history through every announced head; what trimming may do (see Trimming); the `snapshots/` prefix, and that readers ignore snapshot formats they don't know. If comparison reads action fields in unknown versions, it also depends on their structure staying fixed. [OPEN: cross-version-comparison] The same-operation rule and the most reduced form themselves are under Operations.

These can change without a new format version, but every engine follows them, so changing them needs care:

- which key is current, when an engine looks for keys, when a rotated-out device stops uploading, and when a restore starts a key;
- which name a reader tries first when it knows several name keys;
- the rules for building blocks and deleting segments.

The following are policy, so each device can change them without a migration:

- snapshot formats; fan-in, levels and block-aligned cuts; the 4 MiB merge cap, which can be lowered freely but raised only as far as the segment limit allows; [OPEN: segment-cap]
- when passes run, their budgets, and which engines compact; when snapshots are built, by whom, and how many are kept; the scratch database; whether trimming runs; the 30 seconds of listing again; the storage class;
- the intervals of discovery, cutting and status writes; names, labels and notices; the Keychain item's layout, although changing it needs a migration on every device.
