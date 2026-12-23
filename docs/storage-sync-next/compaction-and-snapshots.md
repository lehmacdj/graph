# Compaction and snapshots

Compaction merges small segments, so that devices list and fetch fewer objects. A snapshot lets a device start from a state instead of replaying the whole log. Neither adds facts to the graph. The bucket holds the complete log, and a snapshot is only a cached state at a version vector, so deleting one loses nothing. The order in which reading, merging and building snapshots are built is under Implementation plan.

## History is complete

For every device `D` with announced head `h`, and every seq `s` from 1 to `h`, some segment under `ops/v1/<D>/` holds operation `(D, s)`, as the same operation that was uploaded (see Operations: Comparing operations). **(permanent)** Nothing ever deletes the last segment that holds an announced operation. **(permanent)** This is what writers must keep true. Objects can still be lost through a failure or a deletion, and the repairs for that are under Copies and device identity, and Rebuilding and recovery.

For readers that skip segments ending above `h`, every seq through `h` needs a segment ending at or below `h`. When `h` is positive this implies that some segment ends exactly there. The converse need not hold, and a [head inside a merged segment](../storage-sync-verification.md#a-restored-head-inside-a-block) makes readers wait (see Devices and the directory: Statuses that restores and unions write). No reader applies an operation above the head.

## Merging segments

**Blocks.** For each level `k ≥ 1`, a device's seqs are divided into blocks of `16^k` seqs: 16, 256, 4,096 and so on. Block `j` of level `k` (`j ≥ 0`) holds seqs `j·16^k + 1` through `(j + 1)·16^k`. [AGENT CHOICE: compaction-fan-in]

- The **merged segment** of a block is the segment of that device whose range is the block's. It holds the block's operations in seq order. It is sealed with the graph's key, and named as every segment is.
- The **span** of a segment is `seq end − seq start + 1`.
- Compactors with different fan-ins can work beside each other, because the rule for deleting goes by spans, not by levels.

### Building a block

A compactor may write the merged segment of a level-`k` block of device `D` only when all of these hold: [AGENT CHOICE: compaction-passes]

1. **Announced.** The block's last seq is at or below `D`'s head, as the compactor last read it. No writer lowers a head, so a head read earlier is normally not above the true one.
2. **Covered by small enough segments.** The listed segments of `D` that overlap the block together hold every seq of the block, and each has a span of at most `16^k`. A segment with the block's own range is an earlier merged segment of it, and is an input like the others. A larger segment that overlaps the block stops the merge, so no block is built underneath a larger one.
3. **Opened.** In this pass, it has fetched and opened each of them, and each passed the checks that a reader makes before it applies a segment (see Object storage: Segments).
4. **The same operations.** Wherever two of them hold the same seq, their bytes for it are equal (see Operations: Comparing operations). If they differ, the compactor writes nothing for the block, deletes none of those segments, and adds a `copy diverged` notice that names the device and the seq. It then deletes nothing under that device id, since a segment of one history can look replaced by one of the other. [AGENT CHOICE: compaction-at-two-histories]
5. **Small enough.** The merged segment's plaintext, framing included, is at most 4 MiB. [AGENT CHOICE: segment-cap] A block that would be larger is never merged, and neither is any block that contains it. A compactor may skip a block before fetching only when the plaintext sizes implied by the listed envelope sizes already exceed the limit.
6. **Something new.** The merged segment holds more operations than each input.

A compactor may build a block of any level straight from smaller segments, without building the levels between.

Operations are copied byte for byte. Building from the local log would save no fetches, because deleting an input requires it to have been opened.

**Keys.** A compactor needs the graph's key (see Encryption). Two compactors with the same block and inputs write the same name and plaintext. The bytes may differ because each write draws a fresh salt, and nothing needs cleaning up.

**Unknown and invalid operations** are merged like any others, including those of an unknown format version. Merging reads only an operation's identity and compares bytes. A snapshot never covers an operation that its builder can't decode fully.

**Changes.** Each operation is one change, so a merged segment holds whole changes, and compaction needs to know nothing about where changes end. An operation too large for the cap stays alone in its segment (condition 5).

### Deleting segments

A compactor may delete a segment `X` of device `D` only when, for every operation of `X`, there is a segment `Y` of `D` that the compactor wrote, or fetched, opened and checked, in this pass, and that meets all four conditions below. Different operations of `X` may have different `Y`s. [OPEN: compaction-design-base]

- `Y` holds the operation with the same bytes as `X`.
- `Y`'s object name differs from `X`'s. Otherwise the deletion could remove `Y` itself.
- `Y` ends at or below `D`'s head as the compactor read it in this pass. A segment above the head, such as one of an interrupted upload of history, is never fetched by readers, so it can't stand in for a segment they read.
- `Y` **outranks** `X`: its span is larger. Two segments of one range that hold the same operations have the same name, so neither can stand in for the other.

A compactor never deletes a segment that it cannot open. It also never deletes one just because an object exists under a name it expects: it must have written or opened the `Y`. Under `ops/`, compaction deletes only the segments it has justified this way, and writes only merged segments.

**When a stale witness is safe.** Fix one operation. A span depends only on the name, and every allowed witness outranks its target in a single strict order on object names. Therefore every segment that held the operation either survives or has a higher surviving replacement. A deletion preserves this property even if its witness has since been deleted. The witness then has a higher replacement, which also outranks the target and cannot be the target itself. The [proof](../storage-sync-verification.md#compaction-with-delayed-writes) assumes the head does not fall and no outside deletion removes a witness. Under these conditions the passes need no coordination and a crash simply ends a pass after some of its atomic writes or deletions.

**After an outside loss,** a witness that the pass opened may be gone, and a restore may just have uploaded the smaller segments again. So before each delete request, the compactor lists the device's prefix again, and deletes only what segments that it opened in this pass and that are still listed justify. [OPEN: compaction-design-base] A loss between that listing and the deletion can still leave a gap in the bucket.

**A reader listing between deletions.** Rank and listing order differ. A merged block with the same end as its last input starts earlier, so it sorts before that input. A [paged listing can miss both](../storage-sync-verification.md#a-conflict-split-across-pages) without a failed fetch. If that hides changes, the reader sees a gap, and its next discovery finds them. If it hides one side of a conflict, the reader goes on (see Discovery and upload: Discovery).

**Example.** Seqs 1 to 16 are in segments 1 to 5, 6 to 12 and 13 to 16. A pass fetches the three, writes the merged segment for seqs 1 to 16, and deletes them, since the new segment holds every operation and has a larger span. A second compactor, which had fetched the three a moment earlier, writes the same name and plaintext. It finds the three already gone, which counts as success.

### When compaction runs

Only engines compact. Any engine may compact any device's segments: its own, and those of other devices, retired and paused ones included. The rules in this section are policy, except that a prefix without a status is never compacted. [AGENT CHOICE: compaction-passes]

A **pass** reads the directory and the statuses, as discovery does. Then it goes through the devices whose head has moved since this engine last finished their prefix, meaning that nothing was left there that it could merge or delete. (It keeps that head locally, as a cache.) For each device, it:

1. lists every name under the device's prefix, from the start of the prefix, and ignores names that are not segment names;
2. builds the blocks that the conditions allow;
3. after those merges, deletes every segment of that device that the rule allows. Where the provider has a batch delete, it uses it, so that readers see the names disappear close together. Elsewhere it deletes them one at a time.

- **Budget.** A pass has a time budget. When it runs out, the pass stops between steps, and first deletes what it has already justified.
- **Uploads of history.** An engine that uploads history into a prefix (a restore, a union or a repair) forgets the head it recorded for that prefix, so its next pass lists it.
- **Leftovers.** Other engines find segments added below an unchanged head only when that head next moves. For a retired device that may be never. Such segments come from uploads of history, or from a compactor that worked from an old listing. They cost a few objects.

An engine does not compact:

- while `meta.maintenance` is set;
- while it is paused or retired;
- while it lacks the graph's key;
- on a constrained network (iOS Low Data Mode, or an expensive network).

The Mac service runs a pass at most once an hour, after a discovery that applied operations or after an upload of its own. Without the second case, a graph with only one device would never be compacted. The iOS app runs a pass only in a `BGProcessingTask` that requires network connectivity, usually overnight while charging. Compaction never touches `blobs/`. No compaction rule deletes blobs. (Blobs covers later blob collection, and Writing and applying changes covers tombstone pruning.)

## Trimming

**Trimming** would remove inline content (key 4) from stored operations whose content no device needs again, to save space. Version 1 doesn't trim and has no rule for trimmed operations. Data is kept forever for now, and the inline content of past versions is part of the history.

A later program can add trimming without a new format version. It must wait until the status of every device that isn't retired, paused devices included, says in a new trailing element that its program supports trimming. That program's design also has to settle:

- when trimmed and untrimmed encodings count as the same operation, and what happens to fields that the program doesn't know. A field whose meaning depends on inline content could make an operation invalid once [two trimmed encodings are combined](../storage-sync-verification.md#combining-operation-forms);
- which content no device needs again. At least, a valid operation in object storage must replace that version, and every device that isn't retired must publish a version vector that covers the replacing operation;
- the content of a version that is still current, which must not go before its blob is in the bucket (see Blobs).

A version-1 program that joins later, or restores an old log, can still meet both encodings of an operation. It reports a difference, leaves those blocks unmerged and refuses the restore until it is upgraded. No operation is lost. A program never meets its own trimmed operations after a downgrade, since it refuses the database (see Local database).

Purging history on purpose is left for later. Version 1 has no redacted form, and fixes nothing about one except that action kind 0 is reserved (see Unknown and invalid operations). A purge must leave every device with the same state and the same node times. It can run only once every device that is not retired reports, in its status, a program that supports it.

## Snapshots

A **snapshot** is the state at a version vector `V`. It is what an empty database holds after exactly the operations that `V` covers have been applied, with invalid operations applied as empty. For every device, `V` stands at or below the device's announced head. The builder's own entry is also at or below its `uploaded_seq`. Capping it there keeps out operations that are not announced and may still be renumbered.

A snapshot holds only state, never operations, so a device can use one whether or not it keeps the full log. It holds:

- the live node tags and edge tags;
- the live data versions of every node. Each has its tag, its hash and size, its inline content if the version came with it, and the timestamp of its operation;
- the node times that the local tables cache (creation and modification time), for every node that a covered operation touched, whether or not the node still exists;
- only the **uncovered tombstones**: those of tags whose operation `V` does not cover. This includes the tags of data versions that were replaced before they arrived.

If `V` covers a tag and the tag is not live, the tag was removed or never added. A device that starts from the snapshot never applies that tag's operation again, so the snapshot doesn't need the tombstone.

**What a format-1 snapshot may cover.** A device that loads a snapshot treats every operation that `V` covers as fully applied. So a snapshot must hold the whole effect of the operations it covers:

- A builder never covers an operation that it cannot decode fully.
- A later program may know action kinds or fields whose effect format 1 cannot hold. It builds a format-1 snapshot only at a `V` that covers no operation that uses them. Above that, it builds its own format. Otherwise a device with an older program would load the snapshot, and would never learn the effect of those operations, even after an upgrade.

Snapshots are built from a log, and only by devices whose log is complete. [OPEN: snapshot-builders]

### Snapshot layout

The `snapshots/` prefix is **(permanent)**, and so is the rule that readers ignore snapshot format directories they don't know. Snapshot formats themselves are not permanent, format 1 included. A format that holds more state goes under `snapshots/v<N>/`, which readers that don't know it never list.

```
snapshots/v1/<total>-<tag prefix>.snap
```

- `<total>` is the sum of `V`'s entries, zero-padded to 20 digits.
- `<tag prefix>` is the first 16 bytes (32 hex digits) of the object's content tag.

A snapshot is one object, an envelope of kind 7, without compression. It is sealed and opened chunk by chunk, as a large segment is (see Encryption: Sealing and opening in pieces). Builders of the same `V` that hold the same operations, or one build that is retried, write the same name (see Snapshot format 1). An interrupted upload starts again whole. A later program may upload in pieces that the provider joins, with no format change.

An engine can **use** a snapshot when it can open the object's first chunks, as many as `V` needs, and these agree with the graph id, the name's total and the heads.

Building and pruning go by whether the engine can use a snapshot, not only by whether it exists. A snapshot that no engine can use would otherwise stop every later build and push usable ones out. One whose `V` is above heads that a restore wrote too low is an example. If two builders disagree about the state at `V`, they write two names, and a reader tries each. Reading the first chunks doesn't show damage further on, which a load finds (see Checking a snapshot).

### Snapshot format 1

The object is one deterministically encoded CBOR array, and its integers are below 2^63. Only wall times can be negative. `V` is an array of `[device (bytes16), seq (uint ≥ 1)]`, ascending by device bytes.

```
[ 1 (format version), graph id (bytes16), V,
  largest timestamp of the valid covered operations as [wall, counter]
    ([0, 0] if there are none),
  device table (every device a row refers to, ascending),
  rows ]
```

In rows, a device is its index in the device table. Each row is an array whose first element is its kind:

| Kind | Row |
|---|---|
| 0 | uncovered tombstone: `[0, device, seq, index]` |
| 1 | node tag: `[1, device, seq, index, node]` |
| 2 | edge tag: `[2, device, seq, index, source, label, sink]` |
| 3 | data version: `[3, node, device, seq, index, hash (bytes32) or null, size or null, inline content (bytes) or null, wall, counter]` |
| 4 | node times: `[4, node, created, modified]`, each time in the same shape as an add-node time (see Operations), or null when unknown |

- `node`, `source`, `label` and `sink` are node ids. A deletion is a data version with a null hash.
- The rows are in strictly ascending order: by kind, then by the remaining fields from left to right. Device indexes compare as numbers, and text compares by its UTF-8 bytes.
- Tag rows are unique by `(device, seq, index)`, and so are data-version rows. Node-times rows are unique by node.
- Builders that hold the same operations therefore make the same plaintext for a given `V`.

### Checking a snapshot

A reader makes these checks before it loads anything from a snapshot:

- The object opens, its name's tag prefix included.
- Its format version is 1, its encoding is deterministic, and its integers are below 2^63.
- Its graph id is the remote's. Its `V` is strictly ascending by device with every seq at least 1, and gives the name's total.
- Rows are of known kinds, well typed and strictly ordered. Device indexes are in range, and node fields are node ids.
- `V` does not cover any tombstone row, and covers every tag row and data-version row.
- A row has a size exactly when it has a hash. Inline content appears only with a hash, and must match its hash and size. It may have any size that fits.
- The device table is ascending and names exactly the devices that the rows refer to.
- For every device, `V`'s entry is at or below the head the reader has read. If an entry is above, the reader reads that device's status again before it decides.

If a snapshot fails a check, the reader records the error and tries the next one. An object that twice fails to open, under a key that opens the directory, is damaged, and the reader deletes it, so that a builder can write it again. It also deletes one that opens but was built wrongly, because its encoding, its rows or the total in its name fail a check. [AGENT CHOICE: damaged-snapshot-part] This loses no data, since a snapshot is only a cache. A snapshot of an unknown format version or of another graph id, and one whose `V` is above a head, is only skipped. [AGENT CHOICE: damaged-snapshot-part] A reader also doesn't use a snapshot whose largest timestamp is more than `maxDrift` ahead of its clock and above its stored clock.

### Building a snapshot

A builder never copies the tables of the database that it syncs. Any damage there would spread to every new device. Instead, it replays its log into a **scratch database**, which has the same schema and is outside every graph directory, in the engine's caches. No client opens it, and nothing syncs it. The builder may keep it between builds, and discards it when its program changes, so that a fixed bug in the materialization doesn't live on in it. It also discards it when a rebuild from the remote replaces a row that it has already applied, since it reads only the rows above its vector. [AGENT CHOICE: compaction-passes]

Only a device whose log is complete builds snapshots (see Backfill). It needs no download and no earlier snapshot. [OPEN: snapshot-builders]

1. **Base.** The scratch database starts from what it held after this builder's last build, or else empty. It never starts from another builder's snapshot, so it can't take over that builder's mistakes. [OPEN: snapshot-builders]
2. **Catch up.** It applies the `op` rows above its version vector by the ordinary rules, up to each device's announced head (and up to `uploaded_seq` for its own device). For each device, it stops before the first change that it cannot apply. That may be because it can't decode the operation fully, or because the drift rule would defer it, or because of a gap. `V` is the scratch database's version vector when it stops. If it meets two different operations at one seq, it stops before that change too.
3. **Export.** In one read transaction, it encodes the snapshot into a file in the engine's caches. It gives up above 4 GiB of plaintext, the limit that writers keep for blobs. [AGENT CHOICE: blob-size-limit]
4. **Upload.** It lists `snapshots/v1/`. If it can use the snapshot under that name, or one with a larger total, the build is done. Otherwise it uploads the object, replacing one of the same name that can't be opened.

Engines that build the same snapshot at the same time write the same names.

**When to build.** An engine whose log is complete [OPEN: snapshot-builders] checks whether a snapshot is due, at most once a day, after a successful discovery and outside maintenance. An engine that isn't paused or retired, and that can upload, builds one when either holds: [AGENT CHOICE: snapshot-cadence]

- there is no snapshot it can use, and the log holds at least 1 MiB;
- the operations above the `V` of the newest snapshot it can use amount to at least 1 MiB, and at least a quarter of that snapshot's size. [AGENT CHOICE: snapshot-cadence]

It measures from its `op` rows. [OPEN: snapshot-builders] The user can also ask for one with `ge sync snapshot`. On a device whose log is not complete, that fails with a readable error that keeps its code and names the devices whose logs are complete. [OPEN: snapshot-builders] iOS builds only in a `BGProcessingTask`, usually overnight while charging. It builds only if its log is complete, so not with its default setting. [OPEN: snapshot-builders] Otherwise when and how often to build is policy.

A union can make a snapshot due at once, because the newest snapshot covers none of the device ids it added. Until a new one exists, a new device loads the old snapshot and then applies the whole log that the union brought in. Until a graph's first snapshot exists, a new device applies the whole log, including an import as one change.

### Pruning snapshots

For each snapshot format version it knows, an engine keeps the two snapshots it can use that have the largest totals. Ties are broken by name. It deletes every other snapshot whose total is smaller than the larger of those two totals.

- That removes older snapshots, and snapshots it cannot use that a usable one has passed.
- A builder prunes after it uploads, and a compaction pass may prune too.
- Keeping two makes it rare that a snapshot is deleted while a device loads it, because the newest is pruned only after two more builds. A device whose snapshot is deleted starts its load again.
- How many are kept, and when pruning runs, is policy.

### Starting from a snapshot

These devices start from a snapshot:

- a new device, whether or not it will keep the full log. A joining device's store is created empty, as a synced store with `meta.maintenance = 'rebuilding'`, so its first sync is this procedure;
- a device that does not keep the full log, when it rebuilds;
- a device that keeps the full log, when it rebuilds before its log is complete.

A device with a complete log rebuilds by replaying its own `op` rows. With `ge sync rebuild --from-remote`, any device can rebuild from the remote's segments, without a snapshot. Rebuilding and recovery says how the source is chosen and recorded. The steps are:

1. **Empty the tables.** In one transaction, set `maintenance = 'rebuilding'`. Empty the materialized tables (the node times included) and the version vector. Keep `op` and `deferred`; step 4 deals with the rows that `V` covers.
2. **Choose a snapshot.** Read the directory and the statuses, and complete the directory from a listing of `devices/v1/` (see Devices and the directory: The directory). List `snapshots/v1/`. Of the snapshots the engine can use, take the one with the largest total that passes every check. If none does, replay the log from the segments.
3. **Load the rows** in order, from a file that holds the opened and checked object, in transactions of about a second each.
   - For a tombstone row, insert it and delete its tag from the tag tables.
   - Insert each tag row and each data-version row, unless it is tombstoned. Insert each node-times row.
   - If `meta.pin_all` is set, add pinned wants for the versions that need a blob.
4. **Finish the load.** The transaction that loads the last rows also sets the version vector to `V`, and advances the clock by the receive rule from the snapshot's largest timestamp. The snapshot holds the whole effect of the operations that `V` covers, so they are never applied again. A device that keeps the full log keeps those rows of `op` as history, and moves the `deferred` rows that `V` covers into `op`, with their chunks, unless `op` already has a row at that seq. Otherwise it could delete the last copy of their bytes. A device that does not keep the full log deletes both, except its own operations above `uploaded_seq`. Without those, [a later own-remote check could take the device for a copy](../storage-sync-verification.md#checking-the-own-remote-during-a-rebuild).
5. **Catch up.** Apply the operations above `V` through the heads, including those of its own device, from `op` and `deferred` where they are held and otherwise from the segments. Other devices' operations that wait in `deferred`, for an upgrade, for clock drift or at a gap, don't hold the rebuild back: they wait as after any discovery. A retained `op` row of another device fills a gap in the remote. Retry the `deferred` rows that step 4 kept. Then apply from `op` the device's own operations that are not announced yet, and clear `maintenance`. A rebuild from the remote also replaces rows of other devices that differ from the remote (see Rebuilding and recovery). If an own announced operation is in neither the remote nor `op`, the rebuild waits (see Rebuilding and recovery).

An engine that starts in the middle of a load begins again at step 1. After step 4, it goes on with step 5. Beginning again is also right for an engine that finds the snapshot gone while it downloads it. Rows from two snapshots must never be combined (see [restarting a snapshot load](../storage-sync-verification.md#restarting-a-snapshot-load)). An engine may keep a downloaded snapshot in its caches, by name.

**Example for step 4.** Device A adds an edge in its operation 7 and removes it in operation 9. A phone with an older program didn't know one of operation 7's fields, so it deferred 7 and everything that A wrote after it. Then the phone loads a snapshot that covers both operations. The snapshot holds neither the edge nor a tombstone for it. The phone's version vector now covers both, so its next upgrade applies neither of them, and the edge stays gone.

After the load, a device that keeps the full log backfills the history below the snapshot (see Backfill).

## Backfill

A device that keeps the full log is **backfilling** while its `op` table lacks operations that its version vector covers. This happens to a new device that started from a snapshot, and to a device that has just been switched to keeping the full log. Its log is **complete** once `op` holds every operation that the version vector covers.

- Backfill runs beside discovery, at low priority. It lists each device's prefix from the start and fetches the segments that hold covered operations that `op` lacks. It checks them as any reader does.
- Backfill creates a missing `op` row only for a seq the vector covers in the write transaction, even if a [fetched segment extends further](../storage-sync-verification.md#backfill-across-a-waiting-row). [AGENT CHOICE: backfill-past-vector]
- It stores the operations in short transactions, a large operation in a transaction of its own.
- Backfill never applies an operation. A covered operation's effect is already in the tables, through the snapshot or because it was applied before. While the vector covers it, an upgrade doesn't apply it either. A [local rebuild](rebuilding-and-recovery.md#rebuilding) clears that vector. It refuses first if it would meet an operation that the reader still doesn't understand.
- If a segment disappears during backfill, the engine lists that prefix again.
- Backfill never blocks uploads, wants or discovery.
- Until its log is complete, the device rebuilds from a snapshot, doesn't build snapshots [OPEN: snapshot-builders], and doesn't count as having the full log for restores and unions (see Rebuilding and recovery).

## Cold storage

The history stays under `ops/v1/` and never moves to other names. It may be moved in place to a colder storage class, but never to one that needs a restore or rehydration before a `GET`, such as Azure's Archive tier. At the size expected, this isn't worth configuring.

## What is permanent

This list adds nothing new. It collects the rules of the chapters on the remote that all readers rely on.

- **Object storage:** the object names, except for the parts of the names inside a snapshot format; that a name of a content-named object never holds two different plaintexts; the segment's plaintext, its size limit and the rule that merged segments are ordinary segments.
- **Encryption:** the primitives; every `info` string and derivation, including the tags; the rule for where name keys and salts come from; the envelope with its header, chunks, nonces, associated data, framing and padding; kinds 1, 2, 5, 6 and 7, with 3, 4, 8 and 9 reserved; and the key code.
- **Devices:** the status and directory names and kinds; status elements 0 to 7 and their meanings; that a head counts only operations under `ops/v1/`; that a program keeps the elements it doesn't know in another device's status; the directory's elements 0 to 2, and that every program that rewrites it keeps the elements it doesn't know; that readers apply a device's operations only through its head; that writers never lower a head; who may write a status, always with a conditional write; that a retired status stays retired, although its head may still be raised.
- **Compaction and snapshots:** complete history through every announced head; the `snapshots/` prefix, and that readers ignore snapshot formats they don't know. The rule for comparing operations is under Operations.

These can change without a new format version, but every engine follows them, so changing them needs care:

- the rules for building blocks and deleting segments.

The following are policy, so each device can change them without a migration:

- snapshot formats; fan-in, levels and block-aligned cuts; the 4 MiB merge cap, which can be lowered freely but raised only as far as the segment limit allows; [AGENT CHOICE: segment-cap]
- when passes run, their budgets, and which engines compact; when snapshots are built, by whom, and how many are kept; the scratch database; the 30 seconds of listing again; the storage class;
- the intervals of discovery, cutting and status writes; names, labels and notices; the Keychain item's layout, although changing it needs a migration on every device.
