# Compaction and snapshots, version 2

This updates [compaction-combined.md](compaction-combined.md) (2026-10-29) to be consistent with every decision in [storage-sync-decisions.md](../storage-sync-decisions.md) through 2026-11-04. The decisions that change it most are these. The operation log is the definitive copy of a graph. Macs keep the full log by default and iOS devices do not. Rebuilding replays the local log where there is one. Unions of logs replace seeds and joins. A restore keeps the graph id. The purge rules were frozen in version 1 (withdrawn 2026-11-24: version 1 has no redaction). Discovery works through a directory object and per-device statuses with heads (D1). Devices are retired and paused by command, and restores and unions write statuses (D8, D10). Edges carry no times of their own, and node times are cached (T2, T4). The two source drafts, [compaction-fable.md](compaction-fable.md) and [compaction-opus.md](compaction-opus.md), are still the source of the measurements cited here.

Part 1 is specification text, normative, for `docs/storage-sync.md`. Each subsection names the spec section it belongs to. Parts 2 to 8 are not spec text: what changed from the combined draft, what is permanent, the failure analysis of what is new, numbers, what happened to the old draft's 13 questions, the open questions, and problems found.

**Reconciled 2026-11-04** with [groups-v2.md](groups-v2.md), [encryption-v2.md](encryption-v2.md), and [devices.md](devices.md), whose problem lists named this draft. Each change is marked "Reconciled 2026-11-04" where it is made:

- Question 1 (b) raised heads to "the highest seq present without a gap in the bucket". That can fall inside a change (groups-v2), and it can announce segments that were cut off by a retirement and re-issued under a new id since. It now raises to the end of the last whole change the restorer's own log holds. The recommendation is unchanged.
- `copy detected` is renamed `copy diverged`, the name the decision log uses for the same case in a union.
- The deletion rule's "a key that replaces" clause decides something under a fixed name key only in one rare case (encryption-v2). Said so, with the dependency on encryption questions 1 and 2.
- Questions 3 and 4 claimed that unchanged snapshot parts are skipped by HEAD. They are not: every part names its version vector (encryption-v2). Corrected; recommendations unchanged.
- Question 10 now says that blobs are never re-encrypted (encryption-v2).
- A union must not write a retired status over a device id that already has a status. Added to Devices.
- New question 12: statuses a restore writes for devices that are gone. Question 7 now points to groups-v2 question 7 (a redaction can make an invalid operation valid), and question 3 to groups-v2's point on the first snapshot.

**Refined 2026-11-14** after a review against the decision log, the spec, the code and the sibling drafts. Each change is marked "Refined 2026-11-14" where it is made, and Part 8 lists the problems behind them:

- Specification text corrected: a block may be merged again when an input holds a more reduced form (the old conditions forbade the repair Part 4 describes); the 4 MiB of a segment counts its whole plaintext; snapshots are built, loaded and pruned by whether an engine can use them, not by whether they are complete; a rule for format-1 snapshots built by later programs; own rows below a loaded snapshot are not pending; a builder with a complete log never starts from another builder's snapshot, and the scratch database is discarded when the program changes; a single-device graph is compacted; comparing two redacted actions, and operations whose actions cannot be read; a reader that meets a block ending above the head it knows.
- Question 1 separates its two decisions, says what it does not cover, and names the oplog-v2 questions that depend on it. Exports no longer need to record heads (oplog-v2 section 1.14).
- Question 5: the recommendation's rider is now option (d), with its weak spot.
- Question 6: option (b) contradicts the permanent segment bound unless that bound is 16 MiB.
- Question 9 is split: the digest's input (forced, to confirm) and whether a trimmed form must be kept (the real choice). Option (c) is marked as reversing a decision.
- Question 10: the recommendation changed from (a) to (b).
- Question 11 separates reading, merging and snapshot building.
- Question 12: a new option (d), and how (b) and (c) differ.
- Examples added to the forms of an operation, the deletion rule and the snapshot load.

**Reconciled 2026-11-16:** the deletion rule's "a key that replaces" now points to encryption-v2's Key records, where the relation is defined. Marked where made.

**Reconciled 2026-11-24** with three owner decisions of that day (decision log: "Purging comes later, and version 1 freezes nothing about it", "6.5 Unknown and invalid operations", "When a set-data carries its content inline"; [review-findings-questions.md](review-findings-questions.md) questions 1 to 3). Each change is marked "2026-11-24" where it is made:

- Version 1 has no redaction. Action kind 0 is reserved and unused. The forms of an operation are the original and the trimmed form; "never un-redact" becomes "keep the most reduced form", which covers trimming only. The stale-compactor analysis (Part 4) is restated for trimming.
- An operation is never applied in part (6.5). The "pending re-application" state goes, and with it the exceptions it forced on tombstone pruning, snapshot loading, backfill and the `op` schema.
- Removing key 4 from a version that is still current is not trimming and needs the blob uploaded first; trimming a superseded version needs no blob (Trimming).
- Question 9 is narrowed (its part 1 is moot). Question 7 is narrowed (kind 0 drops out of the structure it would make permanent). Question 2's note on redaction and Part 8's redaction items are marked moot for version 1. Question 8's background no longer names re-application.

## Summary

The history in the bucket is never thinned, so compaction still only re-packs. It merges a device's small segments into aligned blocks of 16, 256 and 4,096 seqs, each at most 4 MiB. It deletes a segment only when segments it has written or opened in the same pass hold all of that segment's operations and outrank it. What is new is the rule "keep the most reduced form", which in version 1 covers trimming only (2026-11-24: redaction is not in version 1). It forces two changes. A merge writes the most reduced form of each operation it has seen. A segment may be deleted only on the strength of a segment that holds every one of its operations in a form at least as reduced. Without that second change, a compactor working from a stale input could delete the only trimmed copy and undo a trim in the bucket (Part 4). Blocks end at or below the device's announced head. Compactors find devices in the directory, and they list a device's prefix only when its head has moved.

Snapshots are still derived, disposable state under `snapshots/v1/`. What changed is who uses them and how they are built:

- Snapshots are now for new devices and for devices that do not keep the full log. A device that keeps the full log rebuilds from its own log.
- A new device that keeps the full log loads a snapshot, then backfills the history below it into `op` without applying it.
- A builder that keeps the full log replays its own log into a scratch database. It downloads nothing.
- A snapshot's version vector never exceeds an announced head.
- Snapshots carry node times instead of per-edge creation times.

Tombstone pruning keeps its sweep, with the condition corrected: as drafted it pruned nothing on a device that keeps the full log. Since an operation is never applied in part (6.5, 2026-11-24), a covered operation is never applied again, so neither the sweep nor a snapshot load needs an exception for rows pending re-application.

Three of the old draft's questions are settled by decisions and two are moot or folded into others. Eight remain open in updated form, and four are new: whether to keep the D8 cleanup, given that restores can write heads that are too low; node times for nodes that no longer exist; trimming's place in the "more reduced" order; and how restore-written statuses of gone devices are shown (question 12, added when the drafts were reconciled on 2026-11-04). See Part 6 and Part 7.

## Part 1: specification text

### Operations: forms of an operation (new subsection after Unknown data is preserved)

This states trimming (decided 2026-10-30) as a rule on forms of an operation. Compaction, unions, restores, backfill and the own-remote check all use it. (2026-11-24: this stated the purge rules frozen on 2026-11-04 too. The owner withdrew them: version 1 has no redacted form and freezes nothing about purging, which a later design adds only once every device that is not retired runs a program that supports it, and which must leave every device in the same state and with the same node times. Decision log, "Purging comes later, and version 1 freezes nothing about it".)

**Action kind 0 is reserved (permanent).** No version-1 program writes an action of kind 0, and version 1 gives it no meaning. A version-1 reader that meets one treats it as an action kind it does not know (see Unknown data is preserved). (2026-11-24: this said that `{0: 0, 1: d}` is a redacted action that every reader applies as nothing. A later redaction may carry a new format version, which a version-1 reader defers.)

**Trimmed form (permanent).** The trimmed form of an action of kind 5 (set data) that carries key 4 (inline content) consistent with it is that action with key 4 removed. Consistent means the content's BLAKE3 hash is the action's key 2 and its length is key 3. Key 4 that disagrees with key 2 or key 3 makes the action invalid, so in a valid action key 4 is always consistent; key 4 may hold content of any size, bounded in practice by the operation limit (2026-11-24). Every other action is its own trimmed form. Removing a map entry from a deterministic encoding only removes its bytes and lowers the count in the map's header, so the trimmed form is a function of the bytes.

**Reduction.** One form `a` of an action is **at least as reduced** as another form `b` when `a = b` or `a` is the trimmed form of `b`. Each action's forms are thus ordered original < trimmed (open question 9 asks the owner to confirm that the trimmed form counts as more reduced). For an action that has no inline content, the two coincide. (2026-11-24: a third form, redacted, and the clause comparing redacted actions are gone with redaction.)

Example. A set-data of 40 bytes of inline text has two forms: the original with key 4, and the trimmed form without key 4. A device that holds the original and receives the trimmed form trims its own copy, finds the two equal, and so knows that they are one action.

**The same operation (permanent).** Two encodings of one `(device, seq)` are the same operation when three things hold: their operation maps are equal outside key 5; their action arrays have equal length; and at each index one action is at least as reduced as the other. One encoding is **at least as reduced** as the other when that holds at every index in the same direction. **The most reduced form** of a set of encodings of the same operation is obtained by taking, at each index, the most reduced action among them. It is itself the same operation as each of them. Two encodings in which this rule cannot be read (key 5 is not an array, or an element of it is not a map) are the same operation only when their bytes are equal (Refined 2026-11-14: the rule did not say what to do with such invalid operations, which a compactor still merges). Wherever this specification compares operations of one `(device, seq)`, it compares them by this rule, after decrypting. That covers the own-remote check, compaction, unions, restores, backfill, and readers that meet two segments holding one seq.

**Keep the most reduced form (permanent).** A device that holds two encodings of the same operation keeps, uploads and merges their most reduced form. That applies to its `op` row, to a merged segment, to a restore and to a union. Replacing a stored row with a more reduced form is the only re-encoding of a received operation besides taking a new identity. Trimming is not enabled in version 1 (see Trimming), so a version-1 device meets a reduced form only from a later program that trims. (2026-11-24: this was "never un-redact", and its only reduction in version 1 was a redaction by a later program.)

**Bytes are not identity (permanent).** Nothing authenticates or names an operation by a hash of its bytes, except the segments and snapshots that hold it, which are rewritten. Removals and replaces lists may name tags and versions that never appear.

### Object storage: Compaction and snapshots (replaces "Compaction (not in version 1 of the implementation)")

Compaction reduces the number of objects a device lists and fetches. Snapshots let a device start from a state instead of replaying the whole log. Neither is a source of facts. The log is the definitive copy of a graph. The bucket holds it in full, and devices that keep the full log hold copies of it, as do exports. A snapshot is a cached value of the state at a version vector.

**History is complete (permanent).** For every device `D` with announced head `h` (its status, see Devices), and every seq `s` from 1 to `h`, some segment under `ops/v1/<D>/` holds operation `(D, s)` as the same operation as was uploaded. Nothing ever deletes the last segment holding an announced operation. Some segment of `D` ends exactly at `h`. Segments above a head are not history: no reader applies them (see Discovery).

**Segment size a reader must accept (permanent).** A segment's plaintext is at most the operation limit plus 1 KiB. A larger segment is invalid. With the 4 MiB operation limit proposed by the groups design (groups-v2 question 1), that is 4 MiB plus 1 KiB. The 1 KiB is for the framing of a segment that holds one operation of the maximum size, which is about 60 bytes. Writers and compactors keep the plaintext of every segment that holds more than one operation within 4 MiB, framing included. (Refined 2026-11-14: this said "within 4 MiB of operations". Each operation in a segment has a length prefix of 1 to 5 bytes, so 4 MiB of small operations would have passed the reader's bound: 40,000 operations of 100 bytes carry about 80 KiB of prefixes.)

#### Merging segments

**Blocks.** For each level `k ≥ 1`, the seqs of a device are divided into blocks of `16^k`. The level-`k` block `j` (`j ≥ 0`) holds seqs `j·16^k + 1` through `(j + 1)·16^k`. The **merged segment** of a block is the segment of that device whose range is the block's. It holds the block's operations in seq order, is sealed with the compactor's current key, and is named as every segment is (see Object storage). The **span** of a segment is `seq end − seq start + 1`. The base 16 and the levels are policy.

**Building a block.** A compactor may write the merged segment of a level-`k` block of device `D` when all of the following hold:

1. the block's last seq is at or below `D`'s announced head, as the compactor last read it;
2. the segments of `D` it listed that overlap the block together hold every seq of the block, and each has a span of at most `16^k`. One with exactly that span and the block's range is an earlier merged segment of the same block, and is an input like the others;
3. it has fetched and opened each of them in this pass, and each passed the checks a reader makes before applying a segment;
4. wherever two of them hold the same seq, they hold the same operation. Otherwise two databases wrote under one device id: the compactor writes nothing for the block, deletes none of those segments, and adds a `copy diverged` notice naming the device and seq (Reconciled 2026-11-04: renamed from `copy detected`, since a union reports the same case under that name, decision log 2026-11-04);
5. the merged segment's plaintext is at most 4 MiB. A block that would be larger is never merged, and neither is any block containing it. A compactor may skip a block early only when the plaintext sizes implied by the listed envelope sizes already exceed the limit;
6. the merged segment differs from every input: it holds more operations than each input, or it holds some operation in a strictly more reduced form than an input of the block's own range does. (Re-sealing an unchanged block under a newer key is open question 10.)

Refined 2026-11-14: condition 2 said "a span below `16^k`", and condition 6 is new. As written, a block that already had a merged segment could never be written again, so the repair that Part 4 relies on (a merged segment holding a less reduced form is replaced by one holding the most reduced form) was not allowed. A larger segment overlapping the block still stops the merge, so no block is built underneath a larger one.

A compactor may build a block of any level directly from smaller segments. It need not build the levels between.

The merged segment holds, for each seq, the most reduced form among the inputs that hold it (see Forms of an operation). A compactor that keeps the full log also takes its own `op` row into account when that row is more reduced than every input. Apart from that, operations are copied byte for byte.

**Keys.** A compactor needs the key of every input, which it finds as any reader does (see Encryption). It never merges a block with an input whose key it lacks. It writes only while it holds a current key that is not superseded. A device that has been rotated out compacts nothing.

**Deleting segments.** A compactor may delete a segment `X` of device `D` only when it has, in this pass, written or fetched, opened and checked a segment `Y` of `D` (several may share the work) that meets all of these conditions for every operation of `X`:

- `Y` holds the operation in a form at least as reduced as `X`'s;
- `Y`'s object name differs from `X`'s;
- `Y` **outranks** `X`. That means `Y`'s span is larger than `X`'s; or `Y` has the same seq range and holds some operation in a strictly more reduced form; or `Y` has the same seq range and the same forms, and `Y` is sealed with a key that replaces `X`'s, directly or through other replacements (see Encryption; "replaces" is defined under Key records in [encryption-v2.md](encryption-v2.md#keys-in-the-bucket-new-section-after-encryption). Reconciled 2026-11-16: this pointed to Encryption only, where the relation was not defined; encryption-v2 Part 9 item 18).

Outranking is a strict order with no infinite descending chains. Spans are bounded, forms are finite, and replacement has no cycles. So a segment that justified a deletion, if later deleted, was itself outranked by one that exists. At every instant some segment holds every announced operation, in a form at least as reduced as any form that has been deleted. This holds even when another compactor deletes `Y` between this pass's fetch of `Y` and its deletion of `X`: whatever justified deleting `Y` outranks `Y`, so it outranks `X` and is not `X`, and it holds `X`'s operations in forms at least as reduced.

Example. A device's seqs 1 to 16 are in upload segments 1–5, 6–12 and 13–16. A pass fetches the three, writes the merged segment 1–16, and deletes the three: the merged segment holds all their operations and has the larger span. A second compactor that fetched the three a moment earlier writes the same merged segment (the same name and plaintext) and finds the three already gone, which is a success.

Nothing under `ops/` other than segments a pass has justified is deleted. Nothing other than merged segments is written there by compaction. Deleting a key that is already gone succeeds.

Note on names and keys (Reconciled 2026-11-04, from encryption-v2 Part 9 item 6; reworded 2026-11-14). When the name key never changes (encryption question 1 (a), recommended there), two segments with equal plaintexts have one name, so the name condition excludes them, and the last outranking clause ("a key that replaces") decides something in one case only: two segments of one range and forms on either side of a restore under a new key, which have different name keys, once a lost key is found again so that one compactor can open both. Under encryption question 1 (b), per-key name keys, the clause decides after every rotation. If encryption question 2 (c) gives segments random names, this rule needs a tiebreak as well (Part 8). So the shape of this rule depends on encryption questions 1 and 2.

**Operations a compactor cannot decode.** Merging needs each operation's device and seq (keys 1 and 2), and comparing needs the rule of Forms of an operation. So a compactor merges every operation whose identity it can read, including operations of unknown kinds and invalid operations. For operations of an unknown format version, see open question 7. A compactor never trims an operation it cannot fully decode, and a snapshot never covers one. (This replaces "A device never compacts an operation it could not fully decode".)

**Changes larger than one operation.** A merged segment may hold any parts of any changes. Heads stand at change boundaries, and a block ends at or below the head, so compaction never makes part of a change visible.

**Running compaction.** Only sync engines compact. Any engine may compact any device's segments, including its own and those of retired and paused devices. A **pass** reads the directory and the statuses, as discovery does. For each device whose head has moved since this engine last finished that device's prefix, with nothing left that it could merge or delete (it records that head locally, as a cache), the pass lists every key under the prefix, with no start position. It ignores keys that are not segment keys and builds the blocks the conditions allow. After its merges for a device, it deletes every segment of that device that the rule allows. Where the provider has a batch delete (`DeleteObjects` on R2 and S3, up to 1,000 keys), it uses it, so that readers see the keys disappear close together. Elsewhere it deletes key by key. An engine that uploads history into a prefix (a restore, a union, a repair) forgets its recorded head for that prefix, so its next pass lists it. Refined 2026-11-14: segments that another engine adds below an unchanged head (such uploads, or a merge by a compactor that worked from an old listing) are found by other engines only when the head next moves, and under a retired head never. They cost a few objects and are otherwise harmless, with one exception that concerns trimming once it is enabled (Part 4, the stale compactor). A pass has a time budget and stops between steps when the budget is spent, first deleting what it has justified. A prefix that has no status is never compacted.

An engine does not compact:

- while `meta.maintenance` is set;
- while the engine is paused or retired;
- while it lacks the graph's current key (see Keys);
- on a constrained network (iOS Low Data Mode or an expensive network).

The Mac service runs a pass at most once an hour, after a discovery that applied operations or an upload of its own. (Refined 2026-11-14: without "or an upload of its own", a graph with one device would never be compacted.) The iOS app runs one only in a `BGProcessingTask` that requires network connectivity. Compaction never touches `blobs/`. These are policy.

**Uploads of history.** An engine cuts its own upload segments at level-1 block boundaries: an uploaded segment never holds both seq `16·n` and seq `16·n + 1`. Uploads of operations that are already history are cut at the boundaries of the largest blocks the 4 MiB cap allows, so that they need no merging. These are a restore, a union, and re-uploading own operations the remote lacks (`remote repaired`). This is upload policy and changes no format.

**Above a retired head.** Segments of a retired device whose seq start is above its retired head were uploaded but never announced. No reader applies them. Whether compaction deletes them is open question 1.

#### Trimming

Trimming is removing consistent inline content (key 4) from a set-data action in a stored operation, which leaves its meaning unchanged. The format allows it in every version (see Forms of an operation). A compactor may trim when it writes a merged segment, and a device holding an operation may trim its own row, but only for a version that no device will need the content of:

- the operation is valid, of a format version the trimmer knows, and fully decoded by it;
- a valid operation in object storage that the trimmer has opened replaces the version;
- every device in the directory that is not retired publishes a version vector that covers that replacing operation. Paused devices count, since they are not retired.

Trimming needs no blob: the trimmer need not hold or upload the version's blob, though it may upload one. Removing key 4 from a stored operation whose version is still current is not trimming. It is allowed only once the version's blob is in the bucket, since a current set-data without key 4 promises that its blob is there (see the set-data action; 2026-11-24, decision log "When a set-data carries its content inline").

**Trimming is not enabled in version 1.** Data is kept forever, and the inline content of past versions is part of the history. The format allows trimming so that the policy can change without a new format version.

#### Snapshots

A **snapshot** is the state at a version vector `V`: what applying exactly the operations `V` covers to an empty database gives, under the rules of Applying an operation, invalid operations applying as empty. For every device, `V` stands at the end of a change and at or below the device's announced head, and the builder's own entry is at or below its `uploaded_seq`. A snapshot holds state only, never operations, so devices that do not keep the full log can use it. It is derived data: deleting one loses nothing.

**What it holds:**

- the live node tags and edge tags;
- the live data versions of every node (the multi-value register), each with its tag, hash, size, inline content when the version came with it, and the timestamp of its operation;
- the node times the local tables cache (creation and modification time; see open question 2 for which nodes);
- the **uncovered tombstones** only: those of tags whose operation `V` does not cover. That includes the tags of data versions replaced before they arrived.

A tag that `V` covers and that is not live was removed or never added, and its operation is never applied again by a device that starts from the snapshot. So covered tombstones carry no information.

**What a format-1 snapshot may cover (Refined 2026-11-14).** A device that loads a snapshot treats every operation `V` covers as fully applied (see Starting from a snapshot). So a snapshot must hold the whole effect of the operations it covers. Two rules follow. A builder never covers an operation it cannot fully decode. And a later program that knows action kinds or fields with an effect that format 1 cannot hold builds a format-1 snapshot only at a `V` that covers no operation using them; beyond that it builds its own format. Otherwise a device running an older program would load the snapshot, and after its upgrade it would never learn the effect of those operations.

**Layout.**

```
snapshots/v1/<total>-<vv name>/manifest-<name hash>.snap
snapshots/v1/<total>-<vv name>/<part>-<name hash>.part
```

`<total>` is the sum of `V`'s entries, zero-padded to 20 digits. `<vv name>` is the first 16 bytes (32 hex digits) of the name tag of the encoded `V` (encryption-v2: a keyed hash under domain byte 9). `<part>` is the part's index, zero-padded to 6 digits. `<name hash>` is the first 16 bytes of the object's content salt. Manifests and parts are envelopes of their own kinds (7 and 8 in encryption-v2). A snapshot is **complete** when its directory holds a manifest whose parts are all present. An engine can **use** a snapshot when it is complete, the engine can open its manifest, and the manifest passes the checks that need no part: its graph id, its `V` against the directory name, and its `V` against the heads. (Refined 2026-11-14: "usable" is new. Building and pruning below went by "complete" alone, so a snapshot that no engine can use, for example one whose `V` is above heads that a restore wrote too low, or one sealed with a lost key, would have stopped every later build and pushed usable snapshots out.) A directory may hold two manifests, or two objects for one part index, when two builders disagreed about the state at `V`. A reader then tries each manifest, and takes for each index the object with the hash that manifest lists. Snapshot formats are not permanent. A format that holds more state goes under `snapshots/v<N>/`, which readers that do not know it never list.

**Format 1.** Every object is one deterministically encoded CBOR item using only version-1 types. Integers are below 2^63. `V` is an array of `[device (bytes16), seq (uint ≥ 1)]`, ascending by device bytes.

The manifest is an array: `[1, graph id (bytes16), V, largest timestamp of the valid covered operations as [wall, counter] ([0, 0] if none), device table (every device a row refers to, ascending), parts ([BLAKE3 hash of the part's plaintext (bytes32), plaintext size, row count] each, in order), row counts ([tombstones, node tags, edge tags, data versions, node times])]`.

A part is an array `[1, graph id, vv name (bytes16), part index, rows]`. Devices in rows are indexes into the device table. A row is an array whose first element is its kind:

| Kind | Row |
|---|---|
| 0 | uncovered tombstone: `[0, device, seq, index]` |
| 1 | node tag: `[1, device, seq, index, node]` |
| 2 | edge tag: `[2, device, seq, index, source, label, sink]` |
| 3 | data version: `[3, node, device, seq, index, hash (bytes32) or null, size or null, inline content (bytes) or null, wall, counter]` |
| 4 | node times: `[4, node, created, modified]`, each time in the shape the times design gives the add-node time field, or null when unknown |

Node, source, label and sink are node ids. The rows of all parts together are in strictly ascending order: by kind first, then by the remaining fields from left to right. Device indexes compare as numbers, and text compares by its UTF-8 bytes. Tag rows are unique by `(device, seq, index)`, and so are data-version rows. Node-times rows are unique by node. Parts are cut greedily, each taking the next rows for as long as its encoding stays within 4 MiB. So the snapshot at a given `V` is the same plaintext whoever builds it.

**Checks.** A reader checks a snapshot before loading anything from it:

- every object opens;
- the manifest's graph id is the remote's, and its `V` gives the directory's total and vv name;
- every listed part exists, opens, and has the listed hash and size;
- each part names the same graph and vv name, and its own index;
- rows are of known kinds, well typed and strictly ordered, with device indexes in range, and node fields are NIDs;
- tombstone rows are uncovered by `V`, and every tag row and data-version row is covered;
- size is present exactly when the hash is; inline content appears only with a hash and matches it (2026-11-24: "and is at most the inline limit" goes; key 4 may hold content of any size, and 1 KiB is only the writers' default);
- the row counts match;
- for every device, `V`'s entry is at or below the head the reader has read for it. A reader that finds an entry above the head reads that device's status again before judging. Heads never decrease, so a snapshot built correctly never fails this.

A snapshot that fails a check is not used: the reader records the error and tries the next one. A snapshot whose largest timestamp is more than `maxDrift` ahead of the reader's clock is not used either.

**Building.** A builder computes a snapshot from a log, never from the tables of the database it syncs. It works in a **scratch database**: a database with the same schema, outside every graph directory (in the engine's caches), which no client opens and nothing syncs, and which it may keep between builds. It discards the scratch database when its program changes, so that a fixed materialization bug does not live on in it (Refined 2026-11-14).

1. **Base.** The scratch database starts from what it held after the builder's previous build. Failing that, a builder whose local log is complete starts empty, and any other builder starts from the newest snapshot it can use and that passes its checks, or else empty. (Refined 2026-11-14: a builder with a complete log no longer starts from another builder's snapshot. It needs no download, and a replay from empty does not inherit that builder's mistakes.)
2. **Catch up.** It applies operations above the scratch database's version vector by the ordinary rules, up to each device's announced head (its own up to its `uploaded_seq`). A builder whose local log is complete (see Backfill) takes them from its `op` rows. Any other builder takes them from the segments it lists. For each device it stops before the first change that holds an operation it cannot fully decode, that the drift rule would defer, that a gap or an incomplete change leaves unapplied, or whose seq it holds in two forms that are not the same operation. `V` is the scratch database's version vector when it stops.
3. **Export.** In one read transaction it encodes the rows, the largest covered timestamp and the manifest.
4. **Upload.** If the directory already holds a snapshot it can use, it is done. Otherwise it uploads every part not present (checking with HEAD), then lists `snapshots/v1/`. It abandons the build if a snapshot it can use with a larger total exists, and otherwise uploads the manifest.

**When to build.** An engine checks at most once a day, outside maintenance, after a successful discovery. A snapshot is due when there is no snapshot the engine can use and the log holds at least 1 MiB. It is also due when the operations above the `V` of the newest snapshot it can use amount to at least the larger of 1 MiB and a quarter of that snapshot's size. A builder with a complete local log measures from its `op` rows; any other builder measures by listed segment sizes. Who builds is open question 5. The user can ask for a snapshot with `ge sync snapshot`. These are policy.

**Pruning.** For each snapshot format version it knows, an engine keeps the two snapshots it can use with the largest totals (ties broken by directory name). It deletes every other directory whose total is smaller than the larger of those two, manifest first and then its parts. That removes older snapshots, abandoned builds, and snapshots it cannot use that a usable one has passed. A directory with a larger total stays: it may be a build in progress. Builders prune after uploading, and a compaction pass may. A device that is loading a snapshot when it is pruned starts its load again (see below). Keeping two makes that rare, since the newest snapshot is pruned only after two more builds.

**Starting from a snapshot.** Three kinds of device start from a snapshot: a new device, whether or not it will keep the full log; a device that does not keep the full log and rebuilds; and a device that keeps the full log and rebuilds before its log is complete. A device joining a graph is created as an empty synced store with `meta.maintenance = 'rebuilding'`, so its first sync is such a rebuild. A device that keeps the full log and whose log is complete rebuilds by replaying its own `op` rows (see Rebuilding). A rebuild of any device from the remote's segments alone stays possible on request (`ge sync rebuild --from-remote`).

1. In one transaction, set `maintenance = 'rebuilding'`, and empty the materialized tables, the version vector and `deferred`, keeping `op`.
2. Read the directory and the statuses. List `snapshots/v1/` and take the snapshots it can use in descending order of total, using the first that passes its checks. If none does, replay the log from the segments.
3. Load the parts in order, in transactions of about a second each. A tombstone row is inserted and its tag deleted from the tag tables. A tag row or data-version row is inserted unless it is tombstoned. A node-times row is inserted. If `meta.pin_all` is set, the engine adds pinned wants for the blob-backed versions.
4. The transaction that loads the last rows does three things. It sets the version vector to `V`. It advances the clock by the receive rule from the snapshot's largest timestamp. And it deletes, on a device that does not keep the full log, the `op` rows `V` covers. The builder fully decoded those operations, so the snapshot holds their whole effect, and an operation the version vector covers is never applied (`deferred` was emptied in step 1). A device that keeps the full log keeps them as history. (2026-11-24: this step stopped treating covered `op` rows as pending re-application after an upgrade, own rows included. An operation is no longer applied in part (6.5), so no row is pending, and the ordinary rule covers what the exception did.)
5. The rebuild goes on as it would without snapshots. It downloads and applies the segments above `V` through the heads, its own device's included; then it applies from `op` its own operations that are not yet announced, and clears `maintenance`.

An engine that finds `maintenance = 'rebuilding'` when it starts begins again from step 1. So does an engine that finds a part gone in the middle of a load (the snapshot was pruned). The rows of two snapshots must never be combined. An engine may keep downloaded parts in its caches, by name.

Example for step 4. Device A adds an edge in its operation 7 and removes it in operation 9. A snapshot at a `V` that covers both holds neither the edge nor a tombstone for it. A phone whose older program did not know one of operation 7's fields deferred it, and A's later operations with it (6.5). The phone loads the snapshot. Its version vector now covers 7 and 9, so its next upgrade applies neither, and the edge stays gone. (2026-11-24: under partial application the phone would have applied 7's known actions and kept the row pending, and applying it again after the upgrade, with no tombstone left, would have brought the edge back.)

#### Backfill (new)

A device that keeps the full log but whose `op` table lacks operations its version vector covers is **backfilling**. This happens to a new device that started from a snapshot, and to a device switched to keeping the full log. Beside discovery and at low priority, it lists each device's prefix from the start. It fetches the segments that hold covered operations it lacks, and inserts their most reduced forms into `op` without applying them. (2026-11-24: "marked as having nothing to re-apply" goes; with no partial application there is nothing to mark.) Their effect is already in its tables, through the snapshot or an earlier application. Its log is **complete** when it holds every covered operation. Until then it rebuilds from a snapshot, builds snapshots from the remote, and cannot restore or take part in a union as a full log. Backfill never blocks uploads, wants or discovery. A segment that disappears during backfill means listing that prefix again.

#### Tombstones (replaces "Tombstones are never pruned in format version 1")

A tombstone matters only while the add it blocks can still be applied. The add of tag `(d, s, i)` is applied only when operation `(d, s)` is, and an operation is never applied again once the version vector covers it. A rebuild empties the tables first, so it needs nothing kept. (2026-11-24: a second exception, re-applying a pending row after an upgrade, went with partial application, 6.5. A deferred operation is not covered by the version vector, so its tombstones are not pruned.) So the engine deletes, outside maintenance, every tombstone whose tag the version vector covers and whose operation is not an own operation not yet announced:

```sql
DELETE FROM tombstone
WHERE seq <= (SELECT v.seq FROM version_vector v
              WHERE v.device = tombstone.device)
  AND NOT (device = :own_device AND seq > :uploaded_seq);
```

The earlier draft kept every tombstone whose operation had an `op` row. On a device that keeps the full log, `op` holds every operation, so that condition would never have pruned anything. The sweep runs in both modes, since every write produces operations. The same rule covers tombstones of data versions. Two devices that have applied the same operations hold the same uncovered tombstones, and comparisons of state in tests compare those. Programs that do not prune keep covered tombstones, which is harmless.

#### Discovery after compaction (amendment to Discovery)

A listed segment that answers 404 has been merged and deleted. The engine lists that device again and goes on. It gives up on the device for that discovery only after 30 seconds of relisting, and records `listingUnstable` then. Suppose a device's version vector entry `v` falls inside a merged block. Discovery then lists the merged segment, since its seq end is above `v`. The engine downloads it whole and skips the operations up to `v`. Blocks of one level are disjoint, so this wastes at most one merged segment per level per device. A compactor may have read a newer head than the reader has, and merged the segment that ended at the reader's head into a block that ends above it. The reader does not fetch a segment that ends above the head it knows (devices design). It reads that device's status again and goes on; the block ends at or below the head it then reads (Refined 2026-11-14). Nothing in discovery or compaction depends on whether a provider's listing start position is inclusive. Discovery starts after `<v>.`, which is never a key. Compaction lists from the start of a prefix.

The occasional format check also lists `snapshots/` with delimiter `/`. A snapshot format newer than the engine knows is reported as an available upgrade.

#### Devices (amendment to the devices design)

Every device id that ever announced keeps its prefix under `ops/v1/`. A retired device's segments through its head stay. Compaction merges them like any others, and since its head never moves, no pass lists its prefix again once it is merged. A paused device's segments are merged by the other devices. A snapshot keeps every device's version vector entry. Compaction and snapshots use the directory and the statuses in five ways:

- the directory lists the devices to compact;
- heads bound blocks;
- heads bound each snapshot's `V`;
- version vectors of devices that are not retired gate trimming (and later blob collection);
- the "keeps the full log" element can decide which devices build snapshots (open question 5).

A status written by a restore or a union (decision D10) is used like any other.

Reconciled 2026-11-04 (two requirements on D10, from groups-v2 and Part 8 of this draft):

- Every head a restore or a union writes for another device stands at the end of a change (groups-v2, A head never splits a change).
- A union writes a status only for a device id that has no status in the remote. A graph that shares history with the remote (a copy of it, or of a graph synced to it) holds device ids that are live there, and marking them retired would retire live devices. D10's "the other graph's device ids" is read as the ids the remote does not know. The decision log does not say this. Refined 2026-11-14: the owner is now asked in [oplog-v2.md](oplog-v2.md) question 8, which also covers the merging device's own id.

#### Blobs (replaces the paragraph on garbage collection in Blobs)

Compaction never touches `blobs/`. Blobs are kept forever for now. A later `ge blob gc` command deletes a blob only under three conditions: no current data version uses it; every device that is not retired has acknowledged the change that stopped using it; and writers refer to a hash only when they hold the blob or the hash is current. That collector needs nothing from snapshots, and snapshots need nothing from it. A snapshot holds only current versions, whose blobs are never collected. Evicting downloaded blobs locally stays safe at any time, except for a blob referred to by an own operation not yet uploaded.

#### Cold storage

The history stays under `ops/v1/` and is never moved to other keys. It may be moved in place to a colder storage class, but never to a class that needs a restore or rehydration before a GET (such as Azure's Archive tier). At the expected size, this is not worth configuring.

### Amendments elsewhere in the specification

- **Unknown data is preserved:** "a device never re-encodes an operation it received" gains "except to replace it with a more reduced form (see Forms of an operation)". The sentence "A device never compacts an operation it could not fully decode" goes.
- **Merge semantics:** "Tombstones are never pruned in format version 1" goes (see Tombstones).
- **The engine double-checks against the remote:** "holds exactly the local operations" and "holds different bytes" compare by the same-operation rule, after decrypting. The segment under `uploaded_key` may have been merged away. The check then fetches the listed segments that end at or above `uploaded_seq` and judges by the operations they hold. When the device's head is `uploaded_seq`, which is the usual case, one of them ends exactly there (see History is complete). (Refined 2026-11-14: this said that a segment ending at `uploaded_seq` always exists. After a crash between the status write and recording `uploaded_seq`, the head is higher, and a block may have absorbed that segment.)
- **Rebuilding:** as decided on 2026-11-04. A device that keeps the full log and has a complete log replays its `op` rows. Any other device follows Starting from a snapshot.
- **Schema, `op`:** no row is pending re-application, since an operation is never applied in part (6.5, 2026-11-24). An operation this reader cannot apply whole waits in `deferred` with its change. (2026-11-24: this said that a row carries whether it is pending, as `fully_decoded = 0`, and that rows below a loaded snapshot and backfilled rows are not pending. [oplog-v2.md](oplog-v2.md) section 1.5 has the schema.)
- **Sync configuration:** `ge sync join` creates the store with `maintenance = 'rebuilding'`. `ge sync snapshot` and `ge sync rebuild --from-remote` are added.
- **Object storage:** the layout gains `snapshots/v1/`, and the reader's segment size bound is stated.
- **Credentials:** an engine's bucket token, or its per-device Azure credential, must allow deleting objects.

## Part 2: what changed from compaction-combined.md

**Kept as it was:** the blocks (16, 256, 4,096) and the 4 MiB cap; building blocks from opened inputs only; the copy refusal (its notice now named `copy diverged`); keys and rotated-out compactors; the outranking idea, with no coordination between compactors; undecodable operations merged verbatim (still tentative, open question 7); block-aligned upload cuts; batched deletes; the 30-second relist; snapshots as encrypted parts of at most 4 MiB, built from a log into a scratch database, named by `V`, keeping two; restarting a snapshot load from step 1; the tombstone sweep's idea; trimming allowed by the format and off.

**Changed by decisions:**

- **The same-operation rule covers trimming** (2026-10-30). The merge writes the most reduced form, and deletion requires the justifying segment to be at least as reduced (Part 4, the stale compactor). (2026-11-24: this included redaction, from the purge rules of 2026-11-04, with the digest over the trimmed form. The owner withdrew those rules; action kind 0 is reserved.)
- **No partial application** (6.5, 2026-11-24). An operation with an unknown action kind or key is deferred whole with its change. The pending state of `op` rows goes, and so do the exceptions it forced on the tombstone sweep, snapshot loading (step 4) and backfill.
- **Inline content** (2026-11-24). Removing key 4 from a current version needs its blob in the bucket first; trimming a superseded version needs no blob (Trimming).
- **Heads (D1).** Blocks end at or below the head. History is complete through heads. A pass finds devices in the directory, not by listing `ops/v1/`, and lists a prefix only when its head moved, replacing the old "skip fully merged prefixes" rule. Snapshot `V` is capped at heads, and readers check it.
- **Rebuilding (2026-11-04).** A device that keeps the full log replays its own log, so the old question 4 is settled. Snapshots serve new devices and devices that do not keep the full log.
- **A new full-log device** loads a snapshot and backfills (2026-11-04). The Backfill section is new. Loading step 4 keeps covered `op` rows on full-log devices instead of deleting them.
- **Builders with a complete local log** replay it instead of downloading (from oplog-fable 3.13).
- **Tombstone sweep condition fixed** for full-log devices (oplog-opus Part 2).
- **Times (T2, T4).** Edge and node tag rows lose their per-tag creation times. Kind 4 node-times rows carry the cached creation and modification times.
- **Unions and restores.** The old draft's "Joining a re-seeded remote downloads the new remote … may start from a snapshot" goes. Uploads of history are block-aligned. Statuses written by restores and unions are used like any others.
- **Blobs.** "A later design may collect blobs, using the newest snapshot …" becomes "`ge blob gc`, by command, with Fable's condition, needing nothing from snapshots".
- **Paused devices.** They hold back trimming, as decided. Their engine does not compact.
- **Azure.** Batch delete is used where it exists. Nothing depends on the listing start being inclusive. No archive tier.
- **Delete rights.** The old question 10 is settled by the backup and full-log decisions (Part 6).

**Removed as moot:**

- the old Devices paragraph on retirement records and dropping a retired device's stranded change (heads stand at change boundaries, so no reader holds part of a change);
- "discovery may use status objects" (decided by D1);
- the listing-cost discussion;
- a pass's listing of `ops/v1/` with delimiter `/`;
- "an existing device never loads a snapshot" (still true, but now said by the rebuilding rules).

## Part 3: what is permanent and what is policy

**Permanent** (in the format, or relied on by every reader):

- history is complete through every announced head;
- action kind 0 is reserved (2026-11-24: it was redaction, with the digest over the trimmed form);
- the trimmed form;
- the same-operation rule, keeping the most reduced form (open question 9), and "bytes are not identity" (2026-11-24: "never un-redact" became "keep the most reduced form");
- merged segments are ordinary segments;
- the reader's segment bound of the operation limit plus 1 KiB;
- the `snapshots/` prefix, and that readers ignore snapshot format directories they do not know.

**Not permanent:** snapshot formats, including format 1 above; and what statuses carry beyond their permanent elements.

**Policy** (local, changeable without migration):

- fan-in, levels, the 4 MiB merge cap, block-aligned cuts. Compactors with different fan-ins work beside each other: the deletion rule goes by spans and forms, not by levels, so a disagreement costs only extra objects. The cap can be lowered freely, and raised only as far as the permanent bound on a segment allows (Refined 2026-11-14);
- pass cadence, budgets, who compacts, constrained networks, the recorded "merged through head" cache;
- whether trimming runs (off in version 1);
- snapshot cadence, who builds, how many are kept, the scratch database;
- tombstone pruning;
- the 404 relist time;
- the cleanup above retired heads (open question 1);
- cold storage.

## Part 4: failure and concurrency, for what is new

The old draft's analyses stand. Crashes mid-pass leave valid states, since a PUT is atomic and deletes come after the outranking segment exists. Two compactors with one key write identical objects. A reader that meets a deleted segment relists. Rotation and trimming races are as described there. What the new decisions add:

**The stale compactor and a trim (why deletion needs "at least as reduced").** A later program, with trimming enabled, trims a superseded set-data in operation `(D, 40)`, held in level-1 segment `A` (seqs 33 to 48). It writes `A'`, of the same range with key 4 removed. `A'` outranks `A`, and `A` is deleted. An older compactor `C` had fetched `A` before the deletion, with its siblings for the level-2 block 1 to 256, and writes the merged segment `B`, which holds the untrimmed form. Then `C` lists, opens `A'`, and asks whether it may delete it. Under the old rule `B` outranks `A'` (larger span, and the same operation), so `C` would delete the only trimmed copy, and the trim would be undone in the bucket. Under the new rule `B` is not at least as reduced as `A'`, so `A'` stays. The next pass that opens both writes the level-2 segment again, in the most reduced form (building conditions 2 and 6), and deletes `B` and `A'`. Until then a reader may fetch the untrimmed form from `B`, which costs only space, since both forms are the same operation. Version-1 compactors must follow this if trimming is to stick once a later program enables it (open question 9), which is why the rule is in Part 1 now. (2026-11-24: this example used a redaction, from the purge rules the owner withdrew. With redaction the stakes were an undone purge; with trimming they are space.)

Refined 2026-11-14, a limit of this repair. "The next pass" lists the prefix only when the device's head has moved, and the head of a retired or idle device does not move. So `B` can stay for as long as that. (2026-11-24: this paragraph also said how a purge must make compactors look again, and that a purge reaches only the bucket's current contents and the devices, since the provider keeps what was deleted. Both are for the later purge design, which version 1 does not constrain.)

**Building merged segments from a local log saves nothing.** Oplog-fable suggested that a compactor holding a complete log could build merged segments from `op` instead of fetching inputs. But deleting an input needs that input opened, to know that it is not more reduced than the merged one. So every input is fetched anyway, and the optimization only changes where the merged plaintext comes from. Not adopted.

**Heads and compaction.** Blocks end at or below the head, so compaction never merges an unannounced upload. The segment ending at the head is never merged into a block ending above it. So the own-remote check's "a valid segment ending at `uploaded_seq`" survives every pass. A compactor with a stale head merges less. A head never decreases, so a stale head is never above the true one.

**Paused devices.** A paused device's engine neither compacts nor builds. Its head is frozen, its prefix is merged by others, and its stale version vector holds back trimming (decided). When it resumes, it catches up from segments like any absent device. Its `uploaded_key` may have been merged away, which costs one GET in the own-remote check.

**Restores and unions.** A restore uploads operations the remote lacks. A union uploads the other graph's operations. Both write statuses (D10). Either may overlap existing segments, which the deletion rule handles. A device that already holds operations of a union's device ids (a copy that shares history) meets the same operation, or `copy diverged`. Compaction's `copy diverged` (Reconciled 2026-11-04: formerly `copy detected`) is the same case in the bucket. A restore from a copy of the remote brings back old snapshots. They pass the checks if their `V` is at or below the restored heads, and are otherwise skipped. A restore under a new key, when every key is lost, leaves old snapshots that need a key. No engine can use either kind, so they do not hold back a new build, and they are pruned once a usable snapshot has a larger total (Refined 2026-11-14; see "use" under Layout). Restores can write a head below operations that some device holds applied, which interacts with the D8 cleanup (open question 1).

**Union and snapshots.** After a union, the newest snapshot covers none of the added device ids. A new device loads it and then applies the whole merged-in log above it (for the owner's graph, about 24 MB, oplog-fable section 2). The quarter rule then makes the next build due at once.

**Full-log builders.** A builder that keeps the full log may hold operations beyond the heads. Its own operations beyond `uploaded_seq` are unannounced and may yet be renumbered by a new identity, and operations of a union it is still uploading are not yet announced. Capping `V` at heads and `uploaded_seq` keeps those out, so a device loading the snapshot agrees with devices that apply through heads.

**Snapshot loads on full-log devices and upgrades.** A full-log device that loaded a snapshot keeps covered `op` rows, and backfill inserts more. The version vector covers them, so no upgrade applies them again, and a state that lacks their covered tombstones is safe. (2026-11-24: under partial application such rows could stay pending re-application, which would have brought removed tags back, so this draft marked them "nothing to re-apply". With no partial application, 6.5, the mark is not needed.)

**Delete rights.** Every engine still needs delete rights for compaction and pruning, so a bug or a stolen token can delete history in the bucket. The remote is no longer the only complete copy. Every Mac keeps the full log by default, and `ge log export` and copies of the remote are backups, so `ge sync restore` repairs such a loss. Blobs are the exception: the log holds only their hashes, and a deleted blob survives only where a device holds the file.

**Azure.** The native backend lists by opaque markers and deletes key by key (deletes are free, according to the decision log). Without a batch delete, readers meet 404s spread over a pass instead of close together, which the relist rule absorbs. Conditional writes are needed only for statuses and the directory, not by compaction.

## Part 5: numbers

From compaction-opus's scripts. These are exact encodings. The reference graph has 100,000 edges, 50,000 nodes and 10,000 data values. The simulated year has three devices, 124,243 operations, 20 MB of history and 72,926 uploaded segments, with requests sequential at 80 ms each. None of this depends on the new decisions, except where noted.

| | Without compaction | With compaction |
|---|---|---|
| Objects under `ops/v1/` after a year | 72,926 | 145 (20 MB) |
| Catching up after 1 / 7 / 30 days | 342 / 1,543 / 5,783 requests | 27 / 54 / 62 requests (0.1 / 0.7 / 1.9 MB) |
| Merging, whole fleet | | about 19 merged segments a day, about 460 requests a day; Class A about 600 PUTs and 2,200 listings a month |

On the owner's `pictures` graph after import, according to oplog-fable section 2 (measured on the node files, 2026-11-02), the log is about 24 MB, in 6 parts of 4 MiB. A snapshot is about the same size, since every imported fact is live: about 6 parts. That is larger than the old draft's 6 MB reference snapshot. It is also past 16 MiB, the size at which the earlier drafts judged a single object too large to decode in memory on iOS (compaction-fable: perhaps three times its size in memory while decoding), which supports parts over a single object. The 6 import parts are about 4 MiB each and are never merged. The 24 MB was measured before `@file-hashes` was dropped, so the real figure is somewhat smaller (decision log, Compaction and snapshots).

Derived figures:

- **The quarter rule.** On a 24 MB snapshot, the quarter rule makes a build due after about 6 MB of new log. At the reference workload's 20 MB a year, that is a build every three to four months. Weekly builds would upload about 1.2 GB a year.
- **A new full-log device.** After a year it downloads the snapshot (about 24 MB), then backfills about 44 MB of history, mostly in 4 MiB objects.
- **Request budget.** The decision log's worst case under D1 is about 84,000 Class A and 1.1 million Class B requests a month, for three always-on Macs and a phone. Compaction adds a few thousand Class A, since D1 removes listings of prefixes whose head has not moved. The total stays well inside R2's free million.

Tombstones without pruning: about 11,000 rows a year on the reference workload (compaction-opus).

No new measurements were made for this draft.

## Part 6: what happened to the old draft's 13 questions

| Old | Topic | Now |
|---|---|---|
| 1 | Snapshot cadence | Still open: question 3 |
| 2 | Snapshot shape and compression | Still open: question 4 (the owner's graph makes parts more clearly needed) |
| 3 | Fan-in and cap | Still open: question 6 |
| 4 | Repair rebuild from a snapshot | **Settled** by "Rebuilding (owner, 2026-11-04)": full-log devices replay their own log; others use a snapshot and the operations after it |
| 5 | Tombstone pruning now | Still open: question 8, with the corrected condition |
| 6 | Discovery without listing | **Settled** by D1 (2026-11-04): a directory object plus per-device statuses with heads, read by GET |
| 7 | Snapshots from the log or the tables | Still open, reshaped by full logs into who builds and from what: question 5 |
| 8 | Trimming stated in the format | **Settled** 2026-10-30 (stated now, off in version 1). A new question about its place beside redaction: question 9 (narrowed 2026-11-24: version 1 has no redaction) |
| 9 | Compacting undecodable operations (6.6) | Still open (6.6 is tentative), sharpened by the redaction rule: question 7 (narrowed 2026-11-24: kind 0 is reserved, not redaction) |
| 10 | Delete rights and a second copy | **Moot**: backups are `ge log export` or a copy of the remote, Macs keep the full log, and `ge sync restore` repairs a remote (2026-11-02 to 2026-11-04). Delete rights remain needed and are no longer the only risk to the history |
| 11 | Re-encrypting old segments after a rotation | Still open, tied to encryption question 1: question 10. Encryption question 2 (c) would also change the deletion rule (Part 1) |
| 12 | The largest segment a reader must accept | **Folded** into groups-v2 question 1 (the old groups question 7): the bound is the operation limit plus 1 KiB, whichever limit that question picks |
| 13 | Rollout of the reader side first | Still open, small: question 11 |

## Part 7: open questions for the owner

Each question is self-contained. "Lasting" is the complexity the finished system keeps, "effort" is the work to build it, and "runtime" is the cost when running.

### 1. Deleting unannounced segments above a retired head, now that restores write heads (new; revisits D8)

**Answered** (owner, 2026-11-29): (b). D8's cleanup is withdrawn, and a restore may raise any head, retired ones included, to the end of the last whole change it holds without a gap. Recorded in the decision log under D8 and D10.

**Background.** A device's status carries its **head**: the seq through which its operations are announced. Readers apply nothing above it. When device A retires device R while R is uploading, the conditional write may cut R off. R's last segment, say seqs 501 to 520, is then in the bucket but never announced, and R re-issues those operations under a new id if it rejoins. D8 (2026-11-04) decided that such segments are deleted later by a compaction cleanup rule. D10 decided that a restore writes the statuses that were lost, with "as head the highest seq it holds without a gap", and that a union writes the other graph's ids as retired at the head it uploaded.

**The problem.** A restore can write a head that is lower than history other devices hold. Example: the bucket is lost. A Mac that was offline for two weeks restores first. It holds R's operations through 450, while R had announced through 500 before R died, so it writes R's status at head 450. The main Mac, which applied R through 500, then restores too. It uploads 451 to 500, but R's status already exists, so D10 does not rewrite it, and 451 to 500 stay unannounced. New devices never apply them while the main Mac has. Their states differ for good. If anyone then retires R (it is dead), the D8 cleanup deletes 451 to 500, which are history some device applied. The same holds for a retired status a restore writes from its `device` table if its log holds less than the recorded head.

**Two decisions in one (Refined 2026-11-14).** The question holds two choices that the options combine. The first is whether a restore may raise a head that an earlier restore wrote too low. Without that, the devices in the example never agree again, whatever happens to the cleanup. The second is whether the cleanup stays. The cleanup saves little: the segments of at most one interrupted upload per retirement race, usually one object. A raise and an immediate cleanup cannot be combined safely: a pass could delete 451 to 500 between the second restorer's upload and its status write, and the raised head would then announce operations no segment holds. That is why (c) needs a waiting time.

**Options.**

- **(a) Keep D8 as decided and D10 as worded.** Lasting: no new rule. Effort: none. Runtime: none. But it accepts the divergence above, and the cleanup can delete history that some device applied.
- **(b) Drop the cleanup, and let a restore raise any status's head, retired ones included, to the end of the last whole change of that device that the restorer's own log holds without a gap** (conditional write). Raising is safe because a restorer's log holds other devices' operations only if it applied them, and so only if they were announced. Reconciled 2026-11-04: this option first said "the highest seq present without a gap in the bucket after its upload". That was wrong in two ways. The bucket may hold the first segments of a cut whose upload was interrupted, so the head could fall inside a change (groups-v2 Part 8 item 1). And the bucket may hold segments above a retired head that the retired device has since re-issued under a new id at its rejoin, so raising to them would apply those operations twice. The safety argument above only covers what the restorer holds, so the option now says that. The recommendation is unchanged. A restore from an export is safe for the same reason (Refined 2026-11-14: this said the export would need to record heads): [oplog-v2.md](oplog-v2.md) section 1.14 now has an export of a synced graph leave out own operations not yet announced, so the end of the last whole change an export holds for a device is a safe head. Lasting: a retired status stays retired, but its head may still be raised by a restore, which is one more writer of a retired status than D10 has; one rule fewer (no cleanup). Effort: small, in the restore path. Runtime: a few orphaned objects forever, at most one interrupted upload's segments per retirement race. The second restore still has to be run by hand on the device that holds more, since other devices' operations are uploaded only by `ge sync restore` (decided).
- **(c) Keep the cleanup and add the raise of (b), with a grace period:** delete only segments above a retired head that are older than, say, 30 days, by `LastModified`. Lasting: both rules, plus a clock-based condition. Effort: the raise, the cleanup and its test of the race. Runtime: no orphaned objects after the grace period. A restore that raises a head after the grace period has passed races with the cleanup and can lose operations, so the hazard of (a) is made rare, not removed.

**Recommendation: (b).** The cleanup saves almost nothing and is the only rule that deletes operations some device may have applied. Raising heads in restores is needed for the devices to agree again, whatever is decided about the cleanup. This reverses D8 and extends D10, both owner decisions of 2026-11-04, so it needs the owner's explicit answer.

**What this question does not cover, and what depends on it** (Refined 2026-11-14).

- The raise only helps where some log still holds the operations. Where none does (the example's 451 to 500, if the main Mac were gone too), nothing brings them back under any option; [oplog-v2.md](oplog-v2.md) question 12 asks what is done with such a hole.
- A live device whose head a restore wrote too low is a separate problem: D10 has it write its own status again, which announces operations that no segment holds unless it uploads them first. That is oplog-v2 question 2 and section 1.15, and [decided-review-sync-storage.md](decided-review-sync-storage.md) finding 1. This question is about devices that cannot repair their own head: dead and retired ones.
- The same raise repairs heads that fell back because an old copy of the remote was copied over newer statuses (decided-review finding 3), provided a restore is run afterwards.
- Oplog-v2 question 2 (d) and question 8 (d) are written on the assumption that restores raise heads, retired ones included. Under (a) here they lose their repair path: an old id retired at a low head could never get its lost operations back.

### 2. Node times for nodes that no longer exist (new; from T2 and the snapshot)

**Background.** Each node's creation time (the earliest add-node, or its explicit time field) and modification time (raised by every applied action touching the node, T2) are cached in the local tables, and snapshots carry them (T2). Both are functions of the operations: a minimum and a maximum over the operations' timestamps, with imported operations counting only through their explicit times.

**The problem.** Suppose the cache, and so the snapshot, keeps times only for nodes that currently exist. Node N is created on Monday and deleted on Tuesday. On Wednesday an edge to N arrives that another device added concurrently with the deletion, so N exists again (add-wins). A device that replayed the log knows N's Monday creation time. A device that loaded a snapshot taken on Tuesday evening does not: its creation time for N is unknown, or comes from the edge's operation. The two devices then show different times for N, for good. The same happens after a restore, a union, or any late operation.

**Options.**

- **(a) Keep a times row for every node any covered operation touched,** existing or not. Lasting: one statement ("times are a function of all operations") that holds on every device and in every snapshot. Runtime: one row per node ever created, not only per live node, in the tables and in snapshots.
- **(b) Drop times with the node.** Lasting: a reappearing node's times depend on how each device reached its state. That is true even without snapshots: a device that applied the late edge before the deletion never saw N go, and keeps Monday; a device that applied them the other way round dropped the row. So under (b) node times are not a function of the operations at all, against T1's "found from the operations". Runtime: rows only for live nodes.

Effort is the same for both. (Refined 2026-11-14: the order-of-arrival point is new.)

**Recommendation: (a).** Times are displayed everywhere, and a value that differs between devices looks like a bug. The cost is one small row (a node id and two times, about 40 bytes) per deleted node. This belongs to the times design; the snapshot only mirrors whatever the table holds.

One limit holds under both options (Refined 2026-11-14): a redacted action no longer names its node, so a device that replays a log holding the redacted form computes times without it, while a device that applied the original keeps them. That is for the later purge design (Part 8). (2026-11-24: moot for version 1, which has no redaction. The owner requires the later purge design to leave every device with the same node times.)

### 3. Snapshot cadence (old question 1)

**Background.** A snapshot lets a new device, or a device without the full log, start without replaying the history. On the owner's graph it is about 24 MB in 6 parts (oplog-fable). Building one costs a replay into the scratch database (free on a full-log Mac) and the upload of all its parts. (Reconciled 2026-11-04: this said "the changed parts". Every part names its snapshot's version vector, so no part is shared between two snapshots; encryption-v2 Part 9 item 7.)

**Options.**

- **(a) Weekly.** Lasting: simplest to explain. Runtime: about 1.2 GB of uploads a year on the owner's graph, since a week in which anything at all changed uploads the whole snapshot again. (Refined 2026-11-14: this said "whether or not anything changed". A week with no change gives the same version vector, and nothing is uploaded.)
- **(b) When the log above the newest snapshot reaches a quarter of its size (at least 1 MiB), checked daily.** Lasting: one ratio. Runtime: a new device downloads at most about 1.25 times the snapshot. Builds come every three to four months on the reference workload, and at once after a union or an import.

Effort is the same for both.

**Recommendation: (b).**

Related (Reconciled 2026-11-04): groups-v2 Part 8 item 12 points out that until the first snapshot exists, a new device applies the whole import as one group, which on iOS needs a foreground session (groups-v2 question 6). Under either option a check right after a device's first upload of a graph would build the first snapshot sooner. That is policy and can be added to either option.

### 4. Snapshot shape and compression (old question 2)

**Background.** A snapshot can be one object or a manifest with parts of at most 4 MiB. The owner's graph gives about 24 MB. The earlier drafts took 16 MiB as the size above which decoding one object in memory on iOS becomes a concern.

**Options.**

- **(a) Parts, uncompressed.** Lasting: a manifest, and greedy part cuts. Runtime: a reader's memory is bounded by 4 MiB, parts load in transactions of about a second, and a retried build, or a second builder of the same `V`, skips parts already present by HEAD. (Reconciled 2026-11-04: this said "unchanged parts are skipped by HEAD". Parts of snapshots at different version vectors are never shared, since each part names its `V`; encryption-v2 Part 9 item 7. The recommendation does not rest on it.)
- **(b) One object.** Lasting: less format (no manifest, no part names, no rule for a part that is missing). Runtime: about 24 MB held at once on iOS, or a decoder that reads the object as a stream; an interrupted download starts again from the beginning.
- **Compression with zlib** (6.0 MB became 3.3 MB on the reference graph, compaction-opus). Lasting: a codec in the snapshot format; Apple's Compression framework has zlib, and the Haskell vectors would need one. Runtime: about half the download. Snapshot formats are not permanent, so compression can come later.

**Recommendation: (a), uncompressed for now.**

### 5. Who builds snapshots, and from what (old question 7, reshaped)

**Background.** A builder replays a log into a scratch database. That catches local damage and differences between the CLI's and the engine's materialization, which spread if a builder copies its own tables. Macs keep the full log by default, so they can replay locally with no download. iOS does not keep it, so an iOS builder downloads the base snapshot (about 24 MB) and the segments above it in a `BGProcessingTask`. The 2026-10 decision let iOS build in a `BGProcessingTask`; that was before full logs.

**Options.**

- **(a) From a log, by any engine:** the local log when complete, else the remote. Lasting: two sources for one replay. The remote source is the same code as a rebuild from a snapshot, so it adds little. Runtime: a device without the full log either keeps the scratch database between builds, which is a second copy of the graph's tables on the phone, and downloads again the segments since its last build; or it downloads the base snapshot (about 24 MB) for each build. Several engines may build the same snapshot at once; they write the same objects.
- **(b) From a log, by devices whose log is complete only.** If no such device exists (the status says so, and `ge sync status` warns), no snapshots are built. Lasting: one source. Runtime: no iOS downloads. A graph with only iOS devices has no new snapshots, so new devices replay the history.
- **(c) From the builder's own tables.** Lasting: no scratch database. But every new device inherits the builder's damage, which is the reason the rebuilding decision gave for not rebuilding a full-log device from a snapshot. Runtime: a build is one read transaction.
- **(d) As (a), but a device whose log is not complete builds only when no device in the directory that is neither retired nor paused keeps the full log** (Refined 2026-11-14: this was the recommendation's rider, now an option of its own). Lasting: (a) plus one condition read from the statuses. Runtime: iOS builds only in graphs without a Mac. Weak spot: a Mac that is in the directory but switched off for months stops snapshots from being built, so new devices replay more of the log until it returns or is paused or retired.

Effort: (b) is the least; (a) and (d) add the remote source; (c) is separate code from every rebuild.

**Recommendation: (d).** Every graph then gets snapshots, and iOS does the work only when it must. Against the recorded decision ("iOS compacts and builds snapshots in a `BGProcessingTask`"), this changes only snapshot building, and only where a full-log Mac exists; iOS still compacts.

### 6. Fan-in and cap (old question 3)

**Background.** Compaction merges blocks of 16, 256 and 4,096 seqs, each at most 4 MiB.

**Options.** (a) 16 with a 4 MiB cap; or (b) 64 with 16 MiB. Lasting: the fan-in is policy either way, and compactors with different fan-ins can work beside each other. The cap is not free (Refined 2026-11-14: this said "identical; both are policy"): Part 1 makes the largest segment a reader must accept permanent at the operation limit plus 1 KiB, so (b) needs that bound to be 16 MiB plus 1 KiB for good, and every reader, iOS included, must then decode 16 MiB segments. Effort: the same. Runtime: 16 halves catch-up and new-device requests (54 against 104 for a week; 145 against 322 objects after a year) for four times as many merge PUTs (6,785 against 1,573 a year, all inside the free tier; compaction-opus). With a 4 MiB cap, no multi-operation segment is ever larger than an upload, which matters with the 4 MiB operation limit proposed for groups. If `ge log export` aligns files to compaction's blocks (oplog-opus C2), the fan-in also fixes the export's file layout.

**Recommendation: (a).**

### 7. Compacting operations a device cannot decode, and what comparisons may assume of future versions (old question 9; decision 6.6 is tentative)

(2026-11-24: narrowed. Version 1 has no redaction, so the structure the same-operation rule reads is key 5, action key 0 and kind 5's key 4; "kind 0 is redaction" drops out of option (a), and kind 0 is only reserved. The redaction example below is moot for version 1: a purge is built only once every device that is not retired runs a program that supports it, so no version-1 compactor is left to meet a redacted form. The question of merging operations of unknown versions or kinds, and invalid ones, stays.)

**Background.** A merge copies an operation's bytes and needs only its device and seq. The strict alternative leaves every block holding an operation of a newer program (or an invalid one) unmerged until an upgraded device compacts it, and invalid ones unmerged forever. New: the frozen same-operation rule compares the action arrays (operation key 5) action by action, and looks for kind 0 (redaction) and kind 5's key 4 (trimming). Only keys 0, 1 and 2 of an operation are permanent today. Suppose a version-2 program redacts an action in a version-2 operation. A version-1 compactor holding both forms can only compare bytes. It finds them different and reports `copy diverged`, refusing to merge. Or, if it merges each form separately, it cannot follow "never un-redact".

**Options.**

- **(a) Allow merging every operation, and make the structure the rule reads permanent:** key 5 is the action array; each action is a map whose key 0 is its kind; kind 0 is redaction; kind 5's key 4 is inline content consistent with keys 2 and 3. Lasting: four more permanent facts about future versions, which a new format version must respect. Effort: none beyond the rule. Runtime: every block merges.
- **(b) Allow merging, but compare operations of unknown versions by bytes only.** Two differing forms of such an operation then make the block unmergeable, with no notice; neither form is deleted. Lasting: one exception in the comparison. Runtime: a redaction by a newer program leaves those blocks unmerged on older compactors until they upgrade.
- **(c) The strict rule:** never merge what the compactor cannot fully decode. Lasting: simplest rule. Runtime: blocks with newer operations stay unmerged until an upgraded device compacts them, and blocks with an invalid operation stay unmerged forever. One invalid operation keeps its level-1, level-2 and level-3 blocks from being built, so its range of 4,096 seqs stays as up to about 45 objects instead of one.

Effort is the same for all three.

**Recommendation: (a).** Version 1 already depends on these keys staying put (the redaction rule is frozen), and stating it makes compaction indifferent to future versions. (2026-11-24: the reason now is trimming, which reads key 5 and kind 5's key 4 in every version; the redaction rule is withdrawn.)

Related (Reconciled 2026-11-04; moot 2026-11-24, since version 1 has no redaction and groups-v2 question 7 is moot): [groups-v2.md](groups-v2.md) question 7 asks about another gap in the frozen purge rules. Redacting the action that made an operation invalid makes its reduced form valid, so devices holding different forms can disagree on what it applied. Under option (a) here, compaction merges such forms as the same operation and keeps the redacted one, which makes that disagreement reach every device that later reads the merged segment. The two questions can be answered independently, but groups-v2 question 7 (a), a writer rule, keeps this one from mattering.

### 8. Local tombstone pruning in version 1 (old question 5)

**Background.** A tombstone records a removed tag so that a late add of it stays dead. Once the version vector covers the add's operation, the add can never be applied again. (2026-11-24: this had an exception, re-application of pending rows after an upgrade, which went with partial application, 6.5. That also settles the decision log's finding 29.) Snapshots carry only uncovered tombstones either way. Neither implementation prunes today: the only `DELETE FROM tombstone` is in clearing tables (`cli/src/DAL/SQLite/Store.hs:422`, `Nodal/GraphKit/Sources/GraphStore/Materialization.swift:263`).

**Options.**

- **(a) Prune now with the sweep in Part 1.** Lasting: one statement in each implementation; tests compare uncovered tombstones only. Runtime: the table holds only removals in flight.
- **(b) Later.** Lasting: none now. Runtime: about 11,000 rows a year on the reference workload. Adding pruning later needs no migration, since devices that prune and devices that do not mix freely.

**Recommendation: (a).** The condition is now written correctly for full-log devices before any code exists. Waiting also buys no simpler reasoning (Refined 2026-11-14): a device that starts from a snapshot holds only uncovered tombstones from its first day, so the rules that make pruning safe (a covered operation is never applied again; 2026-11-24: this read "applied again only when its row is pending") must hold in version 1 under either option. Under (a) every device is in that state, and the tests exercise it.

### 9. Trimming's place beside redaction (new; old question 8 settled)

(2026-11-24: narrowed. Version 1 has no redaction, so part 1, what the digest is taken over, is moot, and so is the redacted end of the order in options (a) and (b). What remains is part 2 without redaction: whether a trimmed form counts as more reduced, so that whoever holds both keeps the trimmed one, original < trimmed. Part 1 of this draft assumes yes. Option (c) is unchanged.)

**Background.** Trimming (decided 2026-10-30, off in version 1) drops inline content (at most 1 KiB by the writers' default; 2026-11-24: any size is valid) from superseded set-data actions. Redaction (frozen 2026-11-04) replaces a whole action with `{0: 0, 1: digest}`. The decision says that whoever holds two forms keeps "the more redacted one". Two things are left unsaid (Refined 2026-11-14: the question is now split into these two).

**Part 1: what the digest is taken over.** The decision says the digest is the hash "of the original action's deterministic encoding", and also that two encodings are the same operation when, "after trimming, each action is equal or one is the redaction of the other". For a set-data with inline content these two sentences do not fit together. Example: a set-data with inline text is redacted on one device, with the digest over the original. Another device holds the trimmed form. It cannot check the digest, because it no longer has the inline text, so it sees two different operations under one `(device, seq)` and reports a copy. Only a digest over the trimmed form can be checked by every holder. There is no real choice here once trimming is in the format; the owner is asked to confirm the reading, since it changes the decision's words. Part 1 of this draft assumes it.

**Part 2: whether a trimmed form counts as "more redacted".** That is, whether a device that holds an untrimmed form and meets the trimmed one must keep and pass on the trimmed one.

**Options for part 2.**

- **(a) One order, original < trimmed < redacted (Part 1).** Lasting: one rule covering both. Every device that receives a trimmed form keeps it, so trimming, once enabled, also removes superseded inline content from full-log devices' local logs. Runtime: none in version 1.
- **(b) Trimming outside the order:** a holder keeps whichever trimmed state it has, and only redaction is "never undo". Lasting: two rules. A version-1 compactor that holds the untrimmed form may publish it again, so trimming could never be relied on to stick. Since trimming only saves space, that is a nuisance, not a leak. Full-log devices keep superseded inline content unless they trim it themselves.
- **(c) Drop trimming from the format** before the freeze. This would reverse the decision of 2026-10-30 (trimming is stated in the format now), and is listed only because it removes both parts of this question. Lasting: one fewer form and no key-4 exception. Runtime: superseded inline contents stay for good. On the owner's graph today that is little: 1,915 data values of at most 1 KiB, 91 KB in all, and 5.2 MB of plain-label texts, of which only edited ones would ever be trimmed (oplog-fable section 2). Enabling it later would need a new format version.

Effort: (a) and (b) are the same in version 1, where nothing trims; (c) is less.

**Recommendation: confirm part 1, and (a) for part 2.** It is the reading of "more redacted" with the fewest rules. (2026-11-24: now (a) without its redacted end, original < trimmed; part 1 needs no answer.)

### 10. Re-encrypting old segments after a rotation (old question 11)

**Background.** After a key rotation, compaction can rewrite blocks under the new key, so that the history eventually holds only new-key segments. That protects against a future leak of the bucket's contents, not against copies already taken. If the name key never changes (encryption question 1, recommended there), a rewrite has the same name and replaces the object in place. If names come from the current key, the old-key segment is deleted by the "key replaces" clause. Compaction never touches `blobs/`, so blobs are never re-encrypted under either option: every blob stays sealed with the key that was current when it was first uploaded, and a holder of an old key can read every blob uploaded before the rotation for as long as it exists (Reconciled 2026-11-04, from encryption-v2 Part 9 item 8).

**What it protects against (Refined 2026-11-14).** Only someone who gets an old key and, separately and later, the bucket's contents, without having had them before. It does nothing against the storage provider, who can keep every old object (encryption-v2's adversaries). It does nothing against a lost device, which holds the graph in plaintext and whose token is revoked first. And it leaves the blobs, which are nearly all of the content (about 49 GB against about 225 MB of log after ten years, oplog-v2), under the old key.

**Options.**

- **(a) Allow as low-priority policy:** rewrite every segment once after a rotation. Lasting: under a fixed name key, a rewrite puts different bytes under an existing segment name. That is an exception to "segment keys are written once and never rewritten in place" (spec, Object storage) and to the recorded intent that objects holding the graph's content are immutable (decision 5.1); it also needs an exception to building condition 6, which otherwise forbids writing a block that holds nothing new. Under per-key name keys there is no overwrite: the rewrite has a new name and the old object is deleted. It also departs from "rotation is forward-only: nothing old is rewritten" (assumed, awaiting confirmation). Effort: a policy for when, and the test of in-place rewrites. Runtime: uploading the whole log once per rotation: 24 MB plus growth on the owner's graph.
- **(b) Never;** old-key segments stay until an ordinary merge happens to rewrite them. Lasting: nothing. Effort: none. Runtime: none.

The "key replaces" clause of the deletion rule stays under either option.

**Recommendation: (b)** (Refined 2026-11-14: this was (a)). The protection is narrow and leaves the blobs out, and (a) is the only thing in the design that would overwrite a content object in place. It can still be added later as policy, without a format change, if rotation turns out to need it. Decided together with rotation.

### 11. Rollout (old question 13)

**Background.** Readers must tolerate compaction: 404s with a time-bounded relist, overlapping segments, merged segments that straddle their version vector, snapshot loading, and joining as a rebuild.

This is a question of order, not of design, and needs only a yes. There are three pieces (Refined 2026-11-14: the question did not separate them):

- **Reading:** everything in the list above. It must be in the first version that syncs real data, under either option, because a reader that lacks it breaks when any later engine compacts.
- **Merging and deleting.** Until it exists, object counts grow as in Part 5's "without compaction" column.
- **Building snapshots.** Until it exists, every new device and every rebuild of a device without the full log replays the whole log from segments. For the owner's graph that means applying the import as one large change, which on iOS needs a foreground session (groups-v2 question 6).

**Options.** (a) Build reading in the first version that syncs real data, and merging and snapshot building after it. (b) Build all three together. Effort: the same code either way; (a) lets the first version ship sooner.

**Recommendation: (a), reader side first,** with snapshot building next, before merging. No released reader then ever meets compaction unprepared.

### 12. Statuses a restore writes for devices that are gone (new, Reconciled 2026-11-04; from Part 8)

**Answered** (owner, 2026-11-29): (b) with the message of (d).

**Background.** When a remote loses device statuses, a restore writes them again from its local `device` table (D10): each device's name, whether it is retired, and a head. A restorer's table may say a device is live when it is not. Either the device died without being retired, or it was retired after the restorer last read its status. Such a status looks like any live status. Live devices that are not retired hold back trimming (off in version 1) and the later `ge blob gc`, through their stale version vectors. A device that is in fact alive is not affected: it finds the rewritten status at its next conditional write and handles it as D10 says.

**Example.** The iPad was retired on Monday. The Mac that restores on Friday was offline all week, so its `device` table still shows the iPad as live. The restored remote lists the iPad as a live device, `last synced` on Friday (the status's `LastModified`). It holds back `ge blob gc` until someone retires it again.

**Options.**

- **(a) Accept it.** The user retires such devices again by hand. Lasting: nothing new. Runtime: none in version 1, since trimming is off and gc does not exist yet. But the device list shows a misleading "last synced" date.
- **(b) Mark restore-written statuses in their display text.** The restorer writes element 6, the program text, as "restored by <restorer's name> on <date>" for every status it writes for another device. `ge sync status` and the sync page show that text, so the user sees which entries came from a restore and may need retiring. A live device replaces it at its next write. Lasting: one display convention, no new status element and no format change; element 6 then holds something other than a program for such statuses, which is harmless while it is display text only (D3) and in the way if it is ever read by programs. Effort: small.
- **(c) A new status element** that records the writer when it is not the device itself. Lasting: an appended status element, which the devices design allows for (readers ignore elements after the permanent ones); each element keeps one meaning, and a program can tell such statuses apart. Effort: small, and slightly more than (b), since readers must show it.
- **(d) Accept it, and have the restore say so** (Refined 2026-11-14). `ge sync restore` ends by listing the statuses it wrote for other devices, with the command to retire each. The user who runs a restore usually knows which devices are gone. Lasting: one message, nothing stored. Weak spot: nothing marks the entries afterwards. It can be combined with (b) or (c).

Writing such statuses as retired is not an option: a live device that found itself retired would stop syncing. ([oplog-v2.md](oplog-v2.md) question 5 does propose retired statuses for ids that a restore from an export does not know at all, which is a different case: there is no `device` row to say they are live.)

**Recommendation: (b), with the message of (d).** It costs nothing in the format and shows the user the entries to check, at the restore and afterwards. If the owner would rather keep element 6 for programs only, (c) is the same idea at the cost of one element.

## Part 8: problems found in the specification and other drafts

- **The old draft's deletion rule breaks "never un-redact".** A larger-span segment holding a less redacted form could justify deleting the only redacted copy (Part 4). Fixed in Part 1: a merge writes the most reduced form, and deletion needs "at least as reduced". (2026-11-24: version 1 has no redaction; the fix stands for trimmed forms, Part 4.)
- **The redaction digest is ambiguous** ("the original action's encoding") once trimming exists. The redaction of a trimmed set-data would not match the untrimmed one. Part 1 takes the digest over the trimmed form (question 9). (2026-11-24: moot; version 1 has no redaction.)
- **The same-operation rule needs more than keys 0 to 2 to be permanent.** It reads key 5, action key 0, kind 0 and kind 5's key 4 in operations of every version (question 7). (2026-11-24: kind 0 drops out; it is reserved.)
- **With a fixed name key, the old "key replaces" deletion clause could delete the object that justified it,** since the re-encrypted segment has the same name. Fixed by the condition that `Y`'s name differs from `X`'s. If D7's revisit of deterministic encryption gives segments random names, two equal segments of one range and key would never outrank each other. A clause "same key and forms: the smaller name outranks" would fix that. It forms a strict order only when restricted to equal keys; mixing it with key replacement can make a cycle.
- **D10's restore heads can be too low,** making devices diverge and letting D8's cleanup delete announced history (question 1). This is a problem in the devices answers, not in compaction alone. Any raise must stop at a change end and at what the restorer holds (question 1 (b), Reconciled 2026-11-04).
- **Statuses a restore writes for devices that are actually gone** (the restorer had not seen their retirement, or they died without one) look live. They hold back trimming and later `ge blob gc` until someone retires them. Reconciled 2026-11-04: now question 12.
- **A union that publishes the other graph's ids as retired (D10)** must skip ids that already have a status in the remote. A graph that shares history with the remote (a copy) holds live device ids. Reconciled 2026-11-04: stated in Part 1, Devices, for the owner to confirm.
- **The tombstone sweep as drafted prunes nothing on full-log devices** (oplog-opus Part 2). Corrected in Part 1.
- **Oplog-fable 3.13's backfill sets `fully_decoded` by decoding.** A backfilled row below a loaded snapshot that this reader cannot decode would then be re-applied after an upgrade and bring back removed tags. Backfilled rows must not be pending. The column's meaning is really "pending re-application", and renaming it would make that clear. (2026-11-24: moot; with no partial application, 6.5, no row is pending.)
- **Oplog-fable 3.13's "compacting from the local log" saves no fetches** under keeping the most reduced form (Part 4; 2026-11-24: was "never-un-redact").
- **Oplog-fable 3.11's restore "cut from seq 1 by the usual rule (so a device whose own uploads are already there meets identical segments)" is not so.** Upload cuts depend on timing (`cut_seq`), not only on seqs. It is harmless, since overlaps are tolerated. Part 1 makes history uploads block-aligned instead.
- **The spec's "History is complete" and the own-remote check speak of "the highest seq in object storage".** Under heads, segments above a head are not history. Stated through heads in Part 1.
- **The spec still says "A device never compacts an operation it could not fully decode"** and "compaction will be able to fold old devices' segments into snapshots" (Discovery). Both go.
- **The decision log's "Compaction and snapshot design questions" still lists "Discovery without listing" with `heads/v1/` and "whether a damage-repair rebuild starts from a snapshot" as open.** D1 and the rebuilding decision settled both.
- **Two notice kinds named one case:** compaction's `copy detected` (in the bucket) and the union's `copy diverged` (in a log). Reconciled 2026-11-04: Part 1 now uses `copy diverged`, the decision log's name. How a union should treat the diverged seqs themselves is groups-v2 question 8.
- **`ObjectStore` has no batch delete and no conditional put** (`Nodal/GraphKit/Sources/GraphSync/ObjectStore.swift`). Compaction needs the first, or per-key deletes on Azure. The devices design needs the second.
- **The spec's Schema still calls `op` "operations in transit only"** and Rebuilding still downloads everything. The 2026-11-04 decisions change both. That is the op-log rewrite, which this draft assumes.

Found in the review of 2026-11-14 (each fixed in this draft unless it says otherwise):

- **A block that had a merged segment could never be merged again** ("each input has a span below `16^k`"), so the repair of the stale compactor in Part 4 was not allowed by Part 1. Fixed by building conditions 2 and 6.
- **The reader's segment bound and the writers' 4 MiB did not fit:** 4 MiB "of operations" plus their length prefixes can exceed the operation limit plus 1 KiB. The 4 MiB now counts the whole plaintext.
- **"Complete" was not enough for building and pruning snapshots.** A complete snapshot that nobody can use (its `V` above the heads, or sealed with a lost key) had the largest total, so it stopped every new build and survived pruning. Both now go by snapshots the engine can use.
- **A format-1 snapshot built by a later program** could cover operations whose effect format 1 cannot hold. A device loading it treats them as fully applied and never learns the rest after its upgrade. Stated as a rule for later programs.
- **Own `op` rows below a loaded snapshot** stayed pending re-application ("of another device"), which could bring back a removed tag after an upgrade. (2026-11-24: moot; no row is pending, 6.5.)
- **A builder with a complete local log started from another builder's snapshot** when it had no scratch database, against the Summary ("it downloads nothing") and against the reason for building from a log.
- **The scratch database was kept across program upgrades,** so a fixed materialization bug would have lived on in every later snapshot.
- **A single-device graph was never compacted** (a pass ran only after a discovery that applied operations).
- **Two redacted actions with different digests** were given a comparison that could never hold; and operations whose action array cannot be read had no comparison at all (now bytes). (2026-11-24: the first half is moot; version 1 has no redaction.)
- **"A segment ending at `uploaded_seq` always exists"** fails after a crash between the status write and recording `uploaded_seq`. The own-remote check judges by operations, so only the sentence was wrong.
- **Leftover segments under a head that no longer moves are never found,** because a pass lists a prefix only when its head moved. Harmless in version 1. Not fixed: the later purge design has to make compactors look again after a redaction (Part 4). (2026-11-24: in version 1 it can only delay a trim, once trimming is enabled.)
- **Node times are not a function of the reduced log.** A redacted action names no node, so a replay or a snapshot build from a log holding the redacted form gives other node times than the devices that applied the original, and a redacted add-node loses a creation time, against T1. Not fixed here: it needs a rule on what may be redacted, which belongs with the frozen purge rules ([decided-review-sync-storage.md](decided-review-sync-storage.md) finding 4; groups-v2 question 7 asks a related question about validity). It also means "the snapshot at a given `V` is the same plaintext whoever builds it" holds only among builders that hold the same forms; two that differ leave two manifests in one directory, which readers now handle. (2026-11-24: moot for version 1, which has no redaction; the owner requires the later purge design to leave every device in the same state and with the same node times.)
- **Question 6 (b) and the permanent segment bound contradict each other:** a 16 MiB merge cap needs a 16 MiB reader bound. Said in the question.
- **Question 10 (a) under a fixed name key overwrites a segment object in place,** against the spec's "never rewritten in place" and the intent recorded with decision 5.1. Said in the question, and the recommendation changed to (b).
- **D10's 412 rule for a live device** can announce operations that no segment holds (decided-review finding 1, oplog-v2 question 2). Question 1 here does not repair that case and now says so.
