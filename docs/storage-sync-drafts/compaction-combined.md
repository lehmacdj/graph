# Compaction and snapshots: the merged proposal

This merges `docs/storage-sync-drafts/compaction-fable.md` and `compaction-opus.md` into one proposal, and updates it for what has been decided or drafted since they were written: encryption of every object, atomic groups, set-data carrying hash and size with optional inline content (labels as nodes v3), the multi-value data register (batch 2), creation times on edge and node rows (batch 4), per-device status objects and retirement (batch 5), and the owner's answers on compaction (history kept forever; iOS compacts in a `BGProcessingTask`; an offline catch-up target of about a week; listing cost deferred).

Part 1 is specification text to replace "Compaction (not in version 1 of the implementation)" in `docs/storage-sync.md`, with the amendments it needs elsewhere. Parts 2 to 7 are not spec text: where the drafts differed and which choice this takes, what is permanent and what is policy, the failure analysis of what is new, numbers, the open questions, and the dependencies on other drafts and problems found.

**Dependencies.** Three designs this one touches are being merged at the same time (encryption, atomic groups, devices). This text refers to them by what it needs from them rather than by their final details: from encryption, that every object is an envelope opened with a key the object names, that encryption is deterministic for a given key and content, that segment names derive from content under the key, and that keys are ordered by replacement (generations or supersession records); from groups, that a version vector advances only by whole changes and that a builder stops before an incomplete change; from devices, a status object per device holding its version vector, and a retirement record holding a retired device's last seq. Where a choice still open there changes this design, Part 7 says so.

## Summary

The history is never thinned: every operation ever uploaded stays, as the same operation, in at least one segment under `ops/v1/<device>/`, forever. Compaction re-packs a device's many small segments into fewer larger ones (aligned blocks of 16, 256 and 4,096 seqs, each merged segment at most 4 MiB) and deletes a segment only when segments it has itself written or opened and checked hold every one of its operations and outrank it. That one deletion rule makes any number of compactors safe without coordination, including compactors holding different keys around a rotation. Merged segments are ordinary segments, so readers need nothing new beyond tolerating a 404 for a while.

Snapshots are derived, disposable objects under `snapshots/v1/`: the state that replaying exactly the operations a version vector covers gives, built by replaying the log in a scratch database rather than copied from the builder's own tables, cut into parts of at most 4 MiB, encrypted like everything else. A new device (and, by default, a damage rebuild) starts from the newest snapshot and catches up from segments; an existing device never loads one. Snapshot formats are not permanent.

Tombstones become local and transient: a tombstone whose operation the version vector covers is never read again, so the engine deletes it, and snapshots carry only the uncovered ones. A device catches up after any absence, since the log stays complete and hot; compaction only makes it cheap (a week offline is about 54 requests instead of about 1,500).

The format says now that the inline content of a superseded data version may be dropped from a stored operation, so that trimming stays possible; no device trims while data is kept forever.

## Part 1: specification text

### Compaction and snapshots

Compaction reduces the number of objects a device lists and fetches; snapshots let a device start from a state instead of replaying the whole log. Neither is a source of facts: the materialized tables stay a function of the operations in object storage plus the own operations not yet uploaded, and a snapshot is a cached value of that function.

**History is complete (permanent).** For every device `D` and every seq `s` from 1 to the highest seq of `D` in object storage, some segment under `ops/v1/<D>/` holds operation `(D, s)` as the same operation (below) as was uploaded. Nothing ever deletes the last segment holding an operation. Every reader relies on this: a device whose highest remote seq drops below its `uploaded_seq` stops syncing (see The engine double-checks against the remote), and a reader that meets a gap waits behind it for good.

**The same operation (permanent).** Two encodings of one `(device, seq)` are the same operation when they are equal byte for byte, or equal after both are put in **trimmed form**: in the action array (key 5), from every action map whose kind (key 0) is 5 (set data), remove key 4 (inline content) wherever its content is consistent with the action (its BLAKE3 hash is the action's key 2 and its length the action's key 3), and re-encode deterministically. Removing a map entry from a deterministic encoding only removes its bytes and lowers the count in the map's header, so the trimmed form is a function of the bytes. In every format version, key 4 of a set-data action is optional inline content whose hash and length are keys 2 and 3, and may be removed (see Trimming); a later version must keep that meaning. Wherever this specification compares operations of one `(device, seq)` (the own-remote check, compaction, readers that meet two segments holding one seq), it compares them by this rule, after decrypting.

**Segment size a reader must accept (permanent).** A segment's plaintext is at most 64 MiB plus 1 KiB: the largest is a segment holding one operation of the maximum size. A larger segment is invalid. Writers keep every segment holding more than one operation within 4 MiB (the upload target), and compaction keeps merged segments within that too (policy, below), so a reader holds one 4 MiB segment at once except for the rare single huge operation.

#### Merging segments

**Blocks.** For each level `k ≥ 1` the seqs of a device are divided into blocks of `16^k`: the level-`k` block `j` (`j ≥ 0`) holds seqs `j·16^k + 1` through `(j + 1)·16^k`. Level 1 blocks hold 16 operations, level 2 blocks 256, level 3 blocks 4,096. The **merged segment** of a block is the segment of that device whose seq start and seq end are the block's, holding the block's operations in seq order, encrypted with the compactor's current key and named as every segment is (see Object storage). The **span** of a segment is `seq end − seq start + 1`. The base 16 and the levels are policy: a different base later only produces merged segments that overlap older ones, which readers and the deletion rule tolerate.

**Building a block.** A compactor may write the merged segment of a level-`k` block of device `D` when:

1. the segments of `D` it listed that overlap the block together hold every seq of it, and each has a span below `16^k` (a segment at least as large already serves the range);
2. it has fetched and opened each of them in this compaction, and each passed the checks a reader makes before applying a segment;
3. wherever two of them hold the same seq, they hold the same operation (otherwise two databases wrote under one device id: the compactor writes nothing for the block, never deletes any of those segments, and adds a `copy detected` notice naming the device and seq, leaving both versions in the bucket);
4. the merged segment's plaintext is at most 4 MiB. A block that would be larger is never merged, and neither is any block containing it, so the smaller objects around a large operation (a part of a large change or a seed) stay as they are. Listed sizes are envelope sizes, which are larger than the plaintext; a compactor may skip a block early only when the plaintext sizes the envelope sizes imply already exceed the limit.

The merged segment holds each operation as it was in its input, byte for byte, except where the compactor trims it (see Trimming); without trimming, two compactors holding the same current key write the same bytes under the same name.

**Keys.** A compactor needs the key of every input, which it finds as any reader does (see Encryption). It never merges a block with an input that needs a key it does not hold. It writes only while it has a current key that is not superseded, as uploads do; a device that has been rotated out compacts nothing.

**Deleting segments.** A compactor may delete a segment `X` of device `D` only when, for every operation of `X`, it has in this compaction written, or fetched, opened and checked, a segment `Y` of `D` that holds the same operation and **outranks** `X`:

- `Y`'s span is larger than `X`'s; or
- `Y` has the same seq range as `X`, and `Y` is encrypted with a key that replaces `X`'s key (directly or through other replacements, see Encryption); or
- `Y` has the same seq range and key as `X`, and the set of set-data actions `Y` holds trimmed is a strict superset of those `X` holds trimmed.

Nothing else under `ops/` is ever deleted, and nothing other than merged segments is ever written there by compaction. A delete of a key already gone succeeds.

Outranking is a strict, well-founded order (spans are bounded, replacement among keys has no cycles, trimmed sets are finite), so if the segment that justified a deletion is itself deleted later, its deleter had one that outranks it in turn, and the chain ends at a segment that exists: some segment holds every operation at every instant. The rule covers every leftover the same way: inputs of an interrupted merge, a level-1 merge made after another compactor already merged the level-2 block, an upload that straddles a block boundary (each of its operations lies inside some larger merged segment), and the same block merged under two keys around a rotation. A compactor never deletes what it just wrote, and a stale listing can only make it do less, since every justification is a segment it wrote or opened.

**Operations a compactor cannot decode.** Merging needs only each operation's device and seq (the permanent keys 1 and 2), so a compactor merges every operation whose identity it can read, including operations it cannot fully decode, operations of unknown format versions and invalid operations; their bytes pass through unchanged. It never trims such an operation, and it never covers one in a snapshot. (This replaces "A device never compacts an operation it could not fully decode".)

**Changes larger than one operation.** A merged segment may hold any parts of any groups, as an uploaded segment may; readers hold the parts of a change until all have arrived, whatever segments they came in (see Applying an operation). Compaction never reorders operations or splits one, so it can never show part of a change.

**Running compaction.** Only sync engines compact. Any engine may compact any device's segments, including its own and those of retired devices. A **pass** lists `ops/v1/` with delimiter `/`, then every key under each device's prefix (no `start-after`), ignoring keys that are not segment keys, and builds blocks level by level from 1 upwards. After its merges for a device, it deletes every segment of that device the rule allows, in `DeleteObjects` requests of up to 1,000 keys, so that readers of that device see keys disappear at one moment per pass. A pass has a time budget and stops between steps when it is spent, first deleting what it has justified; it keeps no state between passes, and the next starts from a fresh listing. An engine does not compact while `meta.maintenance` is set, nor on a constrained network (iOS Low Data Mode or an expensive network). The service runs a pass at most once an hour, after a discovery that applied operations or found new segments; the iOS app runs one only in a `BGProcessingTask` that requires network connectivity. A device whose prefix a pass found fully merged, and that has written nothing since, need not be listed by later passes (policy). Compaction never touches `blobs/`.

**Upload cuts at block boundaries.** An engine also cuts upload segments at level-1 block boundaries: an uploaded segment never holds both seq `16·n` and seq `16·n + 1`. This is upload policy, not format, and does not change where a change or a cut (`cut_seq`) ends; it means a level-1 merge never needs the neighbouring block.

#### Trimming

A set-data action carries its version's hash and size, and content of at most T bytes inline as key 4 (see Operations). Since the action's meaning is in keys 2 and 3, an operation stored with key 4 removed from a set-data action means the same: it sets the data to the version with that hash. **Trimming** is removing that content from the stored operation, which compaction may do when it writes a merged segment, and only for a version that no device will need the content of:

- the operation is valid, of a format version the compactor knows, and fully decoded by it (trimming an invalid operation could make it valid, changing what it means);
- a valid operation in object storage that the compactor has opened replaces the version (lists it among the versions it replaces, see Merge semantics);
- every device that is not retired publishes, in its status object, a version vector that covers that replacing operation.

Nothing else re-encodes an operation a device received. A device that later replays the log applies the trimmed operation and the replacing one in the same rebuild, under maintenance, so it never shows the version; a device that holds a trimmed version as current anyway (the replacing operation waits in `deferred`) reports its content as removed from the history, readably. **Trimming is not enabled in version 1**: data is kept forever (decision log), and the content of past versions is part of the history that a view of the graph at an earlier time would show. The format allows it so that the policy can change without a new format version.

#### Snapshots

A **snapshot** is the state at a version vector `V`: what applying exactly the operations `V` covers (operation `(d, s)` is covered when `s ≤ V[d]`) to an empty database gives under the rules of Applying an operation, invalid operations applying as empty. For every device, `V` stands at the end of a change. It is derived data: deleting one loses nothing.

**What it holds.** The live node tags and edge tags, each with the timestamp of the add that created it (see Identifiers and clocks: the original creation time when the add carries one); the live data versions of every node (batch 2's register), each with its tag, hash, size, inline content when the version came with it, and timestamp; and only the **uncovered tombstones**, those of tags whose operation `V` does not cover. A tag that `V` covers and that is not live was removed, so covered tombstones carry no information (see Tombstones).

**Layout.**

```
snapshots/v1/<total>-<vv name>/manifest-<name hash>.snap
snapshots/v1/<total>-<vv name>/<part>-<name hash>.part
```

`<total>` is the sum of `V`'s entries, zero-padded to 20 digits, so that the snapshots covering the most sort last. `<vv name>` is the first 16 bytes (32 hex digits) of the name the encryption section gives content of the kind "snapshot version vector", computed over the encoded `V` with the writer's key. `<part>` is the part's index, zero-padded to 6 digits. `<name hash>` names each object from its content, as segment names are. Manifests and parts are envelopes of their own kinds (see Encryption). A snapshot is **complete** when its directory holds a manifest whose parts are all present. Snapshot formats are **not permanent**: a format that holds more state (a new action kind with state of its own) is written under `snapshots/v<N>/`, which readers that do not know it never list, so they start from an older snapshot or the log.

**Format 1.** Every object is one deterministically encoded CBOR item using only version-1 types, decoded in the two phases of Operations; integers are below 2^63 and `<total>` below 10^20. `V` is an array of `[device (bytes16), seq (uint ≥ 1)]`, ascending by device bytes.

The manifest is an array: `[1 (format version), graph id (bytes16), V, largest timestamp of the valid covered operations as [wall, counter] ([0, 0] if none), device table (every device a row refers to, ascending), parts ([BLAKE3 hash of the part's plaintext (bytes32), plaintext size, row count] each, in order), row counts ([tombstones, node tags, edge tags, data versions])]`.

A part is an array `[1, graph id, vv name (bytes16), part index, rows]`. Devices in rows are indexes into the device table. A row is an array whose first element is its kind:

| Kind | Row |
|---|---|
| 0 | uncovered tombstone: `[0, device, seq, index]` |
| 1 | node tag: `[1, device, seq, index, node, created wall, created counter]` |
| 2 | edge tag: `[2, device, seq, index, source, label, sink, created wall, created counter]` |
| 3 | data version: `[3, node, device, seq, index, hash (bytes32) or null, size or null, inline content (bytes) or null, wall, counter]` |

Node, source, label and sink are node ids (a label is a node once labels are nodes). The rows of all parts together are in strictly ascending order of kind and then of the remaining fields left to right (device indexes as numbers, which is the order of device bytes; text by its UTF-8 bytes). Tag rows are unique by `(device, seq, index)` and so are data version rows. Parts are cut greedily, each taking the next rows as long as its encoding stays within 4 MiB; a row that does not fit in an empty part is a part of its own. So the snapshot at a given `V` is the same plaintext whoever builds it, and the same objects under the same key.

**Checks.** A reader checks a snapshot before loading anything from it: every object opens (see Encryption); the manifest's graph id is the remote's and its `V` gives the directory's total and vv name; every listed part exists, opens, and has the listed hash and size; each part names the same graph, the same vv name and its own index; rows are of known kinds, well typed, strictly ordered, with device indexes in range; node fields are NIDs; tombstone rows are uncovered by `V` and every other row is covered; size is present exactly when the hash is, and inline content only with a hash, consistent with it and at most T bytes; the row counts match. A snapshot that fails is not used: the reader records the error and tries the next. A snapshot whose largest timestamp is more than `maxDrift` ahead of the reader's clock is not used either, since loading it would move the clock past the bound.

**Building.** A builder computes a snapshot from object storage only, never from the tables of the database it syncs, so that a snapshot is exactly what a device replaying the log with the same engine would get: local damage, and differences between the CLI's and the engine's materialization, never spread through it. It works in a **scratch database**: a database with the same schema outside every graph directory (in the engine's caches), which no client opens and nothing syncs, and which it may keep between builds.

1. **Base.** The scratch database starts from what it held after the builder's previous build, or else from the newest complete snapshot it can read (loaded as below), or else empty.
2. **Catch up.** For each device the builder lists the segments above the scratch database's version vector and applies their operations by the ordinary rules, stopping that device before the first change that holds an operation it cannot fully decode, that the drift rule would defer at its clock, that a gap or an incomplete change leaves unapplied, or whose seq listed segments hold as different operations. `V` is the scratch database's version vector when it stops.
3. **Export.** In one read transaction it encodes the rows, the largest timestamp of the valid operations covered (tracked while applying, and taken from the base snapshot's manifest), and the manifest.
4. **Upload.** If the directory already holds a complete snapshot, it is done. Otherwise it uploads every part not present (checking with HEAD), then lists `snapshots/v1/` and abandons the build if a complete snapshot with a larger total exists, and otherwise uploads the manifest.

**When to build.** An engine checks at most once a day, outside maintenance, after a successful discovery: a snapshot is due when there is no complete snapshot and the device's segments hold at least 1 MiB, or when the segments above the newest complete snapshot's `V` (by listed size, every segment whose seq end is above it) hold at least the larger of 1 MiB and a quarter of that snapshot's size. The service builds; the iOS app builds only in a `BGProcessingTask` requiring network connectivity. The user can ask for one (`ge sync snapshot`). These are policy.

**Pruning.** For each snapshot format version, an engine keeps the two complete snapshots with the largest totals (ties broken by directory name) and deletes the others, manifest first and then its parts; it deletes a directory without a complete manifest once a complete snapshot with a larger total exists. Builders prune after uploading, and a compaction pass may. Pruning needs no clock.

**Starting from a snapshot.** A device starts from a snapshot only by rebuilding: a device joining a graph is created as an empty synced store with `meta.maintenance = 'rebuilding'`, so its first sync is a rebuild; a rebuild to repair damage starts from a snapshot unless the user asks to replay the whole log (`ge sync rebuild --from-history`). An existing device never loads a snapshot; it catches up from segments however long it was away.

1. The first step of a rebuild is unchanged (in one transaction, set `maintenance = 'rebuilding'` and empty the materialized tables, the version vector and `deferred`, keeping `op`).
2. The engine lists `snapshots/v1/` and takes the complete snapshots in descending order of total, using the first that passes its checks. If none does, the rebuild replays the log as without snapshots.
3. It loads the parts in order, in transactions of about a second each. A tombstone row is inserted and its tag deleted from the tag tables; a tag row is inserted unless tombstoned; a data version row is inserted unless tombstoned. (The tables start empty; the rules only make a repeated row harmless.) If `meta.pin_all` is set, it adds pinned wants for the blob-backed versions.
4. The transaction that loads the last rows sets the version vector to `V`, advances the clock by the receive rule from the snapshot's largest timestamp, and deletes from `op` every kept operation of another device that `V` covers: the builder fully decoded it, so the snapshot holds its whole effect, and applying it again after an upgrade could bring back tags whose removal the snapshot does not record.
5. The rebuild goes on as without snapshots: it downloads the segments above `V`, applies the kept `op` rows (those `V` covers are skipped as duplicates and stay in `op` as long as uploading needs them), and clears `maintenance`.

An engine that finds `maintenance = 'rebuilding'` when it starts begins the rebuild again from step 1: emptying is cheap, and the rows of two snapshots must never be combined, since a snapshot does not record removals of tags it covers, so rows of an older one could survive a newer one's removals. (Replaying the whole log over a partly loaded snapshot is correct, since the log holds every removal; an engine that knows no snapshots resuming such a rebuild does that.) An engine may keep downloaded parts in its caches, by name, so that starting again does not download them again.

Joining a re-seeded remote downloads the new remote in its step 2 by the same procedure, so it may start from a snapshot of the new remote.

#### Tombstones

This replaces "Tombstones are never pruned in format version 1".

A tombstone matters only while the add it blocks can still be applied. The add of tag `(d, s, i)` is applied only when operation `(d, s)` is, and an operation is never applied again once the version vector covers it, except by re-applying a kept operation after an upgrade (a rebuild and a join empty the tables first, and taking a new identity rewrites the tags it renumbers). A device's version vector advances only by whole changes, so the parts of a change waiting in `deferred` are uncovered until the change applies. So in synced mode the engine deletes, outside maintenance (after applying operations, for example), every tombstone whose tag the version vector covers and whose operation has no row in `op`:

```sql
DELETE FROM tombstone
WHERE seq <= (SELECT v.seq FROM version_vector v WHERE v.device = tombstone.device)
  AND NOT EXISTS (SELECT 1 FROM op WHERE op.device = tombstone.device AND op.seq = tombstone.seq);
```

What remains are the tombstones of removals that arrived before the adds they kill, and those of operations kept in `op` (own operations not yet uploaded, kept partially decoded ones). Two devices that have applied the same operations hold the same uncovered tombstones; comparisons of state (tests) compare those. Programs that do not prune keep writing covered tombstones, which are harmless. The same rule applies to any other record of a removal that batch 2's register keeps for versions replaced before they arrive. In local mode no tombstone is needed, since no add of an existing tag can arrive.

#### Discovery after compaction

A segment listed in discovery that answers 404 has been merged and deleted: the engine lists that device again and goes on; it gives up the device for that discovery only after 30 seconds of relisting, and records `listingUnstable` then. (A count of relists can be exhausted by one long pass; a time cannot.) For a device whose version vector entry `v` falls inside a merged block, discovery lists the merged segment (its seq end is above `v`), and the engine downloads it whole and skips the operations up to `v`; blocks of one level are disjoint, so this wastes at most one merged segment per level per device, each at most 4 MiB.

The occasional format check also lists `snapshots/` with delimiter `/`: a snapshot format newer than the engine knows means newer programs are running, which the engine reports as an available upgrade; nothing is lost, since it starts from older snapshots or the log.

#### Devices

Every device id that ever wrote keeps its prefix under `ops/v1/`: segments are the history and cannot be folded away. A retired device's segments stay; compaction merges them like any others, and once a pass has merged a retired device's prefix as far as the cap allows, no pass needs to list it again. A snapshot keeps a retired device's version vector entry. A device that has applied a retired device's operations up to the last seq its retirement record names stops listing that device's prefix in discovery, and drops from `deferred` the parts of a change that device never finished uploading (see the devices section).

Compaction reads status objects (decision 5.1) for one purpose only, the trimming condition; snapshots and merges need nothing from them. Discovery may use them to avoid listing (open question 6).

#### Blobs

This replaces the paragraph on garbage collection in Blobs. Compaction never touches `blobs/`. Every blob an operation ever referred to is part of the history while data is kept forever; a later design may collect blobs, using the data versions of the newest snapshot as the blobs the state refers to and the segments above it as the references since, and will need a grace period and a re-check in the upload path (the engine's cache of blobs it found present must be bounded first). Evicting downloaded blobs locally stays safe at any time, except a blob referred to by an own operation not yet uploaded.

#### Cold storage

The history stays under `ops/v1/` and is never moved to other keys. If it is ever moved to a colder storage class, that is done in place (an R2 lifecycle rule to Infrequent Access, on objects older than 90 days, since compaction replaces younger merged segments and Infrequent Access bills 30 days at least), never to a class that needs a restore before a GET. At the expected size (15 to 20 MB of history a year) it is not worth configuring.

### Amendments elsewhere in the specification

- **Unknown data is preserved:** "a device never re-encodes an operation it received: segments carry each operation's original bytes, and compaction copies them" gains "except that compaction may trim (see Trimming)"; "A device never compacts an operation it could not fully decode" goes (see Merging segments).
- **Operations, set data:** key 4 (inline content) is optional in stored operations, may be removed by trimming, and is ignored when operations are compared (see The same operation). (This lands with labels as nodes, which adds key 4.)
- **Merge semantics:** "Tombstones are never pruned in format version 1" goes (see Tombstones).
- **The engine double-checks against the remote:** "holds exactly the local operations" and "holds different bytes" compare operations by The same operation, after decrypting.
- **Rebuilding:** "downloads and applies every segment as a new device would" becomes "starts from a snapshot (see Starting from a snapshot) unless asked to replay the whole log, and downloads and applies every segment above it"; an engine that finds `rebuilding` set resumes from the first step.
- **Sync configuration:** `add-graph --join` (and the setup draft's `ge sync join`) creates the store with `maintenance = 'rebuilding'`.
- **Discovery:** "compaction will be able to fold old devices' segments into snapshots" goes; the 404 rule becomes time-based (see Discovery after compaction); "a 30-second listing per device costs well inside the free allowance" is true only for few device ids (Part 5).
- **Object storage:** the layout gains `snapshots/v1/`; the reader's segment size bound is stated (see Segment size a reader must accept).
- **Credentials:** an engine's bucket token must allow `DeleteObject` and `DeleteObjects`.

## Part 2: where the drafts differed, and the choice taken

**Deletion rule: Opus's span rule, extended.** Fable deletes every fetched segment lying inside a block once it has compared it with the merged segment. Under encryption two compactors holding different keys write two different merged segments for one block, each lying inside the block, so each compactor could delete the other's and lose the block; Fable's safety rested on identical merged objects, which encryption ends. Opus justifies a deletion only by a segment of strictly larger span that the deleter wrote or opened, which a chain argument (and Opus's randomized model in its `calc/`) shows safe for any interleaving. This proposal keeps Opus's rule and extends the order for equal ranges, with a newer key and then a larger trimmed set, so that the two kinds of rewrite that keep the range (re-encrypting after a rotation, trimming) can retire what they replace. Opus's encryption draft proposed the key half of this.

**Block geometry: Opus's fan-in 16 and 4 MiB cap.** Fable used 64 and 16 MiB. A cap equal to the upload target means compaction never makes a segment larger than an upload does, so a reader's memory bound for multi-operation segments stays 4 MiB (it matters more now that decrypting holds ciphertext and plaintext at once); fan-in 16 halves the requests of catching up after a week and of a new device replaying the log, for four times as many cheap merge PUTs. Both are policy (open question 3).

**Boundary-aligned upload cuts: Fable's.** One line of upload policy that keeps new segments from straddling level-1 blocks; Opus's rule handles straddlers anyway, so this only saves fetching a neighbour.

**Batched deletes: Fable's.** Deleting a device's justified segments together, after its merges, makes the window in which its readers meet 404s one moment per pass; Opus deleted per block.

**Pass cadence:** hourly after a discovery that found something (Opus) for the service, rather than daily (Fable); with fan-in 16 that keeps raw segments few. iOS: `BGProcessingTask` only (decided).

**404 tolerance: Fable's time bound.** Version 1's three relists can be used up by one long pass; 30 seconds of relisting cannot. Since nothing is frozen, this should be in the first released reader.

**Snapshot source: Opus's (from the log, in a scratch database).** Fable built from the builder's own tables when `op` is empty. That is simpler (no second database) but makes every new device inherit any damage or materialization difference of the builder: the CLI writes the tables directly in synced mode and is a second implementation. Built from the log by the engine, a snapshot is exactly what a new device would compute itself, which is also what makes rebuilding from a snapshot acceptable as the default (open questions 4 and 7).

**Snapshot shape: Opus's manifest and 4 MiB parts.** The reference graph's snapshot is already 6 MB; parts keep every object within the size readers handle, load naturally in one-second transactions, and let unchanged parts be skipped by HEAD. Fable's single object is simpler but passes 16 MiB at about 300,000 edges. Snapshot formats are not permanent, so this is cheap to revisit (open question 2).

**Snapshot clock: Opus's largest covered timestamp.** It is a function of the log, so two builders at one `V` write the same plaintext; Fable's writer's clock is not.

**Snapshot naming: Opus's directory per `V`,** with the plain BLAKE3 hash of `V` replaced by a keyed name, as every name is under encryption.

**Loading: Fable's restart.** Opus records progress in `sync_state.rebuild_snapshot` and resumes mid-snapshot. Loading the reference snapshot takes a few seconds and parts can be cached locally, so restarting from the first step costs little and needs no new state. Opus's rule that a load deletes covered kept operations is taken; Fable lacked it.

**Joining: both.** A joining device's first sync is a rebuild with `maintenance = 'rebuilding'`, so a snapshot can be loaded under maintenance; this reuses an existing value both binaries accept.

**Tombstone pruning: Opus's sweep** rather than Fable's three changes to the apply path: one statement the engine runs, the same meaning, no change to how clients write removals.

**Undecodable operations: both** (decision 6.6, tentatively allowed): merged verbatim, never trimmed, never covered by a snapshot.

**Status objects as heads:** neither draft had status objects; see open question 6.

## Part 3: what is permanent and what is policy

Permanent (in the format, or relied on by every reader):

- History is complete: every uploaded operation stays, as the same operation, in a segment under `ops/v1/<device>/`.
- The definition of the same operation, and that key 4 of a set-data action may be removed in every format version; the conditions under which trimming may run are policy, but that a stored operation may lack key 4 is format.
- Merged segments are ordinary segments: no new format, key shape or directory under `ops/`.
- A segment's plaintext is at most 64 MiB plus 1 KiB.
- The `snapshots/` prefix, and that readers ignore snapshot format directories they do not know.

Not permanent:

- Snapshot formats (a new format is a new directory; snapshots are derived and pruned).
- Status object contents used here (the devices design versions them; they are overwritten in place).

Local policy, changeable without migration:

- Fan-in, levels, the 4 MiB merge cap (within the reader bound), boundary-aligned cuts.
- Pass cadence, budgets, who compacts, constrained-network rules, skipping fully merged prefixes.
- Whether trimming runs (off in version 1), and its conditions beyond the format's.
- Snapshot cadence, number kept, whether rebuilds start from snapshots, the scratch database.
- Tombstone pruning (devices that prune and devices that do not mix freely).
- 404 relist time, listing idle or retired prefixes less often, using status objects for discovery.
- Cold storage.

## Part 4: failure and concurrency, for what is new

The drafts' analyses stand (crashes mid-pass leave valid states, since a PUT is atomic and deletes come after the outranking segment exists; two compactors with one key write identical objects; a reader that meets a deleted segment relists; a device offline across a compaction downloads at most one merged segment per level per device that straddles its entry). What the updates add:

**Rotation during compaction.** A compactor that has not yet seen a rotation merges under the old key; one that has merges under the new one. Both merged segments are valid, readers tolerate the overlap, and any compactor holding the new key deletes the old-key one by the equal-range rule. A compactor holding only the old key cannot open new-key segments, so it can neither merge nor delete them; after it sees the replacement it writes nothing until given the new key. Two concurrent rotations leave two keys neither of which replaces the other: segments under each stay until a later rotation replaces both, which costs space only. Compaction then also re-encrypts the history under the current key as blocks merge; whether it should do so deliberately for blocks already at their top level is open question 11.

**Trimming races.** Two compactors that trim different sets write two segments for one range under one key; the one with the larger set outranks the other (a set that is not a superset of the other outranks nothing, and both stay until a later merge trims their union). A compactor that trims on a stale view of status objects only trims less. A device whose status object lags (offline) blocks trimming of what it has not acknowledged; a retired device does not.

**Groups.** A pass between the upload of a change's parts merges them like any operations; readers assemble the change from `deferred` across segments. A builder stops before an incomplete change, so `V` stands before it, and a device loading the snapshot holds the parts in turn when it downloads them. A change stranded by a writer lost mid-upload never enters a snapshot; retirement lets readers drop its parts.

**Snapshot built while a copy diverged.** The builder stops that device at the disagreeing seq, as compaction refuses to merge there; both versions stay for the user.

**A snapshot from a buggy engine.** It is checked structurally, not semantically: a materialization bug in the builder's engine version reaches devices that load it. `--from-history` rebuilds without snapshots, and comparing such a rebuild's tables with another device's is how a suspect snapshot is checked; pruning soon replaces it once the bug is fixed.

**Delete rights.** Compaction and pruning need delete permission, so a compromised or buggy engine holding a token can delete history, which R2 cannot undo (no versioning). The guards are the deletion rule and that a pass deletes only what it opened in that pass. Per-device tokens (decided) mean a lost device's token is revoked first. A periodic copy of the bucket elsewhere is the only protection against both this and losing the bucket (open question 10).

**Status object replay.** An adversary holding a token can put back an older status object. It is authentic (encrypted, the device's own), so its content must be monotonic, and readers keep the larger version vector they have seen. A replayed one can only make trimming wait, or a device look staler.

## Part 5: numbers

From compaction-opus's scripts (exact encodings; reference graph 100,000 edges, 50,000 nodes, 10,000 data values; one simulated year of three devices, 124,243 operations, 20 MB, 72,926 uploaded segments; 80 ms per request, sequential), with the encryption drafts' overhead (about 77 bytes plus padding per small object, under 3% for objects from 64 KiB up):

| | Without compaction | With compaction |
|---|---|---|
| Objects under `ops/v1/` after a year | 72,926 (about 30 MB with envelopes) | 145 (20 MB) |
| Catching up after 1 day / 7 days / 30 days | 342 / 1,543 / 5,783 requests (27 s / 2 min / 8 min) | 27 / 54 / 62 requests (2 s / 4 s / 5 s; 0.1 / 0.7 / 1.9 MB) |
| New device after a year | 72,926 requests, 97 min | from a snapshot: listings, a manifest and 2 parts (6 MB), then about 65 segments; seconds |
| Merging, whole fleet | | about 19 merged segments a day, about 460 requests a day (DELETE is free on R2) |
| Snapshot of the reference graph | | 6.0 MB in 2 parts (3.3 MB with zlib); one build every few weeks under the quarter rule |

A week offline fits one 30-second iOS background refresh with room to spare, which meets the owner's catch-up target without any time-based rule; any absence works, at a cost that grows with the operations missed. Discovery's own listing cost (one Class A request per device id per discovery; about 108,000 a month at 3 ids, 840,000 at 30, against a free million) is unchanged by compaction; that is open question 6.

## Part 6: open questions for the owner

Decided already and not reopened: history kept forever; iOS compacts and builds only in a `BGProcessingTask`; listing cost deferred; a catch-up target of about a week (met for any absence).

1. **Snapshot cadence.** Weekly, or when the log above the newest snapshot reaches a quarter of its size (at least 1 MiB). Weekly is simpler to explain and uploads 6 MB a week whether or not anything changed; the quarter rule bounds a new device's download at about 1.25 times the snapshot and uploads only as the graph changes (every few weeks for the reference workload). *Recommendation: the quarter rule, checked daily.*
2. **Snapshot shape and compression.** One object, or a manifest with parts of at most 4 MiB; compressed or not. One object is less format, but passes 16 MiB at about 300,000 edges and loads as one unit; parts bound memory and resume naturally. zlib takes 6.0 MB to 3.3 MB, at the cost of a codec in the format (Apple's Compression has zlib; the Haskell vectors would need one) and less benefit from padding analysis. Snapshot formats are not permanent, so either can change later. *Recommendation: parts, uncompressed.*
3. **Fan-in and cap.** 16 with a 4 MiB cap, or 64 with 16 MiB. 16 halves catch-up and new-device requests (54 against 104 for a week; 145 against 322 objects after a year) for four times as many merge PUTs (6,785 against 1,573 a year, all within the free tier); a 4 MiB cap keeps every multi-operation segment at the upload target. Policy either way. *Recommendation: 16 and 4 MiB.*
4. **Whether a damage-repair rebuild starts from a snapshot.** From a snapshot it takes seconds; replaying the log is independent of any builder's engine version. With snapshots built from the log by the engine (question 7), the remaining risk is a materialization bug in an older engine version. *Recommendation: from a snapshot by default, with `--from-history` on request.*
5. **Local tombstone pruning now or later.** Snapshots carry only uncovered tombstones either way; pruning keeps the local table to removals in flight (otherwise about 11,000 rows a year for the reference workload) at the cost of one reviewed statement and tests that compare uncovered tombstones only. *Recommendation: now.*
6. **Discovery without listing.** Each discovery lists every device id's prefix (Class A, $4.50 per million beyond a free million a month), and ids only accumulate. The decided per-device status object, overwritten in place by its device, can serve as the head the decision log described: if it carries the device's highest uploaded seq, a reader fetches status objects with conditional GETs (Class B, $0.36 per million, 10 million free) and lists only devices whose uploaded seq is above its entry, plus a full listing at start and hourly to find new devices and to cover a status object that lags after a crash between a segment upload and the status write. Costs: one more PUT per upload (Class A), a dependence of discovery latency on status objects, and a second path to test. A separate `heads/` object is not needed. *Recommendation: put the highest uploaded seq in the status object now (a field, no protocol); turn on discovery from status objects only when listing cost matters, as the owner deferred; retirement already removes retired prefixes from listings.*
7. **Snapshots from the log or from the builder's tables** (new). From the log in a scratch database (proposed): the snapshot equals what a new device would compute, and local damage or CLI materialization differences never spread; it costs a second database in the engine's caches and, on iOS, downloading the base snapshot and recent segments for each build. From the builder's tables (Fable): no scratch database, a build is one read transaction, but every new device inherits the builder's state, damage included. *Recommendation: from the log.*
8. **Trimming inline content** (new, from labels v3's question). Say in the format now that key 4 may be absent from a stored operation and that operations are compared in trimmed form (permanent, one rule), or keep inline content permanent and simpler comparisons. Enabling trimming is a separate product decision: it removes past contents of small data from the history, which "data kept forever" currently rules out. *Recommendation: state it in the format now; leave trimming off.*
9. **Compacting operations a device cannot decode** (decision 6.6, tentatively allowed; the owner wanted to revisit after understanding compaction). Merging copies them verbatim, needing only their identity; the strict rule would leave every block holding a newer or invalid operation unmergeable until an upgraded device compacts, and invalid ones forever. Snapshots keep the strict rule. *Recommendation: allow.*
10. **Delete rights and a second copy.** Every engine's token gains delete rights, so a compactor bug or a stolen token can destroy history that R2 cannot restore. A scheduled copy of the bucket (rclone from the Mac, or a second bucket) is the only protection, also against losing the bucket. Tokens of devices that never compact could lack delete rights, but iOS compacts. *Recommendation: give engines delete rights, and set up a periodic copy; the protocol needs nothing for it.*
11. **Re-encrypting old segments after a rotation** (new). The equal-range rule lets a compactor rewrite a top-level block under the current key and delete the old-key one, so that after a rotation the history eventually holds only new-key segments (the old key still opens the ciphertext the provider may have copied, so this protects only against a future leak of the bucket's contents). It costs rewriting the history once per rotation (20 MB a year of history for the reference workload). Blobs are the encryption design's question. *Recommendation: allow as policy, run at low priority; decide together with rotation.*
12. **The largest segment a reader must accept** (decision 6.4 asked for it). 64 MiB plus 1 KiB (one maximum operation), with writers keeping multi-operation segments within 4 MiB; if groups lower the 64 MiB operation limit (groups question 7), this follows. *Recommendation: state it as proposed.*
13. **Rollout.** Ship the reader side (time-bound 404 handling, joining as a rebuild, snapshot loading, tolerance of overlapping and missing segments) in the first released version, before any engine compacts, so that no released reader meets compaction unprepared. *Recommendation: yes.*

## Part 7: dependencies and problems found

**On the encryption design being merged.**

- Segment names: the design works whether the name hash comes from the content under the key (Opus) or from the sealed bytes (Fable); merged segments are named the same way as uploads. With names from sealed bytes a reader can check a name without the key; with names from the content it cannot, but nothing in compaction needs that.
- Key order: the equal-range rule needs to know when one key replaces another. Fable's numbered generations give a total order; Opus's supersession records a partial one (two concurrent rotations replace nothing of each other). Either works.
- Snapshot objects and the snapshot's `V` need kinds and a name derivation for "snapshot version vector"; all derivations must come from CryptoKit (export compliance).
- Plaintext sizes from envelope sizes: the cap's early skip needs the envelope overhead formula.
- Fable's encryption draft proposed re-sealing blobs under unchanged names; that would rewrite an immutable key, and is not part of compaction here.

**On groups.** This design assumes a version vector advances only by whole changes and that a builder stops before an incomplete change, which both group drafts state. It is indifferent to the marker (`continues` or `[first, last]`) and to one timestamp per change or per part (the snapshot's largest timestamp is over operations either way). Data version rows identify their operation by tag, so they do not rely on timestamps being unique per device, which one timestamp per change would end.

**On devices.** Trimming needs every non-retired device's status object to carry its version vector (decided). Discovery from status objects (question 6) needs its highest uploaded seq. Retirement needs a retired device's last seq, so that readers stop listing its prefix and drop its stranded change. Status objects must be monotonic, since they are overwritten in place and can be replayed.

**On batch 2 and labels as nodes.** Snapshot format 1 holds the live data versions of the multi-value register with their tags and inline content, and any record batch 2 keeps of versions replaced before they arrive goes with the uncovered tombstones; the format is fixed when batch 2's tables are, and is not permanent anyway. Edge rows hold the label as a node id once labels are nodes. Trimming's condition "a valid operation replaces the version" is batch 2's replaces list.

**On batch 4.** Edge and node rows record the timestamp of the add that created them (decided); snapshot tag rows carry it, or a device starting from a snapshot would lose every creation time. Neither draft had this.

**Problems found in the existing specification and drafts.**

- Fable's compaction deletion rule loses a block when two compactors write different merged segments for it, which encryption makes possible (Part 2).
- Trimming, as labels v3 proposes it, breaks the spec's "byte for byte" wherever operations are compared: the own-remote check would take a new identity, compaction would report a copy, and segments under one range would never be told apart. Comparisons need the trimmed-form rule, which must be permanent and must also be readable for format versions the comparer does not know, hence the rule that key 4 of a set-data action keeps its meaning in every version.
- Trimming an invalid operation (key 4 inconsistent with its hash) would make it valid on some devices and not others; trimming is restricted to valid operations.
- "Compaction will be able to fold old devices' segments into snapshots" (Discovery) cannot hold: segments are the history.
- "Tombstones are never pruned in format version 1" is stated as format; it is local policy, and snapshots rely on the reading that covered tombstones carry nothing.
- Joining has no maintenance phase; a snapshot load needs one.
- Rebuilding's resume continues from the download; with snapshots it must restart.
- Discovery's relist limit is a count, which one long pass can use up.
- No largest segment size for readers is stated (question 12).
- Listing cost scales with device ids in the expensive request class; "well inside the free allowance" holds for few ids.
- The engine caches blob presence for its lifetime; harmless while blobs are never deleted, and the first thing a blob collector must change.
- GraphKit's `ObjectInfo` lacks `LastModified` (not needed by this design, which uses no clocks) and `ObjectStore` lacks a batch delete (needed).
