# The hierarchy of changes, operations and actions (2026-12)

This note asks which levels the format needs between a change and an action, and what the seq, the timestamp, the tag, validity and size limits attach to. The fixed point is the transaction model ([Changes and groups: The transaction model](../storage-sync-next/changes-and-groups.md#the-transaction-model)). The specification states the rules; this note only explains options and changes none of them. Paths are relative to `docs/`.

An agent wrote this note, and four rounds of review checked it. This version answers all four (Review responses, at the end) and the owner's directions of 2026-12-05, quoted in section 8. The questions in section 9 have premises that a second agent has not yet checked against their sources (docs/CLAUDE.md, Asking a question).

## 1. Summary and recommendation

**Recommendation: one log entry per change, carried as byte pieces in one-seq segments when it is large.** A change gets one seq, one timestamp and one validity result. Its tags number its actions across the whole change. An entry too large for a segment is cut at fixed offsets into pieces. Each piece is the content of a segment whose name gives the seq, the piece's index and the number of pieces. Every piece carries the list of BLAKE3 hashes of all the entry's pieces, so a reader checks each piece on its own, before it decodes anything, and the hash of that list identifies the encoding. A piece that fails its check is junk, like a damaged segment; another copy of it repairs the entry. An entry whose pieces are not all there is not there yet, never invalid. Pieces have no seq, timestamp, validity or version vector entry of their own.

What it removes: key 6, valid and invalid groups, stray parts, runs and their stated last seq, waiting to learn whether the next operation continues a run, the `group` reason of `deferred`, and the `grp_*` columns. Six open questions go, two are replaced and three are added, so three fewer in all (section 5).

What it adds:

- **In the format:** a second form of segment content (a piece) with its own names; a limit of 1,024 pieces, about 3.9 GiB, on one entry; a bound of `P` (4 MiB minus 64 KiB) on each top-level item of an entry and each element of a top-level array, checked with well-formedness, as the depth limit is.
- **Rewordings of permanent rules:** "history is complete" counts a complete set of pieces as holding an entry; "bytes are not identity" admits the hashes that pieces carry.
- **In both programs:** an entry layer that reads and writes an entry's outer map and action array over stored rows, and hands each action, at most `P` bytes, to today's tree code. No item larger than `P` is ever checked or decoded as a stream.

**The main tradeoff.** Groups put the boundary of a change into the meaning layer, where every rule that reads the log has to find it, and a wrong marker degrades to "applies as nothing". Pieces put it into the byte layer, where it is a completeness check, and a wrong piece is junk that waits for a good copy, as a damaged segment does. The cost moves into local code that both programs keep for good (the entry layer). Fixed offsets cost two things that action-boundary cuts don't: trimming one action rewrites every later piece, and a set that lost a piece can't be compared with another encoding until it is whole. Compaction never merges the blocks that hold a pieced seq, as under groups.

## 2. The levels and what attaches to each

| Level | What it is for | What attaches to it |
|---|---|---|
| segment (object) | transport: one `PUT`, one name, one envelope; batches small changes, or carries one piece | device, a seq range, the piece index and count, content tag, key |
| piece (segment content, large entries only) | bytes of an entry that don't fit a segment | the entry's length, its list of piece hashes, the piece's index; no meaning |
| envelope chunk | sealing; 64 KiB while `chunk-size` is open | nonce, authentication tag |
| **change** (the log entry) | atomicity, order, identity, time, validity, deferral | seq, timestamp, import flag, format version, validity, deferral, the same-operation rule |
| **action** | one effect, and the name of the fact it creates | its index, so its tag; its kind; trimming; the bound `P` |

Under groups, a part is an operation that belongs to a group. Groups add no level of nesting; they add a second kind of boundary inside the log, between seqs. That boundary is what this note removes.

Tags numbered over the whole change are what let pieces be pure transport (owner direction 4, section 8). Today a tag counts actions within one operation (`identifiers-and-clocks.md:43`), so cutting a change differently would change what a tag names. Under entries, a tag is `(device, seq, index)` with the index over the whole action array, so any cut leaves every tag the same.

## 3. How a large entry travels: the variants

In every variant the entry is one deterministic CBOR map, today's operation map without key 6.

- **A. One object of any size** (the first draft). Rejected. Objects and rows become unbounded. `op` and `deferred` are `WITHOUT ROWID` (`local-database.md:62-69`, 112-119), which rules out incremental blob I/O (a reviewer reproduced the error on SQLite 3.54.0), and SQLite limits a row to 2,147,483,645 bytes on this Mac (measured) and 1,000,000,000 in the `ge` binary (a reviewer). One upload is retried whole, and compaction meets oversized segments for good: groups-opus's reasons against unbounded operations (Part 5).
- **B. Byte pieces at fixed offsets** (owner direction 1), in two places. **B1**, each piece in a one-seq segment (recommended). **B2**, a list of piece hashes in the entry's segment, and pieces as objects of a new kind. Section 9.3 compares them.
- **C. Pieces at action boundaries, each framed to decode alone.** Today's tree decoders read each piece, and the surviving pieces of a partly lost set can be compared, but an entry gets two encodings, the cut rule enters format version 1, and the same-operation rule must compare differently cut lists. Cutting the one encoding at action starts instead keeps one encoding but saves little, since B's entry layer also decodes action by action.
- **D. The entry as a blob.** A blob is one object of up to 4 GiB (`blobs.md:54`), so D has A's problems, and blob collection would have to know which blobs hold entries.
- **E. Keep groups.** Compared in section 6.

Groups-opus's reasons for groups (Part 5) hold under B1: every object stays near 4 MiB, uploads go piece by piece, compaction meets no oversized segment, and writers need only a change-level tag index. Key 6 also gave progress and a space check before applying (groups-combined:11, :154); a listing gives the piece count, so the size within 4 MiB, and the first piece gives the length.

## 4. The model (variant B1)

### 4.1 The entry

An entry is today's operation map without key 6 (`operations.md:45-56`): keys 0 to 5, and the import flag at key 7 (or 6, if `import-flag-key` takes the freed number).

- **Seq:** one per change. Version vector entries, heads, `uploaded_seq`, `cut_seq` and cuts fall on change boundaries by construction (`identifiers-and-clocks.md:41`).
- **Timestamp:** one per change, as the text already assumes (`identifiers-and-clocks.md:57`, 61-62, 72).
- **Tag:** `(device, seq, index)`, with the index over the whole action array.
- **Import flag:** per change; "parts need not agree" (`operations.md:66`) goes.
- **Validity:** per change, from its bytes only. An invalid change applies as nothing (`unknown-and-invalid-operations.md:21`, without the group clause).

### 4.2 Sizes

Let `P = 4 MiB − 64 KiB` (4,128,768 bytes). The 64 KiB leaves room in a 4 MiB segment for a piece's framing and hash list.

- **Segments.** Every segment that holds a whole entry, and every piece segment, is at most 4 MiB, framing included. Merged segments follow `segment-cap` (4 MiB or 16 MiB, `open-questions.md:209-213`); readers accept the larger. "The operation limit plus 1 KiB" and `operation-limit-scope` go (`operations.md:126`, `object-storage.md:91`).
- **Entries.** An entry of at most `P` bytes stands whole in a segment; a longer one is pieced. The form is a function of the length, so retries and both programs agree. A whole entry longer than `P`, or a piece whose stated length is at most `P`, makes its segment invalid. An entry has at most 1,024 pieces, so at most 4,227,858,432 bytes, about 3.9 GiB **(permanent)**, close to the 4 GiB of a blob.
- **Items (permanent).** An entry is a map. Each of its keys, each value that isn't an array, and each element of a value that is an array, is at most `P` bytes encoded. This is part of well-formedness (`operations.md:22`), like the depth limit, in every format version, and names no key. An entry that breaks it fails well-formedness, so it has no identity and its segment is invalid (`operations.md:37`). It constrains future format versions too: a later version may put large data only in top-level arrays of items of at most `P`. Writers never break it, and the engine's check before uploading refuses an entry that does.
- **Why this bound.** No program ever checks or decodes an item larger than `P`, so no program needs a streaming CBOR checker. It also settles the over-limit trimming case of `compaction-and-snapshots.md:101`: a set-data over `P` has no identity, so it is never the same operation as its trimmed form. A live set-data at `P` still fits a 4 MiB snapshot part, since a data-version row is 6 to 34 bytes longer than its action (`compaction-and-snapshots.md:143`, 176, 182).
- **Inline content** (key 4, R5, `storage-sync-decisions.md:161-162`) is bounded by `P`, where today it is bounded only by the open operation limit, 4 MiB assumed and 64 MiB in both programs (`cli/src/DAL/SQLite/Operation.hs:118-119`, `Nodal/GraphKit/Sources/GraphStore/Operation.swift:199`). Section 9.4 asks it.
- Removals that don't fit are split as today (`operations.md:128`). A set-data whose replaces list can't fit is refused (`operations.md:129`), at about 100,000 concurrent versions as today.

### 4.3 Piece segments

- **Name.** `<s>-<s>-p<index>-<count>-<tag prefix>.seg`. `<s>` is zero-padded to 20 digits as in segment names (`object-storage.md:22`); `<index>` counts from 0 and `<index>` and `<count>` are zero-padded to 4 digits. The content tag is over the plaintext as for any segment (`object-storage.md:13`, `encryption.md:32`), so `random-or-deterministic-sealing` affects piece names as it affects segment names. Before fetching, a reader skips and reports a piece name whose seqs differ, whose count is below 2 or above 1,024, or whose index isn't below its count, as for other bad names (`object-storage.md:95`). The provider learns that seq `s` was one change of about `count × 4 MiB`; sizes and upload times are already visible (`encryption.md:295-297`).
- **Content.** `[1, graph id, device, s, s, [index, length, [piece hash ...], bytes]]`, where today the last element is always `[op bytes ...]` (`object-storage.md:84-89`). A piece's element 0 is a uint, a segment's element 0 a byte string.
- **Checks** (added to `object-storage.md:97-102`): `count = ⌈length / P⌉` with `2 ≤ count ≤ 1,024`; the list holds `count` hashes, each `bytes(32)`; `index < count`, and both match the name; `bytes` is `P` long, or `length − (count − 1) × P` in the last piece; and the BLAKE3 hash of `bytes` is the list's element `index`. A piece that fails is an invalid segment, and is ignored.
- **The entry hash** is the BLAKE3 hash of the list's hashes concatenated. It is computed, not stored, and it names one encoding: two pieces with the same entry hash and index have the same bytes.
- **"Bytes are not identity"** (`operations.md:163`; `storage-sync-decisions.md:217`, permanent) allows hashes of an operation's bytes only in the segments and snapshots that hold it, "which are rewritten". Pieces carry such hashes, unkeyed, and compaction never rewrites them. The rule needs a clause for pieces, and a later purge must rewrite the piece segments of an entry it purges. Section 8 puts this to the owner.

### 4.4 Writing

In the change's one write transaction (`writing-and-applying-changes.md:7-15`):

1. The writer reads `next_seq` = `s`. Every action's tag is `(device, s, i)` as soon as it is made. The greedy cut with 20 bytes reserved for key 6, and encoding at commit (`changes-and-groups.md:30-35`, `writing-and-applying-changes.md:12`), go.
2. It encodes the change as one entry. The action count in the array's header is known only at the end, so a writer that must not hold a large change in memory appends each encoded action to local rows as it goes, and writes the header at commit (section 4.7). Today both programs keep every action in memory until commit (`cli/src/DAL/SQLite/Database.hs:617`, `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:840-841`), which is fine for tens of MB and not for hundreds.
3. It validates the entry with the code readers use (`check-change-when-written`), and refuses one over 1,024 pieces.
4. `next_seq` becomes `s + 1`. The own version vector entry becomes `s` only if it was `s − 1` (`writing-and-applying-changes.md:15`; `GraphStore.swift:872-876`).

A writer announces a long write when its encoded actions pass `P`, instead of when a change starts its second part (`writing-and-applying-changes.md:110`). That is policy.

### 4.5 Uploading

Only the engine cuts and uploads (`commands-and-configuration.md:43`).

- It validates every own entry before uploading it (`writing-and-applying-changes.md:21`, without the group check), and checks the pieces it built with the reader's code. A bad piece then reaches the bucket only through a bug between that check and the `PUT`, or a program whose reader code has the same bug.
- Cutting is unchanged (`discovery-and-upload.md:56-65`); every seq ends a change. Uploads of history are cut at block boundaries (`discovery-and-upload.md:92`), with each pieced seq as its pieces.
- Pieces go up in index order, each sealed in memory, so no read transaction stays open across network I/O. Blobs that the entry refers to go first (`discovery-and-upload.md:71-74`), found action by action.
- **`uploaded_key`** (`local-database.md:178`) records every name of the last entry when it is pieced. The own-remote check skips them all, sees a missing one by its name, and fetches any other name ending at `uploaded_seq`, as today (`copies-and-device-identity.md:63`).
- **After a crash**, the own-remote check compares each piece above `uploaded_seq` with the local entry: the same list and index means its own upload, a different list a copy (`copies-and-device-identity.md:67-70`). It raises the head to the last seq held without a gap, a pieced seq counting once all its pieces are confirmed. Then, as under groups, the engine uploads the cut again from `uploaded_seq` (`discovery-and-upload.md:83`). Skipping objects that are already confirmed would help both designs on iOS, whose upload windows are short (`processes-on-one-device.md:68`); it is not part of either.

### 4.6 Receiving

- **Fetching.** Discovery lists and fetches pieces as segments. A reader checks each piece alone (section 4.3) and stores it durably in a short transaction, with its name, so that it isn't fetched again (`discovery-and-upload.md:19`). Pieces are skipped by the same rules as segments: at or below the version vector in discovery, already in `op` in backfill, or already in `deferred`.
- **Assembling.** Pieces with the same entry hash and index are one piece, whatever their names: a retried `PUT` under a random name, or a restore under another name key, adds a copy, not a conflict. When every index of one entry hash is held, the entry is assembled. Each piece was checked against the list, so the bytes are the writer's.
- **Other encodings.** Pieces with another entry hash for that seq are another encoding: a trimmed form once trimming exists, or another history. Meeting two complete encodings is the existing case of two segments holding one seq (`operations.md:153`).
- **Not there yet:** a missing piece, a piece that is junk after its second fetch, an unknown segment format. The reader waits and reports it, as for a gap ("1 change of Mac A (seq 1) is incomplete in the remote: piece 3 of 6 is missing"). A good copy of the piece, under any name, completes the entry; the junk stays as an invalid segment, reported once, as junk does today (`object-storage.md:106`).
- **Needs a key:** as any segment (`encryption.md:90-100`).
- **No identity:** if the assembled bytes fail well-formedness, including the item bound, or keys 0, 1 and 2 don't name the piece's device and seq (`operations.md:37`), it is an invalid segment: not applied, reported. The reader uses another complete encoding of that seq if it has one.
- **Otherwise** today's table classifies the entry (`unknown-and-invalid-operations.md:7-13`). An entry that waits for an upgrade keeps its bytes durably, as decision 6.5 requires. The `group` reason of `deferred` goes.
- **Why a junk piece can't make its entry invalid.** "One bad writer can't stop every device forever" (`unknown-and-invalid-operations.md:28`) is met for meanings by applying an invalid change as nothing. A piece is not a meaning: readers that fetched different copies of one index would judge the entry differently, so they wait for a good copy instead, as for any damaged segment (`assembly.py` below shows that every reader then ends with the same entries).

**The model.** `storage-sync-drafts/pieces-model/assembly.py` enumerates every subset of a bucket holding a 3-piece entry, a copy of one piece under another name, a bad piece under the true list, a 2-piece trimmed form and a self-consistent wrong piece, and every order of fetching: 256 subsets and 109,601 orders (`pieces-model/output.txt`). Under the rule above, an assembled entry is always its writer's bytes, a complete good set is always assembled, and the result never depends on the order. Under round 4's rule (pieces carrying only the entry hash, and two differing pieces for one index making the reader wait), 16 of the subsets that hold a complete good set never assemble it in some order. Removing the per-piece hash check from the model makes it fail its safety assertion.

### 4.7 Local storage

The owner's direction 2: how entries are stored is a choice of the schema, not the format. The schema is still shared: `ge` and the engine open one database and use the same tables (`local-database.md:46`). One schema that fits:

- `op` and `deferred` keep one row per entry with its clock columns. `bytes` holds an entry of at most `P`; a larger one's row holds its entry hash instead.
- `entry_rope(device, seq, entry_hash, n, bytes)` holds the bytes of every large entry, in rows of at most `P`. An own entry is written there as it is made, and its hash computed at commit from the rows. A received piece is stored with `n` as its index, and `piece_name(name, device, seq)` records its name.
- **Lifecycle.** An entry's rope rows go when its `op` or `deferred` row goes: on a device that doesn't keep the full log, after it is applied or announced (`local-database.md:207-209`), and when a snapshot load empties `deferred`. Rope rows of other encodings of a seq, complete or not, go once the seq is at or below the version vector and not waiting, with the seq's `piece_name` rows. Junk is never stored.
- `uploaded_key` becomes a list of names. `WITHOUT ROWID` stays, every row is at most `P`, and no incremental blob I/O is needed. Applying an entry moves only its `op` or `deferred` row; its rope rows aren't copied.

### 4.8 Validating and applying

- **The entry layer.** The outer map's head, keys and the action array's head are checked over the rope; each item is then read into a buffer of at most `P` and checked and decoded by today's code. Both decoders already decode one item and return the bytes after it, internally (`item` in `cli/src/DAL/SQLite/CBOR.hs:107-109`, not exported; the private `Decoder` of `Nodal/GraphKit/Sources/GraphStore/CBOR.swift:229`, whose public `decode` rejects trailing bytes). The rest is unbuilt: the checks of the outer map across rows, reaching key 7 after the array, writing the rope, hashing and cutting, comparing two large encodings action by action by the same-operation rule (restores, unions, the own-remote check, backfill), re-encoding on a new identity, and scanning blob references.
- **Passes.** Validity, unknown kinds and the drift check are known before the long write transaction starts (`writing-and-applying-changes.md:57-59`), so a large entry is checked in a first pass and applied in a second.
- **Long transactions.** An entry larger than `P` is applied in a transaction of its own, under `long-write.lock`, after the free-space check, as a group is today (`writing-and-applying-changes.md:73`, 87-101, 109). So is replaying one. The twelvefold WAL growth is measured (groups-opus, Part 3), and the check is policy.
- Node times, the drift check, the clock step and `deleted node kept` happen once per change, as today.

### 4.9 Compaction, trimming and rotation

- **Merging.** A piece segment holds no operation for compaction. A block that contains a pieced seq is not covered by its segments (`compaction-and-snapshots.md:26`), so it is never merged. Compactors tell pieces by name and download none. For each pieced seq at most one block per level stays unmerged: with blocks of 16 (the agent choice `compaction-fan-in`), about 15 extra objects per level for each large change. Under groups, blocks whose merged segment would exceed the cap are refused by size (`compaction-and-snapshots.md:29`, 49).
- **Deleting.** The deletion rule (`compaction-and-snapshots.md:51-66`) speaks of a segment's operations, so it would let a compactor delete a piece segment, which holds none. It needs a clause: a compactor never deletes a piece segment in version 1. That rule can change without a new format version (`compaction-and-snapshots.md:279-283`), under `compaction-design-base`. "History is complete" (`compaction-and-snapshots.md:7`) is permanent, and needs "holds" to mean "holds whole, or as a complete set of pieces".
- **Trimming, later.** Pieces are cut at fixed offsets, so trimming one action rewrites every later piece under a new entry hash; under groups it rewrites one part. A trimming program then needs a deletion rule by which a complete, more reduced set (or a whole entry, once it fits) outranks an older set, and a merge of most reduced forms (`operations.md:159`) done action by action.
- **`copy diverged`.** Compaction never compares two encodings of a large entry, so it never reports two histories there (`compaction-and-snapshots.md:28`). Restores and unions do.
- **Rotation.** Compaction never re-seals piece segments. `re-encrypt-after-rotation` would need a way to. A reader without the newer key waits at that seq.

### 4.10 Snapshots, backfill, replay and recovery

- **Snapshots:** catch-up stops before the first change it can't apply (`compaction-and-snapshots.md:206`, without its run sentences). Snapshots cover only fully decoded entries (`compaction-and-snapshots.md:111`).
- **Backfill** stores pieces by name in short transactions, so an interrupted backfill resumes without fetching them again. The note that a batch may hold part of a group (`compaction-and-snapshots.md:261`, `rebuilding-and-recovery.md:48`) becomes the same note for pieces.
- **Replay** applies each entry as a change; only the engine replays (`rebuilding-and-recovery.md:38`). A run at the end of the log can't arise.
- **Restores and unions** compare every seq both sides hold (`rebuilding-and-recovery.md:63`). A pieced seq counts as held by the remote when a complete set is. If the remote lost a piece of a seq whose surviving pieces have another entry hash, the restore can't compare that seq: trimming may be enabled later without a new format version (`compaction-and-snapshots.md:97`), so a different hash doesn't prove two histories. That seq is handled as a lost range (`divergence-over-lost-range`). Groups compare the surviving parts there, and miss a difference only in the lost part. A restore that finds a piece damaged in place uploads that piece again (`rebuilding-and-recovery.md:65`); under the same name key the name is the same.
- **Losing a piece** makes its entry incomplete. A device that keeps the full log sees the missing name when it lists its prefix (`copies-and-device-identity.md:61`) and uploads that piece again. A device that doesn't keep the full log sees it only for its last change, through `uploaded_key`, and can't repair it, as under groups for its last part.
- **Heads** written into statuses at "the end of the last whole change" by restores, unions and devices (`rebuilding-and-recovery.md:65-67`, 83, 112; `devices-and-the-directory.md:26`, 69, 73, 77, 82-83) stand at the last seq held without a gap, where a pieced seq is held once all its pieces are. Each of those places keeps that completeness test.
- **A new identity** renumbers unannounced entries and rewrites tag references action by action (`copies-and-device-identity.md:28-33`; `cli/src/DAL/SQLite/Database.hs:770-833` in Haskell). A large entry is re-encoded in its rope and gets a new hash; it is cut only at upload. No markers are rewritten. Pieces uploaded under the old id are clutter above its head.
- **Exports** write piece files by the names of section 4.3, read from `entry_rope`. An export is local plaintext with no segment cap, so it could hold whole entries instead; pieces keep one file format for exports and the remote and one restore path. An update checks completeness by name and never folds piece files into a larger block. `verify-backup` (`rebuilding-and-recovery.md:144`) opens piece files and segments to group them by entry hash, since names alone could mix pieces of two encodings.

## 5. What disappears and what is added

### 5.1 Rules that disappear or change

- **Changes and groups:** "written as a group" and Groups, Writing a group, Where changes start and end, Forms and unknown parts; Where version vectors and heads stand shrinks to a sentence (`changes-and-groups.md:9-10`, 22-80).
- **Operations:** the definition (`:3`); key 6; the import flag across parts; the operation limit and its scope; well-formedness gains the item bound; "bytes are not identity" admits pieces (`operations.md:22`, 53, 56, 66, 110, 125-129, 163).
- **Object storage:** the piece form, its names, name checks and content checks; "a group's parts may lie in several segments" goes; the size rule (`object-storage.md:13`, 22, 84-102).
- **Identifiers and clocks:** one seq per change, tags over the change; "two operations with one timestamp are parts of one group" goes (`identifiers-and-clocks.md:41-43`, 57, 61-62, 72).
- **Writing and applying changes:** a change is one entry (`:3`); one clock step (`:10`); the gap and wait rules for parts (`:37-38`); encoding at commit, the group check, Finding the end of a change, waiting to judge a run, invalid groups and stray parts, applying parts in seq order, the run at the log end, the group triggers, iOS groups (`writing-and-applying-changes.md:12-13`, 21, 39, 43-51, 57-61, 71, 73, 75, 89-92, 97, 101, 109-110).
- **Unknown and invalid operations:** validity over a group's bytes and the group checks (`:19-21`, 30-34).
- **Data conflicts in use:** "a change written as a group is checked once" (`data-conflicts-in-use.md:90`).
- **Local database:** `grp_first`, `grp_last`; `uploaded_key` as a list; the rope and name tables and their lifecycle (`local-database.md:67`, 116, 159, 178, 207-209).
- **Devices and the directory:** every "end of the last whole change" (`devices-and-the-directory.md:26`, 69, 73, 77, 82-83).
- **Discovery and upload:** skipping, cuts, the six-segment crash example, `uploaded_key`, uploads of history (`discovery-and-upload.md:19`, 63-65, 79, 83, 92).
- **Copies and device identity:** markers on renumbering; the check at and above `uploaded_seq`; uploading whole changes again (`copies-and-device-identity.md:30`, 63, 67-70, 94).
- **Rebuilding and recovery:** a group's transaction in replay; partial loss in restores; heads; exports and `verify-backup` (`rebuilding-and-recovery.md:18`, 21, 48, 63-67, 83, 112, 132-144).
- **Compaction and snapshots:** History is complete; coverage; the Groups paragraph; the deletion clause; the trimming example; the catch-up's run rule; backfill's group note; the permanent-rules summary (`compaction-and-snapshots.md:7`, 26, 49, 51-66, 101, 206, 261, 274-277).
- **Encryption, blobs, merge semantics, imports, processes:** re-sealing (`encryption.md:195-196`); inline content bounded by `P` (`blobs.md:22`); clamping by the one timestamp (`merge-semantics.md:112`); the import is one entry (`imports-types-and-migration.md:112`); iOS uploads (`processes-on-one-device.md:68`).
- **Implementation plan:** group vectors and tests (`implementation-plan.md:41-53`, 65-75), except the union refusal (`:52`), give way to vectors for a piece segment and its name, entries of `P` and `P + 1` bytes and of 1,024 and 1,025 pieces, an item of `P` and `P + 1`, a whole entry over `P` and a piece of at most `P` (both invalid), a piece whose hash isn't in its list, a name that disagrees with its content, duplicate and junk pieces of one index, an incomplete entry, and a repaired piece. The programs stop cutting seed writes (`implementation-plan.md:13`).

### 5.2 Open questions

- **Disappear (6):** `group-marker`, `group-wrong-last`, `change-timestamps`, `operation-limit-scope`, `replay-run-at-log-end`, `snapshot-run-at-log-end`.
- **Replaced (2):** `groups-design-base` by `change-entries`; `operation-limit` by `action-limit`.
- **Added (3):** `large-entry-cut`, `large-entry-pieces`, `change-size-ceiling`. Net: three fewer.
- **Changed:** `operation-encoding` (the piece form; the item bound in well-formedness, which constrains later versions); `segment-cap` (merged segments only); `segment-target-size` (pieces are exactly `P`); `compaction-permanent-points` and `compaction-design-base` (the deletion clause, unmergeable blocks); `trimmed-is-more-reduced` (merges and deletion of piece sets); `undecodable-operations` (pieced seqs are never merged); `object-names` (piece names); `random-or-deterministic-sealing` (piece names too); `divergence-over-lost-range` (a partly lost pieced seq); `one-command-one-change` (one entry); `import-flag-key` (key 6 is free); `check-change-when-written` (the piece self-check, no group check); `op-clock-columns`; `re-encrypt-after-rotation`. `inconsistent-inline-comparison` is untouched.

### 5.3 Agent choices

- `ios-large-groups` becomes "large changes on iOS", same substance (`choices-made-by-agents.md:52-55`).
- `long-write-lock`: the triggers become "larger than `P`".
- `large-change-confirmation`: replaced by the owner's answer to `change-size-ceiling`.
- **New, `large-change-warning`:** writers print a notice after a change over 64 MiB, which doesn't stop it: "this change is 80 MiB; changes over 512 MiB are refused". It can change at any time, needs one check after commit, and answers the owner's wish for notice (section 8). The 64 MiB is an agent's number.
- `snapshot-shape`: unchanged (section 4.2).

## 6. Comparison with groups

### 6.1 Lasting concepts and exceptions

| | Groups (today's text) | Entries in pieces (B1) |
|---|---|---|
| Boundaries in the log | changes and seqs differ; a change's end is found by a rule | every seq is a change |
| Format | key 6 `[first, last]`; timestamp and flag repeated in each part | a piece form of segment content, its names and hash list; the item bound; 1,024 pieces |
| Validity | per operation and per group; invalid groups end early; stray parts | per change |
| Incomplete | a run short of its stated last part, judged with the next operation | an entry missing a piece, seen in the listing |
| Heads, version vectors, cuts | rounded to change ends in about eight places | any seq; the same places count a pieced seq once its pieces are complete |
| Limits | operation 4 MiB (open); segments the limit + 1 KiB | segments 4 MiB; every item `P` |
| Compaction | blocks over the cap don't merge | blocks holding a pieced seq don't merge; piece segments are never deleted |
| A bug in the cut | a wrong marker: the change applies as nothing | a bad piece: junk that waits for a good copy, as a damaged part waits under groups |
| A partly lost large change | surviving parts are compared | uncomparable with another encoding until complete |
| Trimming, later | rewrites one part | rewrites the entry from the trimmed action on; a deletion rule for superseded piece sets |
| Exceptions | stray part, invalid group, run at the log end, wrong stated last, waiting on an unknown or keyless next operation | two segment-content forms; form chosen by length; segments that hold no operation |
| Local code kept for good | group logic in both programs | an entry layer over rows in both programs |
| Executable model | `groups-models/wrong_last.py` | `pieces-model/assembly.py`; no rule reads across entries |

### 6.2 Implementation effort

Neither program has groups yet. Both use a 64 MiB limit, cut only seed writes, give each piece of a cut write its own timestamp and write no marker (`implementation-plan.md:13`; `cli/src/DAL/SQLite/Database.hs:627-699`; `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:822-876`).

- **Haskell (`ge`: writes, validates, exports, renumbers on a new identity; no object storage or replay).** Groups: key 6, encoding at commit, one timestamp, group validation, change ends for exports, `grp_*` columns, markers on renumbering. Entries: stop cutting; change-level tags; the entry layer; the rope for large own entries; exports read from the rope and cut into pieces; `takeNewIdentity` action by action.
- **Swift (GraphKit engine).** Groups: all of the above, plus runs on receipt, waits, invalid groups and stray parts, head rounding in the own-remote check, restores, unions, replay, the snapshot builder's run rule, backfill columns. Entries: the entry layer; piece segments in upload, the self-check, discovery, the own-remote check, restores, backfill and replay; per-piece checks and assembly; the rope tables and their lifecycle.

Not estimated in time. Groups' code is protocol logic spread over many chapters; entries' code is mostly local and testable with vectors, and smaller now that no item is read as a stream.

### 6.3 Runtime cost

Sizes from the drafts, not re-measured:

- The owner's graph as a log after the import was estimated at about 24 MB (oplog-fable, section 2), before dropping `@file-hashes`; its rows add to 430,727 actions, not the 357,000 it states. A reviewer counted the current `pictures` graph read-only and found at least 5,805,234 bytes of actions before labels, types and inline content. The import is over 4 MiB under any estimate.
- A 100,000-use label merge was estimated at about 12.5 MB (mg-fable, line 83). Removing 300,000 edges and adding 300,000 (31.8 MB of actions) left 386 MB of WAL, and the removals took 4.35 s, in Python's sqlite3 on this Mac (groups-opus, Part 3). Nothing was measured in Swift or on iOS.

| | Groups | Entries in pieces |
|---|---|---|
| Largest object | about 4 MiB | about 4 MiB |
| Reader memory | one part as a tree | one item as a tree, at most `P` |
| A 24 MB change | 6 segments, about 16 s each at 2 Mbit/s | 6 piece segments, the same, plus a 200-byte list in each |
| Compaction | blocks over the cap don't merge | blocks holding its seq don't merge |
| Largest change | bounded by disk (WAL) | 1,024 pieces, about 3.9 GiB; a writer limit is policy |

## 7. Edge cases that separate the designs

Devices: Mac A keeps the full log; iPhone P does not; Mac B is a second writer. A crash mid-upload, a rotation mid-upload, deferral on iOS and short background windows play out the same under both designs.

1. **A damaged object.** A's import is one change of about 24 MB: seqs 1 to 6 under groups, seq 1 in six pieces. The object holding the third 4 MiB is damaged in place. Both: P gets junk twice, waits and reports it. A's own checks don't reopen confirmed objects; a restore from A opens every overlapping segment and uploads it again.
2. **A bad action.** B writes one change with an unsorted removal list in its fourth 4 MiB. Groups: parts 40 to 45; the run stops at 43, so 40 to 42 are an invalid group, 43 is invalid, 44 and 45 are stray parts. Entries: change 40 is invalid. Same graph state.
3. **A bug in the cut,** past the engine's own check. Groups: B writes 40 and 41 marked `[40, 44]`, then ordinary changes at 42 to 44; readers apply 40 and 41 as nothing and go on. Entries: one piece of B's 40 doesn't hash to its list; readers ignore it, wait at 40 and report it. B uploads a good copy once fixed, and readers complete 40. iPhone P, after the same bug, has deleted 40 at its announcement and can't, so P's later changes wait for good, as they would under groups after a corrupt part.
4. **Copies of one piece.** Under random names, or after a restore under a new name key, two objects hold piece 2 of seq 1. Both are checked against the list; they are one piece. Under groups, the same holds for a part's two segments.
5. **A new identity mid-upload.** P is restored from a device backup with a 12 MB change unannounced. Groups: 41 to 43 become 1 to 3, marker `[1, 3]`. Entries: 41 becomes 1, re-encoded action by action, and cut at upload.
6. **Two histories with a partial loss.** A's id has two histories at 96 to 100; 98 is a large change in both, and the remote lost one piece or part of its 98. Groups compare the surviving parts and refuse if one differs. Entries can't compare 98, since trimming could explain a different hash; the restore handles 98 as a lost range.
7. **An unknown format version after a broken run.** Groups only: B's buggy program wrote 47 and 48 marked `[47, 49]`, and 49 is format version 2. P can't tell whether 49 continues the run, and waits at 47 until upgraded.
8. **A large change across a block boundary.** A's 10 MB change at seq 16. Groups: parts 16 to 18, in blocks that merge as far as the cap allows. Entries: blocks holding seq 16 never merge.
9. **A large entry of an unknown kind.** B, upgraded, writes a 30 MB change with a new action kind. Both: P stores it and waits. Each of its actions is at most `P` under entries, as each part is at most 4 MiB under groups.
10. **Trimming, later.** A later program trims action 10 of a 24 MB change. Groups: one part is rewritten. Entries: every later piece is rewritten under a new hash, and the old ones stay until a deletion rule for superseded sets exists.

## 8. Owner decisions, the owner's directions, and what was not checked

**The owner's directions of 2026-12-05,** as relayed by the coordinating agent in reviews/r1-merged.md (a scratch file, not in the repository). The first three are the owner's words:

1. "re envelop chunks: but then it doesn't really matter what we upload? all we need to do is say that groups can't be processed until the whole group has arrived and then it doesn't matter how big the group is and we can force any segment limit size we care about?" Read as: one seq, timestamp and validity per change, its bytes in bounded pieces assembled and verified before decoding; an entry whose pieces don't assemble is not there yet, never invalid.
2. "re sqlite row size limits: why does one sqlite row need to hold the entire group? couldn't a group reference several ops in the sqlite row structure?" Read as: rows are a schema choice, not the format.
3. "re uploading why not multipart file uploads for super large groups? though TBH I'm perfectly happy accepting a practical limit of 512mb, though probably with a warning for a smaller size so that I have some notice that I need to add some work around for larger practical sizes if it comes to pass that I start using large sizes" A stated preference, not a decision. Under pieces no object exceeds about 4 MiB, so multipart isn't needed.
4. Not a quotation: tags per change are what make byte pieces pure transport.

**Decisions this touches:**

- **Design atomic groups now** (decision log, Atomic groups, 2026-10-22). The aim, a large change atomic on every device in version 1, is kept. The rule it points to would be rewritten, so the owner confirms that entries replace groups. The rejected alternative, an optional field added later, stays rejected.
- **One long transaction per group** (2026-10-29) holds as one per large change.
- **Inline content of any size** (R5, `storage-sync-decisions.md:161-162`). The item bound narrows it permanently to `P`. Section 9.4 asks it.
- **History is complete** (`compaction-and-snapshots.md:7`, permanent): reworded so that a complete set of pieces holds an entry. The owner confirms the rewording.
- **Bytes are not identity** (`storage-sync-decisions.md:217`, permanent, with purging left for later): pieces carry unkeyed hashes of an entry's bytes and are never rewritten, so the rule needs a clause for them, and a later purge must rewrite them. The owner confirms the rewording.
- **Trimming is stated in the format, off in version 1** (2026-10-30, `storage-sync-decisions.md:166`): kept. Trimming a pieced entry costs more, and a partly lost pieced seq can't be compared (sections 4.9, 4.10).
- **Unknown operations are kept and wait** (6.5): kept, but the item bound constrains what a later format version may write. **Two histories refuse** (groups question 8): kept, except for a partly lost pieced seq (case 7.6). **Identity** `(device, seq)` and tags `(device, seq, index)`: kept; the index now counts over the change.

**Not an owner decision:** "A change has no size limit" (`changes-and-groups.md:9`) is the specification's text and the agent choice `large-change-confirmation` (`choices-made-by-agents.md:42-48`), whose reason for no hard cap was that it refuses legitimate imports.

**Not checked:** iOS memory, background windows and transfer rates; the SQLite length limit on iOS (the `ge` figure and the blob I/O error are a reviewer's); provider documentation (nothing in B1 needs an object over 4 MiB); the owner's graph as a log today; the size of the entry layer in either language (judgment); the decoders' internal prefix decoding was read, not run on buffers that end mid-item. The model checks assembly only, not uploads, compaction or heads.

## 9. Draft questions for the owner

Five related questions, in the order they depend on each other. 9.1 to 9.4 replace `groups-design-base`, the group questions and `operation-limit` at the head of "Before the format is frozen". 9.5 can change at any time and could be an agent choice; it is asked because it changes the transaction model's text and answers your own preference.

### 9.1 A change is one log entry

*Changing it later:* a new format version.

Does each change get one seq and one timestamp, with tags numbering its actions across the whole change, instead of a group of operations each with its own seq?

*Recommendation:* yes. The import must be one atomic change (`imports-types-and-migration.md:112`), so refusing large changes isn't sound. Entries remove every rule about where a change ends. Tradeoff: both programs keep an entry layer over stored rows, and a bug in the cut is a damaged piece that waits for a good copy, where a wrong group marker applies as nothing.

*Example:* B writes one 24 MB change with a bad action in its fourth 4 MiB. Groups: 40 to 42 are an invalid group, 43 invalid, 44 and 45 stray. Entries: change 40 is invalid. If iPhone P's engine cuts a change wrongly, groups apply it as nothing; under entries P's later changes wait, since P doesn't keep its log.

*Options:*

- (a) Entries. Lasting: one boundary per seq; pieces; an entry layer in both programs. Effort: that layer and pieces. Runtime: one item in memory.
- (b) Groups. Lasting: the marker, its exceptions and a model. Effort: group logic in both programs. Runtime: one part in memory.

*Decisive premise:* a judgment that the entry layer is less lasting complexity than group logic. Both decoders hold an internal one-item decoder (`cli/src/DAL/SQLite/CBOR.hs:107-109`, `Nodal/GraphKit/Sources/GraphStore/CBOR.swift:229`); the rest of the layer is unbuilt and unmeasured. If it proves large or impractical on iOS, 9.2 (b) or groups follow.

### 9.2 How a large entry is cut

*Changing it later:* a new format version.

A large entry travels in pieces, each checked before decoding; until all are there the entry waits. Are pieces cut at fixed offsets of the one encoding, or at action boundaries with each piece decoding alone?

*Recommendation:* (a), as your direction of 2026-12-05 describes. Tradeoff: trimming rewrites every later piece, and a partly lost change can't be compared with another encoding.

*Example:* A's 24 MB import. (a): six pieces of 4 MiB minus 64 KiB, the last shorter. (b): about six pieces, each ending at an action. If the remote loses piece 3 and a restore meets a differently trimmed copy, (b) compares the other five; (a) treats seq 1 as a lost range.

*Options:*

- (a) Fixed offsets. Lasting: one encoding; pieces carry no meaning. Effort: the entry layer. Runtime: trimming rewrites from the trimmed action on.
- (b) Action boundaries. Lasting: two encodings of a large entry, a cut rule in format version 1, a same-operation rule over differently cut lists. Effort: today's decoders per piece. Runtime: trimming rewrites one piece.

*Decisive premise:* large changes are rare and trimming is batched and off in version 1 (`compaction-and-snapshots.md:97`; `storage-sync-decisions.md:166`), so (a)'s costs fall on few entries, while (b)'s second encoding and cut rule stay in every reader. The rarity is judged from the drafts' estimates (section 6.3), not measured.

### 9.3 Where pieces live

*Changing it later:* a new format version.

Is each piece the content of a segment of its own, named with the seq, its index and the count, or does the entry's segment list piece objects by hash?

*Recommendation:* (a). Tradeoff: blocks holding a pieced seq never merge.

*Example:* A's 24 MB import at seq 1. (a): six segments `…-p0000-0006-…` to `…-p0005-0006-…`. (b): seq 1's segment lists six hashes, and six objects under a new prefix.

*Options:*

- (a) Piece segments, each carrying the list of piece hashes. Lasting: a second segment-content form and name; at most 1,024 pieces (about 3.9 GiB) per entry; segments that hold no operation, so a deletion clause; `uploaded_key` a list. Effort: names in listings, compaction and exports. Runtime: about 15 extra objects per compaction level for each large change.
- (b) Piece list and piece objects. Lasting: an object kind and prefix; a reachability rule for unused pieces; piece rules in restores, exports, `verify-backup` and the format check (`discovery-and-upload.md:50`). Effort: those rules. Runtime: blocks merge, but copy lists whose pieces they haven't checked.

Both check each piece alone, so copies and junk pieces are harmless (`pieces-model/output.txt`).

*Decisive premise:* large changes are rare, so (a)'s unmerged blocks stay few: at most one per level per pieced seq, with fan-in 16 an agent's choice (`compaction-and-snapshots.md:15`, 29). Checked against the specification; how rare is judged, not measured.

### 9.4 A bound on one item

*Changing it later:* a new object format (`ops/v2/`): it is a permanent rule of well-formedness.

Must each top-level item of an entry, and each element of a top-level array (so each action), be at most 4 MiB minus 64 KiB, so that no program ever reads one item as a stream?

*Recommendation:* yes. Tradeoff: it narrows your rule that inline content may be of any size (R5, `storage-sync-decisions.md:161-162`) to about 4 MiB for good, and later format versions must keep large data in top-level arrays.

*Example:* a set-data with 5 MiB inline is not well formed, and its change waits as a damaged segment does. Writers keep content over 1 KiB in blobs, so none writes it.

*Options:*

- (a) 4 MiB minus 64 KiB. Lasting: one number, the piece size. Effort: none beyond the entry layer. Runtime: buffers up to 4 MiB.
- (b) 1 MiB. Lasting: a second number. Effort: the same. Runtime: smaller buffers.
- (c) No bound. Lasting: a streaming well-formedness checker in both programs, with streaming comparison and re-encoding. Effort: large.

A replaces list too long for one action is refused at about 100,000 versions under any of them (`operations.md:129`).

*Decisive premise:* writers put content over 1 KiB in a blob by convention (`storage-sync-decisions.md:161`), so the bound refuses nothing a writer makes. Inline content is bounded today only by the open operation limit, 64 MiB in both programs (`cli/src/DAL/SQLite/Operation.hs:118-119`, `Nodal/GraphKit/Sources/GraphStore/Operation.swift:199`). Checked in the log and code.

### 9.5 The largest change a writer makes

*Changing it later:* nothing; it is writer policy.

Do version-1 writers refuse a change over 512 MiB?

You said you would accept that. *Recommendation:* yes. Readers accept up to 1,024 pieces (9.3), so raising it to about 3.9 GiB needs only new programs. Tradeoff: an import of a graph over 512 MiB of actions can't be made (`imports-types-and-migration.md:112`), the reason the agent choice of no limit rejected caps (`choices-made-by-agents.md:42-48`). A warning at 64 MiB comes first, an agent choice (section 5.3).

*Example:* the owner's graph was estimated at about 24 MB as a log (`storage-sync-drafts/oplog-fable.md:34`, not re-measured), so its import is far below. A 512 MiB change would grow the WAL by about 6 GB on every device, by the twelvefold growth measured on this Mac (`storage-sync-drafts/groups-opus.md:180-188`), and take minutes to apply.

*Options:*

- (a) Refuse over 512 MiB. Lasting: one number in the writers. Effort: writers that stream to rows (section 4.4), since both hold a change in memory today, and a readable error. Runtime: none.
- (b) Refuse only at 1,024 pieces. Lasting: none beyond 9.3. Effort: the same streaming writers. Runtime: every device applies up to 3.9 GiB; the free-space check is the only bound.

*Decisive premise:* under pieces no object or row grows with a change (section 4.7), so the limit is only about cost on every device. Checked against this design; iOS apply times and the graph's current size are not measured, and a phone that can't apply 512 MiB would argue for less.

## 10. Review responses

Every finding of the four rounds was checked against its source. Round 4 changed the most: each piece carries the list of piece hashes and is checked alone (4.3, 4.6), so junk pieces, copies under other names and repairs are sound, shown by `pieces-model/assembly.py`; this adds a limit of 1,024 pieces. The item bound names no key and covers non-array values (4.2); `P` is fixed at 4 MiB minus 64 KiB and no longer follows `segment-cap`; rope rows have a lifecycle (4.7); the rewordings of "bytes are not identity" and "history is complete" go to the owner, and the deletion rule is marked as changeable (4.9, 8); `unknown-and-invalid-operations.md:28` is cited (4.6); the owner's words are quoted (8); a partly lost pieced seq is uncomparable, a lasting cost of fixed offsets asked in 9.2; crash recovery states what both designs do (4.5). Not adopted as stated:

- **Round 4: state that a bad set blocks for good.** Not needed once each piece is checked alone: a good copy repairs it, and the model checks that. A writer that can't upload again (a device without the full log) still blocks, as after a corrupt part under groups (7.3).
- **Round 4: `inconsistent-inline-comparison` is not closed.** Correct; removed from the list.
- **Round 4: a different entry hash proves two histories in version 1.** Correct that it doesn't; the restore now handles that seq as a lost range.
- **Round 3: count a streaming CBOR subsystem as lasting complexity.** Adopted, then reduced by the item bound; the entry layer is counted as lasting (6.1, 9.1).
- **Rounds 1 and 2:** a rowid schema with incremental blob I/O, temporary sealing files, provider limits and multipart, per-piece `HEAD`s, keyed names in a piece list: moot once rows and objects stay at about 4 MiB. Keeping B2: its other findings vanish under B1.
- Nothing else is rejected.
