# The hierarchy of changes, operations and actions (2026-12)

This note asks which levels the format needs between a change and an action, and what the seq, the timestamp, the tag, validity and size limits attach to. The fixed point is the transaction model ([Changes and groups: The transaction model](../storage-sync-next/changes-and-groups.md#the-transaction-model)). The specification states the rules; this note only explains options and changes none of them. Paths are relative to `docs/`.

An agent wrote this note, and three rounds of review checked it. This version answers all three (Review responses, at the end) and the owner's directions of 2026-12-05, which were relayed in conversation and are not recorded in the repository. The questions in section 9 have premises that a second agent has not yet checked against their sources (docs/CLAUDE.md, Asking a question).

## 1. Summary and recommendation

**Recommendation: one log entry per change, carried as byte pieces in one-seq segments when it is large.** A change gets one seq, one timestamp and one validity result. Its tags number its actions across the whole change. An entry too large for a segment is cut at fixed offsets into pieces. Each piece is the content of a segment whose range is the entry's seq and whose name gives the piece's index and the number of pieces. Each piece carries an unkeyed BLAKE3 hash of the whole entry. Pieces have no seq, timestamp, validity or version vector entry of their own. A reader assembles them and checks the hash before it decodes anything. An entry whose pieces are not all there and verified is not there yet, as an unreadable segment is today, and never invalid.

What it removes: key 6, valid and invalid groups, stray parts, runs and their stated last seq, waiting to learn whether the next operation continues a run, the `group` reason of `deferred`, and the `grp_*` columns. Six open questions go, two are replaced and three are added, so three fewer in all (section 5).

What it adds:

- **In the format:** a second form of segment content (a piece) with its own names; a bound of `P` (4 MiB minus 1 KiB) on each item of an entry, checked with well-formedness, as the depth limit is; a clause that compaction never deletes a piece segment; "holds an operation" read as "whole, or as a complete verified set of pieces" in two permanent rules.
- **In both programs:** an entry layer that reads and writes an entry's outer map and action array over stored rows, and hands each action, at most `P` bytes, to today's tree code. The per-item bound is what keeps this small: no program ever checks or decodes one item larger than `P` as a stream.

**The main tradeoff.** Groups put the boundary of a change into the meaning layer, where every rule that reads the log has to find it, and a wrong marker degrades to "applies as nothing". Pieces put it into the byte layer, where it is a completeness check, and a writer bug that uploads a bad set of pieces blocks that device's later changes on every reader until it is uploaded again; a device that doesn't keep the full log can't do that. The cost also moves into local code that both programs keep for good (the entry layer), and compaction never merges the blocks that hold a pieced seq, as under groups.

The owner has said that a practical limit of 512 MiB on one change is acceptable, with a warning at a smaller size. That is their stated preference, not a decision (section 8). Under pieces no reader or storage limit forces such a cap; it would be writer policy.

## 2. The levels and what attaches to each

| Level | What it is for | What attaches to it |
|---|---|---|
| segment (object) | transport: one `PUT`, one name, one envelope; batches small changes, or carries one piece | device, a seq range, the piece index and count, content tag, key |
| piece (segment content, large entries only) | bytes of an entry that don't fit a segment | the entry's seq, its length and BLAKE3 hash, the piece's index; no meaning |
| envelope chunk | sealing; 64 KiB while `chunk-size` is open | nonce, authentication tag |
| **change** (the log entry) | atomicity, order, identity, time, validity, deferral | seq, timestamp, import flag, format version, validity, deferral, the same-operation rule |
| **action** | one effect, and the name of the fact it creates | its index, so its tag; its kind; trimming; the bound `P` |

Under groups, a part is an operation that belongs to a group. Groups add no level of nesting; they add a second kind of boundary inside the log, between seqs. That boundary is what this note removes.

Owner direction of 2026-12-05: tags numbered over the whole change are what let pieces be pure transport. Today a tag counts actions within one operation (`identifiers-and-clocks.md:43`), so cutting a change differently would change what a tag names. Under entries, a tag is `(device, seq, index)` with the index over the whole action array, so any cut leaves every tag the same.

## 3. How a large entry travels: the variants

In every variant the entry is one deterministic CBOR map, today's operation map without key 6.

- **A. One object of any size** (the first draft). Rejected. Objects and rows become unbounded; `op` and `deferred` are `WITHOUT ROWID` (`local-database.md:62-69`, 112-119), so incremental blob I/O can't open them (a reviewer reproduced the error on SQLite 3.54.0); a row is limited to 2,147,483,645 bytes on this Mac's SQLite (measured) and 1,000,000,000 in the `ge` binary (a reviewer); one upload is retried whole; compaction meets oversized segments for good. These are groups-opus's reasons against unbounded operations (groups-opus, Part 5).
- **B. Byte pieces at fixed offsets** (owner direction of 2026-12-05), in two places. **B1**, each piece in a one-seq segment (recommended). **B2**, a list of BLAKE3 piece hashes in the segment, and pieces as objects of a new kind. Section 9.3 compares them.
- **C. Pieces at action boundaries, each framed to decode alone.** Today's tree decoders read each piece, but an entry gets two encodings, the cut rule enters format version 1, and the same-operation rule must compare differently cut lists. Cutting the one encoding at action starts instead keeps one encoding, but saves nothing once every item is at most `P`, since B's entry layer then also decodes action by action.
- **D. The entry as a blob.** A blob is one object of up to 4 GiB (`blobs.md:54`), so D has A's problems, and blob collection would have to know which blobs hold entries.
- **E. Keep groups.** Compared in section 6.

**Answers to groups-opus's reasons for groups** (Part 5), under B1: every object stays near 4 MiB; uploads resume piece by piece; compaction meets no oversized segment; writers need a change-level tag index. Key 6 also gave progress and a space check before applying (groups-combined:11, :154); every piece states the entry's length, and every name the piece count, so a listing gives both.

## 4. The model (variant B1)

### 4.1 The entry

An entry is today's operation map without key 6 (`operations.md:45-56`): keys 0 to 5, and the import flag at key 7 (or 6, if `import-flag-key` takes the freed number).

- **Seq:** one per change. Version vector entries, heads, `uploaded_seq`, `cut_seq` and cuts fall on change boundaries by construction (`identifiers-and-clocks.md:41`).
- **Timestamp:** one per change, as the text already assumes (`identifiers-and-clocks.md:57`, 61-62, 72).
- **Tag:** `(device, seq, index)`, with the index over the whole action array.
- **Import flag:** per change; "parts need not agree" (`operations.md:66`) goes.
- **Validity:** per change, from its bytes only. An invalid change applies as nothing (`unknown-and-invalid-operations.md:21`, without the group clause).

### 4.2 Sizes

Let `L` be the largest segment plaintext a reader accepts, the answer to `segment-cap` (4 MiB assumed, `open-questions.md:209-213`), and `P = L − 1 KiB` (4,193,280 bytes at 4 MiB). If the owner picks 16 MiB, `P` and the bound below grow with it.

- **Segments.** Every segment plaintext is at most `L`, framing included **(permanent)**. "The operation limit plus 1 KiB" and `operation-limit-scope` go (`operations.md:126`, `object-storage.md:91`).
- **Entries.** The format sets no limit on an entry's length beyond the integer range. An entry of at most `P` bytes stands whole in a segment; a longer one is pieced. The form is a function of the length, so retries and both programs agree. A whole item longer than `P`, or a piece whose stated length is at most `P`, makes its segment invalid.
- **Items (permanent).** Each key and value of the entry's outer map other than key 5, and each element of key 5, is at most `P` bytes encoded. This is part of well-formedness (`operations.md:22`), like the depth limit, for every format version, since key 5 is the action array in every version (`operations.md:155`). An entry that breaks it fails well-formedness, so it has no identity and its segment is invalid (`operations.md:37`). Writers never make one, and the engine's check before uploading refuses it.
- **Why this bound.** It means no reader ever checks or decodes an item larger than a segment, so no program needs a streaming CBOR checker. It also closes a gap of today's trimmed form: a set-data over the limit is a different operation from its trimmed form, since it has no identity at all. Today the operation limit leaves that gap open (`compaction-and-snapshots.md:101` names it for trimmers only).
- **Inline content** (key 4, decision log R5) is bounded by `P`, where today it is bounded only by the open operation limit, 4 MiB assumed and 64 MiB in both programs (`cli/src/DAL/SQLite/Operation.hs:118-119`, `Nodal/GraphKit/Sources/GraphStore/Operation.swift:199`). Section 9.4 asks it.
- Removals that don't fit are split as today (`operations.md:128`). A set-data whose replaces list can't fit is refused (`operations.md:129`), at about 100,000 concurrent versions as today.

### 4.3 Piece segments

- **Name.** `<s>-<s>-p<index>-<count>-<tag prefix>.seg`, with the content tag over the plaintext as for any segment (`object-storage.md:13`, `encryption.md:32`). Exports use the same form with the BLAKE3 prefix of the file (`rebuilding-and-recovery.md:132-135`). So listings show a lost piece, compaction and `verify-backup` tell pieces without opening them, and none of this depends on `random-or-deterministic-sealing`. The provider learns that seq `s` was one change of about `count × 4 MiB`; sizes and upload times are already visible (`encryption.md:295-297`).
- **Content.** `[1, graph id, device, s, s, [index, length, entry hash, bytes]]`, where today the last element is always `[op bytes ...]` (`object-storage.md:84-89`). A piece's element 0 is a uint, a segment's element 0 a byte string; an empty last element is invalid as today.
- **Checks** (added to `object-storage.md:97-102`): the range is one seq; `P < length < 2^63`; `entry hash` is `bytes(32)`; `count = ⌈length / P⌉` and `index < count`, both matching the name; `bytes` is exactly `P` long except in the last piece, where it is the remainder. A piece that fails is an invalid segment.
- **"Bytes are not identity"** (`operations.md:163`, permanent) allows hashes in the segments that hold an operation. The entry hash is in such a segment, but the sentence should name pieces.

### 4.4 Writing

In the change's one write transaction (`writing-and-applying-changes.md:7-15`):

1. The writer reads `next_seq` = `s`. Every action's tag is `(device, s, i)` as soon as it is made. The greedy cut with 20 bytes reserved for key 6, and encoding at commit (`changes-and-groups.md:30-35`, `writing-and-applying-changes.md:12`), go.
2. It encodes the change as one entry. The action count in the array's header is known only at the end, so a writer that must not hold a large change in memory appends each encoded action to local rows as it goes, and writes the header at commit (section 4.7). Today both programs keep every action in memory until commit (`cli/src/DAL/SQLite/Database.hs:617`, `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:840-841`), which is fine for tens of MB and not for hundreds.
3. It validates the entry with the code readers use (`check-change-when-written`).
4. `next_seq` becomes `s + 1`. The own version vector entry becomes `s` only if it was `s − 1` (`writing-and-applying-changes.md:15`; `GraphStore.swift:872-876`).

A writer announces a long write when its encoded actions pass `P`, instead of when a change starts its second part (`writing-and-applying-changes.md:110`). That is policy.

### 4.5 Uploading

- The engine validates every own entry before uploading it (`writing-and-applying-changes.md:21`, without the group check). For a pieced entry it also checks the pieces it built, with the reader's code: each piece's framing and name, and the BLAKE3 hash over their concatenation. A bad cut then reaches the bucket only if the reader's code has the same bug.
- Cutting is unchanged (`discovery-and-upload.md:56-65`); every seq ends a change. Uploads of history are cut at block boundaries as today (`discovery-and-upload.md:92`), with each pieced seq as its pieces.
- Pieces go up in index order, each sealed in memory, so no read transaction stays open across network I/O. Blobs that the entry refers to go first (`discovery-and-upload.md:71-74`), found action by action.
- **`uploaded_key`** (`local-database.md:178`) records every name of the last entry when it is pieced. The own-remote check skips them all and sees a missing one by its name; it fetches any other name ending at `uploaded_seq`, as today (`copies-and-device-identity.md:63`).
- **After a crash**, the own-remote check confirms segments that hold exactly the local entries, and raises the head to the last seq held without a gap, a pieced seq counting once all its pieces are confirmed (`copies-and-device-identity.md:67`, `discovery-and-upload.md:83`). Groups round the head the same way; neither design re-uploads a confirmed object.
- On iOS each object is at most about 4 MiB, as with groups, and each upload must end with the status write (`processes-on-one-device.md:68`).

### 4.6 Receiving

- **Fetching.** Discovery lists and fetches pieces as segments. A reader stores each piece durably in a short transaction, with its name, so that it isn't fetched again (`discovery-and-upload.md:19`). A piece of a seq already in `op` or `deferred` is skipped, as any segment of a held seq.
- **Assembling.** When every index of one entry hash is stored, the reader checks the BLAKE3 hash of their concatenation. Pieces with another entry hash for that seq are another encoding: a trimmed form once trimming exists, or another history. The reader assembles whichever completes first; meeting two is the existing case of two segments holding one seq (`operations.md:153`).
- **Two pieces for one index under one hash** come only from a buggy writer. The reader doesn't search combinations; it reports the seq and waits.
- **Not there yet:** a missing piece, junk after its second fetch, an unknown segment format, a hash that doesn't match. The reader waits and reports it, as for a gap ("1 change of Mac A (seq 1) is incomplete in the remote: piece 3 of 6 is missing"). This follows the rule that invalid segments wait (`object-storage.md:106`) and the owner's direction of 2026-12-05.
- **Needs a key:** as any segment (`encryption.md:90-100`).
- **No identity:** if the assembled bytes fail well-formedness, including the item bound, or keys 0, 1 and 2 don't name the segment's device and seq (`operations.md:37`), it is an invalid segment: not applied, reported. The reader uses another complete encoding of that seq if it has one.
- **Otherwise** today's table classifies the entry (`unknown-and-invalid-operations.md:7-13`). An entry that waits for an upgrade keeps its bytes durably, as decision 6.5 requires. The `group` reason of `deferred` goes.

### 4.7 Local storage

Owner direction of 2026-12-05: how entries are stored is a choice of the schema, not the format. The schema is still shared: `ge` and the engine open one database and use the same tables (`local-database.md:46`). One schema that fits:

- `op` and `deferred` keep one row per entry with its clock columns. `bytes` holds an entry of at most `P`; a larger one's row points to its bytes elsewhere.
- `piece(device, seq, entry_hash, idx, name, bytes)` holds received pieces and the pieces of announced entries. Moving an entry from `deferred` to `op` moves only its row; the pieces stay, so the long apply transaction doesn't copy them.
- `entry_bytes(seq, n, bytes)` holds an own entry that isn't cut yet, as rows of any size up to `P` (header, actions); the cut at upload reads across them.
- `uploaded_key` becomes a list of names.
- `WITHOUT ROWID` stays, every row is at most `P`, and no incremental blob I/O is needed.

### 4.8 Validating and applying

- **The entry layer.** Well-formedness of the outer map and the array header is checked over rows; each item is then read into a buffer of at most `P` and checked and decoded by today's code, which already decodes one item and returns the bytes after it (`cli/src/DAL/SQLite/CBOR.hs:107-109`, the Swift decoder's `position`, `Nodal/GraphKit/Sources/GraphStore/CBOR.swift:219-235`). An item that doesn't end within `P` bytes breaks the bound.
- **Passes.** Validity, unknown kinds and the drift check are known before the long write transaction starts (`writing-and-applying-changes.md:57-59`), so a large entry is checked in a first pass and applied in a second.
- **Long transactions.** An entry larger than `P` is applied in a transaction of its own, under `long-write.lock`, after the free-space check, as a group is today (`writing-and-applying-changes.md:73`, 87-101, 109). So is replaying one. The twelvefold WAL growth is measured (groups-opus, Part 3), and the check is policy.
- Node times, the drift check, the clock step and `deleted node kept` happen once per change, as today.

### 4.9 Compaction, trimming and rotation

- **Merging.** A piece segment holds no operation for compaction. A block that contains a pieced seq is not covered by its segments (`compaction-and-snapshots.md:26`), so it is never merged. Compactors tell pieces by name, so they download none. For each pieced seq at most one block per level stays unmerged: with blocks of 16 (the agent choice `compaction-fan-in`), about 15 extra objects per level for each large change. The Groups paragraph (`compaction-and-snapshots.md:49`) goes.
- **Deleting.** The deletion rule (`compaction-and-snapshots.md:51-66`) speaks of a segment's operations, so it would let a compactor delete a piece segment, which holds none. It needs a clause: a compactor never deletes a piece segment in version 1. "History is complete" (`compaction-and-snapshots.md:7`, permanent) needs "holds" to mean "holds whole, or as a complete verified set of pieces". Both are rewordings of permanent rules (section 8).
- **Trimming, later.** Pieces are cut at fixed offsets, so trimming one early action rewrites every later piece under a new entry hash; under groups it rewrites one part. A trimming program then needs a deletion rule by which a complete, more reduced set (or a whole entry, once it fits) outranks an older set, and a merge of most reduced forms (`operations.md:159`) done action by action.
- **`copy diverged`.** Compaction never compares two encodings of a large entry, so it never reports two histories there (`compaction-and-snapshots.md:28`). Restores and unions do.
- **Rotation.** Compaction never re-seals piece segments, as it doesn't re-seal unmergeable segments under groups. `re-encrypt-after-rotation` would need a way to. A reader without the newer key waits at that seq.

### 4.10 Snapshots, backfill, replay and recovery

- **Snapshots:** catch-up stops before the first change it can't apply (`compaction-and-snapshots.md:206`, without its run sentences). Snapshots cover only fully decoded entries (`compaction-and-snapshots.md:111`).
- **Backfill** stores pieces by name in short transactions, so an interrupted backfill resumes without fetching them again. The note that a batch may hold part of a group (`compaction-and-snapshots.md:261`, `rebuilding-and-recovery.md:48`) becomes the same note for pieces.
- **Replay** applies each entry as a change; only the engine replays (`rebuilding-and-recovery.md:38`). A run at the end of the log can't arise.
- **Restores and unions** compare every seq both sides hold (`rebuilding-and-recovery.md:63`). A pieced seq counts as held by the remote when a complete, verified set is. If the remote lost a piece, its surviving pieces still carry its entry hash: in version 1, with no trimming, a different hash proves two histories, so the restore refuses as under groups. Once trimming exists a different hash may be a trimmed form, and the restore can compare only once the set is complete. A restore that finds one piece damaged in place uploads that piece again under the same name under the same name key, as it does for a damaged segment (`rebuilding-and-recovery.md:65`).
- **Losing a piece** makes its entry incomplete. A device that keeps the full log sees the missing name when it lists its prefix (`copies-and-device-identity.md:61`) and uploads that piece again. A device that doesn't keep the full log sees it only for its last change, through `uploaded_key`, and can't repair it, as under groups for its last part.
- **Heads** that restores, unions and the directory write at "the end of the last whole change" (`rebuilding-and-recovery.md:65-67`, 83, 112; `devices-and-the-directory.md:26`, 69, 73, 77, 82-83) stand at the last seq held without a gap, where a pieced seq is held once all its pieces are. Each of those places keeps that completeness test.
- **A new identity** renumbers entries and rewrites tag references action by action, re-cutting a large entry (`copies-and-device-identity.md:28-33`; `cli/src/DAL/SQLite/Database.hs:770-833` in Haskell). No markers are rewritten. Pieces uploaded under the old id are clutter above its head.
- **Exports** write piece files by the names of section 4.3. An update checks completeness by name and never folds piece files into a larger block. `verify-backup` (`rebuilding-and-recovery.md:144`) counts a pieced seq once all its names are there.

## 5. What disappears and what is added

### 5.1 Rules that disappear or change

- **Changes and groups:** "written as a group" and Groups, Writing a group, Where changes start and end, Forms and unknown parts; Where version vectors and heads stand shrinks to a sentence (`changes-and-groups.md:9-10`, 22-80).
- **Operations:** the definition (`:3`); key 6; the import flag across parts; the operation limit and its scope; well-formedness gains the item bound; "bytes are not identity" names pieces (`operations.md:22`, 53, 56, 66, 110, 125-129, 163).
- **Object storage:** the piece form, its names and checks; "a group's parts may lie in several segments" goes; every segment at most `L` (`object-storage.md:13`, 84-91, 97-102).
- **Identifiers and clocks:** one seq per change, tags over the change; "two operations with one timestamp are parts of one group" goes (`identifiers-and-clocks.md:41-43`, 57, 61-62, 72).
- **Writing and applying changes:** a change is one entry (`:3`); one clock step (`:10`); the gap and wait rules for parts (`:37-38`); encoding at commit, the group check, Finding the end of a change, waiting to judge a run, invalid groups and stray parts, applying parts in seq order, the run at the log end, the group triggers, iOS groups (`writing-and-applying-changes.md:12-13`, 21, 39, 43-51, 57-61, 71, 73, 75, 89-92, 97, 101, 109-110).
- **Unknown and invalid operations:** validity over a group's bytes and the group checks (`:19-21`, 30-34).
- **Data conflicts in use:** "a change written as a group is checked once" (`data-conflicts-in-use.md:90`).
- **Local database:** `grp_first`, `grp_last`; `uploaded_key` as a list; the piece tables; what a transit-only device keeps (`local-database.md:67`, 116, 159, 178, 209).
- **Devices and the directory:** every "end of the last whole change" (`devices-and-the-directory.md:26`, 69, 73, 77, 82-83).
- **Discovery and upload:** skipping held seqs, cuts, the six-segment crash example, `uploaded_key`, uploads of history (`discovery-and-upload.md:19`, 63-65, 79, 83, 92).
- **Copies and device identity:** markers on renumbering; the check at `uploaded_seq`; uploading whole changes again (`copies-and-device-identity.md:30`, 63, 67, 94).
- **Rebuilding and recovery:** a group's transaction in replay; heads; exports and `verify-backup` (`rebuilding-and-recovery.md:18`, 21, 48, 63-67, 83, 112, 132-144).
- **Compaction and snapshots:** History is complete; coverage; the Groups paragraph; the deletion clause; the trimming example; the catch-up's run rule; backfill's group note; the permanent-rules summary (`compaction-and-snapshots.md:7`, 26, 49, 51-66, 101, 206, 261, 274-276).
- **Encryption, blobs, merge semantics, imports, processes:** re-sealing (`encryption.md:195-196`); inline content bounded by `P` (`blobs.md:22`); clamping by the one timestamp (`merge-semantics.md:112`); the import is one entry (`imports-types-and-migration.md:112`); iOS uploads (`processes-on-one-device.md:68`).
- **Implementation plan:** group vectors and tests (`implementation-plan.md:41-53`, 65-75), except the union refusal (`:52`), give way to vectors for a piece segment and its name, entries of `P` and `P + 1` bytes, an item of `P` and `P + 1`, a whole item over `P` and a piece of at most `P` (both invalid), a name that disagrees with its content, an incomplete entry, and a repaired piece. The programs stop cutting seed writes (`implementation-plan.md:13`).

### 5.2 Open questions

- **Disappear (6):** `group-marker`, `group-wrong-last`, `change-timestamps`, `operation-limit-scope`, `replay-run-at-log-end`, `snapshot-run-at-log-end`.
- **Replaced (2):** `groups-design-base` by `change-entries`; `operation-limit` by `action-limit`.
- **Added (3):** `large-entry-cut`, `large-entry-pieces`, `change-size-ceiling`. Net: three fewer.
- **Changed:** `operation-encoding` (the piece form; the item bound in well-formedness); `segment-cap` (now also sets `P`); `segment-target-size` (pieces are exactly `P`); `compaction-permanent-points` and `compaction-design-base` (the deletion clause, unmergeable blocks); `trimmed-is-more-reduced` (merges and deletion of piece sets); `undecodable-operations` (pieced seqs are never merged); `object-names` (piece names); `one-command-one-change` (one entry); `import-flag-key` (key 6 is free); `check-change-when-written` (piece self-check, no group check); `inconsistent-inline-comparison` (closed by the item bound); `op-clock-columns`; `re-encrypt-after-rotation`. `random-or-deterministic-sealing` no longer affects pieces.

### 5.3 Agent choices

- `ios-large-groups` becomes "large changes on iOS", same substance (`choices-made-by-agents.md:52-55`).
- `long-write-lock`: the triggers become "larger than `P`".
- `large-change-confirmation`: replaced by the owner's answer to `change-size-ceiling`.
- **New, `large-change-warning`:** writers print a notice after a change over 64 MiB, which doesn't stop it: "this change is 80 MiB; changes over 512 MiB are refused". It can change at any time, needs one check after commit, and answers the owner's wish for notice (section 8). The 64 MiB is an agent's number.
- `snapshot-shape`: unchanged; a live set-data still fits one part, since a data-version row is 6 to 34 bytes longer than its action (`compaction-and-snapshots.md:169`).

## 6. Comparison with groups

### 6.1 Lasting concepts and exceptions

| | Groups (today's text) | Entries in pieces (B1) |
|---|---|---|
| Boundaries in the log | changes and seqs differ; a change's end is found by a rule | every seq is a change |
| Format | key 6 `[first, last]`; timestamp and flag repeated in each part | a piece form of segment content and its names; the item bound |
| Validity | per operation and per group; invalid groups end early; stray parts | per change |
| Incomplete | a run short of its stated last part, judged with the next operation | an entry missing a piece, seen in the listing |
| Heads, version vectors, cuts | rounded to change ends in about eight places | any seq; the same places count a pieced seq once its pieces are complete |
| Limits | operation 4 MiB (open); segments the limit + 1 KiB | every segment `L`; every item `P` |
| Compaction | blocks holding or straddled by a group don't merge | blocks holding a pieced seq don't merge; piece segments are never deleted |
| A writer bug in the cut | the change applies as nothing; the device goes on | readers wait at that seq for good unless the writer uploads it again |
| Trimming, later | rewrites one part | rewrites the entry from the trimmed action on; a deletion rule for superseded piece sets |
| Exceptions | stray part, invalid group, run at the log end, wrong stated last, waiting on an unknown or keyless next operation | two segment-content forms; form chosen by length; segments that hold no operation; two pieces for one index |
| Local code kept for good | group logic in both programs | an entry layer over rows in both programs |
| Executable model | needed (groups-models/wrong_last.py) | none: no rule reads across entries |

### 6.2 Implementation effort

Neither program has groups yet. Both use a 64 MiB limit, cut only seed writes, give each piece of a cut write its own timestamp and write no marker (`implementation-plan.md:13`; `cli/src/DAL/SQLite/Database.hs:627-699`; `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:822-876`).

- **Haskell (`ge`: writes, validates, exports, renumbers on a new identity; no object storage or replay).** Groups: key 6, encoding at commit, one timestamp, group validation, change ends for exports, `grp_*` columns, markers on renumbering. Entries: stop cutting; change-level tags; the entry layer; rows for large own entries; exports by piece; `takeNewIdentity` action by action.
- **Swift (GraphKit engine).** Groups: all of the above, plus runs on receipt, waits, invalid groups and stray parts, head rounding in the own-remote check, restores, unions, replay, the snapshot builder's run rule, backfill columns. Entries: the entry layer; piece segments in upload, the self-check, discovery, the own-remote check, restores, backfill and replay; assembly and its report; the piece tables.

Not estimated in time. Groups' code is protocol logic spread over many chapters, checked with a model; entries' code is local, testable with vectors, and smaller now that no item is read as a stream.

### 6.3 Runtime cost

Sizes from the drafts, not re-measured:

- The owner's graph as a log after the import was estimated at about 24 MB (oplog-fable, section 2), before dropping `@file-hashes`; its rows add to 430,727 actions, not the 357,000 it states. A reviewer counted the current `pictures` graph read-only and found at least 5,805,234 bytes of actions before labels, types and inline content. The import is over 4 MiB under any estimate.
- A 100,000-use label merge was estimated at about 12.5 MB (mg-fable, line 83). Removing 300,000 edges and adding 300,000 (31.8 MB of actions) left 386 MB of WAL, and the removals took 4.35 s, in Python's sqlite3 on this Mac (groups-opus, Part 3). Nothing was measured in Swift or on iOS.

| | Groups | Entries in pieces |
|---|---|---|
| Largest object | about 4 MiB | about 4 MiB |
| Reader memory | one part as a tree | one item as a tree, at most `P` |
| A 24 MiB change | 6 segments, about 17 s each at 2 Mbit/s | 6 piece segments, the same |
| Compaction | blocks holding or straddled by the change don't merge | blocks holding its seq don't merge |
| Largest change | bounded by disk (WAL) | the same; a writer limit is policy |

## 7. Edge cases that separate the designs

Devices: Mac A keeps the full log; iPhone P does not; Mac B is a second writer. A crash mid-upload, a rotation mid-upload, deferral on iOS and short background windows play out the same under both designs.

1. **A damaged object.** A's import is one change of about 24 MB: seqs 1 to 6 under groups, seq 1 in six pieces. The object holding the third 4 MiB is damaged in place. Both: P gets junk twice, waits and reports it. A's own checks don't reopen confirmed objects; a restore from A opens every overlapping segment and uploads it again under the same name.
2. **A bad action.** B writes one change with an unsorted removal list in its fourth 4 MiB. Groups: parts 40 to 45; the run stops at 43, so 40 to 42 are an invalid group, 43 is invalid, 44 and 45 are stray parts. Entries: change 40 is invalid. Same graph state.
3. **A writer bug in the cut,** past both its own checks. Groups: B writes 40 and 41 marked `[40, 44]`, then ordinary changes at 42 to 44; readers apply 40 and 41 as nothing and go on. Entries: B's pieces of 40 don't hash to the entry hash; readers wait at 40 and report it, and B's later changes wait. Mac B, keeping the full log, uploads 40 again once fixed; iPhone P, after the same bug, has deleted 40 at its announcement and can't, so P's later changes never apply anywhere. A bug that writes depth 17 blocks the same way under both.
4. **A lost piece.** The remote loses piece 3 of A's seq 1. Groups: seq 3 is missing from the listing. Entries: `00…1-00…1-p3-6-…` is missing from the listing. A re-uploads it under either.
5. **A new identity mid-upload.** P is restored from a device backup with a 12 MB change unannounced. Groups: 41 to 43 become 1 to 3, marker `[1, 3]`. Entries: 41 becomes 1, re-encoded action by action and cut again.
6. **Two histories with a partial loss.** A's id has two histories at 96 to 100; 98 is a large change in both, and the remote lost one piece of its 98. Groups compare the surviving parts and refuse. Entries in version 1 compare the entry hash of the surviving pieces, which differs, and refuse. Once trimming exists, entries can compare 98 only when its set is complete.
7. **An unknown format version after a broken run.** Groups only: B's buggy program wrote 47 and 48 marked `[47, 49]`, and 49 is format version 2. P can't tell whether 49 continues the run, and waits at 47 until upgraded.
8. **A large change across a block boundary.** A's 10 MB change at seq 16. Groups: parts 16 to 18; blocks 1 to 16 and 17 to 32 never merge, nor any larger block holding them. Entries: only blocks holding seq 16.
9. **A large entry of an unknown kind.** B, upgraded, writes a 30 MB change with a new action kind. Both: P stores it and waits. Each of its actions is at most `P` under entries, as each part is under groups.
10. **Trimming, later.** A later program trims action 10 of a 24 MB change. Groups: one part is rewritten. Entries: every piece is rewritten under a new hash, and the old ones stay until a deletion rule for superseded sets exists.

## 8. Owner decisions, the owner's stated preference, and what was not checked

**Decisions this touches:**

- **Design atomic groups now** (decision log, Atomic groups, 2026-10-22). The aim, a large change atomic on every device in version 1, is kept. The rule it points to would be rewritten, so the owner confirms that entries replace groups. The rejected alternative, an optional field added later, stays rejected.
- **One long transaction per group** (2026-10-29) holds as one per large change.
- **Inline content of any size** (R5 and review question 2, 2026-11-24, decision log 161-162). The item bound narrows it permanently to `P`. Section 9.4 asks it.
- **History is complete** (`compaction-and-snapshots.md:7`, permanent) and the deletion rule: reworded so that a complete set of pieces holds an entry and piece segments are never deleted. The owner confirms the rewording of a permanent rule.
- **Bytes are not identity** (permanent, 2026-11-24): holds; its wording names pieces.
- **Trimming is stated in the format, off in version 1** (2026-10-30, decision log 166): kept. Its trimmed form is unchanged; trimming a pieced entry costs more (section 4.9).
- **Unknown operations are kept and wait** (6.5), **two histories refuse** (groups question 8), **identity** `(device, seq)` and tags `(device, seq, index)`: kept; the index now counts over the change. **6.2** is about blobs and isn't touched.

**Not an owner decision:** "A change has no size limit" (`changes-and-groups.md:9`) is the specification's text and the agent choice `large-change-confirmation` (`choices-made-by-agents.md:42-48`), whose reason for no hard cap was that it refuses legitimate imports.

**The owner's stated preference (2026-12-05), not a decision.** A practical limit of 512 MiB on one change is acceptable, probably with a warning at a smaller size. They asked why multipart uploads weren't used; under pieces no object exceeds about 4 MiB.

**Not checked:** iOS memory, background windows and transfer rates; the SQLite length limit on iOS (the `ge` figure and the blob I/O error are a reviewer's); provider documentation (nothing in B1 needs an object over 4 MiB); the owner's graph as a log today; the effort of the entry layer in either language (judgment); prefix decoding was read in both decoders, not tested on buffers that end mid-item.

## 9. Draft questions for the owner

Five related questions, in the order they depend on each other. 9.1 to 9.4 replace `groups-design-base`, the group questions and `operation-limit` at the head of "Before the format is frozen". 9.5 can change at any time, but changes the transaction model's text and follows the owner's own preference.

### 9.1 A change is one log entry

*Changing it later:* a new format version.

Does each change get one seq and one timestamp, with tags numbering its actions across the whole change, instead of a group of operations each with its own seq?

*Recommendation:* yes. The import must be one atomic change (`imports-types-and-migration.md:112`), so refusing large changes isn't sound. Entries remove every rule about where a change ends. Tradeoff: a bad cut of a large change is a byte fault, which blocks that device's later changes until it is uploaded again, where groups apply it as nothing; and both programs keep an entry layer over stored rows.

*Example:* iPhone P writes a 24 MB change, and a bug cuts it wrongly past both of P's own checks. Groups apply it as nothing. Entries block P's later changes for good, since P doesn't keep its log to upload it again.

*Options:*

- (a) Entries. Lasting: one boundary per seq; pieces (9.2, 9.3); an entry layer in both programs. Effort: that layer, pieces in upload and discovery. Runtime: one item in memory.
- (b) Groups. Lasting: the marker, its exceptions and a model. Effort: group logic in both programs. Runtime: one part in memory.

*Decisive premise:* both decoders already decode one item from a buffer and return the rest (`cli/src/DAL/SQLite/CBOR.hs:107-109`, `Nodal/GraphKit/Sources/GraphStore/CBOR.swift:219-235`), so with items bounded (9.4) the entry layer is small. Read in the code, not built or tested. If it proves impractical on iOS, 9.2 (b) or groups follow.

### 9.2 How a large entry is cut

*Changing it later:* a new format version.

An entry over about 4 MiB travels in pieces, checked against the entry's BLAKE3 hash before decoding; until all are there it waits, never invalid. Are pieces cut at fixed offsets of the one encoding?

*Recommendation:* (a), as you directed on 2026-12-05. Tradeoff: readers need the entry layer instead of decoding each piece alone.

*Example:* A's 24 MB import. (a): six pieces of 4 MiB, the last shorter, whatever the actions. (b): about six pieces each ending at an action, each a CBOR item of its own.

*Options:*

- (a) Fixed offsets. Lasting: one encoding; pieces carry no meaning. Effort: the entry layer. Runtime: one item in memory; trimming rewrites every later piece.
- (b) At action boundaries, each piece decoding alone. Lasting: two encodings of a large entry, a cut rule in format version 1, a same-operation rule over differently cut lists. Effort: today's decoders per piece. Runtime: trimming rewrites one piece.
- (c) Refuse changes over about 4 MiB. Gives up the import (`imports-types-and-migration.md:112`); not sound.

One object of any size is not offered: unbounded rows fail on `WITHOUT ROWID` tables (`local-database.md:62-69`) and one upload is retried whole.

*Decisive premise:* trimming is off in version 1 (decision log, 2026-10-30), so (b)'s cheaper trimming buys nothing yet. Checked against the log.

### 9.3 Where pieces live

*Changing it later:* a new format version.

Is each piece the content of a segment of its own, named with the seq, the piece's index and the count, or does the entry's segment list piece objects by hash?

*Recommendation:* (a). Tradeoff: blocks holding a pieced seq never merge.

*Example:* A's 24 MB import at seq 1. (a): six segments named `…-p0-6-…` to `…-p5-6-…`. (b): seq 1's segment lists six hashes, and six objects under a new prefix.

*Options:*

- (a) Piece segments. Lasting: a second segment-content form and name; segments that hold no operation, so a clause in the deletion rule; `uploaded_key` a list. Effort: names in listings, compaction and exports. Runtime: about 15 extra objects per compaction level for each large change.
- (b) Piece list and piece objects. Lasting: an object kind and prefix; a reachability rule for unused pieces; piece rules in restores, exports, `verify-backup` and the format check (`discovery-and-upload.md:50`). Effort: those rules. Runtime: blocks merge, but copy lists whose pieces they haven't checked.

*Decisive premise:* large changes are rare, so (a)'s unmerged blocks stay few: at most one per level per pieced seq, with fan-in 16 an agent's choice (`compaction-and-snapshots.md:15`, 29). Checked against the specification; how rare is judged from the drafts' estimates (section 6.3), not measured.

### 9.4 A bound on one action

*Changing it later:* none; a permanent rule of well-formedness.

Must every action, and every other item of an entry, be at most the segment size minus 1 KiB (4 MiB minus 1 KiB today), so that no program ever reads one item as a stream?

*Recommendation:* yes. Tradeoff: it narrows your rule that inline content may be of any size (decision log, R5) to about 4 MiB for good.

*Example:* a set-data with 5 MiB inline is not well formed, and its change is blocked as a damaged segment is. Writers keep content over 1 KiB in blobs, so none writes it.

*Options:*

- (a) `P`, tied to `segment-cap`. Lasting: one number, the piece size. Effort: none beyond the entry layer. Runtime: buffers up to `P`.
- (b) 1 MiB. Lasting: a second number. Effort: the same. Runtime: smaller buffers; inline content to 1 MiB.
- (c) No bound. Lasting: a streaming well-formedness checker in both programs for items of any size, plus streaming comparison and re-encoding. Effort: large. Runtime: bounded memory still, more code.

*Decisive premise:* writers put content over 1 KiB in a blob by convention (decision log 161), so the bound refuses nothing a writer makes. Today inline content is bounded only by the open operation limit, 64 MiB in both programs (`cli/src/DAL/SQLite/Operation.hs:118-119`). Checked in the log and code.

### 9.5 The largest change a writer makes

*Changing it later:* nothing; it is writer policy.

Do version-1 writers refuse a change over 512 MiB?

You said you would accept that. *Recommendation:* yes. Readers enforce nothing, so raising it needs only new programs. Tradeoff: an import of a graph over 512 MiB of actions can't be made (`imports-types-and-migration.md:112`), which is why the agent choice of no limit rejected caps (`choices-made-by-agents.md:42-48`). A warning at 64 MiB comes first, an agent choice (section 5.3).

*Example:* the owner's graph was estimated at about 24 MB as a log (`storage-sync-drafts/oplog-fable.md:34`, not re-measured), so its import is far below. A 512 MiB change would grow the WAL by about 6 GB on every device, by the twelvefold growth measured on this Mac (`storage-sync-drafts/groups-opus.md:180-188`), and take minutes to apply.

*Options:*

- (a) Refuse over 512 MiB. Lasting: one number in the writers. Effort: stop and roll back with a readable error. Runtime: none.
- (b) No limit. Lasting: none. Effort: writers that stream to rows (section 4.4), since both hold a change in memory today. Runtime: every device applies whatever is written; the free-space check is the only bound.

*Decisive premise:* under pieces no object or row grows with a change (section 4.7), so the limit is only about cost on every device. Checked against this design; iOS apply times and the graph's current size are not measured, and a phone that can't apply 512 MiB would argue for a lower limit.

## 10. Review responses

Every finding of the three rounds was checked against its source. Round 3 changed the most: piece names carry index and count (4.3), which settles lost pieces in listings, compaction skipping pieces without downloads, `verify-backup`, exports and independence from `random-or-deterministic-sealing`; `uploaded_key` lists every piece name; the deletion rule and "history is complete" get explicit clauses (4.9, 8); the engine checks its own pieces before uploading; the writer-bug asymmetry is in 1, 6.1, 7.3 and 9.1; heads keep a completeness test in each place that rounds them today; restores refuse on a differing entry hash in version 1; the schema separates received pieces from own rows and moves no bytes on apply; the questions are rewritten, with the cut and the placement asked separately and the warning made an agent choice. Not adopted as stated:

- **Round 3: count a streaming CBOR subsystem as lasting complexity.** Adopted, then reduced: the item bound (4.2) means no item is ever read as a stream, so the lasting code is an entry layer over rows (6.1, 9.1). The bound is a new permanent rule, asked in 9.4.
- **Round 3: an action-limit clause in the trimmed form.** Replaced by the item bound: an over-limit action has no identity, so it is never "the same operation" as its trimmed form. The clause and its question about other format versions go.
- **Round 3: case 4 favoured entries.** Correct; both designs keep the head at 40 and neither re-uploads confirmed objects (4.5). The case is dropped as not separating.
- **Round 3: `ge` replays local graphs.** Correct, it doesn't; `ge sync rebuild` runs the engine (`rebuilding-and-recovery.md:38`, `commands-and-configuration.md:45`). Removed.
- **Round 1: rowid schema with incremental blob I/O; sealing to a temporary file; provider limits, multipart, SigV4.** Moot once rows and objects stay at about 4 MiB.
- **Round 2: per-piece `HEAD`s; a format cap from a piece list's size; keyed names in a piece list.** Moot under B1 with named pieces.
- **Round 2: keep B2.** Its other findings vanish under B1, so the recommendation moved rather than repairing B2.
- Nothing else is rejected.
