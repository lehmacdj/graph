# The hierarchy of changes, operations and actions (2026-12)

This note asks which levels the format needs between a change and an action, and what the seq, the timestamp, the tag, validity and size limits attach to. The fixed point is the transaction model ([Changes and groups: The transaction model](../storage-sync-next/changes-and-groups.md#the-transaction-model)). The specification states the rules; this note only explains options and changes none of them. Paths are relative to `docs/`.

An agent wrote this note, and six rounds of review checked it. This version answers all six (Review responses, at the end). The owner's words of 2026-12-05 are quoted in section 8; everything the note reads into them is marked as the note's own. The questions in section 9 have premises that a second agent has not yet checked against their sources (docs/CLAUDE.md, Asking a question).

## 1. Summary and recommendation

**Recommendation: one log entry per change, carried as byte pieces in one-seq segments when it is large.** A change gets one seq, one timestamp and one validity result. Its tags number its actions across the whole change. An entry too large for a segment is cut at fixed offsets into pieces. Each piece is the content of a segment whose name gives the seq, the piece's index and the number of pieces. Every piece carries the entry's length and the list of BLAKE3 hashes of all its pieces, so a reader checks each piece on its own, before it decodes anything, and the hash of length and list identifies the encoding. A piece that fails its check is an invalid segment; another copy of it repairs the entry. An entry whose pieces are not all there is not there yet, never invalid. Pieces have no seq, timestamp, validity or version vector entry of their own.

What it removes: key 6, valid and invalid groups, stray parts, runs and their stated last seq, waiting to learn whether the next operation continues a run, the `group` reason of `deferred`, and the `grp_*` columns. Six open questions go, two are replaced and three are added, so three fewer in all (section 5).

What it adds:

- **In the format:** a second form of segment content (a piece) with its own names; a limit of 1,024 pieces, about 3.9 GiB, on one entry; a bound of `P` (4 MiB minus 64 KiB) on each top-level item of an entry and each element of a top-level array. Once an entry's identity is read, an item over the bound, or bytes that aren't well formed, make the entry invalid, and it applies as nothing.
- **Rewordings of permanent rules:** "history is complete" counts a complete set of pieces as holding an entry; "bytes are not identity" admits the hashes that pieces carry.
- **In both programs:** an entry layer that reads and writes an entry's outer map and action array over stored rows, and hands each action, at most `P` bytes, to today's tree code. No item larger than `P` is ever checked or decoded as a stream.

**The main tradeoff.** Groups put the boundary of a change into the meaning layer, where every rule that reads the log has to find it, and a wrong marker degrades to "applies as nothing". Pieces put it into the byte layer, where it is a completeness check, and a wrong piece is an invalid segment that waits for a good copy, as a damaged segment does. The cost moves into local code that both programs keep for good (the entry layer), and trimming one action, once a later program trims, rewrites every piece of its entry. In return the hash list lets a restore tell from any one surviving piece whether a partly lost change is its own, which groups can't.

## 2. The levels and what attaches to each

| Level | What it is for | What attaches to it |
|---|---|---|
| segment (object) | transport: one `PUT`, one name, one envelope; batches small changes, or carries one piece | device, a seq range, the piece index and count, content tag, key |
| piece (segment content, large entries only) | bytes of an entry that don't fit a segment | the entry's length, its list of piece hashes, the piece's index; no meaning |
| envelope chunk | sealing; 64 KiB while `chunk-size` is open | nonce, authentication tag |
| **change** (the log entry) | atomicity, order, identity, time, validity, deferral | seq, timestamp, import flag, format version, validity, deferral, the same-operation rule |
| **action** | one effect, and the name of the fact it creates | its index, so its tag; its kind; trimming; the bound `P` |

Under groups, a part is an operation that belongs to a group. Groups add no level of nesting; they add a second kind of boundary inside the log, between seqs. That boundary is what this note removes.

Tags numbered over the whole change are what let pieces be pure transport (the note's reasoning, not the owner's words). Today a tag counts actions within one operation (`identifiers-and-clocks.md:43`), so cutting a change differently would change what a tag names. Under entries, a tag is `(device, seq, index)` with the index over the whole action array, so any cut leaves every tag the same.

## 3. How a large entry travels: the variants

In every variant the entry is one deterministic CBOR map, today's operation map without key 6.

- **A. One object of any size** (the first draft). Rejected. Objects and rows become unbounded. `op` and `deferred` are `WITHOUT ROWID` (`local-database.md:62-69`, 112-119), which rules out incremental blob I/O (a reviewer reproduced the error on SQLite 3.54.0), and SQLite limits a row to 2,147,483,645 bytes on this Mac (measured) and 1,000,000,000 in the `ge` binary (a reviewer). One upload is retried whole, and compaction meets oversized segments for good: groups-opus's reasons against unbounded operations (Part 5).
- **B. Byte pieces at fixed offsets,** the note's reading of the owner's first question (section 8), in two places. **B1**, each piece in a one-seq segment (recommended). **B2**, a list of piece hashes in the entry's segment, and pieces as objects of a new kind. Section 9.3 compares them.
- **C. Pieces at action boundaries, each framed to decode alone** with the index of its first action. Today's tree decoders read each piece. Writers may cut anywhere, as they may cut groups (`changes-and-groups.md:35`), so no cut rule enters the format, but one change then has many encodings, its hash list depends on the cut, and the same-operation rule must compare differently cut lists. Per-piece trimming needs pieces without a shared list (B2); under B1 every piece carries the whole list, so trimming rewrites every piece whatever the cut. Cutting the one encoding at action starts gains nothing for the same reason.
- **D. The entry as a blob.** A blob is one object of up to 4 GiB (`blobs.md:54`), so D has A's problems, and blob collection would have to know which blobs hold entries.
- **E. Keep groups.** Compared in section 6.

Groups-opus's reasons for groups (Part 5) hold under B1: every object stays near 4 MiB, uploads go piece by piece, compaction meets no oversized segment, and writers need only a change-level tag index. Key 6 also gave progress and a space check before applying (groups-combined:11, :154); a listing gives the piece count, so the size within 4 MiB, and any piece gives the length.

## 4. The model (variant B1)

### 4.1 The entry

An entry is today's operation map without key 6 (`operations.md:45-56`): keys 0 to 5, and the import flag at key 7 (or 6, if `import-flag-key` takes the freed number).

- **Seq:** one per change. Version vector entries, heads, `uploaded_seq`, `cut_seq` and cuts fall on change boundaries by construction (`identifiers-and-clocks.md:41`).
- **Timestamp:** one per change, as the text already assumes (`identifiers-and-clocks.md:57`, 61-62, 72).
- **Tag:** `(device, seq, index)`, with the index over the whole action array.
- **Import flag:** per change; "parts need not agree" (`operations.md:66`) goes.
- **Validity:** per change, from its bytes only. An invalid change applies as nothing (`unknown-and-invalid-operations.md:21`, without the group clause).

### 4.2 Sizes and decoding

Let `P = 4 MiB − 64 KiB` (4,128,768 bytes). The 64 KiB leaves room in a 4 MiB segment for a piece's framing and hash list.

- **Segments.** Every segment that holds a whole entry, and every piece segment, is at most 4 MiB, framing included. Merged segments follow `segment-cap` (4 MiB or 16 MiB, `open-questions.md:209-213`); readers accept the larger. "The operation limit plus 1 KiB" and `operation-limit-scope` go (`operations.md:126`, `object-storage.md:91`).
- **Entries.** An entry of at most `P` bytes stands whole in a segment; a longer one is pieced. The form is a function of the length, so retries and both programs agree. A whole entry longer than `P` is invalid and applies as nothing, as an operation over today's limit does (`operations.md:125`); a piece whose stated length is at most `P` is an invalid segment. An entry has at most 1,024 pieces, so at most 4,227,858,432 bytes, about 3.9 GiB **(permanent)**. The number is chosen to stay near the 4 GiB of a blob (`blobs.md:54`); the 4-digit name fields would allow 9,999.
- **Items (permanent).** An entry is a map. Each of its keys, each value that isn't an array, and each element of a value that is an array, is at most `P` bytes encoded, in every format version; the rule names no key, and later versions may put large data only in top-level arrays of such items.
- **Identity first.** Keys 0, 1 and 2 sort before every other key (`operations.md:22`, 31-35). A reader reads the outer map's head and its first three entries; if they aren't keys 0, 1 and 2 of the permanent types, well formed, naming the segment's device and seq, the entry has no identity and its segment is invalid, as today (`operations.md:37`).
- **After identity, one outcome.** Once identity is read, any later failure, an item that hasn't ended after `P` bytes or bytes that aren't well formed, makes the entry invalid, and it applies as nothing, in every format version. Since both failures have the same outcome, readers needn't agree on which comes first, and a decoder that rejects a declared length running past its window gives the same answer as one that fails later. This changes two-phase decoding: today a well-formedness failure anywhere means no identity (`operations.md:20-23`, 37). The row goes above "a format version it doesn't know" in today's table (`unknown-and-invalid-operations.md:7-13`), since both rules bind every version, and it serves "one bad writer can't stop every device forever" (`unknown-and-invalid-operations.md:28`) better than today's.
- **Comparing.** An encoding that is invalid by these rules is the same operation as another only when their bytes are equal, as for encodings the same-operation rule can't read (`operations.md:151`). So an over-limit set-data is never "the same" as its valid trimmed form, whoever supplied either (`compaction-and-snapshots.md:101`).
- **Why this bound.** No program ever checks or decodes an item larger than `P`, so no program needs a streaming CBOR checker. A live set-data at `P` still fits a 4 MiB snapshot part, since a data-version row is 6 to 34 bytes longer than its action (`compaction-and-snapshots.md:143`, 176, 182).
- **Inline content** (key 4, R5, `storage-sync-decisions.md:161-162`) is bounded by `P`. Today it is bounded "in practice by the operation limit" (`operations.md:110`), open and assumed to be 4 MiB (`open-questions.md:12`); against that assumption the bound narrows it by 64 KiB, and against R5's words it fixes "any size" at about 4 MiB for good. Neither program has inline content yet; their 64 MiB limit is the prototype's operation limit (`cli/src/DAL/SQLite/Operation.hs:118-119`, `Nodal/GraphKit/Sources/GraphStore/Operation.swift:199`).
- Removals that don't fit are split as today (`operations.md:128`). A set-data whose replaces list can't fit is refused (`operations.md:129`), at about 100,000 concurrent versions as today.

### 4.3 Piece segments

- **Name.** `<s>-<s>-p<index>-<count>-<tag prefix>.seg`. `<s>` is zero-padded to 20 digits as in segment names (`object-storage.md:22`); `<index>` counts from 0 and `<index>` and `<count>` are zero-padded to 4 digits. The content tag is over the plaintext as for any segment (`object-storage.md:23`, `encryption.md:32`), so `random-or-deterministic-sealing` affects piece names as it affects segment names. Before fetching, a reader skips and reports a piece name whose seqs differ, whose seq is 0 or at least 2^63, whose count is below 2 or above 1,024, or whose index isn't below its count, as for other bad names (`object-storage.md:95`, `identifiers-and-clocks.md:49`). The provider learns that seq `s` was one change of about `count × 4 MiB`; sizes and upload times are already visible (`encryption.md:295-297`).
- **Content.** `[1, graph id, device, s, s, [index, length, [piece hash ...], bytes]]`, where today the last element is always `[op bytes ...]` (`object-storage.md:84-89`). The last element's element 0 is a uint in a piece, a byte string in a segment.
- **Checks** (added to `object-storage.md:97-102`): `count = ⌈length / P⌉` with `2 ≤ count ≤ 1,024`; the list holds `count` hashes, each `bytes(32)`; `index < count`, and both match the name; `bytes` is `P` long, or `length − (count − 1) × P` in the last piece; and the BLAKE3 hash of `bytes` is the list's element `index`. A piece that opens but fails is an invalid segment, fetched once per run (`object-storage.md:106`, 110); one that doesn't open is junk, fetched twice, as any object.
- **The entry hash** is the BLAKE3 hash of `length` as 8 big-endian bytes followed by the list's hashes. It is computed, not stored, and it names one encoding: two pieces with the same entry hash and index have the same bytes and state the same length.
- **"Bytes are not identity"** (`operations.md:163`; `storage-sync-decisions.md:217`, permanent) allows hashes of an operation's bytes only in the segments and snapshots that hold it, "which are rewritten". Pieces carry such hashes, unkeyed, and compaction never rewrites them. The rule needs a clause for pieces, and a later purge must rewrite the piece segments of an entry it purges (9.1).

### 4.4 Writing

In the change's one write transaction (`writing-and-applying-changes.md:7-15`):

1. The writer reads `next_seq` = `s`. Every action's tag is `(device, s, i)` as soon as it is made. The greedy cut with 20 bytes reserved for key 6, and encoding at commit (`changes-and-groups.md:30-35`, `writing-and-applying-changes.md:12`), go.
2. It encodes the change as one entry. The action count in the array's header, and so the header's length, is known only at the end, so a writer that must not hold a large change in memory buffers encoded actions into rows of up to `P`, writes the header and the closing key 7 at commit, and computes the piece hashes over the finished bytes, cutting across rows (section 4.7). Today both programs keep every action in memory until commit (`cli/src/DAL/SQLite/Database.hs:617`, `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:840-841`), which is fine for tens of MB and not for hundreds.
3. It validates the entry with the code readers use (`check-change-when-written`), and refuses one over 1,024 pieces.
4. `next_seq` becomes `s + 1`. The own version vector entry becomes `s` only if it was `s − 1` (`writing-and-applying-changes.md:15`; `GraphStore.swift:872-876`).

A writer announces a long write when its encoded actions pass `P`, instead of when a change starts its second part (`writing-and-applying-changes.md:110`). That is policy.

### 4.5 Uploading

Only the engine cuts and uploads (`processes-on-one-device.md:20`, `discovery-and-upload.md:52-63`).

- It validates every own entry before uploading it (`writing-and-applying-changes.md:21`, without the group check), and checks the pieces it built with the reader's code. A bad piece then reaches the bucket only through a bug between that check and the `PUT`, or a program whose reader code has the same bug.
- Cutting is unchanged (`discovery-and-upload.md:56-65`); every seq ends a change. Uploads of history are cut at block boundaries (`discovery-and-upload.md:92`), with each pieced seq as its pieces.
- Pieces go up in index order, each sealed in memory. Blobs that the entry refers to go first (`discovery-and-upload.md:71-74`), found action by action in batches, with no read transaction open across network I/O (`local-database.md:26`).
- **`uploaded_key`** (`local-database.md:178`) records every name of the last entry when it is pieced. The own-remote check skips them all, sees a missing one by its name, and fetches any other name ending at `uploaded_seq`, as today (`copies-and-device-identity.md:63`).
- **After a crash**, the own-remote check compares each piece above `uploaded_seq` with the local entry: the same list and index means its own upload, a different list a copy (`copies-and-device-identity.md:67-70`). It raises the head to the last seq held without a gap, a pieced seq counting once all its pieces are confirmed. Then, as under groups, the engine uploads the cut again from `uploaded_seq` (`discovery-and-upload.md:83`). Skipping objects that are already confirmed would help both designs on iOS, whose upload windows are short (`processes-on-one-device.md:68`); it is not part of either. Once trimming exists, the check may also meet a trimmed form of its own entry, pieced or whole, which it compares action by action.

### 4.6 Receiving

- **Fetching.** Discovery lists and fetches pieces as segments (`discovery-and-upload.md:11-12`). A reader checks each piece alone (section 4.3) and stores it durably in a short transaction, with its name, so that it isn't fetched again (`discovery-and-upload.md:19`). Pieces are skipped by the same rules as segments: at or below the version vector in discovery, already in `op` in backfill, or already in `deferred`.
- **Assembling.** Pieces with the same entry hash and index are one piece, whatever their names: a retried `PUT` under a random name, or a restore under another name key, adds a copy, not a conflict. When every index of one entry hash is held, the entry is assembled. Each piece was checked against the list, so the bytes are the writer's.
- **Other encodings.** Pieces with another entry hash for that seq are another encoding: a trimmed form once trimming exists, or another history. Meeting two complete encodings is the existing case of two segments holding one seq (`operations.md:153`).
- **Not there yet:** a missing piece, or a piece that is junk or invalid. The reader waits and reports it, as for a gap (`discovery-and-upload.md:34`: "1 change of Mac A (seq 1) is incomplete in the remote: piece 3 of 6 is missing"). A good copy of the piece, under any name, completes the entry; the bad object stays, reported once per run (`object-storage.md:110`). A piece of an unknown segment format is reported as needing an upgrade (`object-storage.md:107`).
- **Needs a key:** as any segment (`encryption.md:90-100`).
- **No identity:** if the assembled entry's identity can't be read (section 4.2), its pieces are invalid segments: not applied, reported, and their names remembered for the run. A restart fetches them again, up to the whole entry, where groups refetch one segment; only a writer bug past the engine's check makes such an entry. The reader uses another complete encoding of that seq if it has one.
- **Otherwise** the entry is classified by section 4.2 and today's table (`unknown-and-invalid-operations.md:7-13`). An entry that waits for an upgrade keeps its bytes durably, as decision 6.5 requires. The `group` reason of `deferred` goes.
- **Why a bad piece can't make its entry invalid.** "One bad writer can't stop every device forever" (`unknown-and-invalid-operations.md:28`) is met for meanings by applying an invalid change as nothing. A piece is not a meaning: readers that fetched different objects for one index would judge the entry differently, so they wait for a good copy instead, as for any damaged segment (the model below shows that every reader then ends with the same entries).

**The model.** `storage-sync-drafts/pieces-model/assembly.py` enumerates every subset of a bucket holding a 3-piece entry, a copy of one piece under another name, a bad piece under the true list, a 2-piece trimmed form and one piece of a self-consistent wrong encoding, and every order of fetching: 256 subsets and 109,601 orders (`pieces-model/output.txt`). Under the rule above, an assembled entry is always its writer's bytes, a complete good set is always assembled, and the result never depends on the order. Under round 4's rule (pieces carrying only the entry hash, and two differing pieces for one index making the reader wait), 16 subsets hold the bad piece and a complete good set that some fetch order never assembles. Removing the per-piece hash check makes the model fail its safety assertion. Its limits: it models B1 only; an 8-byte blake2b stands in for BLAKE3; names are labels, and bounds on names, counts and lengths aren't modelled; the wrong encoding is never complete, so a whole self-consistent wrong set (which assembles, and is then judged by its bytes) isn't covered; uploads, compaction and heads aren't modelled.

### 4.7 Local storage

The owner asked "why does one sqlite row need to hold the entire group? couldn't a group reference several ops in the sqlite row structure?" The note reads this as: how entries are stored is a choice of the schema, not the format. The schema is still shared: `ge` and the engine open one database and use the same tables (`local-database.md:46`). One schema that fits:

- `op` and `deferred` keep one row per entry with its clock columns, plus `entry_length` (every entry), the import flag (which follows the action array in the encoding, `operations.md:45-54`, but is needed before applying action 0), and either `bytes` (an entry of at most `P`; today `NOT NULL`, `local-database.md:65`, 113) or `entry_hash` and `store`, naming where a larger entry's bytes are.
- `entry_rope(device, seq, n, bytes)` holds a large entry written on this device: encoded actions buffered into rows of up to `P`, the header and the closing key 7 written at commit as the first and last rows.
- `received_piece(device, seq, entry_hash, idx, bytes)` holds checked pieces, and `piece_name(name, device, seq, entry_hash)` the names fetched. An assembled entry's row points to its pieces by `entry_hash`; they aren't copied. Own entries downloaded by a rebuild or backfill are stored here too.
- **Lifecycle.** An entry's rope or piece rows go with its `op` or `deferred` row: on a device that doesn't keep the full log, after it is applied or announced (`local-database.md:207-209`). Emptying `deferred` on a snapshot load (`compaction-and-snapshots.md:240`) keeps rows that `op` still uses. Other encodings and incomplete sets of a seq, and its `piece_name` rows, go once the seq is applied, and in `op` too on a device that keeps the full log, so backfill keeps its partial sets (`compaction-and-snapshots.md:257`). Pieces that assemble to an entry with no identity are dropped, and their names kept for the run as invalid segments.
- `uploaded_key` becomes a list of names. Log size (`compaction-and-snapshots.md:214-217`) sums `entry_length`. `WITHOUT ROWID` stays, every row is at most `P`, and no incremental blob I/O is needed.

### 4.8 Validating and applying

- **The entry layer.** Identity is read first (section 4.2). Then each item is decoded by today's code from a window that holds at least `P` bytes from the item's start, copied across row boundaries, about 8 MiB at most. Groups decode a whole 4 MiB part, often 100,000 actions, as one tree, so peak memory is lower under entries. Both decoders already decode one item and return the bytes after it, internally (`item` in `cli/src/DAL/SQLite/CBOR.hs:107-109`, not exported; the private `Decoder` of `Nodal/GraphKit/Sources/GraphStore/CBOR.swift:229`, whose public `decode` rejects trailing bytes). They differ on a declared length that runs past the buffer (Swift rejects it at the head, Haskell decodes until bytes run out), which the single outcome of section 4.2 makes harmless; shared vectors must still cover it. The rest is unbuilt: reaching key 7 after the array, writing the rope, hashing and cutting, comparing two large encodings action by action by the same-operation rule (restores, unions, the own-remote check, backfill) and, once trimming exists, merging them into a most reduced form (`operations.md:159`), re-encoding on a new identity, and scanning blob references.
- **Passes.** Validity, unknown kinds and the drift check are known before the long write transaction starts (`writing-and-applying-changes.md:57-59`), so a large entry is checked in a first pass and applied in a second.
- **Long transactions.** An entry larger than `P` is applied in a transaction of its own, under `long-write.lock`, after the free-space check, as a group is today (`writing-and-applying-changes.md:73`, 87-101, 109). So is replaying one. The twelvefold WAL growth is measured (groups-opus, Part 3), and the check is policy.
- Node times, the drift check, the clock step and `deleted node kept` happen once per change, as today.

### 4.9 Compaction, trimming and rotation

- **Merging.** A piece segment holds no operation for compaction. A block that contains a pieced seq is not covered by its segments (`compaction-and-snapshots.md:26`), so it is never merged. Compactors tell pieces by name and download none. Under groups, a block holding a full part of about 4 MiB plus anything else is over the cap, so it is never merged either, "and neither is any block that contains it" (`compaction-and-snapshots.md:29`; `changes-and-groups.md:33`). Under the assumed 4 MiB cap both designs leave the blocks around a large change unmerged; they differ only if `segment-cap` becomes 16 MiB, where up to three full parts could merge.
- **Deleting.** The deletion rule (`compaction-and-snapshots.md:51-66`) speaks of a segment's operations, so it would let a compactor delete a piece segment, which holds none. It needs a clause: a compactor never deletes a piece segment in version 1. That rule can change without a new format version (`compaction-and-snapshots.md:279-283`), under `compaction-design-base`. "History is complete" (`compaction-and-snapshots.md:7`) is permanent, and needs "holds" to mean "holds whole, or as a complete set of pieces".
- **Trimming, later.** Every piece carries the whole hash list, so trimming one action rewrites every piece under a new entry hash; under groups it rewrites one part. Pieced seqs are never merged, so their trimmed form needs its own upload path rather than compaction's. A trimmed entry that shrinks to `P` or less becomes a whole segment, which compaction may merge, while the old pieces stay. A trimming program then needs a deletion rule by which a complete, more reduced set or whole entry outranks an older set, and a merge of most reduced forms (`operations.md:159`) done action by action.
- **`copy diverged`.** Compaction never compares two encodings of a large entry, so it never reports two histories there (`compaction-and-snapshots.md:28`). Restores and unions do.
- **Rotation.** Compaction never re-seals piece segments. `re-encrypt-after-rotation` would need a way to. A reader without the newer key waits at that seq.

### 4.10 Snapshots, backfill, replay and recovery

- **Snapshots:** catch-up stops before the first change it can't apply (`compaction-and-snapshots.md:206`, without its run sentences). Snapshots cover only fully decoded entries (`compaction-and-snapshots.md:47`, 124).
- **Backfill** stores pieces by name in short transactions, so an interrupted backfill resumes without fetching them again. The note that a batch may hold part of a group (`compaction-and-snapshots.md:261`, `rebuilding-and-recovery.md:48`) becomes the same note for pieces.
- **Replay** applies each entry as a change; only the engine replays (`rebuilding-and-recovery.md:38`). A run at the end of the log can't arise.
- **Restores and unions** compare every seq both sides hold (`rebuilding-and-recovery.md:63`, 109). A pieced seq counts as held by the remote when any of its pieces is. Any one piece carries the list of the remote's whole encoding, so the restore knows whether that encoding is byte for byte its own: equal lists mean equal bytes, even in a lost piece. If the lists differ and the restore can't show the same operation, it refuses, naming the seq. In version 1 no program trims (`compaction-and-snapshots.md:97`), so a different list is always another history or a bug, and the refusal is right; groups compare only the parts that survive and miss a difference in a lost one (`open-questions.md:542-547`). Once trimming exists, the refusal can be wrong only if a trimmed set has itself lost a piece, and restores are program policy, so a trimming program can refine the rule without a new format version. Where the remote's set is complete, the restore compares action by action, so a trimmed form isn't refused. A restore that finds a piece damaged in place uploads that piece again (`rebuilding-and-recovery.md:65`); under the same name key the name is the same.
- **Losing a piece** makes its entry incomplete. A device that keeps the full log sees the missing name when it lists its prefix (`copies-and-device-identity.md:61`) and uploads that piece again. A device that doesn't keep the full log sees it only for its last change, through `uploaded_key`, and can't repair it, as under groups for its last part.
- **Heads** written into statuses at "the end of the last whole change" by restores, unions and devices (`rebuilding-and-recovery.md:65-67`, 83, 112; `devices-and-the-directory.md:26`, 69, 73, 77, 82-83) stand at the last seq held without a gap, where a pieced seq is held once all its pieces are. Each of those places keeps that completeness test.
- **A new identity** renumbers unannounced entries and rewrites tag references action by action (`copies-and-device-identity.md:28-33`; `takeNewIdentity` in `cli/src/DAL/SQLite/Database.hs:774` and `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:405`). A large entry is re-encoded in its rope and gets a new hash; it is cut only at upload. No markers are rewritten. Pieces uploaded under the old id are clutter above its head.
- **Exports** write piece files named `<s>-<s>-p<index>-<count>-<hash prefix>.seg`, the BLAKE3 prefix of the file as for every export file (`rebuilding-and-recovery.md:132-135`), read from the rope or the received pieces, so `ge` must frame and hash pieces too. An export is local plaintext with no segment cap, so it could hold whole entries instead, sparing `ge` the piece code at the cost of a second file form; this note keeps one form. An update writes a seq only if the export holds no complete set for it, opening its piece files to check, so a seq already exported isn't written again because it was since reduced (`rebuilding-and-recovery.md:138`); it never folds piece files into a larger block. `verify-backup` (`rebuilding-and-recovery.md:144`) opens piece files and segments to group them by entry hash, since names alone could mix pieces of two encodings.

## 5. What disappears and what is added

### 5.1 Rules that disappear or change

- **Changes and groups:** "written as a group" and Groups, Writing a group, Where changes start and end, Forms and unknown parts; Where version vectors and heads stand shrinks to a sentence (`changes-and-groups.md:9-10`, 22-80).
- **Operations:** the definition (`:3`); two-phase decoding gains identity first and one outcome after it; key 6; the import flag across parts; the operation limit and its scope, replaced by the item bound; "no other change is refused for its size"; the same-operation rule's clause for invalid encodings; "bytes are not identity" admits pieces (`operations.md:3`, 20-23, 37, 53, 56, 66, 110, 125-131, 151, 163).
- **Object storage:** the piece form, its names, name checks and content checks; "a group's parts may lie in several segments" goes; the size rule (`object-storage.md:13`, 22, 84-102).
- **Identifiers and clocks:** one seq per change, tags over the change; "two operations with one timestamp are parts of one group" goes (`identifiers-and-clocks.md:41-43`, 57, 61-62, 72).
- **Writing and applying changes:** a change is one entry (`:3`); one clock step (`:10`); the gap and wait rules for parts (`:37-38`); encoding at commit, the group check, Finding the end of a change, waiting to judge a run, invalid groups and stray parts, applying parts in seq order, the run at the log end, received parts, the group triggers, "changes have no size limit", iOS groups (`writing-and-applying-changes.md:12-13`, 21, 39, 43-51, 57-61, 71, 73, 75, 89-92, 95, 97, 99, 101, 109-110).
- **Unknown and invalid operations:** the table gains the row of section 4.2; validity over a group's bytes, the group checks, an own group that fails, "with the rest of its change" (`unknown-and-invalid-operations.md:7-13`, 19-21, 30-36, 40).
- **Data conflicts in use:** "a change written as a group is checked once" (`data-conflicts-in-use.md:90`).
- **Local database:** `grp_first`, `grp_last`; `bytes` nullable and the new columns; `uploaded_key` as a list; the rope and piece tables and their lifecycle (`local-database.md:65-67`, 113-116, 159, 178, 207-209).
- **Devices and the directory:** every "end of the last whole change" (`devices-and-the-directory.md:26`, 69, 73, 77, 82-83).
- **Discovery and upload:** listing piece names, skipping, the report of an incomplete entry, cuts, the six-segment crash example, `uploaded_key`, uploads of history with key 6 (`discovery-and-upload.md:11-12`, 19, 34, 63-65, 79, 83, 91-92).
- **Copies and device identity:** markers on renumbering; "groups stay as they are"; the check at and above `uploaded_seq`; uploading whole changes again (`copies-and-device-identity.md:30`, 47, 63, 67-70, 94).
- **Rebuilding and recovery:** a group's transaction in replay; partial loss in restores and unions; heads; exports and `verify-backup` (`rebuilding-and-recovery.md:18`, 21, 48, 63-67, 83, 109, 112, 132-144).
- **Compaction and snapshots:** History is complete; coverage; the Groups paragraph; the deletion clause; the trimming example; `V` at the end of a change; the catch-up's run rule; log size from `op` rows; backfill's group note; the permanent-rules summary (`compaction-and-snapshots.md:7`, 26, 49, 51-66, 101, 111, 206, 214-217, 261, 274-277).
- **Commands:** status shows incomplete pieced entries (`commands-and-configuration.md:125`).
- **Encryption, blobs, merge semantics, imports, processes:** re-sealing (`encryption.md:195-196`); inline content bounded by `P` (`blobs.md:22`); clamping by the one timestamp (`merge-semantics.md:112`); the import is one entry (`imports-types-and-migration.md:112`); iOS uploads (`processes-on-one-device.md:68`).
- **Implementation plan:** group vectors and tests (`implementation-plan.md:41-53`, 65-75), except the union refusal (`:52`), give way to vectors for a piece segment and its name, entries of `P` and `P + 1` bytes and of 1,024 and 1,025 pieces, an item of `P` and `P + 1`, a declared length that runs past the window, ill-formed bytes before and after identity, a piece of at most `P`, a piece whose hash isn't in its list, pieces that disagree on the length, a name that disagrees with its content, duplicate and junk pieces of one index, an incomplete entry, a partly lost entry of another history, and a repaired piece. The programs stop cutting seed writes (`implementation-plan.md:13`).

### 5.2 Open questions

- **Disappear (6):** `group-marker`, `group-wrong-last`, `change-timestamps`, `operation-limit-scope`, `replay-run-at-log-end`, `snapshot-run-at-log-end`.
- **Replaced (2):** `groups-design-base` by `change-entries`; `operation-limit` by `action-limit`.
- **Added (3):** `large-entry-cut`, `large-entry-pieces`, `change-size-ceiling`. Net: three fewer.
- **Changed:** `operation-encoding` (the piece form; identity first and one outcome after it; the item bound, which binds later versions); `invalid-and-unknown` (the new row comes before unknown versions); `segment-cap` (merged segments only, and whether groups' large changes merge); `segment-target-size` (pieces are exactly `P`); `compaction-permanent-points` and `compaction-design-base` (the deletion clause, unmergeable blocks); `trimmed-is-more-reduced` (merges and deletion of piece sets); `undecodable-operations` (pieced seqs are never merged); `object-names` (piece names); `random-or-deterministic-sealing` (piece names too); `divergence-over-lost-range` (a partly lost pieced seq is refused, not lost); `one-command-one-change` (one entry); `import-flag-key` (key 6 is free); `check-change-when-written` (the piece self-check, no group check); `op-clock-columns`; `re-encrypt-after-rotation`. `inconsistent-inline-comparison` is untouched.

### 5.3 Agent choices

- `ios-large-groups` becomes "large changes on iOS", same substance (`choices-made-by-agents.md:52-55`).
- `long-write-lock`: the triggers become "larger than `P`".
- `large-change-confirmation`: replaced by the owner's answer to `change-size-ceiling`.
- **New, `large-change-warning`:** writers print a notice after a change over 64 MiB, which doesn't stop it: "this change is 80 MiB", followed, if the owner sets a writer limit (9.5), by "changes over 512 MiB are refused". It can change at any time, needs one check after commit, and answers the owner's wish for notice (section 8). The 64 MiB is an agent's number.
- `snapshot-shape`: unchanged (section 4.2).

## 6. Comparison with groups

### 6.1 Lasting concepts and exceptions

| | Groups (today's text) | Entries in pieces (B1) |
|---|---|---|
| Boundaries in the log | changes and seqs differ; a change's end is found by a rule | every seq is a change |
| Format | key 6 `[first, last]`; timestamp and flag repeated in each part | a piece form of segment content, its names and hash list; the item bound; 1,024 pieces |
| Decoding | two phases; any ill-formed byte means no identity | identity first; after it, ill-formed bytes or an item over `P` make the entry invalid |
| Validity | per operation and per group; invalid groups end early; stray parts | per change |
| Incomplete | a run short of its stated last part, judged with the next operation | an entry missing a piece, seen in the listing |
| Heads, version vectors, cuts | rounded to change ends in about eight places | any seq; the same places count a pieced seq once its pieces are complete |
| Limits | operation 4 MiB (open); segments the limit + 1 KiB | segments 4 MiB; every item `P` |
| Compaction | blocks around a large change don't merge under a 4 MiB cap | the same, at any cap; piece segments are never deleted |
| A bug in the cut | a wrong marker: the change applies as nothing | a bad piece: an invalid segment that waits for a good copy, as a damaged part waits under groups |
| A partly lost large change of another history | surviving parts are compared; a difference in the lost part is missed | any surviving piece's list shows a difference anywhere; the restore refuses |
| Permanent rules reworded | none | "history is complete", "bytes are not identity" |
| Trimming, later | rewrites one part | rewrites every piece under a new entry hash; a deletion rule for superseded piece sets |
| Exceptions | stray part, invalid group, run at the log end, wrong stated last, waiting on an unknown or keyless next operation | two segment-content forms; form chosen by length; segments that hold no operation |
| Local code kept for good | group logic in both programs | an entry layer over rows in both programs, and two stores of large entries |

Both designs have an executable model of their hardest rule (`groups-models/wrong_last.py`, `pieces-model/assembly.py`); neither model is code kept in the programs.

### 6.2 Implementation effort

Neither program has groups yet. Both use a 64 MiB limit, cut only seed writes, give each piece of a cut write its own timestamp and write no marker (`implementation-plan.md:13`; `cli/src/DAL/SQLite/Database.hs:627-699`; `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:822-876`).

- **Haskell (`ge`: writes, validates, exports, renumbers on a new identity; no object storage or replay).** Groups: key 6, encoding at commit, one timestamp, group validation, change ends for exports, `grp_*` columns, markers on renumbering. Entries: stop cutting; change-level tags; the entry layer; the rope for large own entries; reading received pieces; exports framed and hashed as pieces; `takeNewIdentity` action by action.
- **Swift (GraphKit engine).** Groups: all of the above, plus runs on receipt, waits, invalid groups and stray parts, head rounding in the own-remote check, restores, unions, replay, the snapshot builder's run rule, backfill columns. Entries: the entry layer; piece segments in upload, the self-check, discovery, the own-remote check, restores, backfill and replay; per-piece checks and assembly; the rope and piece tables and their lifecycle.

Not estimated in time. Groups' code is protocol logic spread over many chapters; entries' code is mostly local and testable with vectors, and smaller now that no item is read as a stream.

### 6.3 Runtime cost

Sizes from the drafts and the decision log, not re-measured:

- The owner's graph as a log after the import was estimated at about 24 MB (oplog-fable, section 2), before dropping `@file-hashes`; its rows add to 430,727 actions, not the 357,000 it states. A reviewer counted the current `pictures` graph read-only and found at least 5,805,234 bytes of actions before labels, types and inline content. The import is over 4 MiB under any estimate.
- The largest label a user could merge on the owner's graph has 402 uses, about 50 KB (`storage-sync-decisions.md:74`). A 100,000-use label merge was estimated at about 12.5 MB (mg-fable, line 83). Removing 300,000 edges and adding 300,000 (31.8 MB of actions) left 386 MB of WAL, and the removals took 4.35 s, in Python's sqlite3 on this Mac (groups-opus, Part 3). Nothing was measured in Swift or on iOS.

| | Groups | Entries in pieces |
|---|---|---|
| Largest object | about 4 MiB | about 4 MiB |
| Reader memory | one part as a tree, up to 4 MiB of input | one item as a tree, at most `P`, over a window of about 8 MiB |
| A 24 MB change | 6 segments, about 16 s each at 2 Mbit/s | 6 piece segments, the same, plus a 200-byte list in each |
| Largest change | bounded by disk (WAL) | 1,024 pieces, about 3.9 GiB; a writer limit is policy |

## 7. Edge cases that separate the designs

Devices: Mac A keeps the full log; iPhone P does not; Mac B is a second writer. A crash mid-upload, a rotation mid-upload, deferral on iOS, short background windows and, under a 4 MiB `segment-cap`, compaction around a large change play out the same under both designs.

1. **A damaged object.** A's import is one change of about 24 MB: seqs 1 to 6 under groups, seq 1 in six pieces. The object holding the third 4 MiB is damaged in place. Both: P gets junk twice, waits and reports it. A's own checks don't reopen confirmed objects; a restore from A opens every overlapping segment and uploads it again.
2. **A bad action.** B writes one change with an unsorted removal list in its fourth 4 MiB. Groups: parts 40 to 45; the run stops at 43, so 40 to 42 are an invalid group, 43 is invalid, 44 and 45 are stray parts. Entries: change 40 is invalid. Same graph state.
3. **Ill-formed bytes.** A bug in B's encoder writes a non-shortest integer inside the fourth 4 MiB of change 40. Groups: part 43 has no identity, its segment is invalid, and B's later changes wait. Entries: change 40's identity was read, so it is invalid, applies as nothing, and B's later changes go on.
4. **A bug in the cut,** past the engine's own check. Groups: B writes 40 and 41 marked `[40, 44]`, then ordinary changes at 42 to 44; readers apply 40 and 41 as nothing and go on. Entries: one piece of B's 40 doesn't hash to its list; readers ignore it, wait at 40 and report it. B uploads a good copy once fixed, and readers complete 40. iPhone P, after the same bug, has deleted 40 at its announcement and can't, so P's later changes wait for good, as they would under groups after a corrupt part.
5. **Copies of one piece.** Under random names, or after a restore under a new name key, two objects hold piece 2 of seq 1. Both are checked against the list; they are one piece. Under groups, the same holds for a part's two segments.
6. **A new identity mid-upload.** P is restored from a device backup with a 12 MB change unannounced. Groups: 41 to 43 become 1 to 3, marker `[1, 3]`. Entries: 41 becomes 1, re-encoded action by action, and cut at upload.
7. **Two histories with a partial loss.** A's id has two histories that differ only in the last actions of 98, a 24 MB change, and the remote lost the 4 MiB of its 98 that holds them. Groups compare the surviving parts, find no difference, and upload over the lost one, splicing. Entries read the list from any surviving piece, see that it differs from their own, and refuse. If piece 0 is the one lost, the same holds.
8. **An unknown format version after a broken run.** Groups only: B's buggy program wrote 47 and 48 marked `[47, 49]`, and 49 is format version 2. P can't tell whether 49 continues the run, and waits at 47 until upgraded.
9. **A large entry of an unknown kind.** B, upgraded, writes a 30 MB change with a new action kind. Both: P stores it and waits. Each of its actions is at most `P` under entries, as each part is at most 4 MiB under groups.
10. **A large entry without identity.** A writer bug past the engine's check breaks key 2 of a 400 MB entry. Entries: readers download it whole, find no identity, and download it again after every restart. Groups: only the first part's segment is invalid and refetched.
11. **Trimming, later.** A later program trims action 10 of a 24 MB change. Groups: one part is rewritten. Entries: every piece is rewritten under a new hash and uploaded outside compaction, and the old ones stay until a deletion rule for superseded sets exists. If the trimmed entry fits in `P`, it becomes a whole segment.

## 8. Owner decisions, the owner's directions, and what was not checked

**The owner's words of 2026-12-05,** as relayed by the coordinating agent in reviews/r1-merged.md (a scratch file, not in the repository). Each quotation is followed by what the note reads into it, which is the note's inference, not the owner's:

1. "re envelop chunks: but then it doesn't really matter what we upload? all we need to do is say that groups can't be processed until the whole group has arrived and then it doesn't matter how big the group is and we can force any segment limit size we care about?" The note reads this as bounded pieces of a large change, assembled and verified before decoding, an entry whose pieces don't assemble being not there yet. The owner's words don't choose fixed offsets over action boundaries (9.2), nor one seq per change over groups (9.1).
2. "re sqlite row size limits: why does one sqlite row need to hold the entire group? couldn't a group reference several ops in the sqlite row structure?" The note reads this as: rows are a schema choice, not the format.
3. "re uploading why not multipart file uploads for super large groups? though TBH I'm perfectly happy accepting a practical limit of 512mb, though probably with a warning for a smaller size so that I have some notice that I need to add some work around for larger practical sizes if it comes to pass that I start using large sizes" A stated preference, not a decision; 9.5 asks it. Under pieces no object exceeds about 4 MiB, so multipart isn't needed.

The coordinating agent also relayed that tags per change make byte pieces pure transport. That is the note's reasoning (section 2), not a quotation.

**Decisions this touches:**

- **Design atomic groups now** (`storage-sync-decisions.md:259`, 2026-10-22). The aim, a change larger than one operation atomic on every device, is kept. The rule it points to would be rewritten, so the owner confirms that entries replace groups. The rejected alternative, an optional field added later, stays rejected.
- **One long transaction per group** (2026-10-29) holds as one per large change.
- **Inline content of any size** (R5, `storage-sync-decisions.md:161-162`). The item bound fixes it permanently at `P`, 64 KiB below today's assumed operation limit. Section 9.4 asks it.
- **History is complete** (`compaction-and-snapshots.md:7`, permanent): reworded so that a complete set of pieces holds an entry. The owner confirms it in 9.1.
- **Bytes are not identity** (`storage-sync-decisions.md:217`, permanent, with purging left for later): pieces carry unkeyed hashes of an entry's bytes and are never rewritten, so the rule needs a clause for them, and a later purge must rewrite them. The owner confirms it in 9.1.
- **Trimming is stated in the format, off in version 1** (2026-10-30, `storage-sync-decisions.md:166`): kept. Trimming a pieced entry costs more (section 4.9).
- **Two histories refuse** (groups question 8, `storage-sync-decisions.md:213`): kept, and extended to a partly lost pieced seq (section 4.10).
- **Unknown operations are kept and wait** (6.5): kept, but the item bound constrains what a later format version may write. **Identity** `(device, seq)` and tags `(device, seq, index)`: kept; the index now counts over the change.

**Not an owner decision:** "A change has no size limit" (`changes-and-groups.md:9`) is the specification's text and the agent choice `large-change-confirmation` (`choices-made-by-agents.md:42-48`), whose reason for no hard cap was that it refuses legitimate imports.

**Not checked:** iOS memory, background windows and transfer rates; the SQLite length limit on iOS (the `ge` figure and the blob I/O error are a reviewer's); provider documentation (nothing in B1 needs an object over 4 MiB); the owner's graph as a log today; the size of the entry layer in either language (judgment); the decoders' internal prefix decoding was read, not run on buffers that end mid-item. The model checks assembly only, not uploads, compaction, heads or restores.

## 9. Draft questions for the owner

Five related questions, in the order they depend on each other. 9.1 to 9.4 replace `groups-design-base`, the group questions and `operation-limit` at the head of "Before the format is frozen". 9.5 can change at any time and could be an agent choice; it is asked because it changes the transaction model's text and answers your own preference.

### 9.1 A change is one log entry

*Changing it later:* a new object format (`ops/v2/`).

Does each change get one seq and one timestamp, with tags numbering its actions across the whole change, instead of a group of operations each with its own seq? A large change then travels as pieces (9.2, 9.3), and two permanent rules admit them: "history is complete" counts a complete set of pieces, and "bytes are not identity" allows the hashes pieces carry, so a later purge must rewrite pieces too (`storage-sync-decisions.md:217`).

*Recommendation:* yes. Your decision that large changes are atomic (`storage-sync-decisions.md:259`) and an import over 4 MiB rule out refusing them. Entries remove every rule about where a change ends. Tradeoff: both programs keep an entry layer over stored rows.

*Edge cases that separate the options:*

- A bug in iPhone P's cut: groups apply the change as nothing; under entries P's later changes wait for good, since P can't upload a good piece.
- Ill-formed bytes inside a large change: groups block that device at the part; entries apply the change as nothing.
- Two histories differing only in a lost part: groups splice; entries refuse.
- An unknown format version after a broken run: groups wait; entries have no runs.

*Options:*

- (a) Entries. Lasting: one boundary per seq; pieces; the rewordings; the entry layer (reading and writing over rows, comparing, renumbering and scanning action by action, framing pieces in exports). Runtime: one action in memory; two passes over a large change.
- (b) Groups. Lasting: the marker and its exceptions. Effort: group logic in both programs. Runtime: one part in memory.

*Decisive premise:* a judgment that the entry layer is less lasting complexity than group logic. Both decoders hold an internal one-item decoder (`cli/src/DAL/SQLite/CBOR.hs:107-109`, `Nodal/GraphKit/Sources/GraphStore/CBOR.swift:229`); the rest is unbuilt.

### 9.2 How a large entry is cut

*Changing it later:* a new object format (`ops/v2/`).

A large entry travels in pieces, each checked before decoding; until all are there the entry waits. Are pieces cut at fixed offsets of the one encoding, or at action boundaries with each piece framed to decode alone?

*Recommendation:* (a). Tradeoff: readers need the entry layer instead of decoding each piece by itself.

*Example:* A's 24 MB import. (a): six pieces of 4 MiB minus 64 KiB, whatever the actions; any two copies of the change have the same pieces. (b): about six pieces each ending at an action; two programs may cut differently, so one change has several encodings with different hash lists, and a restore meeting another cut must compare action by action, which it can't do for a lost piece.

*Options:*

- (a) Fixed offsets. Lasting: one encoding; pieces carry no meaning; the entry layer reads across them. Runtime: trimming rewrites every piece.
- (b) Action boundaries. Lasting: many encodings of one change; a same-operation rule over differently cut lists; a list that no longer proves two histories. Effort: today's decoders per piece. Runtime: trimming rewrites every piece too while each piece carries the list (9.3 a), one piece with a piece list (9.3 b).

*Decisive premise:* trimming is off in version 1 (`compaction-and-snapshots.md:97`) and large changes are rare: the largest label you could merge has 402 uses, about 50 KB (`storage-sync-decisions.md:74`), and the import is the one large change known. Future use isn't measured.

### 9.3 Where pieces live

*Changing it later:* a new object format (`ops/v2/`).

Is each piece the content of a segment of its own, named with the seq, its index and the count and carrying the entry's list of piece hashes, or does the entry's segment list piece objects by hash?

*Recommendation:* (a). Tradeoff: at most 1,024 pieces, about 3.9 GiB, per change for good, and trimming rewrites every piece.

*Example:* A's 24 MB import at seq 1. (a): six segments `…-p0000-0006-…` to `…-p0005-0006-…`. (b): seq 1's segment lists six hashes, and six objects under a new prefix.

*Options:*

- (a) Piece segments. Lasting: a second segment-content form and name; the 1,024-piece limit; segments that hold no operation, so a deletion clause now and a rule for superseded sets once trimming exists; compaction never re-seals them after a rotation; `uploaded_key` a list. Effort: names in listings, compaction and exports.
- (b) Piece list and piece objects. Lasting: an object kind and prefix; piece rules in restores, exports, `verify-backup` and the format check (`discovery-and-upload.md:50`); a rule for unused pieces, needed, as (a)'s, only once trimming or purging exists. Gains: no piece limit beyond one list segment, `uploaded_key` one name, blocks merge, and trimming rewrites only the changed pieces and the list.

The model of piece assembly covers (a) only (`pieces-model/output.txt`).

*Decisive premise:* (b)'s gains come with trimming or with changes over 3.9 GiB, neither of which version 1 has (`compaction-and-snapshots.md:97`), while its object kind and piece rules are lasting from the start. Judged, not measured.

### 9.4 A bound on one item

*Changing it later:* a new object format (`ops/v2/`): it is a permanent rule.

Must each top-level item of an entry, and each element of a top-level array (so each action), be at most 4 MiB minus 64 KiB in every format version, an entry that breaks it, or is ill formed after its identity, being invalid?

*Recommendation:* yes. No program then reads one item as a stream, and ill-formed bytes no longer block a device. Tradeoff: your rule that inline content may be of any size (R5, `storage-sync-decisions.md:161-162`) is fixed at about 4 MiB, and later format versions must keep large data in top-level arrays.

*Example:* a set-data with 5 MiB inline makes its change invalid, as an operation over today's limit is (`operations.md:125`). Writers keep content over 1 KiB in blobs.

*Options:*

- (a) 4 MiB minus 64 KiB. Lasting: one number, the piece size. A replaces list fits about 100,000 versions (`operations.md:129`).
- (b) 1 MiB. Lasting: a second number. A replaces list fits about 25,000 versions. Runtime: no saving, since pieces stay at 4 MiB.
- (c) No bound. Lasting: a streaming well-formedness checker in both programs, with streaming comparison and re-encoding. A replaces list is bounded only by the entry. Effort: large.

*Decisive premise:* writers put content over 1 KiB in a blob by convention (`storage-sync-decisions.md:161`), so the bound refuses nothing a writer makes. Today inline content is bounded "in practice by the operation limit" (`operations.md:110`), assumed 4 MiB (`open-questions.md:12`). Neither program has inline content yet.

### 9.5 The largest change a writer makes

*Changing it later:* nothing; it is writer policy.

Do version-1 writers refuse a change over 512 MiB?

You wrote that you are "perfectly happy accepting a practical limit of 512mb, though probably with a warning for a smaller size". *Recommendation:* yes. Readers accept up to 1,024 pieces, about 3.9 GiB, so raising it needs only new programs. Tradeoff: an import of a graph over 512 MiB of actions can't be made (`imports-types-and-migration.md:112`), the reason the agent choice of no limit rejected caps (`choices-made-by-agents.md:42-48`). A warning at 64 MiB comes first, an agent choice.

*Example:* your graph was estimated at about 24 MB as a log (`storage-sync-drafts/oplog-fable.md:34`, not re-measured), so its import is far below. A 512 MiB change would grow the WAL by about 6 GB on every device, by the twelvefold growth measured on this Mac (`storage-sync-drafts/groups-opus.md:180-188`), and take minutes to apply.

*Options:*

- (a) Refuse over 512 MiB. Lasting: one number in the writers. Effort: writers that buffer a change in rows, since both hold it in memory today, and a readable error. Runtime: none.
- (b) Refuse only at 1,024 pieces. Lasting: none beyond 9.3. Effort: the same writers. Runtime: every device applies up to 3.9 GiB; the free-space check is the only bound.

*Decisive premise:* under pieces no object or row grows with a change, so the limit is only about cost on every device. iOS apply times are not measured; a phone that can't apply 512 MiB would argue for less.

## 10. Review responses

Every finding of the six rounds was checked against its source. Round 6 changed:

- **Partial loss (1, 4.10, 6.1, 7.7, 8, 9.1, 9.2).** The reviewers disagreed on whether a partly lost pieced seq must be spliced. The sources settle it: every surviving piece carries the list of the remote's whole encoding (section 4.3), and in version 1 no program trims (`compaction-and-snapshots.md:97`), so a different list is another history or a bug, and the restore refuses, as the owner decided (`storage-sync-decisions.md:213`). That holds when piece 0 is lost too. Restores are policy, so a trimming program can refine the rule. Partial loss is now an advantage of B1, and section 8 no longer asks to narrow the decision.
- **The item rule (4.2, 4.6, 4.8, 9.4).** Identity is read first; after it, an item over the bound and ill-formed bytes have one outcome, an invalid entry. Readers no longer need to agree on which failure comes first, so the decoders' difference on declared lengths past the buffer is harmless; vectors cover it. The change to two-phase decoding is stated (4.2, 5.1, 6.1, 7.3). Invalid encodings compare only by bytes, covering independently supplied copies (the second drafter's difference 2). A whole entry over `P` is now an invalid entry, not an invalid segment.
- **9.2 (b)** puts no cut rule in the format, since writers may cut anywhere; its cost is many encodings of one change. Per-piece trimming needs 9.3 (b).
- **9.4** states the replaces-list ceiling under each option, and that (b) saves no memory.
- **Compaction (4.9, 6.1, 7).** Under the assumed 4 MiB cap groups leave the blocks around a large change unmerged too (`compaction-and-snapshots.md:29`); it is no longer a cost of entries, and the old case 7.8 is dropped.
- **Trimming** rewrites every piece in 6.1 and 7.11.
- **The schema (4.7)** gives every entry row `entry_length`, makes `bytes` nullable with a `store` column, buffers rope rows up to `P` with key 7 in a closing row, and stores own entries downloaded by a rebuild as received pieces; `ge` reads both (6.2). The window is defined by bytes from the item's start, not by rows.
- **Edge cases** added: ill-formed bytes (7.3), a large entry without identity (7.10), trimming to a whole segment (4.9, 7.11).
- **Questions:** `ops/v2/` as the cost of changing 9.1 to 9.3; groups' model is no longer counted as lasting; 9.1 lists what the entry layer does and cites the owner's decision on atomic changes (`storage-sync-decisions.md:259`); 9.3 states B2's gains and that unused pieces need a rule only once trimming or purging exists; references to the note's sections are cut where they restated context.
- **Smaller:** piece names with seq 0 or at least 2^63 are skipped; export updates don't rewrite a reduced seq (`rebuilding-and-recovery.md:138`); the 1,024 limit is explained against the 9,999 the names allow; the warning's text depends on 9.5; "the last element's element 0"; any piece gives the length; the entry hash's length is big-endian; 5.1 gains the listed lines.

Not adopted as stated:

- **Round 6 (Neon): keep groups, or adopt 9.2 (b) with 9.3 (b).** The reviewer's main reasons were the splice over a partly lost seq and blindness when piece 0 is lost, which the list comparison removes, and the ordering of failures in the item rule, which the single outcome removes. The rest (the entry layer, two stores, the rewordings, the 1,024 limit, trimming) are stated as costs in 6.1 and 9.1 to 9.3 for the owner to weigh.
- **Round 5 and the second drafter: ask the two permanent rewordings, or the 1,024-piece limit, as separate questions.** Each follows from pieced entries and the hash list, and can't be answered apart from 9.1 and 9.3: a "no" means groups or B2. They are stated in those questions instead. The 512 MiB question stays in this batch, as 9.5 explains.
- **Round 5: copy assembled pieces into the rope.** The entry row points to its received pieces by entry hash instead, so assembling copies nothing.
- **Round 4: state that a bad set blocks for good.** A good copy repairs it, and the model checks that. A writer without the full log still can't, as after a corrupt part under groups (7.4).
- **Round 3: count a streaming CBOR subsystem as lasting.** Reduced by the item bound; the entry layer is counted as lasting (6.1, 9.1).
- **Rounds 1 and 2:** a rowid schema with incremental blob I/O, temporary sealing files, provider limits and multipart, per-piece `HEAD`s, keyed names in a piece list: moot once rows and objects stay at about 4 MiB. Keeping B2: its other findings vanish under B1.
- Nothing else is rejected.
