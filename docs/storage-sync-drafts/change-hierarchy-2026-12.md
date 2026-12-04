# The hierarchy of changes, operations and actions (2026-12)

This note asks which levels the format needs between a change and an action, and what the seq, the timestamp, the tag, validity and size limits attach to. The fixed point is the transaction model ([Changes and groups: The transaction model](../storage-sync-next/changes-and-groups.md#the-transaction-model)). The specification states the rules; this note only explains options and changes none of them. Paths are relative to `docs/`.

An agent wrote this note, and two rounds of review checked it. This version answers both rounds (Review responses, at the end) and the owner's directions of 2026-12-05, which were relayed in conversation and are not recorded in the repository. The questions in section 9 have premises that a second agent has not yet checked against their sources (docs/CLAUDE.md, Asking a question).

## 1. Summary and recommendation

**Recommendation: one log entry per change, carried as byte pieces in ordinary segments when it is large.** A change gets one seq, one timestamp and one validity result. Its tags number its actions across the whole change. An entry too large for a segment is cut at fixed offsets into pieces of bytes. Each piece is the content of an ordinary segment whose range is the entry's seq, and carries an unkeyed BLAKE3 hash of the whole entry. Pieces have no seq, timestamp, validity or version vector entry of their own. A reader assembles them and checks the hash before it decodes anything. An entry whose pieces are not all there and verified is not there yet, as an unreadable segment is today, and never invalid.

This is variant B1 of section 3. The second round of review moved the recommendation from B2 (a list of piece objects in the segment) to B1: B1 adds no object kind, name or key-dependent plaintext, and restores, exports and checks for lost operations treat pieces as the segments they are.

What it removes: key 6, valid and invalid groups, stray parts, runs and their stated last seq, waiting to learn whether the next operation continues a run, rounding heads and cuts to the end of a change, the `group` reason of `deferred`, and the `grp_*` columns. Six open questions go, two are replaced and two are added, so four fewer in all (section 5).

What it adds: a second form of segment content (a piece), one completeness rule, a limit on one **action** instead of one operation, and a streaming CBOR subsystem in both implementations, so that a large entry can be checked, compared, re-encoded and applied without holding it whole.

**The main tradeoff.** Groups put the boundary of a change into the meaning layer, where every rule that reads the log has to find it. Pieces put it into the byte layer, where it is a completeness check. The cost moves into local code: both programs must read and write deterministic CBOR as a stream over stored rows, where groups decode each 4 MiB part as a tree. A smaller cost stays in the format: like groups, a large entry keeps the compaction blocks that hold its seq from being merged.

The owner has said that a practical limit of 512 MiB on one change is acceptable, with a warning at a smaller size. That is their stated preference, not a decision (section 8). Under pieces no reader or storage limit forces such a cap; it would be writer policy.

## 2. The levels and what attaches to each

| Level | What it is for | What attaches to it |
|---|---|---|
| segment (object) | transport: one `PUT`, one name, one envelope; batches small changes, or carries one piece | device, a seq range, content tag, key |
| piece (segment content, large entries only) | bytes of an entry that don't fit a segment | the entry's seq, its BLAKE3 hash, the piece's index; no meaning |
| envelope chunk | sealing; 64 KiB while `chunk-size` is open (64 KiB or 1 MiB) | nonce, authentication tag |
| **change** (the log entry) | atomicity, order, identity, time, validity, deferral | seq, timestamp, import flag, format version, validity, deferral, the same-operation rule |
| **action** | one effect, and the name of the fact it creates | its index, so its tag; its kind; trimming; the action limit |

Under groups, a part is an operation that belongs to a group. Groups add no level of nesting; they add a second kind of boundary inside the log, between seqs. That boundary is what this note removes.

Owner direction of 2026-12-05: tags numbered over the whole change are what let pieces be pure transport. If tags counted actions within each operation, as under groups (`identifiers-and-clocks.md:43`), cutting a change differently would change what a tag names. Under entries, a tag is `(device, seq, index)` with the index over the change's whole action array, so any cut leaves every tag the same.

## 3. How a large entry travels: the variants

In every variant the entry is one deterministic CBOR map, today's operation map without key 6. Variants differ only in where its bytes live.

**A. One object of any size** (the first draft). Rejected. The object, its `PUT` and its SQLite row become unbounded. `op` and `deferred` are `WITHOUT ROWID` (`local-database.md:62-69`, 112-119), so incremental blob I/O can't open them (a reviewer reproduced the error against SQLite 3.54.0). SQLite limits a whole row: 2,147,483,645 bytes on this Mac's system SQLite (measured), 1,000,000,000 in the `ge` binary (found by a reviewer). One upload is retried whole. Compaction meets oversized segments for good. These are the reasons groups-opus gave for rejecting unbounded operations (groups-opus, Part 5).

**B. Byte pieces.** The entry's bytes are cut at fixed offsets into pieces of `P` bytes, the last shorter, owner direction of 2026-12-05. Two places for them:

- **B1, each piece in a one-seq segment** (recommended). The segment's content is `[1, graph id, device, s, s, [index, length, entry hash, bytes]]`, where `entry hash` is the BLAKE3 hash of the whole entry. Readers find pieces by listing the device's prefix, as they find every segment.
- **B2, a piece list in the segment and pieces as objects of their own.** Where the entry would stand in its segment, the segment holds `[length, [piece hash ...]]`, and the pieces are objects of a new kind fetched by name. The first revision of this note had keyed name tags in that list. Both second-round reviewers showed that this makes segment plaintexts depend on a key, which breaks `ge log export` (keyless, `rebuilding-and-recovery.md:127-139`) and comparisons across name keys, and that it ties the design to `random-or-deterministic-sealing`. The list must therefore hold unkeyed BLAKE3 hashes, with piece names derived from them as blob names are (`encryption.md:33`).

**C. Pieces cut at action boundaries,** so that each piece decodes on its own and the existing tree decoders suffice. Piece 0 would be the entry map with the first run of actions, and each later piece an array of further actions. This keeps the decoders but makes the cut part of the encoding: an entry then has two encodings, the cut rule is specific to format version 1, and the same-operation rule must compare differently cut lists. For an unknown format version the reader can check only bytes anyway. Sound, and the fallback if streaming turns out impractical on iOS.

**D. The entry's bytes as a blob.** A blob is one object of up to 4 GiB (`blobs.md:54`), so D has A's problems, and blob collection would have to know which blobs hold entries.

**E. Keep groups.** Compared in section 6.

**B1 against B2** (B2 with BLAKE3 hashes):

| | B1, pieces in segments | B2, piece list and piece objects |
|---|---|---|
| New permanent things | a second form of segment content | an item form, an object kind, a name prefix, piece names as an exception to "bytes are not identity" |
| Plaintexts | key-independent | key-independent, with BLAKE3 hashes |
| Exports and `verify-backup` | pieces are segment files | piece files need their own names and checks |
| Restores | download and open pieces like segments, so they repair a piece damaged in place | must open pieces too, or they miss such damage |
| Lost pieces | visible in listings, as lost segments are | need `HEAD`s or a listing of `pieces/` |
| Format check | unchanged | must list `pieces/` too (`discovery-and-upload.md:50`) |
| Collecting superseded pieces (once trimming exists) | an extension of compaction's deletion rule | a new reachability rule over all segments |
| Compaction | blocks that hold a pieced seq never merge | merges freely, but copies piece lists whose pieces it hasn't checked |
| Two candidates for one piece | possible only from a buggy writer; the entry hash decides | impossible |

B1's one real loss is compaction: the blocks that hold a pieced seq never merge. Under groups the same blocks never merge, and so do blocks that a group straddles. The cost is bounded: for each level, at most one block per pieced seq stays unmerged, which leaves at most about 15 extra objects per level in that device's prefix (blocks of 16, `compaction-and-snapshots.md:15`, 29). For the import at seq 1 that is a few dozen objects over a graph's life.

**Answers to the reasons groups-opus gave for groups** (Part 5), under B1: every object stays near 4 MiB; uploads resume piece by piece; compaction meets no oversized segment; and writers need a change-level tag index, a small change. Key 6 also gave progress and a space check before applying (groups-combined:11, :154). Every piece states the entry's length, so the first piece fetched gives both.

## 4. The model (variant B1)

### 4.1 The entry

An entry is today's operation map without key 6 (`operations.md:45-56`): keys 0 to 5, and the import flag at key 7 (or key 6, if `import-flag-key` takes the freed number).

- **Seq:** one per change. Version vector entries, heads, `uploaded_seq`, `cut_seq` and cuts fall on change boundaries by construction (`identifiers-and-clocks.md:41`).
- **Timestamp:** one per change, as the text already assumes (`identifiers-and-clocks.md:57`, 61-62, 72).
- **Tag:** `(device, seq, index)`, with the index over the whole action array (`identifiers-and-clocks.md:43`).
- **Import flag:** per change; the sentence that parts need not agree (`operations.md:66`) goes.
- **Validity:** per change, from its bytes only. An invalid change applies as nothing (`unknown-and-invalid-operations.md:21`, without the group clause).

### 4.2 Sizes

Let `P = 4,193,280` bytes (4 MiB minus 1 KiB).

- **Entries.** The format sets no limit on an entry's length beyond the integer range (`identifiers-and-clocks.md:47`). An entry of at most `P` bytes stands whole in a segment, as an operation does today. A longer one is pieced. Which form an entry takes is a function of its length, so retries and both implementations agree. A whole item longer than `P`, or a piece whose `length` is at most `P`, makes its segment invalid.
- **Segments.** Every segment plaintext is at most 4 MiB, framing included **(permanent)**. The reader bound of "the operation limit plus 1 KiB" and `operation-limit-scope` go (`operations.md:126`, `object-storage.md:91`).
- **Actions.** An action is at most `P` bytes encoded **(permanent)**. A version-1 entry with a longer action is invalid. An action of an unknown kind, or with an unknown key, that is longer waits for an upgrade by the order of `invalid-and-unknown` (`unknown-and-invalid-operations.md:11-15`), and the program that knows it then finds it invalid, so devices converge. Finding out means scanning all of that action's keys as a stream.
- **Why `P` and not a smaller limit.** The owner decided that key 4 may carry inline content of any size (decision log, R5, and review question 2, 2026-11-24). Today the operation limit bounds it in practice at about 4 MiB (`operations.md:110`). An action limit of `P` keeps that bound within about 1 KiB. A data-version row of a snapshot is about 36 bytes longer than its action, and a part's framing about 50, so a live set-data at the limit still fits a 4 MiB snapshot part (`compaction-and-snapshots.md:143`, 169, 182). That part cap is the agent choice `snapshot-shape`, not a permanent rule, so the fit is a convenience, not the reason.
- Removals that don't fit are split as today (`operations.md:128`). A set-data whose replaces list can't fit is refused (`operations.md:129`), at about 100,000 concurrent versions as today.
- **The trimmed form exists only within the action limit.** Today the trimmed form of a set-data is the action without key 4 (`operations.md:137`). A set-data over the limit becomes valid when key 4 is removed, so the same-operation rule could call an invalid encoding and a valid one "the same operation", and a restore could splice them. Defining the trimmed form only for actions within the limit closes that. Today's design has the same gap at the operation limit (`compaction-and-snapshots.md:101` names it for trimmers, but nothing guards comparisons of independently supplied copies).

### 4.3 Framing of a piece

- **Content.** A piece segment's content is `[1, graph id, device, s, s, [index, length, entry hash, bytes]]`. Today the last element is always `[op bytes ...]` (`object-storage.md:84-89`); a reader tells the two forms apart by the element's CBOR shape.
- **Checks** (added to `object-storage.md:97-102`): the range is one seq; `P < length < 2^63`; `index < ⌈length / P⌉`; `bytes` is exactly `P` long except in the last piece, where it is the remainder. A piece that fails is an invalid segment.
- **Names.** A piece segment is named like any segment, `<s>-<s>-<tag prefix>.seg`, with its content tag over its plaintext (`object-storage.md:13`, `encryption.md:32`). Plaintexts stay key-independent. Exports name it with the BLAKE3 prefix of its content, as every export file (`rebuilding-and-recovery.md:135`).
- **"Bytes are not identity"** (`operations.md:163`, permanent) allows hashes only in the segments and snapshots that hold an operation. The entry hash is inside a segment, so that sentence covers it as written; it should still name pieces.

### 4.4 Writing

In the change's one write transaction (`writing-and-applying-changes.md:7-15`):

1. The writer reads `next_seq` = `s` inside the transaction. Every action's tag is `(device, s, i)` as soon as it is made. The greedy cut with 20 bytes reserved for key 6, and encoding at commit (`changes-and-groups.md:30-35`, `writing-and-applying-changes.md:12`), go.
2. It encodes the change as one entry. Deterministic CBOR needs the action count in the array's header, which is known only at the end. So a writer that must not hold a large change in memory writes the encoded actions to local rows as it goes, and the header at commit (section 4.7). Today both programs keep every action in memory until commit (`GraphStore.swift:840-841`), which is fine up to tens of MB.
3. It validates the entry with the code readers use (`check-change-when-written`).
4. `next_seq` becomes `s + 1`. The own version vector entry becomes `s` only if it was `s − 1`, as today (`writing-and-applying-changes.md:15`; `GraphStore.swift:872-876`).

A writer announces a long write when its encoded actions pass `P`, instead of "when a change it writes starts its second part" (`writing-and-applying-changes.md:110`). That is policy.

### 4.5 Uploading

- The engine still validates every own entry before uploading it, whatever program wrote it (`writing-and-applying-changes.md:21`, without the group check).
- Cutting is unchanged (`discovery-and-upload.md:56-65`). "A cut always ends at the end of a change" becomes true of every seq.
- A large entry becomes its pieces, uploaded in index order as segments, each sealed in memory at most 4 MiB, so no read transaction stays open across network I/O. Blobs that the entry refers to go first (`discovery-and-upload.md:71-74`), found by scanning its set-data actions as a stream.
- After a crash, the own-remote check confirms segments that hold exactly the local entries and pieces (`copies-and-device-identity.md:61-67`). It raises the head to the last seq that the confirmed segments hold whole, counting a pieced seq only when every piece is confirmed. That is the one place where a byte-level "end of the last whole change" remains, and it is a count of pieces, not a rule over meanings.
- `uploaded_key` names the last segment of a cut, which for a pieced last change is its last piece.
- On iOS, each object is at most about 4 MiB, as with groups, and each upload must end with the status write (`processes-on-one-device.md:68`). A 24 MB entry is six pieces; at 2 Mbit/s that is about 17 s per piece and 96 s in all, the same as six parts.

### 4.6 Receiving

- **Fetching.** Discovery lists and fetches pieces as it does segments. A reader stores each piece durably, in a short transaction of its own, keyed by `(device, seq, entry hash, index)`, with the segment's name, so that discovery doesn't fetch that name again (`discovery-and-upload.md:19`).
- **Assembling.** When every index of one entry hash is stored, the reader checks that the BLAKE3 hash of the concatenated bytes is `entry hash`. The entry is then assembled. Pieces with another entry hash for the same seq are another encoding: a trimmed form, or another history. The reader assembles whichever completes first; meeting two that differ is the existing case of two segments holding one seq (`operations.md:153`).
- **Two candidates for one index under one hash** arise only from a buggy writer. The hash check picks the combination that matches; a reader that can't find one reports it.
- **Not there yet:** a piece that is missing, junk after its second fetch, or of an unknown segment format; a hash that doesn't match. The reader waits and reports it, as for a gap ("1 change of Mac A (seq 1) is incomplete in the remote: piece 3 of 6 is missing"). This follows the rule for invalid segments, which wait rather than apply as nothing (`object-storage.md:106`), and the owner's direction of 2026-12-05.
- **Needs a key:** a piece sealed with a key the reader lacks is passed over and reported as `key needed`, as any segment (`encryption.md:90-100`).
- **No identity:** if the assembled bytes fail deterministic CBOR, or keys 0, 1 and 2 can't be read or don't name the segment's device and seq (`operations.md:37`), the entry is treated as an invalid segment: not applied, reported. The reader uses another complete encoding of that seq if it has one.
- **Unknown, invalid, valid:** otherwise the entry is classified by today's table (`unknown-and-invalid-operations.md:7-13`). An entry that waits for an upgrade keeps its bytes durably, as decision 6.5 requires.
- The reasons of `deferred` lose `group`.

### 4.7 Local storage

Owner direction of 2026-12-05: one row need not hold a whole entry; how entries are stored is a choice of the schema, not the format. One option:

- `op` and `deferred` keep one row per entry with its clock columns. `bytes` holds an entry of at most `P`; a larger entry's bytes are rows of a piece table keyed `(device, seq, entry hash, index)`. `op-clock-columns` then concerns only the entry row.
- Received pieces are stored in the piece table as they arrive; assembling adds the entry row. Moving an assembled entry from `deferred` to `op` copies rows inside the apply transaction, one row at a time.
- An own large entry may be stored as any rope of rows (header, actions, trailer), cut into pieces only at upload.
- `WITHOUT ROWID` stays, every row is at most `P`, and no incremental blob I/O is needed.

### 4.8 Validating and applying

- **The streaming check.** Phase 1 (`operations.md:22`) runs over the rows without holding the entry: definite lengths, shortest forms, UTF-8, depth, no trailing bytes, and map keys sorted and unique, including long keys that are not integers, compared with two cursors. Values under unknown keys, of any size, are checked and skipped. Neither decoder can do this today: `cli/src/DAL/SQLite/CBOR.hs:99-109` and `Nodal/GraphKit/Sources/GraphStore/CBOR.swift:219-235` build a whole tree from bytes in memory.
- **Actions.** For a version-1 entry, each action within the limit is read into a buffer of at most `P` and decoded as a tree by the existing code. A longer action is classified by scanning, never built.
- **Passes.** Validity must be known before the transaction commits. An implementation may validate first and apply second, or apply as it validates and roll back an invalid entry.
- **Long transactions.** An entry larger than `P` is applied in a transaction of its own, under `long-write.lock`, after the free-space check, as a group is today (`writing-and-applying-changes.md:73`, 87-101, 109). So is replaying one. The twelvefold WAL growth is a measured workload (groups-opus, Part 3, Measured apply rates), and the check is policy.
- Node times, the drift check and the clock step happen once per change, as today. `deleted node kept` runs once per change.

### 4.9 Compaction, trimming and rotation

- **Merging.** A piece holds no operation for compaction. A block that contains a pieced seq is not covered by its segments (`compaction-and-snapshots.md:27`), so it is never merged, and piece segments are never inputs. A compactor can tell a piece only by opening it, which costs at most 4 MiB. The Groups paragraph (`compaction-and-snapshots.md:49`) goes.
- **`copy diverged`.** Since blocks with pieced seqs are never merged, compaction never compares two encodings of a large entry, so it never reports two histories there (`compaction-and-snapshots.md:28`). Restores and unions still refuse at them.
- **Deleting.** Nothing deletes a piece segment in version 1. Trimming is off. A later program that trims a large entry writes a new set of pieces under a new entry hash, and needs a deletion rule by which a complete, more reduced set outranks an older one, extending compaction's rule (`compaction-and-snapshots.md:51-66`).
- **Trimming cost.** Pieces are cut at fixed offsets, so trimming one early action shifts every later byte and rewrites every later piece: up to the whole entry. Under groups, trimming rewrites one part. Trimming is rare and batched, so this costs upload volume, not rules.
- **Most reduced forms** (`operations.md:159`) of two large encodings trimmed at different indexes need a streaming merge of their action arrays. Only a trimming program needs it.
- **Rotation.** Compaction never re-seals piece segments, so they stay under the key that sealed them, as unmergeable segments do under groups. `re-encrypt-after-rotation` would need a way to re-seal them. Pieces of one entry uploaded across a rotation may be under two keys; a reader without the new key waits at that seq, as for any segment.

### 4.10 Snapshots, backfill, replay and recovery

- **Snapshots:** catch-up stops before the first change it can't apply (`compaction-and-snapshots.md:206`, without its sentences about runs and missing parts). `V` may be any seq. Snapshots cover only fully decoded entries (`compaction-and-snapshots.md:111`), as today.
- **Backfill** stores pieces and entries in short transactions. The note that a batch may hold part of a group (`compaction-and-snapshots.md:261`, `rebuilding-and-recovery.md:48`) goes.
- **Replay** applies each entry as a change. A run at the end of the log (`rebuilding-and-recovery.md:21`) can't arise.
- **Restores** compare every seq both sides hold and download every overlapping remote segment, pieces included (`rebuilding-and-recovery.md:63`). A pieced seq counts as held by the remote only when a complete, verified set of pieces is. So a restore that finds a piece damaged in place uploads that entry's pieces again under the same names, replacing the junk, as it does for a damaged segment today (`rebuilding-and-recovery.md:65`).
- **Unions** compare the same way. Equal pieces under one name key have equal names, so comparing names first saves downloads, for pieces as for groups' parts (groups-questions-2026-12, section C).
- **Losing a piece** makes its entry incomplete, as losing a part's segment does under groups. A device that keeps the full log finds it by listing its prefix (`copies-and-device-identity.md:61`) and uploads it again. A device without the full log checks only its last segment, so it notices only the loss of its last piece, as under groups it notices only its last part.
- **Damage in place** is not repaired by a device's own checks, which confirm segments by name without opening them, under either design. A restore repairs it.
- **Heads that restores and unions write:** "the end of the last whole change" (`rebuilding-and-recovery.md:65-67`, 83, 112; `devices-and-the-directory.md:69`, 73, 77, 82-83) becomes "the last seq held without a gap", where a pieced seq is held only when its pieces are complete.
- **The lost range** that no comparison sees (`divergence-over-lost-range`) is the same under both designs.
- **A new identity** renumbers entries and rewrites tag references (`copies-and-device-identity.md:28-33`), re-encoding a large entry as a stream, in both implementations (`cli/src/DAL/SQLite/Database.hs:770-833` renumbers in Haskell). No markers are rewritten.
- **Exports** (`rebuilding-and-recovery.md:127-140`) write piece segments as segment files. `verify-backup` (`rebuilding-and-recovery.md:144`) counts a pieced seq only when its pieces are complete.

### 4.11 What the provider learns

Today key 6 is encrypted, and a run of similar uploads suggests a large change. Under B1, a run of one-seq segments with the same seq in their names shows that one change of about `n × 4 MiB` was uploaded then. This is a small loss; sizes and upload times are already visible (`encryption.md:295-297`).

## 5. What disappears and what is added

### 5.1 Rules that disappear or change

- **Changes and groups:** Groups; Writing a group; Where changes start and end, with the example; Forms and unknown parts. Where version vectors and heads stand shrinks to one sentence (`changes-and-groups.md:22-80`).
- **Operations:** key 6 and its validity; the import flag across parts; the operation limit and its scope, replaced by the action limit; the trimmed form gains the limit; "bytes are not identity" names pieces (`operations.md:53`, 56, 66, 110, 125-129, 137, 163).
- **Object storage:** the segment's content gains the piece form and its checks; "a group's parts may lie in several segments" goes; the size rule becomes 4 MiB for every segment (`object-storage.md:84-91`, 97-102). Content-named objects (`object-storage.md:31`) and the invalid-segment outcome (`object-storage.md:106`) are unchanged.
- **Identifiers and clocks:** a change is one entry; one seq per change; tags over the change; "two operations of one device with one timestamp are parts of one group" goes (`identifiers-and-clocks.md:41-43`, 57, 61-62, 72).
- **Encryption:** no new kind or name; rotation and re-sealing as in section 4.9 (`encryption.md:195-196`).
- **Writing and applying changes:** encoding parts at commit; the group check before uploading (the check itself stays); the `group` reason; Finding the end of a change; waiting to judge a run; the replay of a run at the log end; triggers that say "is a group" become "is larger than `P`" (`writing-and-applying-changes.md:12-13`, 21, 39, 43-51, 73, 89-92, 97, 109-110).
- **Unknown and invalid operations:** validity over a group's bytes and the group checks (`unknown-and-invalid-operations.md:19-21`, 30-34).
- **Local database:** `grp_first`, `grp_last` and their paragraph (`local-database.md:67`, 116, 159); a piece table, if chosen.
- **Devices and the directory:** "a head never splits a change" holds by construction; every "end of the last whole change" (`devices-and-the-directory.md:26`, 69, 73, 77, 82-83).
- **Discovery and upload:** cuts, the crash example of a six-segment group, the own-remote check's head (`discovery-and-upload.md:63`, 83).
- **Blobs:** inline content is bounded by the action limit (`blobs.md:22`).
- **Merge semantics:** clamping goes by the change's one timestamp (`merge-semantics.md:112`).
- **Imports, types and migration:** the import is one entry, in pieces (`imports-types-and-migration.md:112`).
- **Compaction and snapshots:** the Groups paragraph; pieced seqs in the block conditions; the trimming example that cites the operation limit; the catch-up's run rule; backfill's group note; the permanent-rules summary (`compaction-and-snapshots.md:27`, 49, 101, 206, 261, 274-276).
- **Copies, Rebuilding and recovery:** section 4.10.
- **Implementation plan:** the group vectors and tests (`implementation-plan.md:41-53`, 65-75) except the union refusal (`:52`), replaced by vectors for a piece segment, an entry of `P` and `P + 1` bytes, an action at the limit and one byte over, a whole item over `P` and a piece of at most `P` (both invalid), an incomplete entry, a piece damaged in place and its repair by a restore, and streaming checks of long unknown values and long map keys. The note on code that differs (`implementation-plan.md:13`): the programs stop cutting seed writes instead of starting to mark them.

### 5.2 Open questions

- **Disappear (6):** `group-marker`, `group-wrong-last`, `change-timestamps`, `operation-limit-scope`, `replay-run-at-log-end`, `snapshot-run-at-log-end`.
- **Replaced (2):** `groups-design-base` by `change-entries`, `operation-limit` by `action-limit`.
- **Added (2):** `large-entry-pieces`, `change-size-ceiling`. Net: four fewer.
- **Changed:**
  - `operation-encoding` (`open-questions.md:259`): the segment content gains the piece form.
  - `segment-cap`, `compaction-permanent-points`: every segment at most 4 MiB.
  - `import-flag-key`: key 6 is free.
  - `check-change-when-written`: no group check.
  - `invalid-and-unknown`: the action limit relies on its assumed answer for long unknown actions.
  - `inconsistent-inline-comparison`: the trimmed form gains the action-limit condition.
  - `op-clock-columns`: only entry rows carry clock columns.
  - `re-encrypt-after-rotation`: piece segments are never re-sealed by compaction.
  - `random-or-deterministic-sealing`: unaffected under B1, since pieces are named like segments. Under B2, random names would break nothing either, because the list holds BLAKE3 hashes.
  - `chunk-size`: unchanged.

### 5.3 Agent choices

- `ios-large-groups` becomes "large changes on iOS", same substance.
- `long-write-lock`: the triggers become "larger than `P`".
- `large-change-confirmation`: replaced by the owner's answer to `change-size-ceiling`.
- `snapshot-shape`: unchanged; the action limit keeps a live set-data within one part.

## 6. Comparison with groups

### 6.1 Lasting concepts and exceptions

| | Groups (today's text) | Entries in pieces (B1) |
|---|---|---|
| Boundaries in the log | changes and seqs differ; a change's end is found by a rule | every seq is a change |
| Format | key 6 `[first, last]`; one timestamp and flag repeated in each part | a piece form of segment content |
| Validity | per operation and per group; invalid groups end early; stray parts | per change |
| Incomplete | a run short of its stated last part, judged with the next operation | an entry missing a piece: not there yet |
| Heads, version vectors, cuts, snapshots | rounded to change ends in about eight places | any seq; a pieced seq counts once its pieces are complete |
| Limits | operation 4 MiB; segments the limit + 1 KiB; scope question | action `P`; every segment 4 MiB |
| Local state | `grp_*` columns; `deferred` reason `group` | a piece table (a local choice) |
| Compaction | blocks holding or straddled by a group don't merge | blocks holding a pieced seq don't merge |
| Trimming, later | rewrites one part | rewrites the entry from the trimmed action on; needs a rule for superseded pieces |
| Exceptions | stray part, invalid group, run at the log end, wrong stated last, waiting on an unknown or keyless next operation | two candidates for one piece (buggy writer only) |
| Executable model | needed (groups-models/wrong_last.py) | none: no rule reads across entries |

### 6.2 Implementation effort

Neither implementation has groups yet. Both use a 64 MiB limit (`cli/src/DAL/SQLite/Operation.hs:118-119`, `Nodal/GraphKit/Sources/GraphStore/Operation.swift:199`), cut only seed writes, give each piece of a cut write its own timestamp, and write no marker (`implementation-plan.md:13`; `cli/src/DAL/SQLite/Database.hs:627-699`; `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:822-876`).

Entries need a **streaming CBOR subsystem** in both languages, over rows: the phase-1 check; reading actions into bounded buffers; writing an entry as a rope; re-encoding on a new identity; the same-operation comparison of two large encodings; scanning blob references; cutting `P`-byte pieces; and, once trimming exists, merging most reduced forms. Both decoders build whole trees from strict bytes today, so this is new code, not a wrapper.

- **Haskell (`ge`: writes, validates, exports, replays local graphs, renumbers on a new identity; no object storage, `cli/src/DAL/SQLite/Sync.hs:1-10`).**
  - Groups: key 6, encoding at commit, one timestamp, group validation, change ends for replays and exports, `grp_*` columns, markers on renumbering.
  - Entries: stop cutting; change-level tags; the streaming subsystem; writing, exporting and replaying entries as rows; streaming re-encoding in `takeNewIdentity`.
- **Swift (GraphKit engine).**
  - Groups: all of the above, plus runs on receipt, waits, invalid groups and stray parts, head rounding in the own-remote check, restores and unions, the snapshot builder's run rule, backfill columns.
  - Entries: the streaming subsystem; piece segments in upload, discovery, the own-remote check, restores and backfill; assembly and its report; the piece table; the size triggers.

The effort is of the same order and not estimated in time. Groups' code is protocol logic spread over many chapters, which needed an executable model to check. Entries' code is local and mechanical, and testable with vectors.

### 6.3 Runtime cost

Sizes from the drafts, not re-measured by me:

- The owner's graph as a log after the import was estimated at about 24 MB (oplog-fable, section 2). Its rows add to 430,727 actions, not the 357,000 it states, and it predates dropping `@file-hashes` (groups-v2 Part 8 item 13).
- A reviewer counted the current `pictures` graph read-only (31,040 node files, 25,846 data files, 183,468 distinct outgoing triples) and found at least 5,805,234 bytes of actions before labels, types and inline content. I didn't re-run it. The import is over 4 MiB under any estimate.
- A 100,000-use label merge was estimated at about 12.5 MB (mg-fable, line 83). Deleting 300,000 edges took 4.35 s in Python's sqlite3 on this Mac on a synthetic graph of 1.2 million edges, with 386 MB of WAL afterwards (groups-opus, Part 3, Measured apply rates). Nothing was measured in Swift or on iOS.

| | Groups | Entries in pieces |
|---|---|---|
| Largest object | about 4 MiB | about 4 MiB |
| Reader memory | one part as a tree, up to 4 MiB | one action as a tree, up to `P`, plus buffers |
| Transactions | one per change (decided); parts stored in short ones | the same; pieces stored in short ones |
| A 24 MB change | 6 segments | 6 piece segments |
| Upload | per part, resumable | per piece, resumable |
| Compaction | blocks holding or straddled by the change don't merge | blocks holding its seq don't merge |
| Largest change | bounded by disk (WAL) | the same; the owner's 512 MiB preference is policy |

## 7. Edge cases that separate the designs

Devices: Mac A keeps the full log; iPhone P does not; Mac B is a second writer. Each case keeps the same user edits on both sides.

1. **A damaged object.** A's import is one change of about 24 MB: seqs 1 to 6 under groups, seq 1 in six pieces under entries. The object holding the third 4 MiB is damaged in place. Both: junk twice, then P waits and reports it, keeping the other five. A's own checks don't reopen confirmed objects, under either design. A restore from A opens every overlapping segment, finds the junk, and uploads it again under the same name.
2. **A bad action.** B writes one change with an unsorted removal list in its fourth 4 MiB. Groups: parts 40 to 45 marked `[40, 45]`; the run stops at 43, so 40 to 42 are an invalid group, 43 is invalid, 44 and 45 are stray parts, and six seqs count as invalid. Entries: change 40 is invalid. Same graph state.
3. **A buggy cut.** In both designs this reaches the bucket only if the engine's check before uploading has the same bug. Groups: B writes 40 and 41 with `[40, 44]`, then ordinary changes at 42 to 44; readers apply 40 and 41 as nothing and go on. Entries: B's pieces of 40 have lengths that don't match, or a hash that doesn't; readers wait at 40, report it, and B's later changes wait until a correct upload. Groups degrade a meaning fault to "applies as nothing"; entries treat a byte fault as invalid segments are treated today (`object-storage.md:106`).
4. **Partial upload, then a crash.** P's change is 12 MB. Groups: 41 to 43 in three segments; P crashes after the first; the own-remote check keeps the head at 40 by the rounding rule and uploads 41 to 43 again. Entries: P uploaded pieces 0 and 1 of 41; the check finds them, keeps the head at 40 because 41 is incomplete, uploads piece 2, then the status.
5. **A new identity mid-upload.** P is restored from a device backup with that 12 MB change unannounced. Groups: 41 to 43 become 1 to 3 under the new id, with marker `[1, 3]`. Entries: 41 becomes 1, re-encoded as a stream, with new pieces. Pieces the original uploaded under the old id are clutter above the old head, as segments are.
6. **Two histories with a partial loss.** A's id has two histories at 96 to 100; 98 is a large change in both. A restore from the copy refuses at the first seq that differs, under both designs, after comparing names first where they match. If the remote lost one 4 MiB piece of its 98, groups can still compare the surviving parts and may prove a difference there; entries can't compare 98 at all until the piece is back, and the restore uploads its own pieces of 98 only where the remote holds no complete set. That case is the lost-range case of `divergence-over-lost-range`.
7. **An unknown format version after a broken run.** Groups only: B's buggy program wrote 47 and 48 marked `[47, 49]`, and 49 is in format version 2. P can't tell whether 49 continues the run and waits at 47 until it is upgraded. Entries have no runs.
8. **A rotation in the middle of a change's upload.** Groups: parts 58 and 59 under the old key, 60 under the new; P without the new key holds 58 and 59 and waits. Entries: pieces 0 and 1 of 58 under the old key, piece 2 under the new; P holds two pieces and waits. Same.
9. **A large change across a block boundary.** A's change of 10 MB at seq 16. Groups: parts 16 to 18; blocks 1 to 16 and 17 to 32 never merge, nor any block holding them. Entries: only the blocks holding seq 16.
10. **Restore after a lost range.** The remote lost A's segments for 30 to 35 while A's head is 40; 33 is a large change. Groups: a restore uploads 30 to 35 and rounds every head to a change end. Entries: a restore uploads 30 to 35, with 33 as pieces.
11. **A large change deferred on iOS.** B's 40 MB change at 70 is two minutes ahead of P's clock. Both: P stores ten parts or pieces in short transactions and applies the change when its time comes.
12. **A large upload from iOS in a short background window.** Both upload objects of about 4 MiB, each resumable, and announce only after the last, with the status write in the same window or a later one.
13. **A large entry of an unknown kind.** B, upgraded, writes a 30 MB change with a new action kind. Both: P stores the bytes and waits. Entries read its identity and check its well-formedness with the streaming check; groups check each 4 MiB part as a tree.
14. **Trimming, later.** A later program trims the inline content of action 10 of a 24 MB change. Groups: one part is rewritten. Entries: every piece is rewritten under a new entry hash, and the old pieces stay until a deletion rule for superseded pieces exists.

## 8. Owner decisions, the owner's stated preference, and what was not checked

**Decisions this touches:**

- **Design atomic groups now** (decision log, Atomic groups, 2026-10-22). The aim, a large change atomic on every device in version 1, is kept. The rule it points to would be rewritten, so the owner confirms that entries replace groups as the way to meet it. The rejected alternative, an optional field added later, stays rejected.
- **One long transaction per group** (2026-10-29) holds as one long transaction per large change.
- **Inline content of any size** (R5 and review question 2, 2026-11-24). The action limit of `P` keeps today's practical bound within about 1 KiB. A smaller action limit would narrow it.
- **Nothing authenticates an operation by a hash of its bytes, except the segments and snapshots that hold it** (permanent, 2026-11-24, decision log, The operation log as the definitive copy). The entry hash lives in a segment, so the rule holds; its wording should name pieces.
- **History is complete** (Foundations; `compaction-and-snapshots.md:7`, permanent). Under B1 pieces are segments, so the rule covers them as written, read with "holds" meaning a complete set.
- **Unknown operations are kept and wait** (6.5): kept; a waiting entry's bytes are durable.
- **Two histories refuse** (groups question 8): kept.
- **Identity** `(device, seq)` and tags `(device, seq, index)` (Foundations): kept in words; the index now counts over the change.
- **6.2** is about blobs and isn't touched.

**Not an owner decision:** "A change has no size limit" (`changes-and-groups.md:9`) is the specification's text and the agent choice `large-change-confirmation` (`choices-made-by-agents.md:42-48`), whose reason for rejecting a hard cap was that it refuses legitimate imports. The transaction model as a whole is the fixed point of this note.

**The owner's stated preference (2026-12-05), not a decision.** The owner is happy to accept a practical limit of 512 MiB on one change, probably with a warning at a smaller size, so that they get notice before they need a way around it. They asked why multipart uploads weren't used for very large changes; under pieces no object exceeds 4 MiB. The warning size isn't set.

**Not checked:**

- iOS memory limits, background windows and transfer rates on a phone.
- The SQLite length limit on iOS; the `ge` figure and the blob I/O error come from a reviewer.
- Primary provider documentation for R2 and S3; nothing in B1 depends on an object larger than 4 MiB.
- The owner's graph as a log today; the reviewer's lower bound wasn't re-run.
- The cost of the streaming subsystem in either language; the effort comparison is judgment.
- The snapshot row arithmetic is a reviewer's (36 bytes over the action at the minimum, up to about 66 with large integers); I checked it only roughly against the row layout (`compaction-and-snapshots.md:169`).

## 9. Draft questions for the owner

Five related questions, in the order in which they depend on each other. Questions 1 to 3 replace `groups-design-base`, the group questions and `operation-limit` at the head of "Before the format is frozen". Questions 4 and 5 can change at any time, but 4 changes the transaction model's text and both follow the owner's own preference.

### 9.1 A change is one log entry

*Changing it later:* a new format version.

Does each change get one seq and one timestamp, with tags numbering actions across the whole change, instead of a group of operations each with its own seq?

*Recommendation:* yes. Refusing large changes isn't sound, since the import must be one atomic change (`imports-types-and-migration.md:112`). Entries remove every rule about where a change ends: the marker, invalid groups, stray parts, runs, rounding heads. That is six open questions gone and two added.

*Example:* B writes one 24 MB change with a bad action in its fourth 4 MiB. Groups: seqs 40 to 45; 40 to 42 are an invalid group, 43 is invalid, 44 and 45 are stray parts. Entries: change 40 is invalid.

*Options:*

- (a) Entries. Lasting: one boundary per seq. Effort: a streaming CBOR subsystem in both programs (check, rope writing, re-encoding, comparison). Runtime: memory bounded by one action. Trimming later rewrites the rest of an entry.
- (b) Groups. Lasting: the marker and its rules, checked by a model. Effort: group logic in both programs. Runtime: memory bounded by one 4 MiB part.

*Decisive premise:* none is a measurement; this is a judgment of lasting complexity. Facts behind it: neither program has groups yet (`implementation-plan.md:13`), so nothing built is lost; and tags over the whole change make any cut of its bytes harmless (`identifiers-and-clocks.md:43`).

### 9.2 Where a large entry's pieces live

*Changing it later:* a new object or segment format.

An entry over about 4 MiB is cut into byte pieces, each checked against the entry's BLAKE3 hash before decoding; until all are there the entry waits, never invalid. Where do the pieces live?

*Recommendation:* (a).

*Example:* A's 24 MB import is seq 1. Under (a), six one-seq segments; blocks holding seq 1 never merge. Under (b), seq 1's segment lists six piece objects, and blocks merge.

*Options:*

- (a) Pieces as one-seq segments. Lasting: a second form of segment content. Restores, exports and loss checks work as for segments. Runtime: about 15 extra objects per compaction level.
- (b) A piece list and piece objects. Lasting: an object kind, a prefix, and later a reachability rule for unused pieces. Effort: restores, exports, `verify-backup` and the format check each need piece rules.
- (c) Pieces cut at action boundaries. Lasting: two encodings of an entry, and a cut rule in format version 1. Effort: the existing tree decoders suffice.
- (d) One object of any size. Lasting: unbounded objects and rows. Runtime: one upload retried whole.

*Decisive premise:* the cost of (a)'s unmerged blocks is at most about 15 objects per level, from the block rules (`compaction-and-snapshots.md:15`, 29). Checked against the specification.

### 9.3 A limit on one action

*Changing it later:* a new format version to raise it.

With no limit on an operation, is one action at most 4 MiB minus 1 KiB encoded, with a longer one making its change invalid?

*Recommendation:* yes. It bounds what a reader decodes at once to what a group's part bounds today. It keeps your rule that inline content may be of any size at today's practical bound. The trimmed form is defined only within the limit, so an invalid encoding and a valid trimmed one are never "the same operation". Today's limit has the same gap.

*Example:* a set-data with 5 MiB of inline content is invalid on every device; one with 4 MiB minus 2 KiB is valid and fits a snapshot part. An unknown action over the limit waits for an upgrade, then is found invalid.

*Options:*

- (a) 4 MiB minus 1 KiB. Lasting: one number, the same as the piece size. Runtime: buffers of up to 4 MiB.
- (b) 1 MiB. Lasting: narrows inline content to 1 MiB. Runtime: smaller buffers.
- (c) No limit. Lasting: none. Effort: streaming inside an action, and `data.inline` of any size.

Writers may always write less. Raising a limit later makes older readers find valid entries invalid.

*Decisive premise:* inline content of any size is your decision (decision log, R5), bounded today by the 4 MiB operation limit (`operations.md:110`). Checked against the decision log.

### 9.4 The largest change a writer makes

*Changing it later:* nothing; it is writer policy.

Do version-1 writers refuse a change over 512 MiB?

You said you would accept a practical limit of 512 MiB. *Recommendation:* yes. Readers enforce nothing, so raising it needs only new programs. It turns "A change has no size limit" (`changes-and-groups.md:9`) into a limit of the writers, and replaces the agent's choice of no limit, whose reason was that a hard limit refuses legitimate imports.

*Example:* the whole graph as a log was estimated at about 24 MB (`storage-sync-drafts/oplog-fable.md:34`). A 512 MiB change would grow the WAL by about 6 GB on every device, from the twelvefold growth measured on this Mac (`storage-sync-drafts/groups-opus.md:180-188`), and take minutes to apply.

*Options:*

- (a) Refuse over 512 MiB. Lasting: one number in the writers. Effort: the writer stops at the size and rolls back its transaction, with a readable error. Runtime: none.
- (b) No limit. Lasting: none. Effort: none. Runtime: every device must apply whatever is written; the free-space check is the only bound.

*Decisive premise:* under pieces no object or row grows with a change (section 4.7), so the limit is only about the cost on every device. iOS is not measured.

### 9.5 A warning before a large change

*Changing it later:* nothing.

Do writers warn when a change exceeds 64 MiB?

*Recommendation:* yes, as a message after the change is written, which doesn't stop it: "this change is 80 MiB; changes over 512 MiB will be refused". The 64 MiB is my number. It gives you notice long before the limit.

*Example:* the largest changes estimated so far are the import (about 24 MB) and a merge of a label used 100,000 times (about 12.5 MB, `storage-sync-drafts/mg-fable.md:83`), so neither warns. A change of 80 MiB, three times the whole graph, would.

*Options:*

- (a) A message, at 64 MiB. Lasting: one number. Effort: one check after commit. Runtime: none.
- (b) A confirmation. Effort: the writer must roll back, ask and run the command again, which the agent choice on confirmations rejected (`choices-made-by-agents.md:42-48`).
- (c) No warning.

*Decisive premise:* your stated wish for notice (2026-12-05, not recorded in the repository).

## 10. Review responses

Every finding of both rounds was checked against its source. These are not adopted as stated:

- **Round 1: a rowid schema with incremental blob I/O; sealing large segments to a temporary file.** Right about the first draft (`local-database.md:62-69`), not needed once rows and objects stay at most about 4 MiB.
- **Round 1: provider limits on one object, multipart cleanup, SigV4 expiry.** Moot under pieces. Kept for variant A in section 3.
- **Round 1: padded listing sizes for compaction skips.** True (`encryption.md:67-73`). Under B1 a compactor opens a one-seq segment to tell a piece, which costs at most 4 MiB, so it needs no size rule.
- **Round 1: storing deferred entries by incremental blob I/O.** Replaced by piece rows; the underlying point (waiting entries keep their bytes) is adopted.
- **Round 2: keep B2 and carry BLAKE3 hashes in its piece list.** Adopted for B2 (section 3), but the second round's other findings on B2 (restores that miss damage, exports, `verify-backup`, the format check, a reachability rule for pieces, piece lists that compaction copies unchecked, tracking which stored piece belongs to which list) all vanish under B1. So the recommendation moved to B1 rather than repairing B2.
- **Round 2: an implicit format cap from the size of a piece list.** Moot under B1, which has no list.
- **Round 2: `random-or-deterministic-sealing` threatens the design.** Under B1 pieces are named and compared exactly as segments are, so whichever answer it gets applies to pieces unchanged.
- **Round 2: per-piece `HEAD`s to find lost own pieces.** Moot under B1: the full-log listing finds them (`copies-and-device-identity.md:61`).
- **Round 2: "as the owner prefers for byte faults" has no source.** Correct; removed. Section 7 case 3 now cites the rule for invalid segments, and section 4.6 the owner's direction of 2026-12-05 as conversation.
- Nothing else is rejected. The remaining findings are adopted where they apply: the snapshot premise and R5 (sections 4.2, 8, 9.3), deferred tracking (4.6), identity checks including key 0 and the piece checks (4.3, 4.6), trimming's cost (4.9, 7.14), rotation (4.9), the streaming subsystem (6.2), the edge cases (7), the citations, the question count, and the questions, now five, with the warning separate from the limit.
