# The hierarchy of changes, operations and actions (2026-12)

This note asks which levels the format needs between a change and an action, and what the seq, the timestamp, the tag, validity and size limits attach to. The fixed point is the transaction model ([Changes and groups: The transaction model](../storage-sync-next/changes-and-groups.md#the-transaction-model)). The specification states the rules; this note only explains options and changes none of them. Paths are relative to `docs/`.

An agent wrote this note. Three reviewers checked a first draft; this version answers their findings (Review responses, at the end) and the owner's directions of 2026-12-05. The questions in section 9 have new premises, which a second agent has not yet checked against their sources (docs/CLAUDE.md, Asking a question).

## 1. Summary and recommendation

**Recommendation: one log entry per change, carried in byte pieces when it is large.** A change gets one seq, one timestamp and one validity result. Its tags number its actions across the whole change. An entry too large for a segment is cut into pieces of bytes, which carry no seq, timestamp, validity or version vector entry. A reader assembles and verifies the pieces before it decodes anything. An entry whose pieces are not all there and verified is simply not there yet, like a gap, and never invalid.

The recommended variant puts a short **piece list** where the entry would stand in its segment, and stores the pieces as objects of their own, each at most 4 MiB (section 3, variant B2). Every object in the bucket and every local row then stays at most about 4 MiB, as with groups.

What it removes: key 6, valid and invalid groups, stray parts, runs and their stated last seq, waiting to learn whether the next operation continues a run, rounding heads and cuts to the end of a change, the `group` reason of `deferred`, and the `grp_*` columns. Six open questions go and two are replaced (section 5).

What it adds: a piece list and piece objects, with one rule for completeness; a limit on one **action** instead of one operation; and a streaming check of deterministic CBOR, so that a large entry can be validated in bounded memory.

**The main tradeoff.** Groups put the boundary of a change into the meaning layer, where every rule that reads the log has to find it. Pieces put it into the byte layer, where it is a plain completeness check, but the reader must now check one large CBOR item without holding it whole. That needs a streaming validator in both implementations, which groups don't need because each part is at most 4 MiB.

The owner has said that a practical limit of 512 MiB on one change is acceptable, with a warning at a smaller size. That is their stated preference, not a decision (section 8). Under the recommended variant no reader or storage limit forces such a cap; it would be writer policy only.

## 2. The levels and what attaches to each

| Level | What it is for | What attaches to it |
|---|---|---|
| segment (object) | transport: one `PUT`, one name, one envelope; batches small changes | device, a seq range, content tag, key |
| piece (object, large entries only) | transport of bytes that don't fit a segment | the entry's seq and its place in the list, content tag, key; no meaning |
| envelope chunk | sealing; 64 KiB while `chunk-size` is open (64 KiB or 1 MiB) | nonce, authentication tag |
| **change** (the log entry) | atomicity, order, identity, time, validity, deferral | seq, timestamp, import flag, format version, validity, deferral, the same-operation rule |
| **action** | one effect, and the name of the fact it creates | its index, so its tag; its kind; trimming; the action limit |

Under groups, a part is an operation that happens to belong to a group. So groups don't add a level of nesting; they add a second kind of boundary inside the log, between seqs. That boundary is what this note removes.

Owner direction of 2026-12-05: tags numbered over the whole change are what let pieces be pure transport. If tags counted actions within each operation, as under groups (`identifiers-and-clocks.md:43`), cutting a change differently would change what a tag names. Under entries, a tag is `(device, seq, index)` with the index over the change's whole action array, so any cut leaves every tag the same.

## 3. How a large entry travels: the variants

In every variant the entry is one deterministic CBOR map, today's operation map without key 6. Variants differ only in where its bytes live.

**A. One object of any size (the first draft).** A segment whose range is one seq may be of any size, sealed and opened chunk by chunk. Rejected:

- every layer becomes unbounded: the object, its `PUT`, and the SQLite row. `op` and `deferred` are `WITHOUT ROWID` (`local-database.md:62-69`, 112-119), and SQLite's incremental blob I/O can't open such tables (a reviewer reproduced the error against SQLite 3.54.0);
- SQLite limits a whole row, not only the blob: 2,147,483,645 bytes on this Mac's system SQLite (measured), 1,000,000,000 in the `ge` binary (a reviewer found `MAX_LENGTH=1000000000` in it);
- one upload is retried whole, and the Swift object store passes whole `Data` (`Nodal/GraphKit/Sources/GraphSync/ObjectStore.swift:32-35`), so it would need streaming transfer, a sealed temporary file and, on iOS, a background session that ends with the status write (`processes-on-one-device.md:68`);
- these are the reasons the groups design gave for rejecting unbounded operations (groups-opus, Part 5): every layer must stream, an upload is one non-resumable `PUT`, and compaction meets oversized segments for good. They still hold against A.

**B. Byte pieces of at most 4 MiB** (owner direction of 2026-12-05). The entry's bytes are cut at fixed offsets into pieces of `P` bytes, the last shorter. Two ways to place them:

- **B1, pieces in one-seq segments.** Each piece is the content of a segment whose range is the entry's seq: `[1, graph id, device, s, s, [k, length, hash of the entry, bytes]]`. A reader lists the device's prefix as today, finds every object for `s`, and assembles those with the same hash.
- **B2, a piece list in the segment** (recommended). Where the entry would stand in its segment, the segment holds a short piece list: the entry's length and the names of its pieces, in order. The pieces are objects of a new kind, fetched by name.

**C. Pieces cut at action boundaries,** so that each piece decodes on its own and the existing tree decoders, bounded by the piece size, suffice. Piece 0 would be the entry map with the first run of actions; each later piece an array of further actions. This keeps the decoders, but makes the cut part of the encoding: an entry then has two encodings (one map, or a list of items), the cut rule is specific to format version 1, and the same-operation rule must compare across differently cut lists. For an unknown format version the reader can't cut or check anything but bytes anyway. So C trades a lasting format concept for code that B needs once. Not recommended, but sound; it is the fallback if a streaming validator turns out impractical on iOS.

**D. The entry's bytes as a blob.** A segment item would name a blob holding the entry. It reuses the blob path, but a blob is one object of up to 4 GiB (`blobs.md:54`), so it has A's problems, and blob collection would have to know which blobs hold entries. Not recommended for version 1. If blobs are ever chunked (`chunked-data-later`), the idea could be revisited.

**E. Keep groups.** Compared in section 6.

**B1 against B2:**

| | B1, pieces in segments | B2, piece list and piece objects |
|---|---|---|
| New permanent things | a second form of segment plaintext | an item form (the piece list), an object kind and a name prefix |
| Completeness | known from any piece (`length`); assembled by hash | known from the list; each piece checked against its name |
| Two candidates for one piece | possible after a buggy or repeated cut; needs a rule | impossible: the list names each piece |
| Compaction | a block that holds a pieced seq is never merged | merges freely: the piece list is a small item |
| Comparing two copies of a large entry | assemble both | equal lists prove equal entries under one name key |
| Finding a lost piece | the listing shows it | a `HEAD` of each listed piece |
| History is complete | pieces are segments, covered today | needs a clause for pieces |

B2 is recommended because its pieces can't be ambiguous, it leaves compaction exactly as it is, and it makes comparisons cheap. B1 has fewer new names. Section 9 asks the owner.

**Answers to the reasons groups-opus gave for groups** (Part 5), under B2: objects stay near 4 MiB (only the decoder streams); uploads resume piece by piece; compaction never meets an oversized segment; and tags need a change-level index instead of a part-level one, a small change to the writers. Key 6 also gave progress and a space check before applying (groups-combined:11, :154); the piece list gives both, since it states the length before any piece is fetched.

## 4. The model (variant B2)

### 4.1 The entry

An entry is today's operation map without key 6 (`operations.md:45-56`): keys 0 to 5, and the import flag at key 7 (or key 6, if `import-flag-key` takes the freed number).

- **Seq:** one per change. Version vector entries, heads, `uploaded_seq`, `cut_seq` and cuts then fall on change boundaries by construction.
- **Timestamp:** one per change, as the text already assumes (`identifiers-and-clocks.md:57`).
- **Tag:** `(device, seq, index)`, the index over the whole action array.
- **Import flag:** per change. The sentence that parts need not agree (`operations.md:66`) goes.
- **Validity:** per change, from its bytes only. An invalid change applies as nothing (`unknown-and-invalid-operations.md:21`, without the group clause).

### 4.2 Sizes

- **No limit on an entry in the format.** The 4 MiB operation limit (`operations.md:125`) goes, and with it `operation-limit-scope`.
- **An action is at most 1 MiB encoded (permanent).** A version-1 entry with a larger action is invalid; an action of an unknown kind that is larger waits for an upgrade by the order of `invalid-and-unknown`, and the program that knows it then finds it invalid, so every device converges. Removals that don't fit are split as today (`operations.md:128`); a set-data whose replaces list doesn't fit is refused (`operations.md:129`), now at about 25,000 concurrent versions instead of about 100,000.
- **Why 1 MiB and not 4 MiB.** A live set-data must fit a snapshot row, and snapshot parts are at most 4 MiB (`compaction-and-snapshots.md:143`). A reviewer computed that an action of exactly 4 MiB needs a part of 4,194,340 bytes. 1 MiB leaves room; it also bounds what a reader decodes as a tree at once. Today's 4 MiB operation limit leaves the same snapshot question open near its edge; I didn't compute it.
- **The trimmed form exists only within the action limit.** Today, the trimmed form of an action is that action without its inline content (`operations.md:137`). A set-data over the limit becomes valid when key 4 is removed, so the same-operation rule could call an invalid and a valid encoding "the same operation" and a restore could splice them. Defining the trimmed form only for an action within the limit closes that. Today's design has the same gap at the operation limit (`compaction-and-snapshots.md:101` names it for trimmers, but nothing guards comparisons of independently supplied copies).
- **Pieces:** `P = 4,193,280` bytes (4 MiB minus 1 KiB), so that a piece object's plaintext, framing included, stays within 4 MiB. An entry of at most `P` bytes stands whole in its segment; a larger one is a piece list. That choice is a function of the bytes, so retries and both implementations agree.
- **Segments:** every segment plaintext is at most 4 MiB, framing included **(permanent)**. The reader bound of "the operation limit plus 1 KiB" (`object-storage.md:91`) goes.

### 4.3 Framing

- **Segment item.** Today a segment holds `[op bytes ...]` (`object-storage.md:84-89`). Under B2 each item is either the entry's bytes (a CBOR byte string) or a piece list, a CBOR array `[length, [piece name tag (bytes16) ...]]`. The count of names must be `⌈length / P⌉`, or the segment is invalid.
- **Piece object.** Kind 10 (kind 9 is reserved for vv tags, `encryption.md:48`), named `pieces/v1/<device hex>/<seq>-<index>-<tag prefix>.piece`, with seq padded to 20 digits and index to 6. Its plaintext is `[1, graph id, device, seq, index, bytes]`. Its name holds the first 16 bytes of its content tag, as segments do (`encryption.md:32`), so opening it checks it against its name, and the piece list names exactly one plaintext.
- **"Bytes are not identity"** (`operations.md:163`, permanent) allows names by hash only for the segments and snapshots that hold an operation. Piece names are the same kind of thing and need adding to that sentence.

### 4.4 Writing

In the change's one write transaction (`writing-and-applying-changes.md:7-15`):

1. The writer reads `next_seq` = `s` inside the transaction. Every action's tag is `(device, s, i)` as soon as it is made. Today's greedy cut with 20 bytes reserved for key 6, and encoding at commit (`changes-and-groups.md:30-35`, `writing-and-applying-changes.md:12`), go.
2. It encodes the change as one entry. Deterministic CBOR needs the action count in the array's header, which is known only at the end, so a writer that must not hold a large change in memory writes the encoded actions to local rows as it goes and writes the header at commit. The local rows then form a rope of bytes (section 4.7). Today both programs keep every action in memory until commit (`GraphStore.swift:840-841`); that is fine up to tens of MB.
3. It validates the entry with the same code readers use (`check-change-when-written`).
4. `next_seq` becomes `s + 1`. The own version vector entry becomes `s` only if it was `s − 1`, as today (`writing-and-applying-changes.md:15`; `GraphStore.swift:872-876`), so a write never hides own operations that a rebuild has yet to download.

A writer announces a long write when its encoded actions pass `P`, instead of "when a change it writes starts its second part" (`writing-and-applying-changes.md:110`). That is policy.

### 4.5 Uploading

- The engine still validates every own entry before uploading it, whatever program wrote it (`writing-and-applying-changes.md:21`, without the group check).
- Cutting into segments is unchanged (`discovery-and-upload.md:56-65`). "A cut always ends at the end of a change" becomes true of every seq.
- For a large entry, the engine cuts the piece objects from the local rope, `P` bytes at a time, and uploads each one that a `HEAD` doesn't find, before the segment that holds the piece list. That is the order already used for blobs (`discovery-and-upload.md:71-74`). Each piece is sealed in memory, at most 4 MiB, so the whole-`Data` object store suffices and no read transaction stays open across network I/O.
- The engine scans the entry's set-data actions for blobs to upload first, one action at a time.
- After a crash, the own-remote check confirms segments holding exactly the local entries. A segment is uploaded only after its pieces, so a confirmed piece list implies its pieces were uploaded; the check raises the head to the last confirmed seq. Rounding to the end of the last whole change (`discovery-and-upload.md:83`, `copies-and-device-identity.md:67`) goes.
- On iOS, each object is at most about 4 MiB, as with groups, and each upload must still end with the status write (`processes-on-one-device.md:68`). A 24 MB entry is six pieces and a segment; at 2 Mbit/s, about 17 s per piece and 96 s in all, the same as six parts.

### 4.6 Receiving

The reader fetches segments as today. For a piece list at seq `v + 1`:

- It fetches the listed pieces by name, checks each as any object (`encryption.md:75-88`), and stores each piece's bytes as a local row in a short transaction of its own. Stored pieces are durable, so it never fetches them again.
- When every piece is stored, it checks that their lengths add up to `length`. The entry is then **assembled**.
- **Not there yet:** a piece that is missing (404), junk after its second fetch, or sealed with a key the reader lacks; a total length that doesn't match. The reader waits, as at a gap, and reports it ("1 change of Mac A (seq 1) is incomplete in the remote: piece 3 of 6 is missing"). An entry that is never completed holds back its device's later changes, as a lost segment does today.
- **No identity:** if the assembled bytes fail deterministic CBOR, or keys 1 and 2 don't name the expected device and seq, the entry is treated as an invalid segment is today (`object-storage.md:106`): not applied, reported, and the device waits.
- **Unknown, invalid, valid:** otherwise the entry is classified by today's table (`unknown-and-invalid-operations.md:7-13`). An entry that waits for an upgrade keeps its bytes durably in `deferred`, as decision 6.5 requires; nothing waiting may be dropped and fetched again later.
- The reasons of `deferred` lose `group` and gain one for an entry whose pieces are still arriving, if pieces are held there (section 4.7).

### 4.7 Local storage

Owner direction of 2026-12-05: one row need not hold a whole entry. How an entry is stored locally is a choice of the schema, not of the format.

- One option: `op` and `deferred` keyed by `(device, seq, piece)`, each row at most `P` bytes, with the clock columns on piece 0. Rows stay small, `WITHOUT ROWID` can stay, and no incremental blob I/O is needed.
- Received pieces map one to one onto rows. Own large entries may be stored as any rope (header row, action rows, trailer), cut into pieces only at upload.
- A full-log device keeps the rows in `op` after applying. Moving them from `deferred` copies row by row inside the apply transaction.
- Every rule that names `op.bytes` or `deferred.bytes` then reads "the entry's bytes, from its rows".

### 4.8 Validating and applying

- **The streaming check.** A reader checks phase 1 (`operations.md:22`) over the rope without holding it: definite lengths, shortest forms, UTF-8, depth, no trailing bytes, and map keys sorted and unique, including long keys that are not integers, compared with two cursors. Values under unknown keys, which may be of any size, are checked and skipped, never built. Neither decoder can do this today: `cli/src/DAL/SQLite/CBOR.hs:99-109` and `Nodal/GraphKit/Sources/GraphStore/CBOR.swift:219-235` build a whole tree from bytes in memory.
- **Actions.** For a version-1 entry, each action is read into a buffer of at most 1 MiB and decoded as a tree by the existing code. An action over the limit is classified without being built.
- **Passes.** Validity must be known before the transaction commits. An implementation may validate in a first pass and apply in a second, or apply as it validates and roll back an invalid entry; either is correct. Two passes keep a rolled-back transaction from growing the WAL.
- **Long transactions.** An entry larger than `P` is applied in a transaction of its own, under `long-write.lock`, after the free-space check, as a group is today (`writing-and-applying-changes.md:73`, 87-101, 109). The same holds for replaying one. The twelvefold WAL growth is a measured workload (groups-opus, Part 5 numbers), and the check is policy.
- Node times, the drift check and the clock step happen once per change, as today. `deleted node kept` runs once per change.

### 4.9 Compaction and trimming

- **Compaction** copies segment items as bytes, piece lists included, and needs no rule about changes (`compaction-and-snapshots.md:49` goes). Pieces are never compaction inputs or outputs, so blocks are never held up by a large entry.
- **Comparing items** (`compaction-and-snapshots.md`, condition 4): equal piece lists are the same operation. Different piece lists for one seq (a trimmed form, another name key after a restore, or two histories) are the same operation only if their assembled entries are; a compactor may leave such a block alone instead of fetching the pieces.
- **History is complete** (`compaction-and-snapshots.md:7`) gains: every piece named by a piece list in a segment that holds an announced seq exists. Nothing deletes a piece in version 1.
- **Trimming** is off in version 1. A later program that trims a large entry writes a new piece list and new pieces. Collecting pieces that no segment names any more needs a rule like blob collection. Under groups, a trimmed part was ordinary and compaction handled it.
- **Most reduced forms** (`operations.md:159`) of two large encodings trimmed at different indexes need a streaming merge of their action arrays, which writes a third encoding. Only a trimming program needs it.

### 4.10 Snapshots, backfill, replay and recovery

- **Snapshots:** catch-up stops before the first change it can't apply (`compaction-and-snapshots.md:206`, without its sentences about runs and missing parts). `V` may be any seq.
- **Backfill** stores rows in short transactions; it fetches the pieces of each large entry. The note that a batch may hold part of a group (`compaction-and-snapshots.md:261`, `rebuilding-and-recovery.md:48`) goes.
- **Replay** applies each entry as a change. A run at the end of the log (`rebuilding-and-recovery.md:21`) can't arise.
- **Restores and unions** compare every seq both sides hold (`rebuilding-and-recovery.md:63`). Equal piece lists under one name key need no download. "Through the end of a change" and "the end of the last whole change" (`rebuilding-and-recovery.md:65-67`, 83, 112; `devices-and-the-directory.md:69`, 73, 77, 82) become "through the last seq held without a gap". The refusal at two histories (decided) stays, and so does its test (`implementation-plan.md:52`).
- **Losing the only copy** of a large entry's piece makes the entry incomplete, as losing a part's segment does under groups. A device that holds the entry puts the piece back: the checks for lost own operations also `HEAD` the pieces of its own large entries, and restores upload missing pieces. Neither design repairs an object damaged in place under its own name, since no check opens objects it already confirmed.
- **The lost range** that no comparison sees (`divergence-over-lost-range`) is the same under both designs.
- **A new identity** renumbers entries and rewrites tag references (`copies-and-device-identity.md:28-33`), re-encoding a large entry with the streaming encoder. No markers are rewritten (`copies-and-device-identity.md:30` goes).
- **Exports** (`rebuilding-and-recovery.md:129-139`) write segments as files, cut at block boundaries; a large entry needs its pieces exported too, for instance as files beside them.

### 4.11 What the provider learns

Today key 6 is encrypted, and a run of similar uploads only suggests a large change. Under B2, pieces under `pieces/v1/` show that one change of about `n × 4 MiB` was uploaded at that time. Under B1 they would be one-seq segments of similar sizes. This is a small loss; object sizes and upload times are already visible (`encryption.md:295-297`).

## 5. What disappears and what is added

### 5.1 Rules that disappear or change

- Changes and groups: Groups; Writing a group; Where changes start and end, with the example; Forms and unknown parts. Where version vectors and heads stand shrinks to one sentence (`changes-and-groups.md:22-80`).
- Operations: key 6 and its validity; the import flag across parts; the operation limit and its scope; the trimmed form gains the action limit (`operations.md:53`, 56, 66, 125-129, 137).
- Object storage: the segment's items gain the piece list; "a group's parts may lie in several segments" goes; the size rule becomes 4 MiB for every segment (`object-storage.md:84-91`); the layout gains `pieces/v1/` (`object-storage.md:11-20`).
- Encryption: kind 10.
- Identifiers and clocks: "two operations of one device with one timestamp are parts of one group" (`identifiers-and-clocks.md:57`).
- Writing and applying changes: encoding parts at commit; the group check before uploading (the check itself stays); the `group` reason; Finding the end of a change; waiting to judge a run; the replay of a run at the log end; triggers that say "is a group" become "is larger than one piece" (`writing-and-applying-changes.md:12-13`, 21, 39, 43-51, 73, 89-92, 97, 109-110).
- Unknown and invalid operations: validity over a group's bytes and the group checks (`unknown-and-invalid-operations.md:19-21`, 30-34).
- Local database: `grp_first` and `grp_last` in `op` and `deferred` and their paragraph (`local-database.md:67`, 116, 159); rows by piece, if chosen.
- Devices and the directory: "a head never splits a change" becomes true by construction; every "end of the last whole change" (`devices-and-the-directory.md:26`, 69, 73, 77, 82).
- Blobs: inline content is bounded by the action limit (`blobs.md:22`).
- Merge semantics: clamping goes by the change's one timestamp, with no parts (`merge-semantics.md:112`).
- Imports, types and migration: the import is one entry, in pieces (`imports-types-and-migration.md:112`).
- Compaction and snapshots: the Groups paragraph, the trimming example that cites the operation limit, the catch-up's run rule, backfill's group note, and the permanent-rules summary (`compaction-and-snapshots.md:49`, 101, 206, 261, 274, 276).
- Discovery and upload, Copies, Rebuilding and recovery: section 4.10.
- Implementation plan: the group vectors and tests (`implementation-plan.md:41-53`, 65-75) except the union refusal (`:52`), replaced by vectors for a piece list, a piece one byte over `P`, an action at the limit and one byte over, an incomplete entry, and streaming checks of long unknown values and long map keys. The note on code that differs (`implementation-plan.md:13`) changes: the programs must stop cutting seed writes, not start marking them.

### 5.2 Open questions

- Disappear: `group-marker`, `group-wrong-last`, `change-timestamps`, `operation-limit-scope`, `replay-run-at-log-end`, `snapshot-run-at-log-end` (six).
- Replaced: `groups-design-base` by `change-entries`, `operation-limit` by `action-limit` (two).
- New: `large-entry-pieces` and `change-size-ceiling` (two). Net: six fewer questions.
- Changed: `segment-cap` and `compaction-permanent-points` (every segment at most 4 MiB), `object-names` and `envelope-and-derivations` (pieces), `import-flag-key` (key 6 is free), `check-change-when-written` (no group check), `chunk-size` (unchanged, but pieces are sealed in its chunks).

### 5.3 Agent choices

- `ios-large-groups` becomes "large changes on iOS", same substance.
- `long-write-lock`: the triggers become "larger than one piece".
- `large-change-confirmation`: replaced by the owner's answer to `change-size-ceiling`.

## 6. Comparison with groups

### 6.1 Lasting concepts and exceptions

| | Groups (today's text) | Entries in pieces (B2) |
|---|---|---|
| Boundaries in the log | changes and seqs differ; a change's end is found by a rule | every seq is a change |
| Format fields | key 6 `[first, last]`; the same timestamp and flag in each part | a piece list item; a piece object |
| Validity | per operation and per group; invalid groups end early; stray parts | per change |
| Incomplete | a run that hasn't reached its stated last part, judged with the next operation | an entry missing a piece: not there yet |
| Heads, version vectors, cuts, snapshots | rounded to change ends in about eight places | any seq |
| Limits | operation 4 MiB; reader segment bound limit + 1 KiB; scope question | action 1 MiB; every object 4 MiB |
| Local state | `grp_*` columns; `deferred` reason `group` | rows by piece (local choice) |
| Exceptions | stray part, invalid group, run at the log end, wrong stated last, waiting on an unknown or keyless next operation | piece names as an exception to "bytes are not identity"; history is complete for pieces |
| Executable model | needed (groups-models/wrong_last.py) | none: no rule reads across entries; completeness is a byte check |

### 6.2 Implementation effort

Neither implementation has groups yet. Both use a 64 MiB limit, cut only seed writes, give each piece of a cut write its own timestamp, and write no marker (`implementation-plan.md:13`; `cli/src/DAL/SQLite/Database.hs:635-671`; `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:822-876`).

- **Haskell (`ge`: writes, validates, exports, replays local graphs; no object storage, `cli/src/DAL/SQLite/Sync.hs:1-10`).**
  - Groups: key 6, encoding at commit, one timestamp, group validation, change ends for replays and exports, `grp_*` columns.
  - Entries: stop cutting; one entry per change with change-level tags; a streaming phase-1 check and per-action decoding over a rope (`item` takes a strict `ByteString` and builds a tree, so this is new code, not a wrapper); writing large entries as rows; validating them when written; replays and exports over rows.
- **Swift (GraphKit engine).**
  - Groups: all of the above, plus runs on receipt, waits, invalid groups and stray parts, head rounding in the own-remote check, restores and unions, marker rewriting on a new identity, the snapshot builder's run rule, backfill columns.
  - Entries: the piece list and piece objects (small objects, so the existing whole-`Data` store works), assembly and the "not there" report, rows by piece, the streaming check, streaming re-encoding on a new identity, scanning blob references one action at a time, the comparison of piece lists, `HEAD` of own pieces in repairs, and the size triggers.

The effort is of the same order. Entries move work from protocol rules spread over many chapters into local, mechanical code, mostly the streaming check, which is testable with vectors and needs no model. Groups need less new decoder code. I have not estimated either in time.

### 6.3 Runtime cost

Sizes from the drafts, not re-measured by me:

- The owner's graph as a log after the import was estimated at about 24 MB (oplog-fable, section 2). Its rows add to 430,727 actions, not the 357,000 it states, and it predates dropping `@file-hashes` (groups-v2 Part 8 item 13).
- A reviewer counted the current `pictures` graph read-only (31,040 node files, 25,846 data files, 183,468 distinct outgoing triples) and found at least 5,805,234 bytes of actions before labels, types and inline content. I didn't re-run it. It shows the import is over 4 MiB under any estimate.
- A 100,000-use label merge was estimated at about 12.5 MB (mg-fable, line 83). Deleting a node with 300,000 edges measured 19.5 MB and 4.4 s, in Python's sqlite3 on this Mac on a synthetic graph (groups-opus). Nothing was measured in Swift or on iOS.

| | Groups | Entries in pieces |
|---|---|---|
| Largest object | about 4 MiB | about 4 MiB |
| Reader memory | one part decoded as a tree, up to 4 MiB | one action, up to 1 MiB, plus buffers; needs the streaming check |
| Transactions | one per change (decided); parts stored in short ones | the same; pieces stored in short ones |
| Download of a 24 MB change | 6 segments | 1 segment item and 6 pieces |
| Upload | per part, resumable | per piece, resumable |
| Compaction | blocks holding the change, or straddled by it, never merge | nothing blocked |
| Largest change | bounded by disk (WAL) | the same; the owner's 512 MiB preference is policy |

## 7. Edge cases that separate the designs

Devices: Mac A keeps the full log; iPhone P does not; Mac B is a second writer. Each case keeps the same user edits on both sides.

1. **A damaged object.** A's import is one change of about 24 MB. Groups: seqs 1 to 6, one segment each; entries: seq 1, six pieces. The object holding the third 4 MiB is corrupted in place. Both: junk twice, then P waits at the change and reports it, keeping the other five pieces or parts. Neither design repairs it automatically: A's checks confirm objects by name and don't reopen them. Deleting the object, or a restore, puts it back.
2. **A bad action.** B writes one change of six 4 MiB pieces with an unsorted removal list in the fourth. Groups: parts 40 to 45 marked `[40, 45]`; the run stops at 43, so 40 to 42 are an invalid group, 43 is invalid, and 44 and 45 are stray parts; six seqs count as invalid. Entries: change 40 is invalid. Same graph state; the group version needs three rules to get there.
3. **A buggy cut.** Groups: B writes 40 and 41 with `[40, 44]`, then ordinary changes at 42 to 44 (a wrong stated last). Readers apply 40 and 41 as nothing and go on. Entries: B's piece list for 40 states a length the pieces don't add to. Readers wait at 40 and report it; B's later changes wait too, until a correct upload of 40 arrives. Here groups degrade and go on, while entries stop and wait for a repair, as the owner prefers for byte faults.
4. **Partial upload, then a crash.** P's change is 12 MB. Groups: 41 to 43 in three segments; P crashes after the first; at start the own-remote check confirms 41 but keeps the head at 40 and uploads 41 to 43 again. Entries: P uploaded pieces 1 and 2 of change 41, not the segment; at start it finds them with `HEAD`, uploads piece 3, the segment, and the status. No rounding rule.
5. **A new identity mid-upload.** P is restored from a device backup with the same 12 MB change unannounced. Groups: 41 to 43 become 1 to 3 under the new id, with marker `[1, 3]`. Entries: 41 becomes 1, re-encoded with new pieces. Pieces already uploaded under the old id are never named by a status and stay as clutter, like segments above a head.
6. **Two histories.** A's id has two histories at 96 to 100, one in the remote and one in a rollback copy; 98 is a large change in both. A restore from the copy refuses at the first seq that differs, under both designs. Entries compare piece lists first, so equal large entries cost no download. Groups compare part by part; a part that survived a partial loss can still prove a difference, while under entries a lost piece makes 98 incomparable until it's back.
7. **An unknown format version after a broken run.** Groups only: B's buggy program wrote 47 and 48 marked `[47, 49]`, and 49 is a change in format version 2. P can't tell whether 49 continues the run, so it waits at 47 until it is upgraded. Entries have no runs: 47 and 48 are two changes and apply.
8. **A rotation in the middle of a change's upload.** Groups: parts 58 and 59 sealed with the old key, part 60 with the new; P without the new key holds 58 and 59 and waits. Entries: pieces 1 and 2 of change 58 under the old key, piece 3 under the new; P waits at 58. Same.
9. **A large change across a block boundary.** A's change of 10 MB at the end of block 1 to 16. Groups: parts 16, 17, 18; blocks 1 to 16 and 17 to 32 can't be merged, nor any block holding them. Entries (B2): seq 16 is a piece list in an ordinary segment; every block merges. Entries (B1): only blocks holding seq 16 are held up. The import at seq 1 shows the same: under groups and B1 the blocks from seq 1 never merge; under B2 they do.
10. **Restore after a lost range.** The remote lost A's segments for 30 to 35 while A's head is 40; 33 is a large change. Groups: parts 33 to 35 of one change; a restore from B uploads 30 to 35 and every head it writes is rounded to a change end. Entries: a restore uploads 30 to 35, and pieces of 33 that a `HEAD` doesn't find.
11. **A large change deferred on iOS.** B's 40 MB change at 70 is two minutes ahead of P's clock. Both: P stores its ten parts or pieces durably in short transactions and applies it when the time comes.
12. **A large upload from iOS in a short background window.** Both upload objects of about 4 MiB, each resumable, and announce only after the last, with the status write in the same window or a later one.
13. **A large entry of an unknown kind.** B, upgraded, writes a 30 MB change with a new action kind. Both: P stores the bytes (eight parts, or eight pieces) and waits. Entries need the streaming check to read its identity and well-formedness without holding it; groups check each 4 MiB part as a tree.

## 8. Owner decisions, the owner's stated preference, and what was not checked

**Decisions this touches:**

- **Design atomic groups now** (decision log, Atomic groups, 2026-10-22). The aim, a large change atomic on every device in version 1, is kept and met by entries. The rule the entry points to would be rewritten, so the owner confirms that entries replace groups as the way to meet it. The rejected alternative, an optional field added later, stays rejected.
- **One long transaction per group** (2026-10-29) holds as one long transaction per large change.
- **A change has no size limit** (`changes-and-groups.md:9`, in the fixed point). Under B2 the format and readers keep it. A writer ceiling would qualify it as policy, and would replace the agent choice `large-change-confirmation`, whose reason for rejecting a hard cap was that it refuses legitimate imports (`choices-made-by-agents.md:45`).
- **Unknown operations are kept and wait** (6.5): kept; a waiting entry's bytes are durable.
- **Two histories refuse** (groups question 8): kept.
- **Identity** `(device, seq)` and tags `(device, seq, index)` (decision log, Foundations): kept in words; the index now counts over the change.
- **6.2** is about blobs (no chunking in version 1, streaming); it is not about operations and isn't touched.

**The owner's stated preference (2026-12-05), not a decision.** The owner is happy to accept a practical limit of 512 MiB on one change, probably with a warning at a smaller size, so that they get notice before they need a way around it. They also asked why multipart uploads weren't used for very large changes; under pieces no object exceeds 4 MiB, so multipart isn't needed. The warning size isn't set; section 9 suggests one.

**Not checked:**

- iOS memory limits, background windows and transfer rates on a phone.
- The SQLite length limit on iOS; the `ge` figure comes from a reviewer.
- Primary provider documentation for R2 and S3: request limits, and that a `PUT` is atomic. The text relies on the specification's provider requirements (`object-storage.md:37-49`). Under B2 nothing depends on an object larger than 4 MiB.
- The owner's graph as a log today; the reviewer's lower bound wasn't re-run.
- The cost of a streaming check in either language; the effort comparison is judgment.
- The snapshot part arithmetic is a reviewer's; I didn't recompute it.

## 9. Draft questions for the owner

Four related questions, in the order in which they depend on each other. Question 1 replaces `groups-design-base` and the group questions at the head of the specification's list, and question 3 replaces `operation-limit`, so all four belong at the head of "Before the format is frozen", except question 4, which can change at any time but needs the owner because it qualifies the transaction model.

### 9.1 A change is one log entry

*Changing it later:* a new format version.

Does each change get one seq and one timestamp, with its tags numbering actions across the whole change, instead of a group of operations each with its own seq?

*Recommendation:* yes. Every rule about where a change ends goes: the marker, invalid groups, stray parts, runs, and rounding heads to change ends, with six open questions. The cost is that a reader must check a large entry with a streaming check instead of 4 MiB pieces decoded as trees.

*Example:* B writes one change of 24 MB with a bad action in its fourth 4 MiB. Groups: seqs 40 to 45; 40 to 42 are an invalid group, 43 is invalid, 44 and 45 are stray parts. Entries: change 40 is invalid. If B's program cuts wrongly, groups apply the broken parts as nothing and go on; entries wait at 40 until a correct upload.

*Options:*

- (a) Entries. Lasting: one boundary per seq; no cross-operation rules. Effort: a streaming check in both programs; stop cutting seed writes. Runtime: memory bounded by one action.
- (b) Groups. Lasting: the marker and its rules. Effort: group logic in both programs, a model to keep. Runtime: memory bounded by one part.

*Decisive premise:* a streaming check of deterministic CBOR is practical on iOS. Both decoders build whole trees today (`cli/src/DAL/SQLite/CBOR.hs:109`, `Nodal/GraphKit/Sources/GraphStore/CBOR.swift:219`). If it isn't, pieces cut at action boundaries keep tree decoders at the price of a second encoding. Not measured.

### 9.2 How a large entry travels

*Changing it later:* a new object format.

An entry over about 4 MiB is cut into pieces of bytes with no meaning, checked before decoding; until all are there the entry is not there yet, never invalid. Where do the pieces live?

*Recommendation:* (a). Every object stays within 4 MiB, compaction is untouched, and comparisons are cheap.

*Example:* A's import is seq 1 of about 24 MB. Under (a) its segment holds a list naming six pieces, and blocks from seq 1 merge as usual. Under (b) the six pieces are one-seq segments, and no block holding seq 1 ever merges.

*Options:*

- (a) A piece list in the segment and pieces as objects of a new kind. Lasting: one object kind and name prefix; "history is complete" covers pieces; piece names join segment names as names by hash. Effort: fetching by name; `HEAD` of own pieces in repairs. Runtime: one more small item per large entry.
- (b) Pieces as one-seq segments. Lasting: a second form of segment; a rule for two candidates of one piece; blocks holding a large entry never merge. Effort: assembling from listings. Runtime: as (a).
- (c) One object of any size. Lasting: unbounded objects and rows. Effort: streaming transfer, temporary files, background uploads that end with the status write. Runtime: one upload retried whole.

*Decisive premise:* with objects of at most 4 MiB the existing object store, which passes whole `Data`, suffices (`Nodal/GraphKit/Sources/GraphSync/ObjectStore.swift:32-35`). Provider documents not checked.

### 9.3 A limit on one action

*Changing it later:* a new format version to raise it.

With no limit on an operation, is one action at most 1 MiB encoded, with a larger one making its change invalid?

*Recommendation:* yes, 1 MiB. It bounds what a reader decodes at once. A live set-data always fits a 4 MiB snapshot part; an action of exactly 4 MiB needs a part of 4,194,340 bytes (a reviewer's arithmetic, not rechecked). The trimmed form is defined only within the limit, so an invalid encoding and a valid trimmed one are never "the same operation". Today's operation limit has the same gap.

*Example:* a set-data with 2 MiB of inline content is invalid on every device. A replaces list can name about 25,000 concurrent versions instead of about 100,000.

*Options:*

- (a) 1 MiB. Lasting: one number; removals split as today. Effort: one check. Runtime: buffers of 1 MiB.
- (b) 4 MiB. Lasting: snapshot parts need a rule for a row over 4 MiB. Effort and runtime: as (a), buffers of 4 MiB.
- (c) No limit. Lasting: none. Effort: streaming inside an action, and inline content of any size in `data.inline`. Runtime: unbounded.

A lower limit can't be raised without a new format version; a higher one can't be lowered at all.

*Decisive premise:* snapshot parts are at most 4 MiB and hold whole rows (`compaction-and-snapshots.md:143`). Checked against the specification.

### 9.4 The largest change a writer makes

*Changing it later:* nothing; it is writer policy.

Do version-1 writers refuse a change over 512 MiB, and warn over a smaller size?

You said you would accept a practical limit of 512 MiB, with an earlier warning. *Recommendation:* yes, with the warning at 64 MiB (my number). Readers enforce nothing, so raising either needs only new programs. It qualifies "A change has no size limit" (`changes-and-groups.md:9`) as policy, and replaces the agent choice of no confirmation, whose reason was that a hard cap refuses legitimate imports.

*Example:* the owner's whole graph as a log was estimated at about 24 MB, and deleting a node with 300,000 edges measured 19.5 MB. A 512 MiB change would grow the WAL by about 6 GB on every device, from the twelvefold growth measured on this Mac, and take minutes to apply.

*Options:*

- (a) Refuse over 512 MiB, warn over 64 MiB. Lasting: two numbers in the writers. Effort: one check, as for `blob-too-large`. Runtime: none.
- (b) No limit, as the text says. Lasting: none. Runtime: the disk space check is the only bound, on every device.
- (c) Warn only.

*Decisive premise:* under pieces no object or row grows with a change (section 4.7), so the limit is only about cost. The WAL figure is a measured workload (groups-opus); iOS is not measured.

## 10. Review responses

Every finding of the first review was checked against its source; the ones below are not adopted as stated.

- **Use a rowid schema with incremental blob I/O for `op` and `deferred`, and seal large segments to a temporary file before uploading.** The findings are right about the first draft (`local-database.md:62-69` is `WITHOUT ROWID`; the object store passes whole `Data`). The fixes aren't needed: under pieces, rows and objects stay at most about 4 MiB.
- **Provider limits on one object (R2's 5 GiB per request and 5 TiB per object), multipart cleanup, SigV4 expiry for long background uploads.** Moot under pieces, which keep every object near 4 MiB. Kept for variant A in section 3.
- **Listing sizes are padded ciphertext, so a compactor can't skip a block by size exactly.** True (`encryption.md:67-73`), but it matters only for B1; under B2 no segment is oversized.
- **Commit to storing deferred entries by incremental blob I/O.** Replaced by rows by piece; the underlying finding (deferred bytes must stay durable; no dropping and fetching again) is adopted in section 4.6.
- **"Every implementation must decode twice"** was the first draft's claim, and the review is right that it isn't required: section 4.8 now says validity must be known before commit.
- Nothing else is rejected. The rest of the findings are adopted in the sections named in their places: sizes and their labels (6.3), long transactions (4.8), compaction across blocks (7.9), recovery and loss (4.10, 7.6), encryption metadata (4.11), missing chapters (5.1), code effort (6.2), the edge cases rebuilt on equal histories (7), and the questions split in four (9).
