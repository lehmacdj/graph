# The hierarchy of changes, operations and actions (2026-12)

**Decided** (owner, 2026-12-05): the owner chose the recommended option of each question in section 5. See the decision log, [Changes as log entries](../storage-sync-decisions.md#changes-as-log-entries). The specification now states the rules ([Changes](../storage-sync-next/changes.md)); this note is kept as the analysis.

A decision document: it proposes replacing atomic groups with one log entry per change. The fixed point is the transaction model ([Changes and groups: The transaction model](../storage-sync-next/changes-and-groups.md#the-transaction-model)). The specification states the rules; this note changes none of them. Paths are relative to `docs/`.

## 1. Summary

**Recommendation: one log entry per change. A large entry travels alone in one segment, streamed, and is stored locally in bounded rows.**

- **Change → entry.** A change gets one seq, one timestamp and one validity result. Its tags number its actions across the change: `(device, seq, index)`.
- **A large entry is one object.** Readers accept a segment of up to 4 GiB of plaintext; writers keep a segment holding several entries within 4 MiB, as today, and put a larger entry alone in its segment. It is sealed and opened chunk by chunk, as blobs are, and fetched with resumable ranged `GET`s into a temporary file.
- **Bounded rows and the item cap.** Locally a large entry is stored in rows of at most `P` (4 MiB minus 64 KiB). Each key of an entry, each value that isn't an array, and each element of one that is, is at most `P`. A program then decodes one item at a time and never streams an item.

**Why.** Groups put a change's boundary into the meaning layer. That brings key 6, invalid groups, stray parts, runs, waiting on the next operation, and heads rounded in about eight places. A wrong marker that reaches readers makes them apply a change as nothing while its writer applied it whole. One entry per seq removes all of that. A single segment per large entry adds almost nothing to the remote format. Readers already accept a segment holding one operation that is larger than writers make one holding several (`object-storage.md:91`). It needs no piece form or hash list, and leaves "history is complete" and "bytes are not identity" as they are.

**Main costs.** Both programs keep an entry layer that reads, writes, compares and merges an entry over bounded rows. In version 1 an interrupted upload resends the whole entry, and iOS background windows may not fit a large one. A lost object loses the whole change. Trimming a large entry rewrites all of it.

**This recommendation changed in the final review.** Revisions 1 to 10 recommended byte pieces in one-seq segments, each carrying the list of piece hashes. That design is now option (b) of 9.2, and its full text is in the jj history.

**The owner's words, in conversation, 2026-12-05.** What follows each is the note's inference:

1. "re envelop chunks: but then it doesn't really matter what we upload? all we need to do is say that groups can't be processed until the whole group has arrived and then it doesn't matter how big the group is and we can force any segment limit size we care about?" Read as: a change is processed only once it has wholly arrived, whatever its transport. "Force any segment limit size" points to pieces (9.2 b). The recommendation departs from it for fewer lasting rules.
2. "re sqlite row size limits: why does one sqlite row need to hold the entire group? couldn't a group reference several ops in the sqlite row structure?" Read as: rows are a schema choice, independent of objects.
3. "re uploading why not multipart file uploads for super large groups? though TBH I'm perfectly happy accepting a practical limit of 512mb, though probably with a warning for a smaller size so that I have some notice that I need to add some work around for larger practical sizes if it comes to pass that I start using large sizes" Read as: one large object per change is acceptable, up to a practical limit; 9.4 asks the limit. Version 1 uploads in one request, as for blobs (`choices-made-by-agents.md:84`); multipart can come later with no format change (9.2).

## 2. The design for version 1

### Entries, identity and tags

- An entry is today's operation map without key 6 (`operations.md:45-56`), with one import flag per change (`operations.md:66` goes).
- One seq and one timestamp per change. Version vectors, heads, `uploaded_seq` and cuts fall on change boundaries (`identifiers-and-clocks.md:41`, 57, 61-62).
- A tag's index counts over the whole action array; today it counts within an operation (`identifiers-and-clocks.md:43`).
- Validity is per change, from its bytes; an invalid change applies as nothing (`unknown-and-invalid-operations.md:21`).
- A writer tags each action `(device, s, i)` as it is made. The greedy cut and encoding at commit go (`changes-and-groups.md:30-35`). It validates the entry with the reader's code.

### Sizes

`P = 4 MiB − 64 KiB` (4,128,768 bytes).

- A segment's plaintext is at most 4 GiB (4,294,967,296 bytes) **(permanent for `ops/v1/`)**. This replaces "the operation limit plus 1 KiB" (`object-storage.md:91`). Its envelope stays below R2's single-request limit as given in the review, as a blob's does; Azure's limit wasn't checked (`choices-made-by-agents.md:84-86`).
- Writers and compactors keep a segment holding more than one entry within 4 MiB, framing included, as today, and follow `segment-cap` (`open-questions.md:209-213`). A writer puts an entry larger than that alone in its segment.

### Validity outcomes

- A segment over its limit is invalid, as today (`object-storage.md:102`).
- **The item cap (permanent for `ops/v1/`).** An item over `P` is not well formed. A top-level item that isn't a map counts as one item. Under two-phase decoding (`operations.md:20-23`, 37), whose first phase covers the whole entry, the entry then has no identity and its segment is invalid. Every failure of well-formedness has that one outcome, so readers needn't agree on which comes first.
- **The limits are frozen.** A version-1 restore uploads each operation that "no valid listed segment holds" (`rebuilding-and-recovery.md:65`). A segment that version 1 can't check would count as absent, and a restore holding another history could upload its own segment beside it. So raising the segment limit or the item cap needs a new object format, as an operation more than 1 KiB over today's limit does (`operations.md:126`). Today's spec has no such hole for unknown operations: a segment holding an operation of an unknown format version is still valid, and the same-operation rule reads every version (`operations.md:153-155`).
- Otherwise today's table classifies the entry (`unknown-and-invalid-operations.md:7-13`). The `group` reason of `deferred` goes.

### Writing, uploading and fetching

- A writer buffers encoded actions in rows of its transaction. At commit it writes the entry's header, whose action count is known only then, and the closing key 7, each a row of its own, so no action row is re-cut. Today both programs hold a change in memory (`cli/src/DAL/SQLite/Database.hs:617`, `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:840-841`).
- Only the engine uploads (`processes-on-one-device.md:20`). It validates every own entry first (`writing-and-applying-changes.md:21`), and uploads all the blobs an entry refers to before its segment (`discovery-and-upload.md:73-74`). A large segment is sealed chunk by chunk from the rows (`encryption.md:103`) and sent in one `PUT`; in version 1 an interrupted `PUT` is sent again whole.
- A reader fetches a segment with one `GET`, or ranged `GET`s carrying `If-Match`, so an interrupted fetch resumes (`encryption.md:109`). It opens it chunk by chunk into a temporary file in its cache, as for blobs and snapshot parts (`encryption.md:108`, `compaction-and-snapshots.md:249`). Nothing reaches the database until the last chunk has opened, the name has matched and the entry is well formed. An abandoned fetch leaves only a cache file.
- A fetched entry the device doesn't hold is copied into rows in the transaction that applies or defers it.
- Every path that fetches a seq the device holds compares the file with the stored entry by the same-operation rule, streaming both through decoding windows, and stores nothing: the own-remote check, a restore's and a union's compare step, a rebuild's catch-up on a device that keeps the full log, compaction's deletion check, and a reader that meets two segments holding one seq (`operations.md:153`; `copies-and-device-identity.md:61`; `rebuilding-and-recovery.md:25`, 63, 109; `compaction-and-snapshots.md:53-60`). The one exception is a more reduced form (below).
- `uploaded_key`, exports and `verify-backup` work on segments as today; every seq is one change in one segment. Junk is fetched twice before it is invalid (`object-storage.md:110`), so a large junk object costs two full downloads.

### Compaction

A block whose merged segment would exceed the cap is never merged, and neither is any block containing it (`compaction-and-snapshots.md:29`). So a large entry's segment stays alone, as a full group part does today. An entry at most the cap merges with its neighbours as today. No deletion clause is needed.

### Trimmed forms

Trimming is off in version 1, but the format allows it in every version so that a later program can enable it with no new format version (`compaction-and-snapshots.md:97`; `storage-sync-decisions.md:166`). Version-1 devices then meet trimmed large entries. So version 1 must already:

- compare two encodings of a large entry by the same-operation rule **(permanent)**, action by action through two windows in step (`operations.md:143-153`);
- keep, upload and merge their most reduced form (`operations.md:159`), as the text assumes (`open-questions.md:39-42`, `trimmed-is-more-reduced`). The merged form is written to a cache file, then replaces the stored rows in one transaction.

### The local schema

The schema is shared by `ge` and the engine (`local-database.md:46`).

- `op` and `deferred` keep one row per entry, plus `entry_length`. They hold `bytes` for an entry of at most `P` (today `NOT NULL`, `local-database.md:65`, 113), or point to `entry_chunk(device, seq, n, bytes)`, rows of at most `P`, for a larger one. Fetches never write these rows (above), so `(device, seq)` names one stored entry.
- Chunks go with their `op` or `deferred` row, under today's lifecycle (`local-database.md:207-209`, 221; `compaction-and-snapshots.md:240`, 246). Chunks are written and replaced only in the transaction that writes or replaces their row.
- Every row is at most `P`; `WITHOUT ROWID` stays (`local-database.md:62-69`).

### The decoding window

- The entry layer decodes each item with today's code, at its depth, from a window of the next `P` bytes copied across rows. An item that doesn't end within the window is over the cap. No declared count can reserve more elements than the window has bytes (`Nodal/GraphKit/Sources/GraphStore/CBOR.swift:260-275`).
- Both decoders already decode one item internally (`cli/src/DAL/SQLite/CBOR.hs:107-109`, not exported; `CBOR.swift:229-290`). They differ on a count that runs past the buffer (`CBOR.swift:260-272`, `CBOR.hs:129-157`), which is harmless under the single outcome.
- A large entry is checked in one pass and applied in a second, in its own transaction under `long-write.lock`, as a group is (`writing-and-applying-changes.md:57-59`, 73, 87-109).

## 3. Comparison with groups

### Lasting concepts and exceptions

| | Groups (today's text) | Entries, one segment each |
|---|---|---|
| Boundaries | changes and seqs differ; a change's end is found by a rule | every seq is a change |
| Format | key 6; timestamp and flag repeated per part | a 4 GiB segment limit; the item cap |
| Validity | per operation and per group; invalid groups; stray parts | per change |
| Incomplete | a run short of its last part, judged with the next operation | none: one object per change |
| Heads, cuts | rounded to change ends in about eight places | any seq |
| Permanent rules reworded | none | no owner-decided permanent rule; the open size rules (key 6, `object-storage.md:91`) are replaced |
| Exceptions | stray part, invalid group, run at log end, wrong stated last, waiting on the next operation | the item cap's rule for top-level items |
| Local code kept | group logic | entry layer over bounded rows |

### Effort

Neither program has groups; both cut only seed writes (`implementation-plan.md:13`; `cli/src/DAL/SQLite/Database.hs:627-699`; `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:822-876`). Not estimated in time.

| | Groups | Entries |
|---|---|---|
| `ge` | key 6, encoding at commit, group validation, `grp_*` columns, markers on renumbering | change-level tags; the entry layer; chunk rows; streamed export files and renumbering; streamed comparison and merging of forms |
| Engine | the above, plus runs, waits, invalid groups, stray parts, head rounding in recovery, replay, snapshots | the above, plus streamed sealing, upload and ranged fetch of large segments, reusing the blob code |

### Runtime

From the drafts and decision log, not re-measured: the owner's graph is about 24 MB as a log (`storage-sync-decisions.md:288`), and the largest mergeable label is about 50 KB (`storage-sync-decisions.md:74`).

| | Groups | Entries |
|---|---|---|
| Largest object | about 4 MiB | the largest change, up to the writer limit |
| Reader memory | one 4 MiB part as a tree | one item, from a window of `P` |
| Interrupted upload | resends one part | version 1 resends the whole entry; multipart, later, one part |
| Largest change | bounded by disk | 4 GiB per segment; the writer limit is policy |

### Edge cases that separate the designs

Mac B writes; iPhone P lacks the full log. Ill-formed bytes, a bad action, an unknown action kind, a crash mid-upload and compaction under either cap play out alike.

1. **A writer bug at a change's boundary.** Groups: if B's wrong marker gets past the engine's pre-upload check (`writing-and-applying-changes.md:21`), readers apply the parts as nothing and report it (`writing-and-applying-changes.md:57`), while B applied them whole, so B and its readers differ for good (`storage-sync-drafts/groups-questions-2026-12.md`, section B). Entries have no boundary to get wrong.
2. **An unknown format version after a broken run:** groups wait; entries have no runs.
3. **A 500 MB change uploaded from P.** Groups: about 120 parts, each finishing within a background window (`processes-on-one-device.md:68`). Entries: in version 1 one `PUT`, resent whole if interrupted, which may not fit a background window (not checked); a later program can use multipart with no format change (9.2).
4. **Part of a large change lost.** Groups: readers wait at the lost part; a restore re-uploads it, and splices two histories only if both stamped and cut the change alike (`open-questions.md:542-547`). Entries: the change is lost whole, a lost range (`copies-and-device-identity.md:83-105`; `rebuilding-and-recovery.md:63`, 70).
5. **Trimming, by a later program:** groups rewrite one part; entries rewrite the whole entry's segment.

## 4. Spec and decision-log impact

### Open questions

- **Disappear:** `group-marker`, `group-wrong-last`, `change-timestamps`, `operation-limit-scope`, `replay-run-at-log-end`, `snapshot-run-at-log-end`.
- **Replaced:** `groups-design-base` by `change-entries`; `operation-limit` by `action-limit`.
- **Added:** `large-entry-transport`, `change-size-ceiling`. Net four fewer.
- **Changed:** `operation-encoding` (the item cap); `segment-cap` and `segment-target-size` (writer limits only); `compaction-permanent-points` (the 4 GiB limit); `one-command-one-change`; `import-flag-key` (key 6 is free); `check-change-when-written`; `op-clock-columns`; `chunked-data-later`.
- **Agent choices:** `ios-large-groups` and `long-write-lock` reworded (`choices-made-by-agents.md:50-56`, 58-64). `large-change-confirmation` is replaced by `change-size-ceiling`. A new `large-change-warning` gives notice after 64 MiB, an agent's number.

### Owner decisions touched

- **Design atomic groups now** (`storage-sync-decisions.md:259`): the aim stays; the rule is rewritten.
- **Inline content of any size** (R5, `storage-sync-decisions.md:161-162`) is limited to `P` for `ops/v1/`. Today it is bounded "in practice by the operation limit" (`operations.md:110`).
- **Chunked data stays cheap** (6.2, `storage-sync-decisions.md:246`): about 121,000 chunk hashes of 34 bytes fit one action.
- **History is complete** and **bytes are not identity** (`storage-sync-decisions.md:31`, 287; `operations.md:163`): unchanged.
- "A change has no size limit" (`changes-and-groups.md:9`) is spec text and an agent choice (`choices-made-by-agents.md:42-48`), not an owner decision.

### Spec text that changes, by chapter

- **Changes and groups:** the group sections go (`changes-and-groups.md:9-10`, 22-80).
- **Operations:** key 6, the import flag across parts, the operation limit and its scope (replaced by the item cap), and "no other change is refused for its size" (`operations.md:3`, 22, 53-66, 110, 125-131).
- **Object storage:** groups across segments and the size rule (`object-storage.md:89`, 91, 102).
- **Identifiers and clocks:** one seq and timestamp per change; tags over the change (`identifiers-and-clocks.md:41-43`, 57-72).
- **Writing and applying, unknown and invalid:** one entry per change. Group checks, runs, stray parts and triggers go (`writing-and-applying-changes.md:3-15`, 21, 37-61, 71-75, 89-110; `unknown-and-invalid-operations.md:19-21`, 30-40).
- **Local database:** `grp_*` go; `entry_length` and chunk rows come in (`local-database.md:65-67`, 113-116, 159).
- **Copies:** markers on renumbering and change-end rules go (`copies-and-device-identity.md:30`, 34, 47, 67, 94).
- **Discovery, upload, devices, rebuilding, compaction:** "end of the last whole change" becomes the seq; run rules go (`discovery-and-upload.md:63-65`, 83, 91-93; `devices-and-the-directory.md:26-83`; `rebuilding-and-recovery.md:18-21`, 48, 65-67; `compaction-and-snapshots.md:111`, 206, 261).
- **Elsewhere:** `data-conflicts-in-use.md:90`, `merge-semantics.md:112`, `imports-types-and-migration.md:112`, `processes-on-one-device.md:68`, and the implementation plan's group vectors (`implementation-plan.md:41-75`).

## 5. Questions for the owner

Four questions in dependency order. 9.1 to 9.3 replace `groups-design-base`, the group questions and `operation-limit` at the head of "Before the format is frozen". 9.4 could be an agent choice; it answers your preference.

### 9.1 A change is one log entry

*Changing it later:* a new object format (`ops/v2/`).

Does each change get one seq and one timestamp, with tags numbering its actions across the change, instead of a group of operations with a seq each?

*Recommendation:* yes. Atomic large changes (`storage-sync-decisions.md:259`) and a 24 MB import (`storage-sync-decisions.md:288`) rule out refusing them. Entries remove every rule about where a change ends. Tradeoff: both programs keep an entry layer over bounded rows.

*Edge cases that separate the options:*

- A wrong marker that gets past the engine's pre-upload check: under groups, readers apply the parts as nothing and report it while the writer applied them whole, for good; entries have no marker.
- An unknown format version after a broken run: groups wait; entries have no runs.
- Transport differences (interrupted uploads, partial loss, trimming) depend on 9.2.

*Options:*

- (a) Entries. Lasting: the entry layer; the item cap (9.3). Effort: change-level tags, the entry layer, and large-entry transport (9.2). Runtime: one item in memory.
- (b) Groups. Lasting: the marker and its exceptions. Effort: group logic in both programs; head rounding in about eight places. Runtime: one 4 MiB part in memory.

*Decisive premise:* a judgment that the entry layer is less lasting complexity than group logic. Both decoders have an internal one-item decoder (`cli/src/DAL/SQLite/CBOR.hs:107-109`, `Nodal/GraphKit/Sources/GraphStore/CBOR.swift:229-290`). They were read, not run; the rest is unbuilt.

### 9.2 How a large entry travels

*Changing it later:* a new object format (`ops/v2/`).

Does an entry too large for a 4 MiB segment travel alone in one larger segment, or as byte pieces of at most 4 MiB?

*Recommendation:* (a). Tradeoff: losing the object loses the whole change; in version 1 an interrupted upload resends it whole.

*Edge cases:*

- A 500 MB change from an iPhone: (a) one `PUT` in version 1, which may not fit a background window (not checked); (b), (c) 4 MiB pieces, each finishing on its own.
- Part of a change of another history lost: under (b) any surviving piece's hash list makes a restore refuse; (a) loses the change whole, a lost range (`copies-and-device-identity.md:83-105`; `rebuilding-and-recovery.md:63`, 70).
- Trimming by a later program: (a) rewrites one segment; (b) rewrites every piece outside compaction.

*Options:*

- (a) One segment, up to 4 GiB. Lasting: one segment limit. Effort: streamed sealing and ranged fetch, as for blobs (`encryption.md:103-109`). Runtime: whole-entry resends in version 1. Answering your multipart question: a later program can upload in parts (S3 and R2 multipart, Azure Put Block) with no format change, as for blobs (`choices-made-by-agents.md:87`). That needs requests per provider, cleanup of unfinished uploads, and the same sealed bytes on resume.
- (b) Piece segments, at fixed offsets, each carrying the hash list. Lasting: a second content form and name; at most 1,024 pieces; completeness tests in every presence check (listings, `uploaded_key`, restores, `verify-backup`); a deletion clause; "history is complete" and "bytes are not identity" reworded. Effort: assembly, a piece store. Runtime: 4 MiB retries. Modelled (`storage-sync-drafts/pieces-model/assembly.py`, `pieces-model/output.txt`).
- (c) A hash list in the entry's segment, pieces as a new object kind. Lasting: the object kind and its rules. Runtime: as (b).

*Decisive premise:* a judgment that (b)'s lasting rules cost more than (a)'s version-1 resends, which multipart can remove later; the only large change known is a 24 MB import. Blobs make the same choice (`choices-made-by-agents.md:84-87`).

### 9.3 A cap on one item

*Changing it later:* a new object format (`ops/v2/`). A version-1 restore treats a segment it can't check as absent (`rebuilding-and-recovery.md:65`). Raising the cap without a new format would let a restore upload its own segment beside one holding a larger item. The alternative, counting any seq with an unchecked segment as occupied in every recovery path, adds a rule to each.

Must each key of an entry, each value that isn't an array, and each element of one that is (so each action) be at most 4 MiB minus 64 KiB, an item over it counting as bytes that aren't well formed?

*Recommendation:* yes. No program then reads an item as a stream. Tradeoff: inline content of any size (R5, `storage-sync-decisions.md:161-162`) is limited to about 4 MiB, and a chunked set-data to about 121,000 chunks (6.2). A writer refuses an over-cap action, as it refuses a replaces list that can't fit (`operations.md:129`). That includes a copy by hash that takes near-cap inline content (`blobs.md:25`).

*Example:* a set-data with 5 MiB inline leaves its change without identity; its segment is invalid, readers wait, and the segment is fetched again on each run (`object-storage.md:110`).

*Options:*

- (a) 4 MiB minus 64 KiB. Lasting: one number. Effort: one check per item. Runtime: a replaces list fits about 100,000 versions (`operations.md:129`).
- (b) 1 MiB. Lasting: a second number. Effort: the same. Runtime: a smaller decoded tree per item (Swift reserves elements, `CBOR.swift:260`), and a replaces list fits about 25,000 versions.
- (c) No cap. Lasting: a streaming checker in both programs, with streaming comparison and re-encoding. Effort: large. Runtime: a replaces list is bounded only by the entry.

*Decisive premise:* writers put content over 1 KiB in a blob by convention (`storage-sync-decisions.md:161`). Today inline content is bounded "in practice by the operation limit" (`operations.md:110`), assumed 4 MiB (`open-questions.md:12`). Neither program writes it yet (`cli/src/DAL/SQLite/Operation.hs:177-179`, `Nodal/GraphKit/Sources/GraphStore/Operation.swift:63-70`).

### 9.4 The largest change a writer makes

*Changing it later:* nothing; it is writer policy.

Do version-1 writers refuse a change over 512 MiB?

You wrote that you are "perfectly happy accepting a practical limit of 512mb, though probably with a warning for a smaller size". *Recommendation:* yes. Readers accept segments up to 4 GiB, so raising it needs only new programs (Azure's single-request limit unchecked). Tradeoff: an import of a graph over 512 MiB of actions can't be made (`imports-types-and-migration.md:112`), the reason the agent choice of no limit rejected caps (`choices-made-by-agents.md:42-48`). A warning at 64 MiB comes first, an agent choice.

*Example:* your graph was estimated at about 24 MB as a log (`storage-sync-decisions.md:288`, not re-measured). At the twelvefold WAL growth measured for one edge workload on this Mac (`storage-sync-drafts/groups-opus.md:178-188`), a 512 MiB change would need about 6 GB of free space. That is an extrapolation, not a measurement.

*Options:*

- (a) Refuse over 512 MiB. Lasting: one number in the writers. Effort: writers that buffer a change in rows, and a readable error. Runtime: uploads and retries of at most 512 MiB.
- (b) Refuse only at 4 GiB. Lasting: none beyond 9.2. Effort: the same writers. Runtime: every device applies and resends up to 4 GiB; the free-space check is the only bound.

*Decisive premise:* every row stays within `P`, so the limit is about cost on every device and per upload. iOS apply and upload times are not measured; a phone that can't handle 512 MiB would argue for less.

## 6. Deferred until trimming or purging is designed

Version 1 already compares and merges trimmed forms (§2). These issues arise only when a program trims or purges, and must be designed with it:

- rewriting a large entry's segment to trim or purge it, at the cost of uploading the whole entry again;
- a later program's trimmed segment of the same range replacing a large segment (`compaction-and-snapshots.md:59`).

## 7. Review history

Nine rounds reviewed the pieces design (Opus and Neon each round, Astra in round 1). They fixed these design bugs:

- an assembly rule under which a bad piece could block a good set;
- a splice over a partly lost pieced seq;
- decoders disagreeing on which failure comes first;
- a whole entry over `P` whose validity depended on how it travelled;
- a false copy in the own-remote check;
- orphaned and shared piece rows;
- a missing identity check after assembly;
- compaction merging over a pieced history;
- an unbounded decoding window.

A final review (Astra and Opus) found two more, and its second round (Opus and Neon) two:

- a version-1 restore could upload beside a segment whose raised limits it can't check, so the limits are now frozen for `ops/v1/`;
- a single streamed segment per large entry, which the earlier rounds had dismissed with variant A's unbounded rows, needs far fewer lasting rules once rows are bounded, so it became the recommendation;
- fetched chunks keyed by `(device, seq)` overwrote a stored entry of that seq, the counterpart of the orphaned piece rows; fetches now open into a cache file;
- version 1 must compare and merge trimmed forms of large entries, since a later program may trim with no new format version.

The jj commits hold every revision and response.
