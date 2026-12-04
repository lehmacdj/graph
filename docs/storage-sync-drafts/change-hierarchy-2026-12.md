# The hierarchy of changes, operations and actions: one log entry per change (2026-12)

This note re-examines the levels between a change and an action: what each level is for, which ones the format needs, and what the seq, the timestamp, the tag, validity and the size limits attach to. The fixed point is the transaction model ([Changes and groups: The transaction model](../storage-sync-next/changes-and-groups.md#the-transaction-model)). The leading candidate, from the owner, is one log entry per change, with a change too large for the bucket's limits cut into chunks below the meaning layer. The specification states the rules; this note only explains options and does not change them. Paths are relative to `docs/`.

An agent wrote this note. No second agent has checked its sources yet; the question in section 7 needs that check before the owner sees it (docs/CLAUDE.md, Asking a question).

## 1. Summary and recommendation

**Recommendation: one entry per change, with no group level.** A change is one operation: one seq, one timestamp, one validity, and tags `[device, seq, index]` with the index over the change's whole action list. A change too large to share a segment is a segment of its own, of any size. The "chunks" are the envelope's existing 64 KiB chunks, which every reader can already open one at a time (`storage-sync-next/encryption.md:103-110`). No new framing, object kind or marker is needed.

What it removes: key 6, valid and invalid groups, stray parts, runs and their stated last seq, waiting to see whether the next operation continues a run, rounding heads down to the end of a change, the `group` reason of `deferred`, the `grp_*` columns, and six open questions (section 3).

What it adds: a limit on one **action** instead of one operation; a rule that a segment whose range is one seq may be of any size; streaming decoding and applying in both implementations; and a practical ceiling on a change's size, which touches "A change has no size limit" (`changes-and-groups.md:9`).

**The main tradeoff.** Groups spread a change's boundary over several separately valid operations, and every rule that reads the log pays for that. Entries put the whole change in one object whose upload is atomic, so the boundary costs nothing, but large changes become large objects. That needs streaming code, loses the 4 MiB granularity of uploads and downloads, and makes the largest change bounded by what one SQLite row and one `PUT` can hold, unless more byte-layer work is built (section 2.8).

Other hierarchies were considered (section 2.9). None is cleaner than change and action; the group is the only level that earns nothing.

## 2. The model

### 2.1 The levels and what attaches to each

| Level | What it is for | What attaches to it |
|---|---|---|
| segment (object) | transport: one `PUT`, one name, one envelope; batches small changes | the device, a seq range, the content tag, the key |
| envelope chunk | sealing and streaming, 64 KiB | nonce, authentication tag |
| **change** (the log entry) | atomicity, order, identity, time, validity, deferral | seq, timestamp, import flag, format version, validity, deferral, the same-operation rule |
| **action** | one effect, and the name of the fact it creates | its index (and so its tag), its kind, trimming |

The group level of today (`changes-and-groups.md:22-28`) has no job of its own: it carries a change that one operation cannot. Under this model the operation **is** the change. The specification could keep the word "operation" for the encoded bytes of a change, or drop it and say "change" throughout. Dropping it leaves one word for one thing.

### 2.2 The entry

An entry is today's operation map without key 6 (`operations.md:45-56`): keys 0 to 5, and key 7 for the import flag (or key 6, if `import-flag-key` takes the freed number).

- Seq: one per change. The seq counter counts changes. A version vector entry, a head, `uploaded_seq`, `cut_seq` and every cut are then at a change boundary by construction.
- Timestamp: one per change, as today's text already assumes (`identifiers-and-clocks.md:57`).
- Tag: `(device, seq, index)`, where index is the position in the change's action array (`identifiers-and-clocks.md:43`, unchanged in words). An import of 357,000 actions has indexes up to 356,999.
- Import flag: per change. The sentence that parts need not agree (`operations.md:66`) goes.
- Validity: per change, as a function of its bytes only. An invalid change applies as nothing (`unknown-and-invalid-operations.md:21`, minus the group clause).

### 2.3 Size limits

- **No limit on an entry in the format.** The 4 MiB operation limit (`operations.md:125`) goes.
- **An action is at most 4 MiB encoded (permanent).** A version-1 change with a larger action is invalid. This keeps today's two consequences: a removal whose list of tags would not fit is written as several removals (`operations.md:128`), and a set-data whose replaces list cannot fit is refused (`operations.md:129`). It also bounds inline content, which today the operation limit bounds. It is what lets a reader decode a change of any size with bounded memory (section 2.6). The number could be smaller; 4 MiB keeps today's arithmetic of about 100,000 concurrent versions.
- **Segments.** A segment whose range holds more than one seq stays within 4 MiB, framing included, as writers and compactors already keep it (`object-storage.md:91`). A segment whose range is one seq (`seq start = seq end`) may be of any size **(permanent)**. A reader can tell which rule applies from the name, before fetching.
- The "operation limit plus 1 KiB" reader bound, and the band of about 1 KiB that `operation-limit-scope` is about (`operations.md:126`), disappear. A later format version may write larger changes without a new object format, since a one-seq segment has no limit.

### 2.4 Writing

In the change's one write transaction (`writing-and-applying-changes.md:7-15`):

1. The writer reads `next_seq` = `s` inside the transaction, as today. Every action's tag is `(device, s, i)` as soon as it is made, so nothing is cut while the change is computed. Today's rule that a writer cuts greedily, counts 20 bytes for key 6 and encodes parts only at commit (`changes-and-groups.md:30-35`, `writing-and-applying-changes.md:12`) goes.
2. It encodes the change as one entry and stores it in `op.bytes`. For a large change it writes the row with SQLite's incremental blob I/O (the encoded length is computable before writing, since deterministic CBOR has definite lengths), or simply builds the bytes in memory; see section 2.8 for the size this allows.
3. It checks the entry with the same validation code readers use, as today (`check-change-when-written`). There is no group check.
4. `next_seq` becomes `s + 1`; the own version vector entry becomes `s`.

A long write is announced when the writer's encoded actions pass a threshold (for example 4 MiB) instead of "when a change it writes starts its second part" (`writing-and-applying-changes.md:110`). That is policy.

### 2.5 Uploading

- Cutting is unchanged (`discovery-and-upload.md:56-63`), minus "A cut always ends at the end of a change", which becomes true of every seq.
- Segments are split greedily as today. A change that does not fit within 4 MiB with its neighbours goes alone into a one-seq segment.
- A one-seq segment is sealed as a blob is: one pass computes the content tag for the name (HMAC over the plaintext), a second pass seals and uploads the envelope from the `op` row, one chunk at a time (`encryption.md:103-107`). It is one `PUT`, which is atomic: either the whole change is in the bucket under its name or nothing is.
- Version 1 uploads each segment in one request, like each blob (`blobs.md:54`). Multipart uploads could be added later without a format change, since a finished multipart object looks the same to readers.
- After a crash, the own-remote check confirms segments that hold exactly the local operations and raises the head to the last confirmed seq. The rule "only to the end of the last change those operations hold whole" (`discovery-and-upload.md:83`, `copies-and-device-identity.md:67`) goes.

### 2.6 Receiving, holding and applying

- **Download.** A reader fetches a one-seq segment as a blob is fetched: one `GET`, or ranged `GET`s with `If-Match` when it resumes (`encryption.md:110`), into a temporary file. It opens the envelope chunk by chunk and checks the name's tag prefix over the plaintext stream. An incomplete download is a failed download and is retried; there is no "held part" state. All of a change's bytes are present exactly when its segment has opened.
- **Check.** The segment checks are unchanged (`object-storage.md:97-102`) except the size check, which depends on the range.
- **Hold.** If the change can't apply yet (gap, drift, unknown version or kind, a head below it), its bytes go into `deferred` as today, in one insert. The reason `group` goes (`writing-and-applying-changes.md:39`). A reader may also drop the file and fetch again later; that is policy.
- **Validate.** A first pass decodes the entry with a cursor: the map header, the permanent keys, the action array one action at a time, then the keys after key 5 (the import flag, unknown keys). It classifies the change as unknown, invalid or valid by today's table (`unknown-and-invalid-operations.md:7-13`). Memory is bounded by the action limit plus a read buffer. Two passes are needed whatever the decoder does, because an invalid action near the end, or an unknown key after key 5, decides what the whole change does.
- **Apply.** A second pass applies the actions in order in one transaction, as today's group (`writing-and-applying-changes.md:59-61`, 73). Node times, the drift check and the clock step are once per change, as today.

On iOS, this needs: a download to a file (the blob code path), a byte source over a file or an SQLite blob (`sqlite3_blob_read`), and a cursor decoder in Swift. The transaction is as long as today's group transaction; the session rules of `ios-large-groups` apply unchanged to large changes.

### 2.7 Compaction, trimming, snapshots and recovery

- **Compaction** needs no rule about changes, as today (`compaction-and-snapshots.md:49`), and that paragraph's argument about invalid groups goes. A one-seq segment over 4 MiB makes every block that contains it too large (`compaction-and-snapshots.md:29`), so it is never merged and never fetched by a compactor: the listed size already exceeds the cap. Today a group over 4 MiB blocks the same blocks, because the sum of its parts exceeds the cap. The import at seq 1 therefore leaves the blocks from seq 1 unmerged under both designs.
- **Trimming** is per action and changes nothing outside key 5 (`operations.md:137-139`), so it never changes a change's boundary or validity under either design. Under entries there is no boundary to protect. A trimmed one-seq segment of a large change outranks the untrimmed one by the rule for the same range (`compaction-and-snapshots.md`, Deleting segments), but no block holds it, so a later program that trims would need a rule for rewriting a lone segment. That is the same gap groups have for a lone 4 MiB part.
- **The same-operation rule and most reduced forms** (`operations.md:143-159`) are per `(device, seq)` and apply unchanged; comparing two large entries walks both action arrays.
- **Snapshots**: catch-up stops before the first change it can't apply, with no rule about runs (`compaction-and-snapshots.md:206`, minus its two group sentences). `V` is any seq.
- **Backfill** stores entries; "one batch may hold only some of a group's parts" (`compaction-and-snapshots.md:261`, `rebuilding-and-recovery.md:48`) goes.
- **Replay** applies each `op` row as a change. The case of a run at the end of the log (`rebuilding-and-recovery.md:21`) cannot arise.
- **Restores, unions, exports**: "through the end of a change" and "the end of the last whole change" (`rebuilding-and-recovery.md:65-67`, 83, 112) become "through the last seq held without a gap".
- **A new identity** renumbers seqs and rewrites tag references, with no markers to rewrite (`copies-and-device-identity.md:30`). A renumbered large change is re-encoded in the same long transaction as today.
- **Two histories of one device id**: the refusal at the first difference (decided) compares per seq as today. Nothing changes, including the uncovered case of a lost range (`divergence-over-lost-range`).

### 2.8 The ceiling on a change

Groups store a change of any size as rows of at most 4 MiB, and upload it as objects of at most 4 MiB. An entry is one row and one object, so three limits meet it:

- SQLite's largest string or blob. The system SQLite on this Mac reports 2,147,483,645 bytes (`sqlite3_limit(db, SQLITE_LIMIT_LENGTH, -1)`, SQLite 3.54.0, measured here). The CLI's `direct-sqlite` builds its bundled SQLite by default, whose default limit is 1,000,000,000 bytes; its build flags were not checked. iOS was not checked.
- One request: R2 accepts at most 5 GiB (`blobs.md:54`, from the review).
- The disk: a long transaction can grow the WAL to about twelve times the change (`writing-and-applying-changes.md:97`), so a 1 GB change needs about 12 GB free on every device, under either design.

Two ways out, each keeping the format without a limit:

- **(i) A writer limit, like `blob-too-large`.** Version-1 writers refuse a change whose encoding exceeds, say, 512 MiB, with a readable error. Readers enforce nothing. Raising it later needs every reader able to store larger entries first, which is a program change, not a format change. 512 MiB is about twenty times the owner's whole graph as a log (section 4.3). This is the simplest, but it qualifies the transaction model's "A change has no size limit" and the agent choice `large-change-confirmation`, whose reason for rejecting a hard cap was that it refuses legitimate imports.
- **(ii) Byte-layer pieces.** Store an entry above a local threshold in a local piece table, and upload one-seq segments above the request limit with multipart uploads. Both are below the meaning layer and invisible to the format, but they add a local table, a provider-specific upload path, and code that real data would never exercise.

The recommendation is (i), with the owner deciding, because it touches the fixed point's wording (section 6).

### 2.9 Variants considered

- **A. Large change as its own segment, chunked by the envelope** (recommended). Nothing new in the format beyond the size rule for one-seq segments.
- **B. Fragments inside segments.** A segment's array would hold either whole operations or framed fragments `[seq, offset, total, bytes]`, so a change could span segments. This brings back pieces with their own validity: a segment's range no longer says which seqs it holds whole, a reader must hold fragments until the last arrives, a damaged fragment needs a rule, and compaction must reassemble or copy fragments while keeping "history is complete" true for every fragment. It is groups again, one level lower.
- **C. A small entry that names a separate body object.** The change's actions would live in a content-named object that the entry references by hash. It adds an object kind, a reference that can dangle, a "history is complete" clause for bodies, and trimming and the same-operation rule would have to open bodies. Segments stay small, but nothing else is simpler than A.
- **D. Multipart uploads for every large change.** The provider's own chunking. It is an upload technique for A, invisible to readers; it is (ii) above.
- **E. Keep groups.** Section 4 compares.

Other hierarchies, asked about separately:

- **Validity per action** (skip a bad action, apply the rest) contradicts the owner's rule that a change is never applied in part (decision log, 6.5). Validity stays with the change.
- **Tags not tied to positions**, such as a per-device action counter or a content hash. A hash contradicts "bytes are not identity" (`operations.md:163`, permanent). A counter would free tags from seqs but adds a second counter with the same job; `(device, seq, index)` is decided (decision log, Foundations: Identity) and costs nothing under entries.
- **No action limit** (actions of any size, streamed inside an action). Decoders would have to stream inside a byte string and inside a tag list. Inline content above 1 KiB is already only a writer convention (`operations.md:118`). An action limit is simpler.
- **One segment per change always.** It would remove the batching rules but multiply requests and listings by the number of changes (50 to 150 bytes each). Rejected.
- **Putting the per-change fields before the actions** (actions at the highest key) would let one pass know the import flag before the actions. It saves nothing, because validation needs the whole change before anything applies.

## 3. What disappears and what is added

### 3.1 Rules that disappear

- Changes and groups: Groups; Writing a group; Where changes start and end, with valid and invalid groups, stray parts and the example; Forms and unknown parts. Where version vectors and heads stand shrinks to one sentence: every seq ends a change. (`changes-and-groups.md:22-80`)
- Operations: key 6 and its validity rule; the import flag across parts; the operation limit and its scope (`operations.md:53`, 56, 66, 125-126).
- Object storage: "a group's parts may lie in several segments"; the reader bound of the operation limit plus 1 KiB, replaced by section 2.3 (`object-storage.md:89-91`).
- Identifiers and clocks: "two operations of one device with one timestamp are parts of one group" (`identifiers-and-clocks.md:57`).
- Writing and applying changes: encoding parts at commit; the group check before uploading; the `group` reason; when a group's end is known; waiting while the next operation can't be judged; Finding the end of a change; the replay of a run at the log end; "a head never splits a change" as a rule (it holds by construction) (`writing-and-applying-changes.md:12-13`, 21, 39, 43-51).
- Unknown and invalid operations: validity over a group's bytes, the group checks before uploading (`unknown-and-invalid-operations.md:19-21`, 30-34).
- Local database: `grp_first`, `grp_last` in `op` and `deferred`, and their paragraph (`local-database.md:67`, 116, 159).
- Discovery and upload, Copies, Rebuilding and recovery, Compaction and snapshots: every "end of the last whole change", the crash example of a six-segment group, marker rewriting, the compaction Groups paragraph, the snapshot run rule and the backfill note (section 2.7).
- Implementation plan: the group test vectors and tests (`implementation-plan.md:41-53`, 65-74), replaced by vectors for a large one-seq segment, an action at the limit and one byte over, and streaming apply.

### 3.2 Open questions that disappear

- `group-marker`, `group-wrong-last`, `change-timestamps`: nothing to mark, nothing to get wrong, one timestamp by construction.
- `groups-design-base`: replaced by the question in section 7.
- `operation-limit`: replaced by `action-limit` below.
- `operation-limit-scope`: there is no operation limit.
- `replay-run-at-log-end`, `snapshot-run-at-log-end`: a run cannot exist.

Changed but not gone: `segment-cap` and `compaction-permanent-points` (the reader's bound becomes section 2.3's two rules), `import-flag-key` (key 6 is free), `check-change-when-written` (no group check), `invalid-and-unknown` (unchanged in substance; it came from the groups draft).

### 3.3 Agent choices

- `ios-large-groups` becomes "large changes on iOS", same substance.
- `long-write-lock`: the trigger "starts its second part" becomes a size threshold; the rest stands.
- `large-change-confirmation`: stands if section 2.8 (ii) is chosen; under (i) its reason for rejecting a hard cap needs the owner (section 6).

### 3.4 New rules and questions

- **`change-entries`** (before the format is frozen): is a change one log entry, with no group level? Section 7.
- **`action-limit`** (before the format is frozen): an action is at most 4 MiB encoded, and a larger one makes its change invalid. Permanent, since raising it later makes older readers find valid changes invalid.
- **`one-seq-segment-size`** (before the format is frozen, part of `segment-cap`): a one-seq segment may be of any size, every other at most 4 MiB. Permanent, since readers must accept it.
- **`change-size-ceiling`** (before real data syncs, needs the owner): section 2.8 (i) or (ii).
- Agent-level: reading one-seq segments by streaming, and the threshold for announcing a long write, are implementation and policy.

## 4. Comparison with groups

### 4.1 Lasting concepts and exceptions

| | Groups (today's text) | Entries |
|---|---|---|
| Levels between change and action | change, group, operation, part | change |
| Fields | key 6 `[first, last]`, the same timestamp and flag in each part | none |
| Validity | per operation, and per group; invalid group ends early; stray part | per change |
| Where a change ends | a rule over the bytes of several operations, with waiting when the next can't be judged | every seq |
| Heads, version vectors, cuts, snapshots | must be rounded to change ends in about eight places | any seq |
| Limits | operation 4 MiB; reader segment bound limit + 1 KiB; scope question | action 4 MiB; segment 4 MiB unless one seq |
| Local state | `grp_*` columns; `deferred` reason `group` | none |
| Exceptions | stray part, invalid group, run at the log end, wrong stated last, waits on unknown or keyless next operation | one-seq segments are exempt from the segment cap; a ceiling on a change (section 2.8) |
| Executable model needed | yes (groups-models/wrong_last.py) | no rule reads across entries |

### 4.2 Implementation effort

Neither implementation has groups yet. Both still use a 64 MiB operation limit, cut only seed writes, give each piece its own timestamp and write no marker (`implementation-plan.md:13`; `cli/src/DAL/SQLite/Operation.hs:117-124`, `cli/src/DAL/SQLite/Database.hs:666-671`; `Nodal/GraphKit/Sources/GraphStore/Operation.swift:199`, 214). Both decode CBOR into a whole tree from bytes in memory (`cli/src/DAL/SQLite/CBOR.hs:99`, 109; `Nodal/GraphKit/Sources/GraphStore/CBOR.swift:219-235`).

- **Haskell (`ge`, writer and validator; no object storage, `cli/src/DAL/SQLite/Sync.hs:1-10`).** Groups: key 6, encoding at commit, one timestamp, group validation, change-end finding for replays and exports, `grp_*` columns. Entries: delete the seed cutting, write one entry per change, add the action limit, drop the 64 MiB limit. A cursor decoder is needed only for changes too large to decode as a tree on a Mac; `item` already returns the remaining bytes, so iterating an array from a memory-mapped or blob-read buffer is a small addition. Entries are less work.
- **Swift (GraphKit engine).** Groups: everything above plus run detection on receipt, waits, invalid groups and stray parts, head rounding in the own-remote check, restores and unions, marker rewriting on a new identity, the snapshot builder's run rule, and backfill columns. Entries: streaming download, opening and naming of one-seq segments (the blob path already does this), an SQLite blob byte source, a cursor decoder, and two-pass validate-and-apply. Entries replace protocol logic spread over many rules with local, mechanical I/O code that has a model in the blob code.

On balance entries are less work in both, and the work they need is easier to test: it is local and has no cross-operation states.

### 4.3 Runtime cost

Real sizes, from the drafts (not re-measured): the owner's graph as a log after the import is about 24 MB, about 357,000 actions (oplog-fable, section 2), and smaller today, since `@file-hashes` went (groups-v2 Part 8 item 13). A 100,000-use label merge is about 12.5 MB (mg-fable, Sizes, line 83); deleting a node with 300,000 edges was 19.5 MB and 4.4 s (groups-v2 Part 5). Applying runs at about 1 s per 2 to 4 MiB on this Mac (decision log, Atomic groups, Measured).

| | Groups | Entries |
|---|---|---|
| Memory to apply | one part, at most 4 MiB, decoded as a tree | one action (at most 4 MiB) and a read buffer, with a cursor decoder; the whole entry if decoded as a tree (24 MB of bytes, several times that as a tree) |
| Decode | validate every part, then apply | the same two passes over one row |
| Transaction | one per change (decided) | the same |
| Download of the import | 6 objects of 4 MiB, progress kept per object | 1 object of about 24 MB, resumable by ranged `GET` |
| Upload of the import | 6 `PUT`s, each retried alone | 1 `PUT`, retried whole; a background upload from a file on iOS |
| Requests and listings | one object per part | fewer |
| Compaction | the blocks that contain the change never merge | the same |
| Largest change | bounded by disk (WAL) | bounded by disk and by section 2.8 |

The costs that grow are retries of one large upload on a poor network, and the need for streaming decoding on iOS. Neither matters at the sizes measured: the largest real change is the import, a few tens of MB.

## 5. Edge cases that separate the designs

Devices: Mac A keeps the full log; iPhone P does not; Mac B is a second writer.

1. **A damaged chunk.** A's import is seq 1. Entries: one 24 MB segment; one chunk fails to open, so the object is junk, fetched once more, then invalid. P waits at seq 1 and reports it; A's repair of its own operations uploads it again. Groups: six segments for seqs 1 to 6; if the segment of part 3 is junk, P holds parts 1, 2, 4, 5, 6 in `deferred` and waits the same way. Same outcome; groups keep the other 20 MB downloaded.
2. **A buggy writer.** B writes change 40 with an unsorted removal list in action 200,000. Entries: 40 is invalid and applies as nothing; 41 applies. Groups: if 40 is parts 40 to 45 and part 43 holds the action, 40 to 45 are an invalid group. A wrong stated last seq (B writes 40 and 41 with `[40, 44]`, then ordinary changes at 42 to 44) exists only under groups, and needs the rule that 40 and 41 apply as nothing and 42 to 44 apply. Under entries the nearest bug is writing one change as two entries, which no reader can see under either design.
3. **Partial upload, then a crash.** P's change 41 is 12 MB. Groups: segments 41, 42, 43; P crashes after 41. At start the own-remote check confirms 41 but raises the head only to 40 and uploads 41 to 43 again. Entries: one `PUT` either completed or did not. If it did, the check confirms 41 and raises the head to 41.
4. **A new identity mid-upload.** P is restored from a device backup with changes 41 to 43 unannounced, and the original uploaded segment 41. P renumbers. Groups: 41 to 43 (one group) become 1 to 3, and the marker becomes `[1, 3]`. Entries: 41 to 43 (three changes) become 1 to 3. Same safety; one less thing to rewrite.
5. **Two histories.** A's id holds history H1 at 96 to 100 in the remote; a rollback copy holds H2 there. A restore from the copy refuses at the first seq that differs, under both designs. Under groups, H2 may group differently (one group 96 to 100 against five changes), which the same-operation rule catches at 96 through key 6. Under entries the difference is in the bytes of 96. The lost-range case (`divergence-over-lost-range`) is the same under both.
6. **An unknown format version.** B, upgraded, writes seq 50 in format version 2; P is not upgraded. Entries: 47 to 49 apply, 50 and later wait. Groups: if 47 to 49 carry `[47, 50]` with part 50 in version 2, P can't tell whether 50 continues the run, so it applies none of 47 to 49 and waits at 47. After the upgrade both converge.
7. **A key the reader lacks.** B rotates and seals the segment holding 60 with the new key before P has it. Entries: P applies through 59 and waits at 60. Groups: if 58 to 60 is one group, P can't judge it and waits at 58; if the segment holding 60 also holds an ordinary change after a run that stops short, the run rule makes it wait too.
8. **Compaction across a large change.** A's seqs 1 (the import) and 2 to 16. Entries: segment `1-1` (24 MB) and `2-16`; block 1 to 16 is never merged, since the listed size exceeds 4 MiB, and the compactor never fetches the large one. Groups: segments for parts 1 to 6 and `7-16`; block 1 to 16 is never merged either. Entries list two objects instead of seven.
9. **Restore after a lost range.** The remote lost A's segments for 30 to 35 while A's head is 40; seq 33 was a large change. Entries: a restore from B, which keeps the full log, uploads 30 to 35, one of them a one-seq segment. Groups: if the large change was parts 32 to 34, and an older union left segment 32 in the remote, the restore compares 32, uploads 30, 31, 33 to 35, and every head it writes is rounded to a change end. Same result, more rules to get there.

## 6. Owner decisions it touches, and what was not checked

**Decisions it would reopen or restate:**

- **Design atomic groups now** (decision log, Atomic groups, 2026-10-22). The owner's aim, a large change atomic on every device in version 1, is kept and met more directly. The rule it points to, Changes and groups, would be rewritten, so the owner should confirm that one entry per change replaces groups as the way to meet it. The rejected alternative (an optional field added later) stays rejected.
- **One long transaction per group** (2026-10-29) holds as one long transaction per large change.
- **A change has no size limit** (`changes-and-groups.md:9`, part of the fixed point) and the agent choice `large-change-confirmation`: under section 2.8 (i), version-1 writers refuse changes above a size, which needs the owner. Under (ii), nothing is reopened.
- **Identity `(device, seq)` and tags `(device, seq, index)`** (decision log, Foundations) are kept in words; only what an index counts over grows.
- Not touched: groups question 8 (two histories refuse), 6.5 (never applied in part; easier to state), 6.2 and `blob-size-limit` (the model for one-seq segments), heads and discovery (D1), the envelope and Padmé.

**Not checked:**

- iOS memory limits for engines and background tasks, and whether a 24 MB tree decode would fit; the note assumes a cursor decoder and does not rely on this.
- The SQLite length limit of `direct-sqlite`'s bundled build and of iOS.
- Azure's single-request limit (also unchecked for blobs).
- The size of the owner's graph as a log today; the 24 MB figure is old and too high. It does not decide anything here: the import is over 4 MiB under every estimate, so both designs must handle it as a large change.
- How long a background `URLSession` upload of tens of MB takes on a phone, and how often it is retried.
- The effort figures are judgments from reading the code, not estimates from building.
- No executable model was written: entries have no rule that reads across operations. The existing model of wrong last seqs (groups-models) has no counterpart to check.

## 7. Draft question for the owner

**One log entry per change, instead of groups.** Changing it after the freeze needs a new format version.

Is a change always one log entry, with one seq, one timestamp and its whole action list, instead of a group of operations when it exceeds 4 MiB?

*Recommendation:* yes. Every rule about where a change ends goes, with six open questions, because a head, cut or version vector can then stand at any seq. The cost is that large changes become large objects: both programs need streaming decoding, and a change is bounded by one SQLite row and one upload (about 1 GB and 5 GiB) unless more storage code is built.

*Example:* the import (about 24 MB) is seq 1, uploaded as one segment and applied in one transaction, instead of seqs 1 to 6 marked `[1, 6]`.

*Options:*

- (a) One entry per change; a segment of one seq may be any size; an action is at most 4 MiB. Fewest concepts. Streaming code in both programs; one large upload retried whole.
- (b) Keep groups. Small objects and rows; marker, invalid groups, stray parts and runs stay, with their open questions.
- (c) Entries split across segments: groups' problems one level lower.

*Decisive premise:* every envelope can already be opened one chunk at a time, and a `PUT` is atomic (`encryption.md`, Sealing and opening in pieces; `compaction-and-snapshots.md`, Why deleting is safe). Otherwise chunks with their own validity return. Checked against the specification; iOS memory and uploads were not measured.
