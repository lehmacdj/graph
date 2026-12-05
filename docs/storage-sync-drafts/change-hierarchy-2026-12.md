# The hierarchy of changes, operations and actions (2026-12)

A decision document: it proposes replacing atomic groups with one log entry per change, carried as byte pieces when large. The fixed point is the transaction model ([Changes and groups: The transaction model](../storage-sync-next/changes-and-groups.md#the-transaction-model)). The specification states the rules; this note changes none of them. Paths are relative to `docs/`.

## 1. Summary

**Recommendation: one log entry per change, carried as byte pieces in one-seq segments when it is large.**

- **Change → entry.** A change gets one seq, one timestamp and one validity result. Its tags number its actions across the change: `(device, seq, index)`, whatever the transport.
- **Entry → pieces.** An entry larger than `P` (4 MiB minus 64 KiB) is cut at fixed offsets into at most 1,024 pieces, each the content of a segment named with the seq, its index and the count. Every piece carries the entry's length and the BLAKE3 hashes of all pieces, so a reader checks each piece alone before decoding. A bad piece is an invalid segment; an entry missing a piece is not there yet.
- **The item cap.** Each key of an entry, each value that isn't an array, and each element of one that is, is at most `P`, so no program decodes an item as a stream.

**Why.** Groups put a change's boundary into the meaning layer (key 6, invalid groups, stray parts, runs, waiting on the next operation, heads rounded in about eight places), and a wrong marker makes readers apply a change as nothing while its writer applied it whole. Pieces put the boundary into the byte layer as a completeness check, and a bad piece makes readers wait and report it. Every object and row stays near 4 MiB.

**Main costs.** Both programs keep an entry layer and a piece store for good. The format gains a second segment-content form, a piece name, the hash list and the item cap; "history is complete" and "bytes are not identity" are reworded. Trimming a pieced entry, once a program trims, rewrites every piece.

**The owner's words of 2026-12-05,** relayed by the coordinating agent (reviews/r1-merged.md, a scratch file). What follows each is the note's inference:

1. "re envelop chunks: but then it doesn't really matter what we upload? all we need to do is say that groups can't be processed until the whole group has arrived and then it doesn't matter how big the group is and we can force any segment limit size we care about?" Read as: bounded pieces, assembled and verified before decoding. It doesn't choose fixed offsets (9.2) or one seq per change (9.1).
2. "re sqlite row size limits: why does one sqlite row need to hold the entire group? couldn't a group reference several ops in the sqlite row structure?" Read as: rows are a schema choice.
3. "re uploading why not multipart file uploads for super large groups? though TBH I'm perfectly happy accepting a practical limit of 512mb, though probably with a warning for a smaller size so that I have some notice that I need to add some work around for larger practical sizes if it comes to pass that I start using large sizes" A preference, asked in 9.5. No object exceeds about 4 MiB, so multipart isn't needed.

That tags per change make pieces pure transport is the note's reasoning.

## 2. The design for version 1

### Entries, identity and tags

- An entry is today's operation map without key 6 (`operations.md:45-56`), with one import flag per change (`operations.md:66` goes).
- One seq and one timestamp per change; version vectors, heads, `uploaded_seq` and cuts fall on change boundaries (`identifiers-and-clocks.md:41`, 57, 61-62).
- A tag's index counts over the whole action array; today it counts within an operation (`identifiers-and-clocks.md:43`).
- Validity is per change, from its bytes; an invalid change applies as nothing (`unknown-and-invalid-operations.md:21`).
- A writer tags each action `(device, s, i)` as it is made; the greedy cut and encoding at commit go (`changes-and-groups.md:30-35`). It validates the entry with the reader's code and refuses one over 1,024 pieces.

### Pieces, names and the hash list

`P = 4 MiB − 64 KiB` (4,128,768 bytes); the margin holds a piece's framing and list.

- Every uploaded segment, pieces included, is at most 4 MiB; merged segments follow `segment-cap` (`open-questions.md:209-213`). "The operation limit plus 1 KiB" goes (`object-storage.md:91`).
- An entry of at most `P` stands whole in a segment; a longer one is pieced, into at most 1,024 pieces (about 3.9 GiB).
- **Name:** `<s>-<s>-p<index>-<count>-<tag prefix>.seg` (`object-storage.md:22-23`), index and count 4 digits. A reader skips and reports a name whose seqs differ, whose seq is 0 or at least 2^63, whose count is below 2 or above 1,024, or whose index isn't below its count (`object-storage.md:95`).
- **Content:** `[1, graph id, device, s, s, [index, length, [piece hash ...], bytes]]` in place of `[op bytes ...]` (`object-storage.md:84-89`); the form must match the name's.
- **Checks** (with `object-storage.md:97-102`): `count = ⌈length / P⌉`, `2 ≤ count ≤ 1,024`; `count` hashes of `bytes(32)`; index and count match the name; `bytes` is `P` long, or the remainder in the last piece; BLAKE3 of `bytes` is the list's element `index`.
- **The entry hash** is BLAKE3 of `length` (8 bytes, big-endian) followed by the list. It is computed, not stored, and names one encoding.

### Validity outcomes

- A piece that opens but fails its checks is an invalid segment (`object-storage.md:106`); one that doesn't open is junk.
- A segment holding a whole entry longer than `P`, or a piece stating a length of at most `P`, is an invalid segment in every format version.
- **Item cap.** An item over `P` is not well formed, so under two-phase decoding (`operations.md:20-23`, 37), whose first phase covers the whole entry, the entry has no identity and its segments are invalid. Every failure of well-formedness has that one outcome.
- A reader meeting a larger item or more than 1,024 pieces waits and applies the entry once upgraded. So later programs may raise the cap, raise the piece limit to about 1,900, or apply an over-cap item as nothing, without a format change, by the owner's reasoning for unknown keys (decision 6.5, `storage-sync-decisions.md:248`). Lowering either needs a new object format.
- Otherwise today's table classifies the entry (`unknown-and-invalid-operations.md:7-13`); the `group` reason of `deferred` goes.

### Assembly and the per-piece check

- Pieces are listed and fetched as segments (`discovery-and-upload.md:11-12`), checked alone and stored with their names; a fetched name is skipped.
- Pieces with the same entry hash and index are one piece, whatever their names. When every index of one entry hash is held, the entry is assembled, and its bytes are the writer's.
- **Identity after assembly.** If the assembled entry isn't well formed, has no identity, or names another device or seq than its pieces (as `object-storage.md:101` requires of segments), its pieces are invalid segments.
- A missing, junk or invalid piece leaves the entry not there yet; the reader waits and reports it (`discovery-and-upload.md:34`), and a good copy under any name completes it. Two complete encodings are today's case of two segments holding one seq (`operations.md:153`).
- **The model.** `storage-sync-drafts/pieces-model/assembly.py` enumerates every subset and fetch order of a bucket holding a 3-piece entry, a duplicate, a bad piece, another encoding and a wrong piece: 256 subsets, 109,601 orders (`pieces-model/output.txt`). An assembled entry is always its writer's bytes, a complete good set always assembles, and order never matters; without the per-piece check it fails. It models assembly only.

### Uploading and the own-remote check

- Only the engine uploads (`processes-on-one-device.md:20`). It validates every own entry and checks the pieces it built with the reader's code (`writing-and-applying-changes.md:21`). Every seq ends a change (`discovery-and-upload.md:56-65`); pieces go up in index order, after the blobs they refer to (`discovery-and-upload.md:71-74`).
- `uploaded_key` (`local-database.md:178`) lists every name of a pieced last entry (`copies-and-device-identity.md:63`).
- The check compares by the same-operation rule (`copies-and-device-identity.md:61`): pieces of the local entry hash are its own; above `uploaded_seq`, pieces of another entry hash are a copy (`copies-and-device-identity.md:67-70`). A pieced seq is confirmed once all its pieces are.

### Compaction

- A block containing a seq with any piece segment listed is not covered (`compaction-and-snapshots.md:26`), so it is never merged, even if a whole segment holds that seq too. Compaction never compares a pieced encoding and never reports `copy diverged` there (`compaction-and-snapshots.md:28`); restores and unions do.
- A compactor never deletes a piece segment in version 1, a clause the deletion rule needs (`compaction-and-snapshots.md:51-66`), changeable without a format version (`compaction-and-snapshots.md:279-283`).

### Recovery

- Restores and unions compare every seq both sides hold (`rebuilding-and-recovery.md:63`, 109); a pieced seq is held when any piece is. Equal lists mean equal bytes, even in a lost piece; a complete differing set is compared action by action; otherwise the restore refuses, naming the seq.
- A full-log device's listing (`copies-and-device-identity.md:61`, 85-86) and every head written into a status (`rebuilding-and-recovery.md:65-67`; `devices-and-the-directory.md:26`, 69-83) count a pieced seq only when one encoding's set is complete.
- A new identity re-encodes a large unannounced entry as new pieces (`cli/src/DAL/SQLite/Database.hs:774`, `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:405`). Exports write piece files (`rebuilding-and-recovery.md:132-144`).

### The local schema

The schema is shared by `ge` and the engine (`local-database.md:46`).

- `op` and `deferred` gain `entry_length`, and hold `bytes` (at most `P`; today `NOT NULL`, `local-database.md:65`) or `entry_hash`.
- One store for every large entry: `piece_set(id, device, seq, entry_hash, length, hash list)`, `piece(set, idx, bytes)`, `piece_name(name, set)`. A writer buffers actions in rows of its transaction and writes pieces at commit; today both programs hold a change in memory (`cli/src/DAL/SQLite/Database.hs:617`, `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:840-841`).
- A set is kept while an `op` or `deferred` row uses it, or while it is incomplete and the device lacks the seq (so backfill keeps partial sets, `compaction-and-snapshots.md:257`). Other sets go when rows change: applying, announcing (`local-database.md:207-209`), snapshot loads (`compaction-and-snapshots.md:240`, 246), rebuilds and turning the full log off (`local-database.md:221`).

### The decoding window

- The entry layer decodes each item with today's code, at its depth, from a window of the next `P` bytes copied across pieces. An item that doesn't end within it is over the cap, and no declared count can reserve more than the window (`Nodal/GraphKit/Sources/GraphStore/CBOR.swift:260-275`).
- Both decoders already decode one item internally (`cli/src/DAL/SQLite/CBOR.hs:107-109`, not exported; `CBOR.swift:229-290`). Their difference on a count past the buffer (`CBOR.swift:260-272`, `CBOR.hs:129-157`) is harmless under the single outcome.
- A large entry is checked in one pass and applied in a second, in its own transaction under `long-write.lock`, as a group is (`writing-and-applying-changes.md:57-59`, 73, 87-109).

## 3. Comparison with groups

### Lasting concepts and exceptions

| | Groups (today's text) | Entries in pieces |
|---|---|---|
| Boundaries | changes and seqs differ; a change's end is found by a rule | every seq is a change |
| Format | key 6; timestamp and flag repeated per part | piece form, name and hash list; item cap; 1,024 pieces |
| Validity | per operation and per group; invalid groups; stray parts | per change |
| Incomplete | a run short of its last part, judged with the next operation | a missing piece, seen in the listing |
| Heads, cuts | rounded to change ends in about eight places | the same places test a pieced seq for completeness |
| Permanent rules reworded | none | "history is complete", "bytes are not identity" |
| Exceptions | stray part, invalid group, run at log end, wrong stated last, waiting on the next operation | two content forms; form by length; segments holding no operation |
| Local code kept | group logic | entry layer and piece store |

### Effort

Neither program has groups; both cut only seed writes (`implementation-plan.md:13`; `cli/src/DAL/SQLite/Database.hs:627-699`; `Nodal/GraphKit/Sources/GraphStore/GraphStore.swift:822-876`). Not estimated in time.

| | Groups | Entries |
|---|---|---|
| `ge` | key 6, encoding at commit, group validation, `grp_*` columns, markers on renumbering | change-level tags, entry layer, piece store, piece exports |
| Engine | the above, plus runs, waits, invalid groups, stray parts, head rounding in recovery, replay, snapshots | the above, plus pieces in upload, discovery, the own-remote check, restores, backfill; assembly |

### Runtime

From the drafts and decision log, not re-measured: the owner's graph is about 24 MB as a log (`storage-sync-decisions.md:288`); the largest mergeable label is about 50 KB (`storage-sync-decisions.md:74`); applying a large change grows the WAL about twelvefold (groups-opus, Part 3).

| | Groups | Entries |
|---|---|---|
| Largest object | about 4 MiB | about 4 MiB |
| Reader memory | one 4 MiB part as a tree | one item, from a window of `P` |
| Largest change | bounded by disk | 1,024 pieces, about 3.9 GiB |
| Compaction, 4 MiB cap | blocks around a large change don't merge (`compaction-and-snapshots.md:29`) | the same |

### Edge cases that separate the designs

A damaged object, a bad action, ill-formed bytes, duplicate pieces, a crash or rotation mid-upload and unknown kinds play out alike. These differ (Mac B writes; iPhone P lacks the full log):

1. **A bug in the cut.** Groups: readers apply the change as nothing while B applied it whole, for good (`storage-sync-drafts/groups-questions-2026-12.md`, section B). Entries: readers wait and report it; a restore from B repairs it if B's stored pieces are good, otherwise, or from P, readers wait for good.
2. **An unknown format version after a broken run:** groups wait; entries have no runs.
3. **Two histories differing only in a lost part, stamped and cut alike** (rare; otherwise a surviving part's timestamp differs): groups splice; entries refuse.
4. **A change over 1,024 pieces:** groups write it; entries need newer programs.
5. **A 16 MiB `segment-cap`:** a group under 16 MiB merges; a pieced change never.
6. **Trimming, by a later program:** groups rewrite one part in compaction; entries rewrite every piece outside it.

## 4. Spec and decision-log impact

### Open questions

- **Disappear:** `group-marker`, `group-wrong-last`, `change-timestamps`, `operation-limit-scope`, `replay-run-at-log-end`, `snapshot-run-at-log-end`.
- **Replaced:** `groups-design-base` by `change-entries`; `operation-limit` by `action-limit`.
- **Added:** `large-entry-cut`, `large-entry-pieces`, `change-size-ceiling`. Net three fewer.
- **Changed:** `operation-encoding`, `segment-cap`, `segment-target-size`, `compaction-permanent-points`, `compaction-design-base`, `trimmed-is-more-reduced`, `undecodable-operations`, `object-names`, `random-or-deterministic-sealing`, `divergence-over-lost-range`, `one-command-one-change`, `import-flag-key`, `check-change-when-written`, `op-clock-columns`, `chunked-data-later`, `re-encrypt-after-rotation`.
- **Agent choices:** `ios-large-groups` and `long-write-lock` reworded (`choices-made-by-agents.md:52-55`); `large-change-confirmation` replaced by `change-size-ceiling`; a new `large-change-warning` after 64 MiB, an agent's number.

### Owner decisions touched

- **History is complete** (`compaction-and-snapshots.md:7`, permanent): "holds", in both sentences, means "whole, or as a complete set of pieces".
- **Bytes are not identity** (`operations.md:163`, `storage-sync-decisions.md:217`, permanent): hashes of bytes are allowed only in segments and snapshots, "which are rewritten"; pieces carry unkeyed hashes that compaction never rewrites, so the rule needs a clause for them.
- **Design atomic groups now** (`storage-sync-decisions.md:259`): the aim stays; the rule is rewritten.
- **Inline content of any size** (R5, `storage-sync-decisions.md:161-162`) is limited to `P` until raised; today it is bounded "in practice by the operation limit" (`operations.md:110`).
- **Chunked data stays cheap** (6.2, `storage-sync-decisions.md:246`): about 121,000 chunk hashes fit one action.
- **Two histories refuse** (`storage-sync-decisions.md:213`): extended to a partly lost pieced seq.
- "A change has no size limit" (`changes-and-groups.md:9`) is spec text and an agent choice (`choices-made-by-agents.md:42-48`), not an owner decision.

### Spec text that changes, by chapter

- **Changes and groups:** the group sections go (`changes-and-groups.md:9-10`, 22-80).
- **Operations:** key 6, the import flag across parts, the operation limit and its scope, "no other change is refused for its size", "bytes are not identity" (`operations.md:3`, 22, 53-66, 110, 125-131, 163).
- **Object storage:** piece form, names, checks, size rule (`object-storage.md:13`, 22, 84-106).
- **Identifiers and clocks:** one seq and timestamp per change; tags over the change (`identifiers-and-clocks.md:41-43`, 57-72).
- **Writing and applying, unknown and invalid:** one entry per change; group checks, runs, stray parts and triggers go (`writing-and-applying-changes.md:3-15`, 21, 37-61, 71-75, 89-110; `unknown-and-invalid-operations.md:19-21`, 30-40).
- **Local database:** `grp_*` go; the piece store and lifecycle (`local-database.md:65-67`, 113-116, 159, 178, 207-221).
- **Discovery, copies, devices, rebuilding:** piece names, `uploaded_key`, the own-remote check, completeness, heads, exports (`discovery-and-upload.md:11-93`; `copies-and-device-identity.md:30-94`; `devices-and-the-directory.md:26-83`; `rebuilding-and-recovery.md:17-144`).
- **Compaction and snapshots:** history is complete, coverage, deletion, run rules (`compaction-and-snapshots.md:7`, 26-66, 111, 206-261, 274-277).
- **Elsewhere:** `data-conflicts-in-use.md:90`, `commands-and-configuration.md:125`, `encryption.md:195-196`, 295, `blobs.md:22`, `merge-semantics.md:112`, `imports-types-and-migration.md:112`, `processes-on-one-device.md:68`, `implementation-plan.md:41-75`.

## 5. Questions for the owner

Five questions in dependency order. 9.1 to 9.4 replace `groups-design-base`, the group questions and `operation-limit` at the head of "Before the format is frozen". 9.5 could be an agent choice; it answers your preference.

### 9.1 A change is one log entry

*Changing it later:* a new object format (`ops/v2/`).

Does each change get one seq and one timestamp, with tags numbering its actions across the change, instead of a group of operations with a seq each? Large changes then travel as pieces (9.2, 9.3), and two permanent rules are reworded: "history is complete" counts a complete set of pieces, and "bytes are not identity" allows their hashes, so a purge rewrites pieces too (`storage-sync-decisions.md:217`).

*Recommendation:* yes. Atomic large changes (`storage-sync-decisions.md:259`) and a 24 MB import (`storage-sync-decisions.md:288`) rule out refusing them. Entries remove every rule about where a change ends. Tradeoff: both programs keep an entry layer and piece store.

*Edge cases:*

- A bug in B's cut: groups apply the change as nothing on readers while B applied it whole, silently; entries make readers wait and report it, for good unless B's good bytes are restored.
- An unknown format version after a broken run: groups wait; entries have no runs.
- Two histories differing only in a lost part, stamped alike (rare): groups splice; entries refuse.
- With pieces as segments (9.3 a): a change over 1,024 pieces needs newer programs; a later trim rewrites every piece outside compaction, not one part; under a 16 MiB `segment-cap` a pieced change never merges.

*Options:*

- (a) Entries. Lasting: pieces, the rewordings, the entry layer and piece store. Effort: those, and completeness tests where groups round heads. Runtime: one item in memory.
- (b) Groups. Lasting: the marker and its exceptions. Effort: group logic in both programs, head rounding in eight places. Runtime: one part in memory.

*Decisive premise:* a judgment that the entry layer is less lasting complexity than group logic. Both decoders have an internal one-item decoder (`cli/src/DAL/SQLite/CBOR.hs:107-109`, `Nodal/GraphKit/Sources/GraphStore/CBOR.swift:229-290`), read, not run; the rest is unbuilt.

### 9.2 How a large entry is cut

*Changing it later:* a new object format (`ops/v2/`).

Are a large entry's pieces cut at fixed offsets of its one encoding, or at action boundaries with each piece framed to decode alone, and if so, is the cut fixed by the format?

*Recommendation:* (a). Tradeoff: readers need the entry layer instead of decoding each piece alone.

*Example:* A's 24 MB import. (a): six pieces of 4 MiB minus 64 KiB, whatever the actions. (b): two programs may cut differently, so a restore meeting another cut must compare action by action, which it can't for a lost piece. (c): one cut, checked after assembly.

*Options:*

- (a) Fixed offsets. Lasting: one encoding, each piece checked by length alone, in any format version. Effort: the entry layer reads items across pieces. Runtime: a 4 MiB window.
- (b) Action boundaries, any cut. Lasting: many encodings of one change; a same-operation rule over differently cut lists; a list that no longer proves two histories. Effort: today's decoders per piece. Runtime: one piece in memory.
- (c) Action boundaries, a greedy cut fixed by the format. Lasting: one encoding; a header per piece; a cut rule checked after assembly; framing tied to the action array, so a later version with another large array needs a new piece form. Effort: today's decoders per piece. Runtime: one piece in memory.

While each piece carries the list (9.3 a), trimming rewrites every piece under all three.

*Decisive premise:* a judgment, not measured, that (a)'s entry layer is less lasting complexity than (c)'s cut rule, headers and framing tied to version 1's action array. Neither is built.

### 9.3 Where pieces live

*Changing it later:* a new object format (`ops/v2/`).

Is each piece a segment of its own, named with the seq, its index and the count and carrying the list of piece hashes, or does the entry's segment list piece objects by hash?

*Recommendation:* (a). Tradeoff: at most 1,024 pieces, about 3.9 GiB, per change, which later programs may raise to about 1,900.

*Example:* A's 24 MB import at seq 1. (a): six segments `…-p0000-0006-…` to `…-p0005-0006-…`. (b): seq 1's segment lists six hashes, and six objects sit under a new prefix.

*Edge case:* the remote loses part of a change of another history. Under (a) any surviving piece carries the list, so a restore refuses. Under (b) a restore refuses if the list segment survives, and misses the difference, as under groups, if it is lost.

*Options:*

- (a) Piece segments. Lasting: a second content form and name; the piece limit; segments holding no operation, so a deletion clause; `uploaded_key` a list. Effort: names in listings, compaction and exports. Runtime: blocks around a pieced seq never merge.
- (b) Piece list and piece objects. Lasting: an object kind and prefix; piece rules in restores, exports, `verify-backup` and the format check (`discovery-and-upload.md:50`); a rule for unused pieces once a program trims or purges. Effort: the new kind. Runtime: no limit beyond one list segment; one `uploaded_key` name; blocks merge; trimming rewrites pieces from the trimmed action on.

The assembly model covers (a) only (`pieces-model/output.txt`).

*Decisive premise:* a judgment, not measured, that (a)'s second content form, deletion clause and list of names are less lasting complexity than (b)'s object kind, prefix and piece rules. Under a 4 MiB cap groups don't merge those blocks either (`compaction-and-snapshots.md:29`).

### 9.4 A bound on one item

*Changing it later:* raising it needs only new programs, while older readers wait at larger items, reporting invalid segments rather than "upgrade needed"; lowering it needs a new object format (`ops/v2/`).

Must each key of an entry, each value that isn't an array, and each element of one that is (so each action) be at most 4 MiB minus 64 KiB, an item over it counting as bytes that aren't well formed?

*Recommendation:* yes. No program then reads an item as a stream. Tradeoff: inline content of any size (R5, `storage-sync-decisions.md:161-162`) is limited to about 4 MiB, and a chunked set-data to about 121,000 chunks (6.2), until raised; later versions keep large data in arrays.

*Example:* a set-data with 5 MiB inline leaves its change without identity; readers wait, as for any ill-formed bytes. A later program may apply it as nothing instead, without a format change, as for unknown keys (`storage-sync-decisions.md:248`).

*Options:*

- (a) 4 MiB minus 64 KiB. Lasting: one number, the piece size. Effort: one check per item. Runtime: a replaces list fits about 100,000 versions (`operations.md:129`).
- (b) 1 MiB, raisable to (a) later. Lasting: a second number. Effort: the same. Runtime: no memory saved; a replaces list fits about 25,000 versions.
- (c) No bound. Lasting: a streaming checker in both programs, with streaming comparison and re-encoding. Effort: large. Runtime: a replaces list is bounded only by the entry.

*Decisive premise:* writers put content over 1 KiB in a blob by convention (`storage-sync-decisions.md:161`), so the bound refuses no inline content a writer makes. Today inline content is bounded "in practice by the operation limit" (`operations.md:110`), assumed 4 MiB (`open-questions.md:12`). Neither program writes it yet (`cli/src/DAL/SQLite/Operation.hs:177-179`, `Nodal/GraphKit/Sources/GraphStore/Operation.swift:62-70`).

### 9.5 The largest change a writer makes

*Changing it later:* nothing; it is writer policy.

Do version-1 writers refuse a change over 512 MiB?

You wrote that you are "perfectly happy accepting a practical limit of 512mb, though probably with a warning for a smaller size". *Recommendation:* yes. Readers accept up to 1,024 pieces, about 3.9 GiB, so raising it needs only new programs. Tradeoff: an import of a graph over 512 MiB of actions can't be made (`imports-types-and-migration.md:112`), the reason the agent choice of no limit rejected caps (`choices-made-by-agents.md:42-48`). A warning at 64 MiB comes first, an agent choice.

*Example:* your graph was estimated at about 24 MB as a log (`storage-sync-decisions.md:288`, not re-measured). A 512 MiB change would grow the WAL by about 6 GB on every device, by the twelvefold growth measured on this Mac (`storage-sync-drafts/groups-opus.md:180-188`), and take minutes to apply.

*Options:*

- (a) Refuse over 512 MiB. Lasting: one number in the writers. Effort: writers that buffer a change in rows, and a readable error. Runtime: none.
- (b) Refuse only at 1,024 pieces. Lasting: none beyond 9.3. Effort: the same writers. Runtime: every device applies up to 3.9 GiB; the free-space check is the only bound.

*Decisive premise:* every object and row stays within about 4 MiB, so the limit is only about cost on every device. iOS apply times are not measured; a phone that can't apply 512 MiB would argue for less.

## 6. Deferred until trimming or purging is designed

Trimming is in the format and off in version 1; a later program may enable it without a new format version (`compaction-and-snapshots.md:97`; `storage-sync-decisions.md:166`). These issues arise only then, are open, and must be designed with trimming or purging:

- trimmed forms in the own-remote check, including an incomplete set of another entry hash at `uploaded_seq`;
- restores and unions meeting a trimmed set that has lost a piece;
- superseded piece sets, and the deletion rule by which a more reduced set or whole entry outranks them;
- merging differently trimmed forms into a most reduced form (`operations.md:159`), and what version 1 must do about it;
- per-piece trimming, since every piece carries the list;
- re-sealing pieces after a rotation (`re-encrypt-after-rotation`);
- purging an entry's pieces and the local rows that name it by entry hash.

## 7. Review history

Nine rounds reviewed this note (Opus and Neon each round, Astra in round 1). They found and fixed these design bugs: an assembly rule under which a bad piece could block a good set (replaced by the per-piece check against the hash list, confirmed by the model); a splice over a partly lost pieced seq; decoders disagreeing on which failure comes first; a whole entry over `P` whose validity depended on how it travelled; a false copy in the own-remote check; orphaned and shared piece rows; a missing identity check after assembly; compaction merging over a pieced history; and an unbounded decoding window. The jj commits of revisions 1 to 10 hold the full text and every response.
