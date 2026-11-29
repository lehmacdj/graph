# Atomic groups, version 2

This updates [groups-combined.md](groups-combined.md) (2026-10-29) to be consistent with every decision in [storage-sync-decisions.md](../storage-sync-decisions.md) through 2026-11-04. The source drafts [groups-fable.md](groups-fable.md) and [groups-opus.md](groups-opus.md) are still the source of the apply-rate measurements cited here.

The decisions that change this design most:

- **One long transaction per group** (Atomic groups, question 1, 2026-10-29).
- **The operation log is the definitive copy** (2026-11-02 to 2026-11-04). Local graphs write operations too. Seeds, re-seeding and joins are gone. A lost remote is restored from a log (`ge sync restore`), and merging two graphs is the union of their logs. The node-file import is the only large writer, and it carries the import flag on its operations. A device that keeps the full log rebuilds by replaying its own `op` rows. A new device that keeps the full log loads a snapshot and backfills the history below it. The purge rules (redacted actions, the same-operation rule, never un-redact) were frozen in version 1 (withdrawn 2026-11-24, see below).
- **Heads** (batch 5, D1 to D10, 2026-11-04). Each device's status carries a head, the seq through which its operations are announced. Readers apply nothing above a head, and only announcements raise a head. Restores and unions write statuses (D10). Devices are retired (`ge sync retire [--force]`) or paused.
- **Times** (T2 to T5, 2026-11-02 and 2026-11-03). Node times are cached from operations. Add-node has an optional time field. A flag on an operation says its clock counts for no node's times.
- **URL imports** (3.4 answers, 2026-11-04). An import belongs to the command that names it, also inside `at`.
- **Multi-value data** (batch 2) and the conflicts answers of 2026-11-03: data versions are tags.

Part 1 is specification text for `docs/storage-sync.md`, normative. Each subsection names the spec section it belongs to. Where the spec section is itself being rewritten by another draft (the op-log rewrite, devices, compaction-v2), the subsection says so. Parts 2 to 9 are not spec text: what changed and why, what is permanent, the analysis of the new interactions, numbers, what happened to the old questions, the open questions, problems found, and test notes.

**Reconciled 2026-11-04** with [compaction-v2.md](compaction-v2.md), [devices.md](devices.md) and [encryption-v2.md](encryption-v2.md). Each change is marked "Reconciled 2026-11-04" where it is made:

- Compaction-v2 question 1 (b) now raises heads only to the end of the last whole change the restorer holds (Part 8 item 1 is fixed there). Devices.md's start-up check now rounds down to a change end (Part 8 item 2 is fixed there).
- A union writes statuses only for device ids that the remote does not know (Restores and unions), matching compaction-v2.
- Part 8 item 4 (the union's splice of two histories) is now open question 8, since it changes a recorded decision.
- Question 7 now notes how it relates to compaction-v2 question 7.
- The import also carries the type and extension edges that types-extensions.md proposes (Part 4).

**Refined 2026-11-14** after a review against the decision log, the spec, the code and the sibling drafts. Each change is marked "Refined 2026-11-14" where it is made:

- Question 3 said both implementations already encode parts at commit. They do not: both encode each seed part when it fills (`recordAction` in `cli/src/DAL/SQLite/Database.hs`, `WriteTransaction.record` in GraphKit). The cost of `[first, last]` is restated, and so are its size and what `continues` can and cannot tell from one operation. The recommendation is unchanged.
- Question 4 gains option (d), waiting on the database itself with no lock file, and says that the lock file is itself not decided.
- Question 6: the time guessed for a 16 MiB group on a phone is 8 to 16 s, not 8 s, and applying in the foreground blocks the user's own edits for that long.
- Question 7 (a) said what a purge may not do, but not how to purge content that sits in an invalid or partly decoded change. It now does.
- Question 8 now says when the case can arise at all. Under oplog-v2's proposed union it arises only in a restore into a remote that lost part of a device's history, or if a union announces operations above the head of an id the remote knows.
- New question 9: a group whose `last` is wrong can swallow later changes or hold its device back for good. New question 10: validating own changes when they are written (it was Part 8 item 9).
- Part 1: a worked example of where changes start; key 6's size when cutting; each waiter needs its own descriptor on the lock file; a retried upload after a crash writes the same keys; the stray-part rule covers restores as well as unions.
- Part 8 gains items 14 to 17.

**Reconciled 2026-11-16** with the refined [oplog-v2.md](oplog-v2.md): question 8 ("When it can arise") and Restores and unions described oplog-v2's first merge step 3; each now points to oplog-v2 question 8's second case. Marked "Reconciled 2026-11-16" where made.

**Reconciled 2026-11-24** with three owner decisions of that day (decision log: "Purging comes later, and version 1 freezes nothing about it", "6.5 Unknown and invalid operations", "When a set-data carries its content inline"; [review-findings-questions.md](review-findings-questions.md) questions 1 to 3). Each change is marked "2026-11-24" where it is made:

- Version 1 has no redaction; action kind 0 is reserved. The only reduced form of a part is the trimmed one, which never changes validity. Question 7 is moot; Part 4's purges inside a group and Part 8 item 6 are marked.
- An operation is never applied in part. A change holding an operation with an action kind or key the reader does not know waits whole in `deferred` until an upgrade, like one of an unknown format version, and so does everything after it from that device. Re-applying kept parts after an upgrade goes, from Part 1 (Unknown parts, the amendment to Unknown data is preserved, Local database, Applying a change) and Part 4 (Backfill). Part 8 item 16 is resolved.
- Key 4 may hold inline content of any size; 1 KiB is the writers' default (Encoding, sizes).

## Summary

A **change** is everything one command or app action changed, made in one local transaction. A change is one operation when it fits in 4 MiB. Otherwise it is a **group**: consecutive operations of one device, each carrying key 6 `[first seq, last seq]` and all carrying the change's one timestamp. Readers apply a change whole, in one transaction.

Heads make most of the old draft's machinery for incomplete groups unnecessary. A device announces only at change boundaries, and readers never fetch or apply above a head. So a reader holds part of a change only for the moments between downloading two segments of one announced change. Stranded partial groups cannot form, the `change incomplete` notice goes, and "the end of the last change uploaded whole" is just `uploaded_seq`. The seed writes and the join's waits go with seeds and joins.

What is new is that more paths now move groups around: unions and restores upload other devices' groups, backfill stores them without applying them, rebuilds replay them from the local log, and an upgrade applies changes that waited for it. (2026-11-24: this listed purges redacting actions inside groups; version 1 has no redaction.) Each path either applies whole changes or never applies at all. One new requirement falls out: any head written for a device other than the writer itself (a restore, a union, compaction-v2's proposed head raise) must stand at the end of a change.

Six questions remain open in updated form: the operation limit, timestamps per change or per part, the marker, blocked writers, a confirmation for large changes, and large groups on iOS. Two were new on 2026-11-04: whether a redaction may make an invalid operation valid, which can split devices on a whole group (question 7, moot 2026-11-24: version 1 has no redaction); and how a union treats a device id with two histories (question 8). Two more were added on 2026-11-14: what a reader does with a group whose stated last seq is wrong (question 9), and whether writers validate their own changes when they write them (question 10). Questions 1 to 3 and 9 fix permanent format rules (and 7 did, until it became moot on 2026-11-24), so they must be answered before the freeze. Questions 4 to 6 and 10 are policy and can change later. Question 8 is a rule of restores and unions, not of the format.

## Part 1: specification text

### Operations (replaces the opening paragraph "An operation is one transaction …")

A **change** is everything a single CLI command or app action changed, made in one local transaction. A change is written as one **operation** or, when it does not fit in one, as a **group** of consecutive operations of its device (see Groups). Every device applies a change whole, in one transaction, so no device ever sees part of a change or bases an edit on part of one.

Commands that run other commands make one change per command they run. Each command of a `;` sequence is its own change. `at p cmd` runs `cmd` at each target of `p` as a change of its own, and a URL that a command's path names is imported in that command's change, at each target inside `at` (decision 3.4, U1 and U2).

### Encoding, operation table (new row)

| Key | Field | Type |
|---|---|---|
| 6 | group: `[first seq, last seq]` of the change this operation is part of; absent when the operation is a whole change | array of two uint |

### Encoding, sizes (replaces "Actions apply in array order … are split (see Seed operations)")

Actions apply in array order, so an operation may remove a tag that an earlier action of the same operation added. An operation is at most 4 MiB (4,194,304 bytes) encoded (**permanent**; a larger operation is invalid; open question 1). This bounds what a reader must hold and decode at once, and it is the size writers cut changes at.

Every version-1 action is far below it. An edge or node action is three node ids and a tag at most. An add-node with its time field is a few dozen bytes. A set-data carries a hash, a size, inline content (writers include it for content of at most 1 KiB by default; key 4 may hold any size, bounded only by this limit, 2026-11-24) and a replaces list, which lists only the versions live on the writer, so it is as long as the number of concurrent versions. A removal whose tag list would not fit is written as several removals of the same fact in the same change, each listing a disjoint run of the tags. So no change is refused for its size. (Refined 2026-11-14: the one action that cannot be divided is a set-data whose replaces list alone passes 4 MiB. A tag is about 30 bytes, so that needs a node with more than about 100,000 concurrent data versions. Such a write is refused with a readable error that keeps the code.)

### Groups (new subsection after Encoding)

A **group** is a run of at least two consecutive operations of one device, seq `first` through `last`, that together are one change. Each of them is a **part** and carries `[first, last]` under key 6. An operation that is a whole change carries no key 6. Every part carries the change's timestamp (keys 3 and 4), the same in every part (open question 2). The value `[first, last]` must have `first < last` and `first ≤ seq ≤ last`, or the operation is invalid.

**Writing a change.** All parts of a group are written in the change's one local transaction. The change's actions, in the order the change makes them, are cut greedily into parts: each part takes the next actions as long as its encoding, key 6 included, stays within 4 MiB. A writer cuts before it knows the change's last seq, and key 6 takes 4 to 20 bytes depending on the two seqs, so it allows key 6 its largest size (20 bytes) when it measures a part (Refined 2026-11-14). Implementations need not cut at the same places, and a reader must not assume where the cuts are. A change's actions apply in order, the operations in seq order and each operation's actions in array order. A part may therefore remove a tag that an earlier part of the same change added. A tag refers to the operation that holds its add action, as before. A set-data in a later part may list a version set in an earlier part as replaced.

**Where changes start.** A device's operations divide into changes from seq 1 on, and the division depends only on their bytes. The change that starts at seq `b` is the group `b` through `l` when operation `b` is valid and carries `[b, l]`, and operation `b` alone otherwise. The next change starts after it. Every reader therefore agrees where each change starts and ends. A version vector entry for a device only ever stands at the end of a change of that device: in the local database, in a snapshot, and in a status.

**Valid groups.** A group `b` through `l` is valid when every operation from `b` to `l` is valid, carries exactly `[b, l]`, and carries the same timestamp as operation `b`. An invalid group is applied as if each of its operations had no actions: the version vector advances to `l`, each of them counts as an invalid operation, and the clock does not move. An operation that carries key 6 with a `first` other than its own seq and stands where a change starts (a **stray part**) is a change by itself, applied as if it had no actions. Applying nothing is invisible, so these rules need no atomicity. They make every reader treat bad bytes alike.

Example (Refined 2026-11-14). A device's operations 7 to 12 are: 7 with no key 6; 8, 9 and 10 each carrying `[8, 10]` and one timestamp; 11 carrying `[11, 12]`; and 12, damaged, with a text under key 6 where the array of two seqs should be. Operation 7 is a change by itself. Operations 8 to 10 are a valid group and apply together. Operation 11 is valid and carries `[11, 12]`, so the change that starts at 11 is the group 11 through 12. Operation 12 is invalid, so the group is invalid: 11 and 12 apply as nothing and the version vector advances to 12. Had 11 been the damaged one and 12 intact, 11 would be a change by itself, applied as nothing, and 12 (carrying `[11, 12]`, standing where a change starts, and not its group's first part) would be a stray part, also applied as nothing. Either way every reader ends at 12 with neither applied.

The rule takes operation `b`'s word for where its group ends. Open question 9 asks what happens when that word is wrong.

**Forms of a part.** A part's trimmed form (see Forms of an operation, compaction-v2) is the same operation as the part. Trimming a part never changes keys 0 to 4 or 6, nor the length of its action array, so it changes neither where changes start nor whether a group is valid: key 4 is optional, and a trimmed form exists only for a consistent key 4, so the trimmed form is valid exactly when the original is. A reader applies a group from whatever form of each part it holds. (2026-11-24: this covered redacted forms too, with the proviso of open question 7; version 1 has no redaction, so the question is moot.)

**The import flag.** The flag that says an operation's clock counts for no node's times is read per operation. A writer sets it on every part of a change it marks. Parts need not agree for the group to be valid: the flag decides only which node times each part's actions give, and the change still applies whole.

**Unknown parts.** A part of an unknown format version holds back its change, and every later operation of its device, until an upgrade, as any operation of an unknown version does. So does a part in a segment that needs a key the reader does not hold, and so does a part with an action kind or a map key the reader does not know (6.5, 2026-11-24: an operation is never applied in part; this said that such a part is applied with its known actions and kept in `op`).

**History.** A change is one event at its timestamp. A consistent cut of the history at a time `T` holds the changes whose timestamp is at or before `T`, and so never holds part of a change. Because a change that could have seen another has the larger timestamp, a cut never holds an effect without its cause.

### Identifiers and clocks (addition after the local event rule)

A change is one local event of the clock, however many operations it is written as. Every operation of a group carries the change's timestamp, and the clock state advances once, in the transaction that writes the change. Timestamps therefore order changes totally, by `(wall, counter, device)`. A device never gives two changes one timestamp; two operations of one device with one timestamp are parts of one group, ordered by seq. A reader applies the receive rule once per change and judges a change against `maxDrift` once. A time on an add-node later than its operation's timestamp is clamped to the change's timestamp (T5).

### Invalid operations and unknown data (amendments)

Replace "Validity depends only on an operation's bytes" with "Validity depends only on bytes: an operation's own, and for a change written as a group the bytes of all its parts".

Replace "the engine decodes and validates every own operation before uploading it" with "the engine decodes and validates every own operation before uploading it and, before uploading the first part of a group, the whole group: every part from `first` to `last` is in `op`, each is valid, and all carry exactly `[first, last]` and one timestamp". An own group that fails is a writer bug, treated like an invalid own operation.

Replace in Unknown data is preserved the rule for an operation with an action kind or key the reader does not know ("the known actions are applied, and the whole operation is applied again from its kept bytes after an upgrade") with: such an operation is not applied at all. It waits in `deferred` with the rest of its change, and the device's later operations wait behind it, as for an unknown format version, until an upgrade lets the change apply whole (6.5, 2026-11-24). (This replaces the amendment that kept parts of one change are applied again after an upgrade in one transaction: nothing is applied in part, so nothing is applied again.)

### Local database (amends the opening paragraph's last sentence, "Long transactions … are split …")

A transaction holds the write lock for at most about a second, with one exception: a transaction that writes or applies one change too large for that, which must be one transaction because the change must appear whole. These are:

- a command or app action whose change is large;
- applying another device's group, including groups that a union or a restore brings in;
- replaying a group from the local log during a rebuild;
- applying, after an upgrade, a group that waited for it (2026-11-24: this was "re-applying a kept group after an upgrade");
- taking a new identity when many own operations must be re-numbered (a synced graph with a large backlog not yet announced).

Everything else that takes long is split: changes of one operation are applied in batches of about a second; received parts are stored in short transactions; snapshot loads and backfill insert in batches. The node-file import writes its graph in a directory that no other process opens until it is complete, so its long transaction blocks no one.

**Long writes are announced.** A process that holds the write lock (after its `BEGIN IMMEDIATE`) takes an exclusive `flock` on `<graph>/long-write.lock` as soon as it knows its transaction may be long, and keeps it until the transaction ends. It knows this before applying a group, when the change it writes starts its second part, and at the start of the other long transactions above. Only the holder of the write lock asks for the file exclusively, and no process holds it shared while it waits for the database, so taking it cannot deadlock. A process whose `BEGIN IMMEDIATE` fails after the busy timeout (5 seconds) tries a shared lock on the file without blocking. If it gets it, no long write is running: it releases it and fails as before ("database is locked"). Otherwise it says what it waits for ("waiting for a large change to the graph to finish being written; this can take minutes"), waits interruptibly for a shared lock, releases it at once, and begins again (open question 4). Like the engine lock, it is a file so that the kernel releases it when its holder crashes, and it is not a channel.

Refined 2026-11-14, three notes on this paragraph. First, `flock` locks belong to an open file description, so every connection that may wait opens the file itself. The iOS app's reading and writing connection and its engine are in one process, and they would not exclude each other through one shared descriptor. Second, a transaction that runs over the busy timeout before it knows it is long (a command that computes for more than 5 seconds before it writes its second part) still makes waiters fail with "database is locked", as today. Third, the lock file itself is not a recorded decision. The decision log lists it as assumed, awaiting confirmation, and question 4 (d) is the alternative without it.

**WAL size.** A long transaction grows the WAL to several times the change's size (about twelve times its operations' bytes, measured, when the changed rows spread over a large graph), and SQLite reuses the file rather than shrinking it. Every connection sets `PRAGMA journal_size_limit = 67108864` (64 MiB), which truncates it after the next checkpoint. Before applying a group the engine checks that the volume has room for about twelve times the group's size; if not, it records a readable error ("applying a change of 540 MB from <device> needs about 6.5 GB of free space") and retries with the download backoff.

**Reading in the engine's process.** A program that both runs the engine and reads (the iOS app) reads through a connection other than the engine's, so its reads go on, on the committed state, while the engine applies a large change.

### Schema (amendments; the op-log rewrite reshapes `op` itself)

`op` gains `grp_first INTEGER, grp_last INTEGER` (key 6; NULL for a whole change). `deferred` gains `hlc_wall INTEGER, hlc_counter INTEGER, grp_first INTEGER, grp_last INTEGER` (NULL unless a valid version-1 operation, or part). The columns let the engine judge completeness and drift without decoding every held part, and let a replay or an export find change boundaries without decoding. Backfilled rows fill them too.

### Modes (amendment to the op-log rewrite's text)

In both modes every write transaction appends the `op` rows of its change (one operation, or the parts of a group), advances the clock once to the change's timestamp and `next_seq` past the change's last seq, and sets the own device's `version_vector` entry to the change's last seq. So a large local change is a group, and `long-write.lock` applies to local graphs.

### Importing (replaces "Seed operations")

Importing a graph of node files is one change: the first change of the new graph's log, written as a group, with the import flag on every part. Its add-node actions carry the times of the date tree (T6, T8); its set-data actions carry hash and size, with inline content for values of at most 1 KiB. Nothing else marks these operations, and implementations need not cut or order them the same way. No other write re-adds a graph's worth of facts.

### Applying a change (replaces the first two paragraphs of "Applying an operation", and the section's title)

A device applies each other device's changes in seq order, each whole and in one transaction. For a device whose version vector entry is `v` and whose announced head is `h`, only the change that starts at `v + 1` can apply, and only operations at or below `h` are fetched (see Discovery by statuses, devices draft). A received operation of that device:

- at or below `v` is a duplicate: it is skipped, and removed from `deferred` if it is there;
- of an unknown format version waits in `deferred` (reason `unknown format version N`), and so does everything after it;
- with an action kind or a map key the reader does not know (in the operation or in an action) waits in `deferred` (reason `unknown kind or key`) with every other part of its change, and so does everything after it (6.5, 2026-11-24);
- above `v + 1` and not a part of a group that starts at `v + 1` waits in `deferred` (reason `gap`);
- that is a part of the group starting at `v + 1` waits in `deferred` (reason `group`) until every part from `first` to `last` is there.

When the change starting at `v + 1` is all there and none of its operations waits for an upgrade, it is applied as follows. If it is invalid (an invalid operation, an invalid group or a stray part), it is applied as if it had no actions, counted in `sync_state.invalid_ops`, and the version vector advances past it. Otherwise, if its timestamp is more than `maxDrift` ahead of the receiver's clock, the whole change waits in `deferred` (reason `clock drift`) until the known time `wall − maxDrift`. Otherwise it is applied in one transaction that reads its operations one at a time:

1. for each operation in seq order: keep it in `op` if the device keeps the full log; then apply each of its actions (2026-11-24: this read "or it was not fully decoded; then apply each known action");
2. update the node times of the nodes the change touched, run the `deleted node kept` check over the nodes any of its operations touched (conflicts answer 6), advance the version vector entry to the change's last seq, advance the clock by the receive rule from the change's timestamp, and delete the change's operations from `deferred`.

After applying, retry deferred changes that may now apply. Changes of one operation may share a transaction, in batches of about a second; a group is applied in a transaction of its own, announced as a long write. An engine on iOS applies a group only where it expects to finish it (see Processes on one device; open question 6).

**A head never splits a change** (permanent, with the devices design). A device announces only at the end of a change, and every head written for another device (by a restore or a union) stands at the end of a change. A reader that finds the change at `v + 1` reaching beyond `h` holds what it has, applies nothing of it, and waits for the head to move, as for a gap.

**Deferred reasons.** `deferred.reason` is one of `gap`, `group`, `clock drift`, `unknown format version N` and `unknown kind or key` (2026-11-24; the name is this draft's). `ge sync status` and the app show counts by reason. When a change waits for an upgrade, GraphKit records `upgrade needed`, and the engine shows "N changes from <device> wait for an update"; after the upgrade it shows once which devices' changes then applied (6.5).

**Reads during an apply.** A process that reads while a group is being applied reads the state before the change until the applying transaction commits, and the state after it from then on. The engine posts the change notification after the commit.

### Upload and announcing (amendments to Upload and to the devices draft's Writing the status)

A cut (`cut_seq`) always falls at the end of a change. A group's parts are uploaded like any operations, in as many segments as their size needs; segments need not align with changes. The status write that ends the upload of a cut sets the head to the cut's last seq, which is the end of a change. An intermediate status write inside a long cut (devices draft, policy) is made only after a segment whose last seq ends a change.

**At start** (devices draft, section 4), the own-remote check confirms the segments above `uploaded_seq` that hold exactly the local operations, compared by the same-operation rule after decrypting. The head is then raised, and `uploaded_seq` recorded, only to the end of the last change that the confirmed operations hold whole. Confirmed segments above it hold the start of a change whose upload was cut short; the engine then uploads the cut again from `uploaded_seq`. The cut is recorded (`cut_seq`) and split greedily from `uploaded_seq`, so the retry normally writes the same keys with the same content and only the missing segments are new. Where it does not (a newer program that splits differently), the segments overlap, which readers and compaction tolerate. (Refined 2026-11-14: this said the retried segments "possibly overlap" without saying that the usual case is the same keys.)

Nothing leaves `op` before it is announced (devices draft), so a group's parts never need a retention rule of their own, and on a device that keeps the full log nothing leaves `op` at all. Re-uploading own operations the remote lacks (`remote repaired`) uploads whole changes; the head is already above them.

### Copies of a database, taking a new identity (amends the second and third bullets)

- The own operations in `op` above `uploaded_seq` have not been announced from this copy. Re-number them by position, in seq order, as seq 1, 2, … under the new device id, and rewrite key 6 of each part to its group's new first and last seq, so a change is never torn into one half under each id. Rewrite every reference to a tag or a data version one of them created, in their own encodings (removal lists, replaces lists) and in the local tables, and no other. Timestamps are unchanged. The new id's version vector entry is the number of re-numbered operations, and `next_seq` follows it.
- Set the version vector entry of the old device id to `uploaded_seq`. It stands at the end of a change, since heads do.

A local graph re-numbers nothing (decided 2026-11-04, copies of a local graph): the copy keeps the old device id's operations as shared history, sets the old id's version vector entry to the last seq it holds, and writes new operations under the new id from seq 1. Groups are untouched. (Corrected 2026-11-04 after the spec audit: an earlier version of this draft re-numbered the whole log, against the decision.)

Rejoining after a retirement (D2, D5) is taking a new identity, so it follows the same rules.

### Rebuilding, snapshots, backfill (amendments to the op-log rewrite and compaction-v2)

**Replaying the local log.** A device that keeps the full log rebuilds by replaying its own `op` rows under `maintenance = 'rebuilding'`, in an order that keeps each device's seq order, by the rules of Applying a change. Each change is applied whole; a group is a transaction of its own, and changes of one operation share transactions of about a second.

**Snapshots.** A snapshot's version vector stands at the end of a change for every device, as compaction-v2 requires. A builder that stops a device early stops it before the change that holds the operation it cannot apply. A device that loads a snapshot continues from a change boundary.

**Backfill.** Backfill inserts operations into `op` without applying them, in batches, with key 6 recorded in `grp_first` and `grp_last`. It may store part of a group in one batch and the rest in another, since nothing is applied. A log is complete only when every covered operation is present, so a replay, a restore or a union never reads a log holding part of a change.

### Restores and unions (requirements on the op-log rewrite and on D10)

A restore or a union uploads operations as their bytes (their most reduced forms), key 6 included, and never re-encodes them. It uploads through the end of a change for each device before it writes that device's status. A head it writes (D10: the statuses of device ids whose statuses were lost, and the other graph's device ids as retired) is the end of the last change it uploaded whole for that device. A full log holds only whole changes, so the highest seq it holds without a gap is such an end.

Reconciled 2026-11-04: a union writes a status only for a device id that has no status in the remote. An id the remote already knows may be live there (the other graph shares history with it), and a retired status would retire that device. Compaction-v2 (Devices) states the same requirement, for the owner to confirm.

A union that meets two different operations under one `(device, seq)` keeps the first (op-log decision of 2026-11-04). Where that splices two histories of one device, the stray-part rule applies: an operation of the other history that carries key 6 and stands where a change starts, but is not its group's first part, applies as nothing. So no part of a group ever applies without the rest. (Open question 8 asks whether to use a simpler rule.)

Refined 2026-11-14: the same holds for a restore, which uploads "each operation that no valid listed segment holds" (oplog-v2, Restoring a remote) and so can splice in the same way when the remote kept part of a device's history and the restorer holds another history of that id. Oplog-v2's proposed union uploads nothing above the head of an id the target knows (its Merging graphs, step 3), which leaves the restore as the main way to a splice. Question 8 covers both. (Reconciled 2026-11-16: oplog-v2's step 3 has since changed; operations above the target's head are its question 8's second case, see question 8 here.)

On the device that runs a union, applying the other graph's operations follows Applying a change, so the other graph's import applies as one long transaction.

### Compaction (amendment to compaction-v2's "Changes larger than one operation")

A merged segment may hold any parts of any changes. Heads stand at change boundaries and a block ends at or below the head, so compaction never makes part of a change visible. Compaction needs to know nothing more about changes.

### Encryption (interplay)

A segment is a sealed object; key 6, the timestamps and the import flag are inside the encrypted operation bytes. The provider learns of a large change only what segment names and sizes already show: a run of consecutive segments of about 4 MiB. Held parts sit in `deferred` in the clear, like everything local.

### Processes on one device (new paragraph after "The engine reconciles state")

While a process writes or applies a large change it holds `long-write.lock`. Clients that write wait for it, with a message; clients that read go on reading the state before the change. The embedded engine on iOS applies a group above 16 MiB only in the foreground or in a `BGProcessingTask`; a group that an interrupted attempt could not finish is tried again only in such a session (open question 6). A transaction killed before its commit is redone; nothing is lost but the work.

### Sync configuration, status (addition)

`ge sync status` and the app show deferred operations by reason and whether a long write is running on the graph.

### Command-line behavior (replaces the third bullet)

Each command is one transaction and one change: one operation, or a group when it does not fit in one (see Operations for `;` and `at`). A command that cannot get the write lock within 5 seconds while another process writes or applies a large change says so and waits until it can, or until it is interrupted.

**Decision 3.4** reads "one command is one change, applied atomically everywhere; `at` makes one change per target". (The decision log records this wording as assumed, awaiting confirmation: it was recommended and later answers rest on it, but it was never decided in so many words.)

## Part 2: what changed from groups-combined.md

**Kept as it was:** changes and groups; key 6 `[first, last]`; one timestamp per change; greedy cuts at 4 MiB; where changes start, valid groups, stray parts and invalid groups applying as nothing; holding parts in `deferred` until complete; one transaction per group (now decided); `long-write.lock`, `journal_size_limit`, the free-space check and the reading connection; validating an own group before its first part is uploaded; cuts at change ends; key 6 rewritten when taking a new identity; the 4 MiB operation limit as the recommendation.

**Changed by decisions:**

- **Heads (D1).** Readers fetch nothing above a head, and heads stand at change ends. "The end of the last change uploaded whole" becomes `uploaded_seq` everywhere, as the devices draft foresaw. The rule that kept a split group's parts in `op` until its last part was uploaded goes: nothing leaves `op` before announcement anyway. The old id's version vector entry after a new identity is `uploaded_seq` again; the combined draft's section 5 scenario (a copy that sees the other copy's tail as stray parts) cannot arise, since the original's partial upload is not announced and no reader applies it.
- **The own-remote check at start** raises the head only to a change end (new; the devices draft would have raised it to the last confirmed seq, which may be inside a group).
- **Seeds, re-seeding and joins are gone.** "Writes that re-add a whole graph", the join's bounded wait for an arriving group, the join amendments, and the analysis of seeds seen in halves all go. The import replaces them as the one large writer.
- **Local graphs write operations.** Groups and the long-write lock apply in local mode.
- **Full logs.** Applied operations stay in `op` on full-log devices. Rebuilds replay the local log, change by change. Backfill stores parts without applying. Unions and restores upload groups as bytes and write heads at change ends.
- **Batch 2.** The combined draft's `data.seq` column and its amendment to last-writer-wins order go: versions are tags, and the register replaces last-writer-wins.
- **Times.** Node times and the `deleted node kept` check are computed once per change. Clamping (T5) compares with the change's timestamp. The import flag is read per operation and is not part of group validity.
- **Command atomicity.** `;` and `at` make one change per command they run (U2, and the CLI's `inOneOperation`, `cli/src/Graph/Command.hs`). Refined 2026-11-14: the code does not follow U2 yet. Its comment on `inOneOperation` still says that inside `at` the import of a URL is a change of its own (Part 8 item 15).
- **Purge rules.** Reduced forms of a part are the same operation and do not change change boundaries. (2026-11-24: version 1 has no redaction; this holds for the trimmed form.)
- **No partial application** (6.5, 2026-11-24). A change with an operation of an unknown kind or key waits whole for an upgrade, so a change is never partly applied at any time, and nothing is re-applied after an upgrade.

**Removed as moot:**

- stranded partial groups, the 24-hour `change incomplete` notice, and retirement dropping a retired device's trailing parts (heads);
- the `group` progress lines in `status` ("12 of 25 parts, 48 MB"): parts are held only between two segment downloads of an announced change;
- `deferred` holding parts across discoveries, and the discovery note that held groups' segments are listed again at every discovery;
- the "Re-seeding a lost remote, joining" amendments and the join's `join incomplete` notice for groups;
- the combined question 9's alternative (a `sync_state.applying` row) as a question of its own; it is folded into open question 4.

**Considered and rejected: heads instead of a marker.** Since every announcement covers whole changes, a reader could apply everything up to a head in one transaction and need no marker. That fails three ways: replay from a local log, backfill, snapshots and time cuts have no heads to go by; a device that catches up over many announcements would apply them all in one transaction; and atomicity would rest on a mutable object rather than on the operations' bytes.

## Part 3: what is permanent and what is policy

**Permanent:** key 6, its shape and validity rules (open question 3); one timestamp per change, equal in every part (open question 2); where changes start, invalid groups and stray parts (open question 9); the 4 MiB operation limit (open question 1); the meaning of a time cut; that a head never splits a change (shared with the devices design); that reduced forms keep key 6 and the action count (2026-11-24: the trimmed form, the only one in version 1).

**Policy:** cutting at exactly the limit; the lock file, the busy timeout, the wait and its message; `journal_size_limit` and the free-space check; the reading connection; the iOS rules for when a group is applied; batch sizes; where an intermediate status write may fall inside a long cut.

## Part 4: the new interactions

**Heads.** A head moves only when the device writes its status, after the last segment of a cut, and a cut ends at a change end. So the only partial group a reader can hold is one whose segments it has partly downloaded in the current discovery. A segment in the announced range that fails its checks is a gap, as before; compaction-v2's "history is complete" says a valid one exists. A device lost mid-upload leaves segments above its head that no reader fetches; D8 (or compaction-v2's question 1) decides whether they are deleted.

**The own-remote check after a crash mid-cut.** Suppose a cut holds seqs 41 to 46, a group `[41, 46]` of 24 MB in six segments, and the engine crashes after uploading three. At start the check confirms 41 to 43. Raising the head to 43 would split the change. Readers would hold 41 to 43 and wait (by the head rule above), so nothing tears, but a head inside a change violates the permanent rule. Hence the rounding to the last change end, here 40. The upload then resumes from 41. It normally writes the same six keys, three of which are already there, since the recorded cut is split greedily from `uploaded_seq` (Refined 2026-11-14).

**Restores and unions.** Both upload other devices' groups. A full log holds only whole changes: own operations are written a change at a time, other devices' operations enter `op` when a change applies, and a backfilling log does not count as complete. So a restore's "highest seq it holds without a gap" is at a change end, and a union uploads whole changes. The requirement still has to be stated, because compaction-v2's question 1 proposes raising heads to "the highest seq present without a gap in the bucket", and the bucket may hold a cut whose upload was interrupted: in the example above, 41 to 43. That raise must round down to a change end too.

**A union that meets a diverged copy.** Device id A has two histories: the remote holds a single operation at 14, the merged-in log a group `[14, 17]`. "Keep the first" keeps the remote's 14 and takes 15 to 17 from the other side. Each of 15 to 17 carries `[14, 17]` and stands where a change starts, so each is a stray part and applies as nothing, on every device. No half group applies, but operations of the other history from 18 on apply on top of a history they were not written on. Open question 8 asks whether to keep one side for a device id from the first divergence on.

**Backfill.** Rows are stored, not applied, so a group may be split across batches. The version vector covers them, so they are never applied (2026-11-24: this said they are not pending re-application, a state that went with partial application). The `grp_` columns let a later replay find change boundaries without decoding.

**Replaying the full local log.** Replay applies each change whole, so it uses the receive path unchanged. On the owner's graph the import replays as one transaction of about 6 to 12 seconds. Clients already refuse writes during maintenance, so the long transaction costs nobody a wait they would not have had. Splitting groups during replay would shorten transactions but add an exception to a rule that otherwise has none.

**The import as one change.** About 357,000 actions and 24 MB, cut into 6 parts (oplog-fable, section 2). Writing it blocks no one, since the graph is built in a directory no other process has open (`cli/src/DAL/SQLite/Import.hs`). Its cost falls on devices that apply it: a new device before the first snapshot exists, a full-log device replaying its log, a snapshot builder replaying into a scratch database, and every device of a graph that the imported graph is later unioned into. Compaction-v2 makes a snapshot due when none exists and the log holds at least 1 MiB, checked at most once a day. So a device that joins within a day of a graph's first upload applies the whole import group. The figure of 24 MB predates the decision that `@file-hashes` goes (2026-11-04); its 23,746 one-use hash labels were among the largest items of the import (oplog-opus, Part 5), so the import will be somewhat smaller. It was not re-measured. Reconciled 2026-11-04: if the import also types every data node ([types-extensions.md](types-extensions.md) question 4 (a)), it gains about 51,000 edges and 2.3 MB of operations in the same group. Nothing here depends on the exact size.

**Heads and the import.** The first upload of an imported graph is one cut of six or more segments, announced by one status write after the last. Nothing of the graph is visible elsewhere until then.

**Purges inside a group.** A purge redacts actions in place and keeps every operation's identity, key 6 and action count, so the change keeps its parts and its boundaries. The rest of the change still applies whole. A later part's removal of a tag whose add was redacted records a harmless tombstone. Redacting every action of every part purges a whole change. The one gap is validity: an invalid part's redacted form can be valid, and then devices holding different forms disagree on whether the whole group applies (open question 7). (2026-11-24: moot for version 1, which has no redaction. A later purge must leave every device in the same state, and is built only once every device that is not retired supports it.)

**Taking a new identity on a full log.** A copied local graph re-numbers nothing (decided 2026-11-04), so this costs nothing; oplog-fable 3.6's estimate of re-encoding the 24 MB log (about 360,000 rows, a few seconds) applies only to the rejected option. (Corrected 2026-11-04.)

**Retirement and pause.** A retirement's conditional write freezes the head at the last announced head, which is at a change end. `ge sync retire --force` leaves the device's unannounced changes in its database; a later rejoin re-numbers them, key 6 included. A paused device stops mid-cut only between segments; its unannounced segments are invisible until it resumes and announces.

**Node times and the `deleted node kept` check.** Both run per change. Per operation, a node deleted in one part and given a new edge in a later part of the same change would be flagged by the check after the first part. That cannot be seen by any reader, so it must not be reported.

**`at` and URL imports.** `at` is one change per target, so a large `at` makes many small changes, not a group, and each target's URL import is in that target's change (U2).

## Part 5: numbers

All measured figures come from the source drafts; nothing new was measured for this draft.

| Figure | Value | Source |
|---|---|---|
| Apply rate, remove-edge | 300,000 in 4.35 s on a 1.2 M-edge graph (69,000/s); 100,000 in 1.42 s on 400 k edges | groups-opus, Python `sqlite3`, SQLite 3.54, this Mac |
| Apply rate, add-edge | 300,000 in 6.28 s (48,000/s); 100,000 in 2.29 s | groups-opus |
| WAL growth | about 12 times the operations' bytes (386 MB for 31.8 MB) | groups-opus |
| Storing parts in `deferred` | 0.04 s for four 4 MiB parts | groups-opus |
| Rule of thumb | about 1 s per 2 to 4 MiB of operations on this Mac; iOS not measured | groups-opus |
| Deleting a node with 300,000 edges | 19.5 MB, 5 parts, 4.4 s | groups-opus (measured) |
| The owner's graph | 30,598 nodes, 180,445 edges, 25,456 data values | oplog-fable, section 2 |
| Its import as a log | about 357,000 actions, about 24 MB, 6 parts | oplog-fable, section 2 (oplog-opus: about 23 MB) |
| Applying the import | about 6 to 12 s, WAL up to about 300 MB | oplog-fable, derived from groups-opus's rate |
| Largest user-mergeable label | 402 uses, about 50 KB | decision 3.3, 2026-11-02 |

Derived here: a change of 256 MiB would need about 3 GB of WAL and about 1 to 2 minutes to apply on this Mac, from the rule of thumb. The owner's whole graph is a tenth of that.

## Part 6: what happened to the old questions

| Old | Topic | Now |
|---|---|---|
| 1 | One long transaction or staged visibility | **Decided** 2026-10-29: one long transaction |
| 2 | Writers blocked by a long write | **Still open**: question 4, with old question 9 folded in. The writers it affects now include local graphs |
| 3 | Cut every change at 4 MiB or only above 64 MiB | **Still open**, folded into question 1: it is settled if the limit is 4 MiB |
| 4 | One timestamp per change or per part | **Still open**: question 2. Batch 2 (versions are tags) removes the old cost of a `data.seq` column |
| 5 | Marker `[first, last]` or `continues` | **Still open**: question 3. Heads remove two of the old reasons for `[first, last]` (progress while a group is held, the join's view of an arriving group) |
| 6 | Stranded partial groups, the 24-hour notice, the join's wait | **Moot.** Heads (D1, 2026-11-04): readers never fetch above a head and heads stand at change ends, so no reader holds a stranded group, and the notice has nothing to report. The join's wait goes with joins (union of logs, 2026-11-04). Unannounced segments above a retired head are D8's cleanup, revisited by compaction-v2 question 1 |
| 7 | A size limit on changes; the operation limit | **Split.** The operation limit is question 1. The change limit is question 5, reshaped: seeds are gone, and `mg` already has its own prompt (decided 2026-11-02) |
| 8 | Large groups on iOS | **Still open**: question 6. iOS devices do not keep the full log by default (2026-11-04) and new ones start from snapshots, so large groups reach them from bulk commands and unions rather than from the import |
| 9 (combined) | A descriptive message for waiters | **Folded** into question 4 |
| 10 (combined) | Timestamp-ordered application | **Settled** by labels answer 14 (2026-10-30): deferred as engine work, with the condition that groups still apply whole |

## Part 7: open questions for the owner

Each question is self-contained. "Lasting" is the complexity the finished system keeps, "effort" the work to build it, and "runtime" the cost when running.

### 1. The operation limit: 4 MiB, or keep 64 MiB (old questions 3 and 7)

**Background.** An operation is the unit a reader decodes at once; a change too big for one operation is a group of parts. Writers cut parts at 4 MiB, which is also the segment target. The spec today allows an operation of up to 64 MiB, kept for "a single huge action" such as a label of several MiB. Under labels as nodes no such action exists: a label is a node id, label text is node data, inline content is at most 1 KiB (labels answer 5), and a removal with a very long tag list can be written as several removals. A reader must also accept the largest segment, which compaction-v2 sets at the operation limit plus 1 KiB.

**Options.**

- **(a) 4 MiB limit, equal to the cut.** Lasting: one constant; a reader holds at most 4 MiB of one operation (roughly 20 to 40 MB decoded, groups-fable's estimate). Every multi-operation segment and every merged block fits the same bound. A future action kind with a payload over 4 MiB needs a new format version; older readers would see such segments as invalid and wait behind the gap. Effort: the seed cut becomes the only cut.
- **(b) 64 MiB limit, writers still cut at 4 MiB.** Lasting: two constants and a reader bound 16 times the common case, kept for no version-1 action. Runtime: iOS must survive decoding 64 MiB, several hundred MB decoded.
- **(c) 64 MiB limit, groups only above 64 MiB.** Lasting: two writer paths; operations up to 64 MiB that compaction's 4 MiB blocks cannot hold; groups exercised only by rare changes, so rarely tested. Effort: keeps today's writer path for most commands.

**Recommendation: (a).** No version-1 action approaches the limit, and one constant serves writers, readers and compaction.

### 2. One timestamp per change, or one per part (old question 4)

**Background.** Every operation carries a hybrid logical clock timestamp. The clock orders changes, decides drift deferral (an operation more than 60 s ahead of the receiver waits), defines consistent time cuts of the history, and gives node times (creation and modification, T2) and version labels (device and time). Example: deleting a node with 300,000 edges is a change of 5 parts.

**Options.**

- **(a) One per change** (every part carries the same timestamp). Lasting: the clock advances once per change; time cuts, drift and a later timestamp-ordered apply are whole-change by construction; a timestamp identifies a change, not an operation, which nothing decided depends on (versions are tags). Runtime: none.
- **(b) One per part** (each part is a clock step). Lasting: timestamps stay unique per operation, but a cut needs a group-aware rule ("a change is in a cut when its last part is"), drift needs one ("wait for the largest part"), and the nodes one command touches get times that differ by clock steps. Effort: about the same.

Permanent either way. **Recommendation: (a).**

### 3. The marker: `[first, last]` on every part, or `continues` on all but the last (old question 5)

**Background.** Key 6 says which operations form one change. Example: a change written as operations 41 to 46. With `[first, last]`, each of the six carries `[41, 46]`. With `continues`, operations 41 to 45 carry a mark and 46 carries none.

`[first, last]` costs 4 to 20 bytes per part (one byte for the key, one for the array, and 1 to 9 for each seq; 6 to 12 for seqs between 24 and four billion). A part can be encoded only once the last seq is known, which is at commit. `continues` costs 2 bytes, and a writer can encode each part as it fills.

Refined 2026-11-14: this said both implementations encode at commit anyway. They do not. Both encode each seed part when it fills, and write its row then (`recordAction` in the CLI, `WriteTransaction.record` in GraphKit). Both do already keep every action of a transaction in memory until it commits (the CLI for dry-run output, GraphKit to report changed nodes), so encoding at commit needs no new buffer. What it costs is peak memory during a large change: the actions and, for a moment, one part's encoding, instead of one part's actions.

What heads changed: readers no longer hold a group for long, so showing progress of a held group and the join's view of a group still arriving no longer matter. The free-space check works either way, since a group is applied only once all its parts are held.

**Options.**

- **(a) `[first, last]`.** Lasting: one validity rule across parts; a damaged middle part makes the whole change apply as nothing; any one part says where its change starts and ends, so rounding a seq down to a change end (the own-remote check, restores, exports) reads one row. The stated `last` can be wrong, which needs a rule of its own (open question 9). Effort: the writers encode parts at commit instead of as they fill, a small change to the seed cut. Runtime: memory as above.
- **(b) `continues`.** Lasting: whether an operation ends a change is read from that operation alone, but where the change starts and how long it is are known only by reading its neighbours; an invalid middle part ends the change there, so a damaged change applies as two halves, each atomic, which is part of a command; a part that lost its mark joins two changes into one. There is no stated end to be wrong, so question 9 does not arise. Effort: the seed cut as it is, plus the mark. Runtime: at most 18 bytes less per 4 MiB part.

Permanent. **Recommendation: (a).** The size difference is negligible, the extra memory is what both writers hold today, and (a) is the one where a damaged change never applies in part.

### 4. Writers blocked by a long write: wait, or fail (old questions 2 and 9)

**Background.** While one process writes or applies a large change it holds the database's write lock for its whole transaction: about 4.4 s for a 300,000-edge deletion, 6 to 12 s for the owner's import replayed, minutes for a gigabyte. Other writers' 5-second busy timeout expires. Today they fail with "database is locked". With this design they find `long-write.lock` held. Who is affected: `ge` while the Mac service applies a group, the iOS app's edits while its engine applies one, the service while `ge` writes a large change. Readers are never blocked.

**Options.**

- **(a) Wait, interruptibly, with a generic message** ("waiting for a large change to the graph to finish being written"). Lasting: one rule. A script that must not hang can time itself out.
- **(b) Fail readably after the busy timeout** ("a large change is being applied; try again in a few minutes"). Lasting: one rule. Interactive users retry by hand; scripts fail midway.
- **(c) Wait up to a bound, then fail.** Lasting: a constant to choose.
- **(d) Wait on the database itself, with no lock file** (Refined 2026-11-14). After the first busy timeout the writer prints a generic message ("waiting for another program to finish writing the graph") and tries `BEGIN IMMEDIATE` again, until it succeeds or is interrupted. Lasting: no second lock file and no rule for who takes it when; the wait is SQLite's busy handler, which retries on a timer and is not woken when the lock is released. A waiter cannot tell a large change from a transaction that is long by mistake (one that breaks the one-second rule), so such a bug shows as a wait where today it shows as an error, and `ge sync status` cannot say that a long write is running. Effort: the least.
- **A descriptive message** (the old question 9): a `sync_state.applying` row (device, size, start) written by the engine before applying, so the waiter can say "applying a change of 55 MB from <device>". Lasting: a second mechanism that only covers the engine's applies, and is stale after a crash until the next engine start. Can be added later; it is policy.

**Recommendation: (a), with the generic message.** Options (a) to (c) all rest on `long-write.lock`, which the decision log lists as assumed and not decided, so answering (a), (b) or (c) also confirms the lock file. (d) is the simplest finished system. (a) is recommended over it because the wait then ends when the lock is released, with no timer, and because ordinary contention keeps failing fast, which is how a transaction that is long by mistake gets noticed.

### 5. A confirmation before a large change (old question 7, the change-size half)

**Background.** Every device must hold a group whole and stops writing while it applies it. A change costs every device its size on disk, about twelve times that in WAL for a moment, and about a second per 2 to 4 MiB to apply (on this Mac). With seeds gone, large changes come from the import (a new graph, which no one waits for while it is written), bulk deletes, and `mg`. `mg` already asks above about 10,000 edges with a `proceed (y/n)` prompt, end of input counting as no, and `--yes` to skip (decided 2026-11-02). The owner's whole graph is about 24 MB of operations, so on it no single command can come near the old draft's 256 MiB threshold. A prompt for a generic size cannot be asked before the change is computed; the command would compute it, roll back, ask, and run again, as commands already do when they need a blob (spec, Local database).

**Options.**

- **(a) No generic prompt and no cap;** `mg`'s prompt only. Lasting: nothing. Can be added later, since it is client policy.
- **(b) A generic prompt above a size** (say 256 MiB), in `mg`'s form with `--yes`, and the same alert in the app. Lasting: a threshold and a rollback-and-ask path in both clients. Effort: moderate.
- **(c) A hard cap.** Lasting: a limit that a legitimate import of a big graph would hit.

**Recommendation: (a).** No command on the owner's graph can reach a size that hurts, and the option stays open.

### 6. Large groups on iOS (old question 8)

**Background.** The iOS app's engine runs only while the app runs; a background refresh gets about 30 s (the figure the combined draft used), and iOS kills a task that runs over. A transaction killed before it commits is redone from the start, so a group that takes longer than the window is never applied there. iOS devices do not keep the full log by default and start from snapshots, so they rarely apply the import. Large groups reach them from bulk commands on a Mac (the 300,000-edge deletion: 19.5 MB, 4.4 s on this Mac) and from unions (another imported graph: about 24 MB, 6 to 12 s on this Mac). iOS was not measured; the combined draft guessed twice the Mac's time.

**Options.**

- **(a) Apply groups above a threshold only in the foreground or in a `BGProcessingTask`** (which iOS runs, typically overnight while charging, with minutes of time). Say 16 MiB, which takes 4 to 8 s on this Mac by the rule of thumb and so 8 to 16 s on a phone by that guess, inside the 30 s window (Refined 2026-11-14: this said about 8 s). Lasting: one threshold and one session test. Runtime: such a change appears when the app is next opened or overnight, and the device's later changes from that writer wait behind it. Applied in the foreground, it holds the write lock while the user is using the app, so an edit made in the app during those seconds waits as question 4 decides.
- **(b) Try in any session, and start again after each kill.** Lasting: no rule. Runtime: wasted work and battery, and a group that never fits a background window is only applied in the foreground anyway.

**Recommendation: (a).** Policy, changeable later.

### 7. Validity of a reduced form (new; from the frozen purge rules)

(2026-11-24: moot. Version 1 has no redaction: action kind 0 is reserved, and the same-operation rule covers trimming only, which never changes validity (Part 1, Forms of a part). The owner requires the later purge design to leave every device in the same state, whatever form it meets; that design decides how. The text below is kept as asked.)

**Background.** Purging, when it comes, replaces an action by a redacted action `{0: 0, 1: digest}`, which every reader applies as nothing and treats as valid and fully decoded. Two encodings of one `(device, seq)` are the same operation when, action by action, one is the redaction of the other (frozen in version 1, 2026-11-04). An invalid operation is applied as nothing. Suppose a part of a group holds one action with a wrongly typed field, so the part, and the whole group, is invalid. If a purge redacts that action, the redacted part is valid. A device that applied the original applied nothing of the change; a device that receives only the redacted form applies all the rest of it. Both have advanced past it and never apply it again, so they differ for good. The same holds for a single operation, but a group makes the difference a whole change. A similar case: an action of an unknown kind (kept for re-application after an upgrade) redacted by a newer program.

**Options.**

- **(a) A writer rule:** a program redacts single actions only in a change that is valid and that it fully decodes. Lasting: one sentence in the frozen rules. Runtime: none. A buggy purger could still split devices, as a buggy writer can today. Refined 2026-11-14: that sentence alone would leave private content in an invalid change impossible to purge. The rule therefore has a second half: in an invalid change, a program redacts every action of every operation of the change, or none. Every reader then applies nothing whichever form it holds, since an invalid change and a change of redacted actions both apply as nothing. A change the program only partly decodes is purged by a program new enough to decode it fully.
- **(b) A reader rule:** validity and full decoding are judged on the original form, and a redaction cannot change them; a reader that holds only a redacted form trusts that it was valid. This cannot be checked, since the reader does not hold the original. Lasting: a rule nobody can verify.
- **(c) Re-application on meeting a reduced form:** a device that holds an invalid or partly decoded operation and meets a reduced form of it re-applies the change. Lasting: a new re-application path that touches the "never applied twice" rule. Effort: real.

**Recommendation: (a).** Purging is a deliberate act by the owner's own program, and the rule keeps the frozen format unchanged.

Related (Reconciled 2026-11-04): [compaction-v2.md](compaction-v2.md) defines the reduced forms and the same-operation rule (Part 1, Forms of an operation). Its question 7 asks whether compaction merges operations it cannot fully decode, invalid ones included. If it does, a merged segment keeps the more reduced form, and with it the disagreement described here reaches every device that reads the merged segment. Option (a) here prevents that case under any answer to compaction-v2 question 7.

### 8. A union that meets two histories of one device id (new, Reconciled 2026-11-04; from Part 8 item 4)

**Answered** (owner, 2026-11-29): refuse, for unions and restores alike, an option not listed below. At the first seq where the two histories of an id differ, the union or restore uploads nothing and refuses, naming the id and the seq. This follows oplog-v2 question 8, whose first case was answered by refusing too; (b) can be added later as local policy.

**Background.** Merging two graphs uploads the other graph's operations under their original device ids. A copy of a database that kept writing under an old id produces two different operations under one `(device, seq)`. The op-log decision of 2026-11-04 says that a union that meets two different operations under one `(device, seq)` keeps the first and reports `copy diverged`. Read per seq, that splices two histories of one id.

**When it can arise** (Refined 2026-11-14). Two histories of one id mean the remote already knows that id. Oplog-v2's proposed union (Merging graphs, step 3) uploads, for an id the target knows, only operations at or below that id's head in the target, and those the target normally holds already. So under that proposal a union keeps the target's history of the id and uploads nothing of the other side's from the divergence on, which is option (b) below in effect. (Reconciled 2026-11-16: this describes oplog-v2's first step 3. Its step 3 now handles operations the source holds above the target's head as a restore does, which is [oplog-v2.md](oplog-v2.md) question 8's second case, recommending (d): upload them as a restore does, and raise the head if restores raise heads. The paragraph above holds as written only under its option (e).) A splice then needs one of two things. One is a restore into a remote that lost part of a device's segments, from a restorer that holds another history of that id: a restore uploads every operation no listed segment holds, and writes or raises the head. The other is a union that announces operations above the head of an id the remote knows, which D10 as worded does and oplog-v2 question 8 asks about. The question is therefore which rule restores and unions state, more than how often the case occurs.

**Example.** Device id A has two histories. The remote holds a single operation at seq 14 and more after it through 20. The merged-in log holds a group `[14, 17]` and more operations from 18 to 30. Per seq, the union keeps the remote's 14 to 20 and takes 21 to 30 from the other side. If the remote stopped at 14, it would take 15 to 30 from the other side: 15 to 17 are stray parts and apply as nothing (Groups), and 18 to 30 apply on top of a history they were not written on. Their removals name tags of the other history and their replaces lists name versions that never arrive, so they do less than their writer meant, without any error.

**Options.**

- **(a) Per seq, as the decision reads.** Lasting: no rule beyond the decision; the stray-part rule keeps groups whole. Runtime: none. The spliced tail applies in a way no device ever wrote.
- **(b) Per device id from the first divergence.** For each device id, the union or restore keeps the remote's operations from the first seq where the two sides differ, drops the other side's operations of that id from there on, and reports `copy diverged` with the id, the seq and how many operations it dropped. Lasting: one sentence in the rule for uploads of history, the same for restores and unions. Runtime: the dropped operations are lost from the merged graph; they stay in the other graph's log, and the user can copy them over by hand.
- **(c) As (b), but re-issue the dropped operations under a new device id,** as taking a new identity does. Lasting: the union reuses the renumbering code. Effort: more, since renumbering must rewrite tags and replaces lists inside operations that never belonged to this database. Runtime: nothing is lost.

Under every option the device that runs the union or restore has itself applied the other history, so it ends up different from every other device unless it replays its log with the kept side's operations in place of its own (oplog-v2, Merging graphs, step 4, requires that replay). Under (b) and (c) the replay also leaves out the dropped operations. (Refined 2026-11-14.)

**Recommendation: (b).** It keeps every applied operation on the base it was written on, says what was dropped, and is the smallest rule. It is also what oplog-v2's proposed union already does for ids the target knows, so (b) makes restores follow the same rule. For the merging device's own id, oplog-v2 question 8 (b) proposes re-numbering its later operations under a new id, which is (c) for that one id; the two answers should be given together. (c) can be added later without a format change if diverged copies turn out to matter. The decision log leaves smarter merges of long-diverged copies until after version 1 (O4), which fits (b).

### 9. A group whose stated last seq is wrong (new, Refined 2026-11-14)

**Background.** This question exists only under `[first, last]` (question 3 (a)). The rule in Part 1 (Where changes start) takes the first part's word for where its group ends: if operation `b` is valid and carries `[b, l]`, the change is `b` through `l`, and it is valid only if every operation from `b` to `l` carries exactly `[b, l]` and the same timestamp. A correct writer never gets `l` wrong, and the engine validates a whole own group before it uploads its first part. The rule matters when both fail, which is the case the rules for bad bytes are there for: uploaded bytes can never be corrected, and every reader must treat them alike.

**Example.** A buggy writer writes operations 8 and 9 carrying `[8, 12]`, then three ordinary changes at 10, 11 and 12, and then 13. As drafted, the change that starts at 8 is 8 through 12, it is invalid (10 to 12 do not carry `[8, 12]`), and all five operations apply as nothing on every device. Three good changes are lost with the bad group, counted as invalid operations. If the writer had written `[8, 5000]`, every reader would hold 8 and 9 and wait for a head of 5000 or more, applying nothing of that device meanwhile, and would then apply all of 8 to 5000 as nothing. If it had written `[8, 2^62]`, they would wait for good. All readers agree in each case, so nothing diverges. The cost is the lost or delayed changes of that one device.

**Options.**

- **(a) As drafted: the first part decides the extent.** Lasting: where a change starts and ends is read from one operation. A wrong `last` swallows up to `last − first` later operations of its device, or holds the device back until its head passes `last`. Runtime: none.
- **(b) The group ends where its parts end.** The change that starts at `b` is the run of operations from `b` on that are valid and carry exactly `[b, l]` and `b`'s timestamp, up to `l` at most. If the run reaches `l`, it is a valid group. If it stops at `m < l`, operations `b` through `m` apply as nothing and the next change starts at `m + 1`. In the example, 8 and 9 apply as nothing and 10 to 13 apply normally, whatever `l` said. Where a group really has all its parts and one is damaged, the result is the same as under (a): the parts after the damaged one are stray parts and apply as nothing. Lasting: a rule of about the same length, but a change's end is known only once the run is read, as with `continues`; a reader that holds every part so far and no operation after them still waits, as under (a), but only until the device's next operation arrives. Effort: the same loop with a different stop.
- **(c) As (a), with a bound:** an operation whose key 6 spans more than some number of parts (say 2^20, which is 4 TiB of operations) is invalid. Lasting: a constant in the permanent format. It bounds the swallowing and the wait without removing either.

Permanent either way. **Recommendation: (b).** It costs no more to state or to build, and it keeps a bad group from taking anything but itself. (a) is defensible if the owner prefers that one operation settle a change's extent and accepts the loss on a double failure.

### 10. Validating own changes when they are written (new, Refined 2026-11-14; was Part 8 item 9)

**Background.** The spec has the engine decode and validate every own operation before uploading it; an invalid one is not uploaded, and uploads stop "until it is fixed (no other device has seen it, so its writer may still replace it under the same seq)". That was written when a device held its operations only until upload. Now every graph keeps its log, and a local graph can write operations for months before it is first synced. An invalid own operation (or an own group that fails the check in Part 1) found at the first upload has months of later changes built on it, in a log that is the definitive copy. Replacing it is not realistic, and the device could never sync. An invalid operation can only come from a bug: the two implementations disagreeing about validity, or one writing what it would not read.

**Options.**

- **(a) Writers validate at commit.** Before a write transaction commits, the writer decodes and validates the change it just encoded (each operation, and the group as a whole), by the code that validates received operations. A change that fails is rolled back with a readable error that keeps the code, so a bug in the writer shows at once and nothing bad enters the log. The engine's check before upload stays; it then finds only disagreements between the CLI and GraphKit. Lasting: one check in each writer. Runtime: decoding each change once more, about as long as encoding it.
- **(b) As today: only the engine checks, at upload.** Lasting: nothing new. A local graph learns of a bad operation only when it is first synced, with no way forward.
- **(c) Upload invalid own operations anyway.** They apply as nothing everywhere else, as invalid operations do. The writer's own tables hold their effect, so the writer differs from every other device until it rebuilds by replaying its log. Lasting: a rule that makes the engine's check advisory. This is the only option that lets a device with a bad operation deep in its log sync at all, and it could be added to (a) as the way out for a disagreement between implementations.

Policy, not format. **Recommendation: (a).** It turns a failure that would surface months later, unfixable, into an error on the command that caused it. What the engine does when its own check still fails, (c) or stopping as today, can wait until it happens in testing.

## Part 8: problems found in the specification and other drafts

1. **Compaction-v2 question 1 (b)** raises a status's head to "the highest seq present without a gap in the bucket". The bucket can hold the first segments of a cut whose upload was interrupted, so that head can fall inside a change. It must round down to the end of a change, like every head. Reconciled 2026-11-04: compaction-v2 now raises only to the end of the last whole change the restorer's own log holds.
2. **The devices draft's start-up check** (section 4) raises the head "to the confirmed seq". After a crash mid-cut that can be inside a group. It must be the end of the last change the confirmed operations hold whole (Part 1, Upload and announcing). Reconciled 2026-11-04: corrected in devices.md section 4.
3. **D10** says a restore writes "as head the highest seq it holds without a gap". That is a change end only because a complete full log holds whole changes; the rule should say "the end of the last whole change", so it survives any later source of logs.
4. **The union's "keeps the first"** per `(device, seq)` can splice two histories of one device id. With groups, the stray-part rule keeps the result deterministic and no half group applies (Part 4), but later operations of the other history then apply on a base they were not written on. Simpler: from the first diverging seq of a device id, keep only one side's operations for that id, and report `copy diverged` with how many were dropped. This belongs to the op-log rewrite. Reconciled 2026-11-04: it changes a recorded decision, so it is now open question 8.
5. **The `deleted node kept` check** (conflicts answer 6) runs "after applying an operation". With groups it must run after applying a change, or it reports a state no reader ever saw.
6. **Validity is not invariant under redaction** (open question 7). This is a gap in the frozen purge rules, not only in groups. Compaction-v2 question 7 is related (see question 7). (2026-11-24: moot; version 1 has no redaction.)
7. **The spec** still describes seed operations, the 64 MiB limit, "a transaction holds the lock for about a second except the switch and re-seed", "operations are kept only in transit", and "a `data` row identifies its operation by the operation's timestamp". The op-log rewrite, batch 2 and this draft replace all of them; "Timestamps compare by (wall, counter, device), which makes the order total" becomes total over changes.
8. **The decision log's Atomic groups entry** still lists "seed writes should be groups" and "taking a new identity, joining and rebuilding use the end of the last change uploaded whole" among the agreed points. Both are moot (seeds gone; heads make the boundary `uploaded_seq`). Decision 6.4's "add atomic groups later as an optional field" is moot too: an old reader would have kept every part as partly decoded. (2026-11-24: under 6.5 as changed, it would defer every such change whole instead.)
9. **An invalid own operation deep in a local log.** The spec says an invalid own operation blocks uploads "until it is fixed (no other device has seen it, so its writer may still replace it)". A local graph now writes operations for months before it is first synced, and later changes build on the bad one, so replacing it is no longer realistic. The writers could validate a change (and a group) when they encode it at commit, which is cheap, so the engine's check finds only bugs between the two implementations. Refined 2026-11-14: now open question 10.
10. **D4's "changes not yet uploaded"** counts seqs, so a 6-part import shows as 6 changes. Either say "operations", or count changes using `grp_` columns where the device has them (only its own engine can).
11. **The decision text for devices that do not keep the full log** lists "parts of incomplete groups" among what `op` keeps. Held parts live in `deferred`, not `op`, and with heads they are held only briefly.
12. **First snapshot timing.** Compaction-v2 builds the first snapshot at most a day after a graph's log reaches 1 MiB. Until then a new device applies the whole import (about 24 MB) as one group, which on iOS needs a foreground session under question 6. Checking right after a device's first upload of a graph would avoid that; it is compaction policy (its question 3).
13. **The 24 MB import figure predates `@file-hashes` going** and the new `@import-urls` shape (2026-11-04). The import is smaller; nothing here depends on the exact figure.
14. **A copy of a graph that was just switched to synced renumbers its whole log** (Refined 2026-11-14). Copying a local graph renumbers nothing (decided 2026-11-04). But oplog-v2 switches a local graph to synced by uploading its existing log, so until that first upload is announced `uploaded_seq` is 0 and every own operation is "above `uploaded_seq`". A copy detected in that window re-numbers the whole log under a new id, in one long transaction (the last bullet of the list in Part 1, Local database), and the two copies then upload the same history twice, once under each id. The same holds for any synced graph with a long backlog. It is correct (the facts are added under two tags each) but costs a second copy of the history for good. Treating unannounced own operations as shared history, as a local copy does, would avoid it; that is a question for the op-log draft, not for groups.
15. **The CLI does not follow U2 yet** (Refined 2026-11-14). The comment on `inOneOperation` (`cli/src/Graph/Command.hs`) says that inside `at` the import of a URL is a change of its own, which U2 (2026-11-04) replaced: the import belongs to the target's command.
16. **Validity also depends on the reader's version** (Refined 2026-11-14; the same family as item 6). The spec lets a newer reader find invalid an operation that an older reader applied in part (an action of a kind the old reader did not know, with fields of the wrong types): the old reader applied the known actions, the new one applies nothing, and re-applying after the upgrade does not undo what was applied. With groups the difference is a whole change. It needs a writer bug in a newer program, and question 10 (a) is the guard. (2026-11-24: resolved. The owner decided that an operation is never applied in part (6.5): an older reader defers it whole, so after its upgrade it applies the operation as nothing, as a newer reader does.)
17. **Oplog-v2 question 8 (b)** (Refined 2026-11-14) has the merging device keep its own id's operations through the target's head "after checking that they are the same operations", and does not say what happens when they are not, which is the diverged case of question 8 here.

## Part 9: test vectors, tests and implementation notes (not spec text)

**Vectors** (`docs/storage-sync-vectors/`): a valid three-part group with one timestamp and consistent key 6; the same change cut differently by the two implementations; key 6 with `first ≥ last`, with a seq outside its range, or not two uints (each invalid); parts that disagree in key 6 or in timestamp (applied as nothing); a stray part; a part of exactly 4 MiB and one a byte over; a group across two segments, with the state after each (nothing, then everything); the import as a group with the import flag on every part; a group with one part trimmed (the change applies whole, as untrimmed; 2026-11-24: this was a group with one action redacted); a group with one part of an unknown action kind (the whole change and every later operation of its device wait in `deferred`); a union splice (stray tail applies as nothing); a group whose stated last seq is beyond its parts (question 9: the result under the option chosen).

**Tests.** A group split across segments and discoveries; a crash after uploading part of a cut, then a restart (the head rounds down, the upload resumes) and a new identity; a reader killed while applying (parts still held, applied again); an upgrade that applies a change deferred for an unknown kind, then the device's later changes; a full-log rebuild replaying a group; backfill storing a group across batches, then a replay; a restore and a union whose statuses' heads end changes; a writer blocked by a long apply that waits and succeeds, and one that fails when nothing holds the lock file; reads from a second connection during a large apply; `journal_size_limit` observed after a large transaction; the `deleted node kept` check across two parts of one change.

**GraphKit.** `GraphOperation` gains `group: (first, last)?`; `WriteTransaction` always cuts and keeps one timestamp across parts; `applyOne` and `retryDeferredInTransaction` gain the change at `v + 1`; the start-up check rounds the head to a change end; replay and backfill use the `grp_` columns; a second, reading connection; `journal_size_limit` on every connection; the iOS session rule.

**CLI** (`DAL.SQLite.Database`): `recordAction` always cuts (the seed cut, `seedSize`, becomes the only cut) and `writeSeedOperations` goes; `finishOperation` writes key 6 on every part, which means encoding the parts at commit and no longer as each fills (Refined 2026-11-14; see question 3); `renumberOwnOperations` rewrites key 6 and renumbers local graphs too; `withTransaction`'s `BEGIN IMMEDIATE` gets the busy fallback through `long-write.lock`.
