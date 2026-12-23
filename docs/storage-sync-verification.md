# Storage and sync verification

The [specification](storage-sync-next.md) owns the rules. This tracker records evidence and outstanding work. The first checks target the design at `7a465e129`. A proof covers only its definitions and assumptions. [Prototype tests](#checking-the-prototypes) exercised the subset that the prototype's Haskell and Swift stores implement. The prototype is being replaced, so those results are historical. Its files and tests are named here as they are at `809106c0`.

Version 1 uses [one fixed key per graph](storage-sync-decisions.md#encryption). The earlier rotation and key-dependent deletion experiments are archived in revision `b60a616d` under `verification/` and in that revision's copy of this tracker.

[Before building](#what-to-decide-before-building) · [Run the checks](#reproduce) · [Work queue](#work-queue) · [How to add evidence](#how-to-add-evidence)

| Area | Evidence |
|---|---|
| Recovery | [Snapshots](#snapshot-recovery), [snapshot restarts](#restarting-a-snapshot-load), [the own-remote check during a rebuild](#checking-the-own-remote-during-a-rebuild), [repeating a rebuild](#rebuilding-twice), [offline replay](#which-prefix-can-an-offline-reader-rebuild), [deferred rows](#a-replacement-waiting-for-the-clock), [backfill](#backfill-across-a-waiting-row), [chunks](#moving-chunked-rows) |
| Identity | [The Swift engine with random faults](#the-swift-engine-with-random-faults), [Changes named by their hashes](#changes-named-by-their-hashes), [Renumbering](#renumbering-a-pending-add), [old prefixes](#which-operations-should-keep-their-old-tags), [exports](#can-an-export-restore-a-deleted-edge), [copies](#copy-marker-and-late-announcements), [offline originals](#progress-when-the-original-stays-offline), [local rollback merges](#same-id-conflicts-with-a-working-marker), [committing to a prefix](#committing-to-an-announced-prefix), [lost ranges](#a-missing-operation-behind-a-surviving-snapshot) |
| Storage | [Concurrent compaction](#compaction-with-delayed-writes), [restored heads](#a-restored-head-inside-a-block), [paged listings](#a-conflict-split-across-pages), [grouped end scans](#scanning-complete-end-groups), [first sync](#who-created-the-directory), [whole engines](#whole-engines-against-one-bucket), [rules for restores and merges](#rules-for-restores-merges-and-renumbering), [a lost announced change](#an-announced-change-that-loses-against-another-history), [leaving a bucket and lost changes](#leaving-a-bucket-exports-and-lost-changes), [conditional retries](#retrying-a-conditional-write), [missing statuses](#recreating-a-missing-status), [upload cuts](#a-later-cut-during-an-upload), [resuming history](#resuming-a-history-upload), [the rows it covers](#which-rows-a-restart-may-upload), [foreign status creation](#concurrent-merges-and-foreign-status-creation), [rejoining with an unfinished merge](#rejoining-with-an-unfinished-merge), [finishing it from an export](#finishing-the-merge-from-an-export), [blobs](#blobs-with-whole-engines), [unusable operations](#operations-that-a-program-cant-use), [losses before a restore](#before-anyone-restores), [collecting blobs](#collecting-blobs-later) |
| Applying changes | [Commands on two devices](#commands-on-two-devices-at-once), [Tags and node times](#merge-semantics), [operation forms](#combining-operation-forms), [clock order and drift](#clock-order-and-drift), [both stores](#checking-both-stores), [prototype tests](#checking-the-prototypes) |

## What to decide before building

**Advice from the checks.** Start the local store and the reference replay tests now, on disposable data. The biggest risk is fixing the meaning of a device id and seq in several places before deciding which histories a copy may publish. The [implementation gates](storage-sync-next/implementation-plan.md#gates) and [open questions](storage-sync-next/open-questions.md) still govern the release. The recommendations below are proposals.

### Decisions that shape the protocol

1. **Give an edit one lasting identity.** Even on [one Mac](#can-an-export-restore-a-deleted-edge), exporting an add, moving the database, removing the renumbered add and restoring the export can bring the edge back. Every reader can agree on that wrong result. Decide what makes an edit safe to renumber **before** implementing copy, rejoin, merge or export. I would make edits durable before handing them on, preserve inherited tags and use a fresh id only for new edits. Where provenance or the right to finish a prefix is uncertain, retain those rows for explicit recovery. A hold can also block later edits that refer to them. That cost matters given [decision 5.5](storage-sync-decisions.md#devices-and-discovery-batch-5) on taking a fresh identity for newer-format segments. [Silence](#progress-when-the-original-stays-offline), a marker and a recorded upload number cannot prove exclusivity. [Runs of whole engines](#power-failures) support both rules that this needs, to [flush every edit](storage-sync-next/local-database.md#durability) and [keep the ids of pending changes](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id).
2. **Decide what establishes the contents of an announced prefix.** A head gives a limit. [Two Swift readers](#a-conflict-split-across-pages) reached 16 with different nodes at 3 given conflicting uploads and a merge inserted between pages. The test supplies the objects. The prototype has no status gate. Collect and compare the candidates before applying one. Stop if they disagree. That handles visible disagreement only.

   Version 1 doesn't have to notice a conflict when only the wrong operation is visible. The owner [chose to state that assumption](storage-sync-decisions.md#devices-and-discovery-batch-5) and not to make every status [commit to the prefix](#committing-to-an-announced-prefix). Automatic repair of a gap can't rely on readers catching a wrong source. [Matching the snapshot](#a-missing-operation-behind-a-surviving-snapshot) cannot settle a lost range.
3. **Test the first sync as decided.** Keep `If-None-Match: *` on `devices/v1/directory`, and accept a directory only if it [lists no other device](storage-sync-next/encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged). [Membership can admit a device that never tried to create the directory](#who-created-the-directory). A device whose [missing status could have been retired](#recreating-a-missing-status) [goes on](storage-sync-next/devices-and-the-directory.md#who-writes-a-status).
4. **Compare operations by their bytes.** Version 1 has [one encoding per operation](storage-sync-next/operations.md#comparing-operations) and never combines two. The shared fixtures should include two valid encodings of one seq and expect a reported difference. A later design for trimming has to meet the [conditions for combining forms](#combining-operation-forms).
5. **Keep the head limit precise.** A rebuild from the log [refuses before clearing](storage-sync-next/rebuilding-and-recovery.md#rebuilding) if a restored head of 2 would hide two of four applied edits. The models don't cover [the head across object versions](storage-sync-next/devices-and-the-directory.md#the-status-object).

### Proposed acceptance tests

These test the recommendations, including alternatives to open rules. Use the controls to compare the outcomes before adopting a rule.

| Build | Acceptance test |
|---|---|
| One reference interpreter and the two local stores | Compare live facts, tags, replacements, tombstones and times after every step and a fresh replay. Include [old adds arriving after removals](#which-operations-should-keep-their-old-tags). With proven origins, keep a removed add dead and an independent unseen add live. When the evidence is identical, test stopping before the ambiguous change. |
| Restartable SQLite maintenance | Preflight the intended applied prefix before clearing anything. Persist the source and target vector with maintenance. [Interrupt recovery](#which-prefix-can-an-offline-reader-rebuild) and rebuild twice. Keep the only surviving deferred operation [including its chunks](#moving-chunked-rows), respect clock waits and expose gaps or upgrade requirements. |
| A fault-injecting object store | Delay a conditional write, lose the reply, add another member, roll a head back to 8 inside 1–16 and replace objects between pages. Require evidence before admitting the creator or advancing a prefix. For [matching operations](#a-restored-head-inside-a-block), try verifying the whole segment and applying only through 8. This relaxes the current fetch rule and exposes an unannounced suffix. Hold off on deleting inputs until the scan is safe under concurrent replacement. If the [grouped-end scan](#scanning-complete-end-groups) is ever adopted, test dropping the trailing end group, listing again after `(end - 1).`, stalling on a single-end truncated page, rejecting an earlier-end deletion witness, and reading the status again until the reader has checked through the head it reads, including a merged segment that the first page listed above the old head. |
| The upload engine | Keep the [active upload end](#a-later-cut-during-an-upload) separate from a newer cut. Persist [the requested history upload](#resuming-a-history-upload) until the corresponding entries and statuses are confirmed. Crash at every local commit and remote reply. For a fixed source and target with matching rows and eventual success, require all requested rows to become visible and no unrequested repair of another device's history. |

Keep a failing history, a passing control and the same tests in both implementations for each adopted rule. A proof about matching operations cannot discharge the separate requirement that the two writers actually agree. A passing model run can also mean a known counterexample reproduced exactly.

## Snapshot recovery

**Counterexample** to a proposed guarantee. Once a full-log reader has received an announced operation, its bytes should remain recoverable from that reader or the bucket through a snapshot rebuild, even if the bucket loses segments.

[SnapshotRecovery.tla](../verification/tla/SnapshotRecovery.tla) models one writer with four announced operations in separate segments, one full-log reader, and no other surviving copy. The status and a newer snapshot through 4 survive. The reader joined earlier from a snapshot through 1 and still lacks operation 1, so [rebuild source selection](storage-sync-next/rebuilding-and-recovery.md#rebuilding) permits a snapshot rebuild.

TLC found this execution of the [current rule](storage-sync-next/compaction-and-snapshots.md#starting-from-a-snapshot) in five transitions.

1. The bucket loses segment 2.
2. Discovery receives 3 and [defers it behind the gap](storage-sync-next/writing-and-applying-changes.md#receiving).
3. The bucket loses segment 3.
4. The user starts a rebuild before backfill completes. The reader clears the vector and keeps the deferred bytes.
5. Loading the snapshot advances the vector to 4 and discards 3. The state includes its effect. Backfill can never retrieve its bytes.

**Candidate only.** Moving covered deferred rows into history in the final transaction preserved availability and disjointness of the two tables in all 676 distinct states TLC explored. This saves 3. It cannot recover 2. The model has no operation in both tables. Collisions are covered by the [SQLite tests](#restarting-a-snapshot-load). See [the rule](storage-sync-next/compaction-and-snapshots.md#starting-from-a-snapshot).

The model tracks operation IDs as bytes under an assumption of one immutable payload per ID. It allows arbitrary segment loss, ordered discovery across gaps, backfill and rebuild. It collapses the load to clearing and finishing, with a fixed newest snapshot. It omits divergent copies, partial coverage of deferred rows, repairs, key loss, local disk loss and progress guarantees. The gap cannot heal in this model. Deadlock checking is off because losing all segments can leave no work possible.

### Restarting a snapshot load

Five SQLite tests in WAL mode in [test_snapshot_restart.py](../verification/test_snapshot_restart.py) check multi-transaction loads on an incomplete full-log database using the [v1 schema](storage-sync-next/local-database.md#schema) (`meta`, `sync_state`, `version_vector`, `op`, `op_chunk`, `deferred`, `deferred_chunk`, `edge`, `node` and `tombstone`).

Before step 4 commits, repeating step 1 clears partial rows so a newer snapshot never mixes with earlier parts. Skipping step 1 after part 0 leaks a deleted node and covered tombstone. Splitting step 1 leaves `maintenance` set and `version_vector` empty without `rebuild_source`, while splitting step 4 changes chunked deferred rows before `version_vector` commits.

The fixture starts with A:2 missing and A:3 waiting behind it. In [step 4](storage-sync-next/compaction-and-snapshots.md#starting-from-a-snapshot) a snapshot through 3 deletes the waiting row and its chunks. Restarting with an older snapshot through 1 while `maintenance` is still set cannot bring those bytes back.

The [candidate](storage-sync-next/compaction-and-snapshots.md#starting-from-a-snapshot) moves covered rows and chunks into the log in the last transaction. The bytes and stored clock columns of every moved row survive. No chunks are orphaned, and a collision with an existing chunked row rolls back the transaction. After falling back to 1, A:3 now sits above the vector in `op` with no `deferred` row or wait reason. The test leaves open [whether step 5 will use it](storage-sync-next/rebuilding-and-recovery.md#rebuilding) and how to handle a second deferral.

Scope covers opaque bytes, chunk layout and covered tag effects only, excluding CBOR, form comparison, HLC updates, `data`, `node_time`, `blob_want`, status selection, segment fetches, step 5 catch-up, `full_log = 0`, power loss and engine behavior.

### Checking the own remote during a rebuild

**Two rules interact at `832c8aa1`.** The engine [checks its own remote](storage-sync-next/copies-and-device-identity.md#the-own-remote-check) every time it starts. A segment above `uploaded_seq` whose operation the database lacks shows that the database is a copy. A device without the full log also [deletes covered `op` rows](storage-sync-next/compaction-and-snapshots.md#starting-from-a-snapshot) in step 4 of a snapshot load. Suppose it announced its operation 1 and lost the reply, so `uploaded_seq` is still 0.

[SnapshotPhase.tla](../verification/tla/SnapshotPhase.tla) models one own operation R:1, another writer A, and three snapshots with vectors (1, 0), (2, 1) and (4, 0) for (A, R). The last can appear during the rebuild. Its builder stopped before R:1 at a gap or for clock drift, and it wins by total.

| Order and rule | Result |
|---|---|
| The rebuild goes first, then the check | With no fault, restart or other device involved, step 4 deletes the row and the check then finds R:1 only in the remote. The device takes itself for a copy (`phase-text-copy`). |
| The check goes first | The fault-free run finishes (`phase-text-quiet`). Confirming R:1 deletes its row though (`phase-text-own`). If the rebuild then loads (4, 0) and the remote has lost R:1, catch-up [stops at the gap](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id) (`phase-text-stuck`). |
| Resume at step 5 after step 4, keep covered waiting rows as history and own rows above `uploaded_seq` | Still stops, because the check confirms the row and deletes it in the middle of the rebuild (`phase-both-stuck`). |
| The same, and no own row leaves `op` until a check after maintenance finds it in the remote | Finishes in either order, with and without the full log (`phase-hold-first`, `phase-hold-wait`, `phase-hold-full`, `phase-hold-lower`). |
| The same, but R:1 was confirmed and deleted before the rebuild | Can still stop (`phase-hold-dropped`). No local rule brings those bytes back. |

The text puts the check before the first discovery and upload, and says that a copy takes its new identity before it downloads anything. It doesn't mention the rebuild, which downloads too. The [copy marker's check](storage-sync-next/copies-and-device-identity.md#copy-marker) is the one that explicitly waits for maintenance. [The order](storage-sync-next/choices-made-by-agents.md#own-check-during-rebuild) and [keeping the rows](storage-sync-next/discovery-and-upload.md#upload) are now part of the specification.

**For a device with an incomplete full log.** Resuming at step 5 alone doesn't save a [covered waiting operation](#snapshot-recovery) (`phase-durable-received`). Keeping such rows but restarting at step 1 can finish on an older snapshot with a lower vector than the first load committed (`phase-retain-lower`). Letting catch-up [use the retained row](storage-sync-next/rebuilding-and-recovery.md#rebuilding) closes that gap (`phase-retain-fallback`). A restart onto the newer (4, 0) lowers R's entry until catch-up (`phase-retain-rollback`), which by itself loses nothing.

**Limits.** At most one restart and atomic steps. The model tracks one own operation and one of A's. Once the third snapshot appears, A's later operations count as available and applicable. The remote can lose either tracked segment at any time. For losing R:1 before it was ever confirmed, see [the rule](storage-sync-next/choices-made-by-agents.md#divergence-over-lost-range), and the model lets the device keep its row and go on. A rule that waits there instead can stop the last candidate too. With a durable resume point, the check that no restart lowers the vector holds by construction. The model leaves out the new identity itself, blobs, chunks and a snapshot that fails while loading.

## Rebuilding twice

**Two counterexamples at `1d4d44aa`.** With no new information, can a [remote rebuild followed by local replay](storage-sync-next/rebuilding-and-recovery.md#rebuilding) change the graph or leave maintenance unable to finish? The specification explicitly uses local rows to fill missing *own* operations. It says to keep other writers' rows but leaves their use unclear. [RebuildReplay.tla](../verification/tla/RebuildReplay.tla) tests both readings.

Take another writer whose head is still 4 after all four segments disappear. Each operation adds a separate fact. The reader keeps a full log. A remote rebuild without fallback applies nothing and clears maintenance. Its new vector covers nothing, so the [completeness test](storage-sync-next/compaction-and-snapshots.md#backfill) allows local replay in both cases below.

| Rows retained before the remote rebuild | Result of the next local rebuild |
|---|---|
| 1–4 | Replay restores all four facts without any new input. |
| 2–4, after joining from a snapshot through 1 before backfill | No legal first step applies 2. Waiting for 1 cannot complete an offline replay of every row. |

The proposed checks are stability on completion (`Stable`) and the existence of a legal next step while replaying (`CanFinish`). The second checks for a stuck state, without promising eventual scheduling. TLC reproduced both failures. Testing [fallback to retained rows](storage-sync-next/rebuilding-and-recovery.md#rebuilding) alone still leaves the second failure. Testing [stopping at a gap](storage-sync-next/rebuilding-and-recovery.md#rebuilding) alone still leaves the first.

**Candidate only.** Catch up using both sources through the head, keeping the remote's precedence where applicable. Replay only the contiguous prefix locally and keep rows beyond it. Both checks passed across 2,472 distinct states. The model varies the lost segments, the rows held after a partial backfill and the snapshot base (0 for no snapshot). `Stable` is the substantive check, since stopping at a gap makes `CanFinish` hold by construction. A fetched row above a gap that is already in `op` isn't also stored in `deferred`. Each operation has one immutable meaning. It excludes concurrent writes, crashes, changing heads, pre-existing deferred rows, upgrades, invalid operations and clock deferrals.

**Proved in Lean** for arbitrary finite heads under those restrictions. [Prefix.lean](../verification/lean/Prefix.lean) proves that if catch-up stops only at the head or a gap in both sources, and the snapshot prefix is stored, then local replay ends at exactly the same seq. Retrying rows from that fetch cannot advance it. The proof assumes the final log contains exactly the retained and applied rows and both passes use the same head. It establishes prefix equality, leaving byte identity and the correctness of snapshot contents as separate obligations.

## Which prefix can an offline reader rebuild?

**Counterexamples at `25845f23`.** A [complete log](storage-sync-next/compaction-and-snapshots.md#backfill) guarantees the bytes through the applied vector. It can also contain later rows. [ReplayBoundary.tla](../verification/tla/ReplayBoundary.tla) checks whether an offline rebuild of an undamaged graph reproduces that vector before ordinary retries. This is a proposed test of stability. The [owner's decision](storage-sync-decisions.md#the-operation-log-as-the-definitive-copy) already selects the log as the source, to avoid reusing a buggy snapshot.

**Unknown operations.** A new reader loads a snapshot through 4 from a builder that knows a field on operation 1. The reader understands the whole snapshot, including the field's effect, and backfills all four operations without applying them. The [step 4 example](storage-sync-next/compaction-and-snapshots.md#starting-from-a-snapshot) likewise covers an operation the reader wouldn't understand. The [clock columns](storage-sync-next/local-database.md#schema) explicitly allow such rows. Now [replay](storage-sync-next/rebuilding-and-recovery.md#rebuilding) clears the vector. The very first operation [waits for an upgrade](storage-sync-next/writing-and-applying-changes.md#receiving), blocking all four. Finishing at that point hides the four facts until an upgrade and catch-up or replay (`boundary-defer`). Insisting on applying every row can leave maintenance set forever (`boundary-block`). The same conflict can follow a downgrade.

**A restored status.** Start with four known operations applied. A backup puts back a status at 2. [Reading that status](storage-sync-next/devices-and-the-directory.md#the-status-object) leaves 4 applied. An explicit rebuild from the remote through 2 instead leaves 2 applied and retains the other two rows. Both databases can have the same cached head and the same complete log. Applying every row would change the second graph (`boundary-all`). This reading of the replay step already conflicts with the permanent head cap. Capping at the cached head changes the first (`boundary-cached`). TLC finds both already at head 0. A later increase of the cached head before catch-up needn't describe the applied prefix either.

| Candidate for another writer's rows | Result |
|---|---|
| Preflight the applied prefix, then remember the limit in memory only | Restarting from the partially rebuilt vector can finish at 0 after clearing a nonempty prefix (`boundary-volatile`). |
| Refuse before clearing if the prefix exceeds the cached head or a row in it requires an upgrade. Otherwise persist the old vector with the source and replay through it on every restart. | Stable, capped and terminating in 428 distinct states (`boundary-saved`). Every refusal had one of the two stated causes. |
| Same check, but restart under a less capable program | Progress can stop (`boundary-downgrade`). With a compatible reader eventually returning, all checks pass in 463 states (`boundary-upgrade`). |

[Prefix.lean](../verification/lean/Prefix.lean) proves `replay_target_iff` for every finite target with arbitrary missing and unknown rows. Under a cap at the smaller of head and target, the replay loop can stop exactly at the target iff it doesn't exceed the head and every positive seq through it is stored and can be processed without an upgrade. This includes known invalid rows. This proves reachability of a prefix given the limit. It doesn't prove the saved vector is correct after a bug.

**Scope.** One other writer, four distinct immutable adds, snapshot admission and backfill already complete. The model varies the first unsupported seq, the head and an optional remote rebuild. It allows at most one interruption, assumes weak fairness of the next step and models only the blocking effect of an unknown row. It omits deferred storage, drift, retries after the replay, concurrent writes and corrupted tables. `boundary-upgrade` enables a single return to a compatible engine if needed. It gives no guarantee of such an upgrade in practice. No candidate changes the rules for own pending writes.

**Interleaved writers.** [ReplayPlan.lean](../verification/lean/ReplayPlan.lean) extends the saved-target candidate to any finite number of interleaved other writers. If preflight finds every row through the target ready and within its head, each completed pass capped at the target applies those IDs exactly once. After a restart from zero this holds for the final pass if no head is lower and no row through the target has become blocked. In the two-writer example, whose proof builds this history, the reader applies the second writer’s first row and crashes. After a clock wait clears, the restart finishes at (1, 2), while replay through the head would reach (1, 3). The partial vector (0, 1) fits targets (0, 1), (1, 1) and (1, 2), so that vector, the heads and which rows are ready cannot recover the target. The proof doesn't look at the bytes of the rows. The proposal would persist the target before clearing the tables. The proof assumes a trustworthy target and atomic steps. It omits materialized facts, local graphs, own writes and deferred retries.

## A replacement waiting for the clock

**Counterexample to applying every stored row without checking drift.** A Mac has applied another writer's operation 1. A [remote rebuild](storage-sync-next/rebuilding-and-recovery.md#rebuilding) finds a different valid operation there, replaces the old row and finds the new wall time 61 seconds ahead. The [receive rule](storage-sync-next/writing-and-applying-changes.md#the-steps) defers it for one second. The rebuild can finish with this vector entry at zero. The log covers that empty prefix. Before time advances the Mac goes offline and the user requests a local rebuild.

[WaitingRow.tla](../verification/tla/WaitingRow.tla) checks combinations of the replacement, deferral and replay clauses. If the replacement is in both tables, replaying every `op` row without checking drift applies it early (`wait-all`). Unlike a row backfilled from a correct snapshot, this replacement's timestamp has never advanced the receiver's clock. Keeping the replacement only in `op` and replaying only through the old vector leaves nothing for the scheduled retry (`wait-op`).

Two candidates retained the bytes, kept the change out until due and applied it on retry. One keeps both copies but skips the waiting row on replay, then removes the waiting one in the retry transaction (`wait-both`). The two copies are always identical in the model. The other puts the replacement into `deferred` alone until application (`wait-move`). Only the second checks disjointness. A move would also need to protect the [only surviving bytes on a later snapshot load](#snapshot-recovery) and account for backups that read only `op`. Neither choice is settled.

The check starts with the difference that the remote rebuild rule explicitly handles. It does not model its origin, a second network fetch, a later snapshot, chunk storage or crashes. One seq, head 1, one replacement and one local replay. Weak fairness makes time advance and schedules any enabled retry.

## Backfill across a waiting row

**At `02859fc9`, which rows of a segment belong in history?** A full-log reader has loaded a snapshot but lacks the bytes of 1. [Backfill](storage-sync-next/compaction-and-snapshots.md#backfill) tells it to fetch segments containing missing covered operations, then insert the operations it lacks. This leaves the unit of selection implicit. Suppose a segment holds 1 and 2. The [head filter for discovery](storage-sync-next/discovery-and-upload.md#discovery) and the [limit on application](storage-sync-next/writing-and-applying-changes.md#receiving) leave a question for backfill, which applies nothing.

[BackfillRows.tla](../verification/tla/BackfillRows.tla) checks the following readings and implementation choices. The reader's vector starts at 1 except in the last row.

| Policy tested | Result |
|---|---|
| Insert every operation from the segment | If backfill can open a segment across head 1, an unannounced 2 can get into `op` (`rows-whole`). A [log export](storage-sync-next/rebuilding-and-recovery.md#log-exports) would then include it. The model checks the insertion, assuming the crossing input. |
| Insert everything through head 2 | With the clock still blocking 2, the new history row duplicates a waiting one (`rows-head`). This violates our proposed limit on *new backfill rows*. The bytes are identical. Replaying every `op` row can now [admit 2 early](#a-replacement-waiting-for-the-clock). |
| Ignore everything above the vector | A waiting 2 can miss a reduction found in the fetched segment (`rows-skip`) if that comparison is required. |
| Choose the destination before the store transaction | A retry can apply 2 in between. Backfill then recreates a deferred row at or below the vector (`rows-stale`). |
| Keep 2 in both tables, updating only `op` | A retry that replaces `op` from `deferred` can put omitted inline content back (`rows-one`). |
| For 2, update only existing rows | With a snapshot through 2 and neither row of 2 present, 2 never enters history during that pass (`rows-existing`). |

**Candidate only.** Inside the write transaction, check the current vector and which copies exist. Create missing history only for covered operations. Leave a row that is already held as it is. Never admit a suffix just because it arrived with a prefix. This passed `rows-cross` and `rows-plain`. With neither row of 2 present, backfill left it absent at vector 1 and stored it at vector 2 (`rows-missing`, `rows-covered`). The checks also require that backfill never creates a waiting row and never uses a row above the head.

**Forms in this model.** The model also merges differing forms of one operation (`rows-skip`, `rows-one`, `rows-wait`, `rows-both`, `rows-join`). Version 1 [never does that](storage-sync-next/operations.md#comparing-operations). It compares bytes and reports a difference. Those runs matter only for designing trimming later.

**When to compare.** [Operations](storage-sync-next/operations.md#comparing-operations) and [object storage](storage-sync-next/object-storage.md#segments) require comparing bytes when a backfill fetches a seq the device already holds. Equal bytes change nothing. This left the [choice of new rows](storage-sync-next/choices-made-by-agents.md#backfill-past-vector) and [where waiting copies live](storage-sync-next/choices-made-by-agents.md#replay-waiting-row) to the specification.

**Scope.** Two seqs, one backfill segment, one possible abort before a short transaction, at most one retry when the clock permits, and a fixed head. Weak fairness eventually schedules the enabled steps. `rows-plain` requires no trimming. The cases that distinguish forms assume two fully understood actions with consistent inline content omitted at opposite positions. The model starts with the stated rows and assumes atomic writes. It doesn't generate the input via a rebuild, choose the waiting representation, compare unknown or conflicting operations, or split a large change across chunks. A [large operation](storage-sync-next/local-database.md#schema) gets its own transaction, including its chunks.

## Moving chunked rows

**SQLite checks at `02859fc9`.** [The tests](../verification/test_history_rows.py) execute the [schema](storage-sync-next/local-database.md#schema) for `op`, `deferred`, their two chunk tables and `version_vector`. The bytes stand for checked operations. The checks follow the stored chunks in order against the source bytes, accounting for the actual length of each chunk. At the [item cap](storage-sync-next/operations.md#limits) of 4,128,768 bytes and one byte below, the parent holds the bytes. One byte over, its bytes column is NULL. Replacing three chunks by two, then by inline storage, preserves the neighbouring seq and device. A control replacing only the parent leaves three stale chunks. Deleting a deferred parent alone leaves two.

Two storage transactions illustrate [moving a waiting row](#a-replacement-waiting-for-the-clock) and [keeping covered history](#snapshot-recovery). The first admits only the next seq after the other checks have succeeded. The second transfers all deferred rows covered by a two-device snapshot, including through a gap, leaving later rows and a third writer alone. Neither assumes the snapshot supplies missing operation bytes. Interrupting each SQL step before commit and rolling back restored the original rows and vector. Retrying succeeded and repeating the transfer made no further change. An existing history row made the plain insert fail and roll back. The test assumes a separate comparison would be needed there.

The tests use one in-memory connection, separate from the prototypes. They don't decode CBOR, validate clocks, apply a graph, test WAL durability or simulate loss of power. Long values are compared by size and SHA-256.

## Renumbering a pending add

**Proved in Lean at `ca6e007c`.** [Tags.lean](../verification/lean/Tags.lean) gives sufficient conditions for [renumbering pending operations](storage-sync-next/copies-and-device-identity.md#taking-a-new-identity). Replaying the new log gives the renamed live tags and tombstones if both conditions hold.

- Distinct tags anywhere in the history still have distinct images. Include tags that appear only in removal or replaces lists.
- The renaming fixes every tag mentioned by the operations whose bytes stay unchanged. In the pending operations it renames both creations and references.

This is a theorem about membership in a complete finite history. It assumes a deterministic tag mapping. It says nothing about time ordering, unknown actions, changes still to arrive, or whether the old identity can publish the same operations later.

**Counterexample even without an announcement.** [The format](storage-sync-next/operations.md#tags-and-lists-of-tags) admits references to absent tags. Consider a synthetic, valid removal from R naming `(D, 1, 0)` before D creates that tag. [Remove-edge](storage-sync-next/merge-semantics.md#edges) and [remove-node writers](storage-sync-next/commands-that-rearrange-facts.md#rmnf) name tags they saw. The example tests the reader on a fabricated input. A normal writer would need to have seen that tag elsewhere, as can happen with [two databases using one id](storage-sync-next/copies-and-device-identity.md#copy-marker).

1. D applies the removal, then writes a pending add of node N at that tag. The [tombstone](storage-sync-next/writing-and-applying-changes.md#tombstones) keeps N dead. D has never uploaded the add.
2. D takes a new identity E. It renumbers the add and moves the tombstone to `(E, 1, 0)`. N stays dead locally.
3. A fresh reader applies R's unchanged removal and the renumbered add. R kills only the old tag. N is live. The Swift test (`TagReplayTests.swift`) reproduces exactly this difference. `fixed_kill_misses_moved_add` proves it in the tag model.

**Which live tags can diverge immediately?** Assume every moved tag is a pending creation, nothing fixed adds it, no fixed operation mentions its destination, and the mapping is injective on the history. `replay_rename_moved_iff` proves an exact test for the live set. For every moved tag that's dead before the change, some pending operation must kill it. If no pending one does, only a fixed operation can have killed it, and the moved add escapes. Check this from pending operations and tombstones, provided none of those tombstones are missing. [Local pruning](storage-sync-next/writing-and-applying-changes.md#tombstones) protects unannounced own tags. This test concerns tags, even when another tag keeps the same fact visible.

**What about later delivery?** Suppose D both adds the tag and removes it locally. R's removal list can be empty or also name this tag. Both histories give the same pending operations and live and dead sets. The moved tag stays dead in both. After renumbering, replay kills the old tag only in the second history. The [old id's vector entry drops to `uploaded_seq`](storage-sync-next/copies-and-device-identity.md#taking-a-new-identity), so this matters if a later operation adds the old tag. `cannot_move_from_sets` and `old_add` prove that no function of the sets with this fixed pending log can reproduce both results. Keeping the foreign removal or a record of which pending tags it killed would distinguish this pair.

`originalAddAfterRenumbering` exercises the later case with real store writes. A second store receives the original add and may remove it too. After renumbering, a fresh reader and the copy agree the node is gone. Delivering just the original add brings it back on the copy. If the second store removed it, the node stays gone on the fresh reader. Without that second removal both bring it back. The test drives delivery directly. It makes no assumption that the engine would schedule that history.

[The immediate case](storage-sync-next/copies-and-device-identity.md#when-the-bucket-holds-a-different-change) affects devices even with a complete log. [Late delivery](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id) creates an additional problem for devices that discarded the fixed operations.

## Which operations should keep their old tags?

**Proved in Lean.** [Handoff in Tags.lean](../verification/lean/Tags.lean) starts with n separate adds of different facts, at seqs 1 through n on A. A [new identity](storage-sync-next/copies-and-device-identity.md#taking-a-new-identity) R keeps the tags through b, renumbers everything above b in order and removes everything it sees. A fresh reader gets the entire new suffix and the old prefix through h, possibly from a later restore. Both numbers are between 0 and n. Assume matching contents at common seqs and no other edits.

| Old history the reader gets | Before applying R's removal | After applying it |
|---|---|---|
| h < b | Missing edits h + 1 through b | Nothing live |
| h = b | Each edit once | Nothing live |
| h > b | Two tags each for edits b + 1 through h | Exactly those old tags live |

`dup_iff`, `gap_iff` and `residue` give the individual tags. `replay_eq` covers any order and repeats of the same changes. `exact_iff` gives the equality test for all edits together. `no_b_fits_two` shows why choosing the boundary from a retired status alone can fail. Suppose the status says 500 and the log reaches 600. Keeping 600 leaves a gap if the old prefix stops at 500. Keeping 500 duplicates 100 adds if a restore later raises the old head to 600. No intermediate boundary works in both cases. Keeping 600 avoids duplication throughout recovery **if** the old prefix never passes 600 and eventually reaches it. Neither a file copy nor an observation of the current head establishes that promise. These are necessary tests for a general policy. Other histories can also have [unchanged removals](#renumbering-a-pending-add) or different contents under one id.

**Prototype checks.** With four adds, both tests try each boundary from 0 to 4 and all five old prefixes. Swift (`TagReplayTests.swift`) `removalAfterHandoff` checks the writer's tags and the reader's live facts and tombstones. It rebuilds with the new log first and old adds last. It uses one removal per node with the same combined kill set. Haskell (`SyncSpec.hs`) “hands off four adds” simulates discarding the acknowledged operations, changes the marker, reopens the database and checks the emitted adds and a single four-action removal. It computes the reader's resulting tag set from the decoded operations. These tests supply the old prefix directly or by calculation. The tests exercise the identity change that [rejoining](storage-sync-next/retiring-pausing-and-rejoining.md#rejoining) shares with taking a copy. They don't drive retirement, rejoin or remote restore.

## Can an export restore a deleted edge?

**Counterexamples against `62560fdb`.** [D10](storage-sync-decisions.md#devices-and-discovery-batch-5) lets a restore raise a head to the contiguous prefix the restorer holds. Its safety argument assumes a foreign row got there by applying an announced operation. [ExportOrigin.tla](../verification/tla/ExportOrigin.tla) checks that premise and a separate property, that restoring an earlier backup cannot turn a single removed edit into a new add.

1. On a Mac, A adds an edge at A:1. Its endpoints and label exist in earlier shared history. The operation is durable. A [local export](storage-sync-next/rebuilding-and-recovery.md#log-exports) saves it.
2. [Sync starts](storage-sync-next/local-database.md#the-log). The directory create succeeds. The gate clears. A writes its first status at 0. Before announcing 1, move the database to another volume. No other copy keeps writing.
3. Under a [marker rule that renumbers](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id), the database takes id R and renumbers the add as R:1. R removes the edge at R:2 and announces both operations. The removal names only R:1. Discovery sees A's live status at 0.
4. On that same Mac the user asks to [restore with the export](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote), for example to make sure the backup made it to the bucket. Same graph, known id, no conflicting operations. Raising A to 1 exposes the old add. A reader that has applied everything sees the edge again (`origin-local`). This needs no lost object, second writer, partial log or unknown id.

**Which backups?** Updating that directory from R adds R's files without removing A's (`origin-update`, `origin-retained`). If A uploaded the segment before the move but never announced it, the comparison even finds matching bytes (`origin-staged`). A fresh directory written only in synced mode avoids this particular failure when the own-id cap is observed (`origin-fresh`, `origin-uncapped`).

Even a fresh synced export needn't contain only announced operations. A copy made **while local** retains A:1 as shared history under A's id. The copy switches to synced under R. Its full log has A:1 before the background upload. The export stops at R's recorded announcement only for R, and can write A:1 (`origin-shared`). Waiting for the shared announcement passes in this case (`origin-wait`). This tests the premise alone. Keeping A:1 under its original tag doesn't duplicate it. `OnlyAnnounced` checks A:1 when the shared export is taken or the restore begins its comparison, allowing the handoff control to finish publishing A:1 first.

**Why present evidence can be insufficient.** Alternatively R joins at A:0 and independently adds and removes that edge before learning of A:1. A announces 1 and exports it. Before R sees A:1, a backup puts A's status back to 0. The two adds are independent. The [add-wins rule](storage-sync-next/merge-semantics.md#edges) requires the unseen add to survive (`origin-recover`). Capping at the current status would strand it (`origin-current`). Requiring a matching segment also strands it when the segment is lost, yet permits the moved edit to return when its segment was staged (`origin-gone`, `origin-present`).

[Origin.lean](../verification/lean/Origin.lean) formalizes the evidence needed to choose a head. For any projection of histories to observations and any interval of acceptable heads per history, `exists_iff` proves that a deterministic choice exists exactly when no history demands more than any history with the same observations allows. This is an existence test, not an algorithm that constructs the set of histories.

Here both views can have the same graph and device ids, operations, current heads and matching segment presence. Even the clock pair in the add payloads can match on [different devices](storage-sync-next/identifiers-and-clocks.md#the-hybrid-logical-clock). The [operation fields](storage-sync-next/operations.md#the-operation-map) carry no renumbering record. With the other fields fixed as in the model, `no_rule` rules out choosing correctly from this evidence. The theorem compares these inputs only. It doesn't equate every column of the restorer's database, its file metadata, user knowledge or external records.

**What would separate the cases?** A trustworthy record of whether A:1 was announced separates just the first pair (`origin-evidence`, `origin-evidence-lost`). If A actually announced 1, lost the reply and the remote status was rolled back to 0 before the move, even a perfect announcement record can't solve both problems by choosing a head. Restoring 1 brings the edit back. Leaving 0 fails to recover the earlier head (`origin-reply`, `origin-cap`). In the [single-add-per-edit model](#which-operations-should-keep-their-old-tags), a head above the boundary brings a removed edit back (`no_revival_iff`). With that bound, `can_restore` says when a compatible head exists. The earlier head must be at or below the boundary kept under the old id.

Keeping the inherited tag and finishing that prefix before removing the edge passes in the two move controls (`origin-keep`, `origin-safe`). Both assume explicit authority to finish A's prefix, matching contents and no other A writer. They don't decide the general [copy case](#progress-when-the-original-stays-offline). The model fixes the order of the named events, treats an announced segment as readable and uses weak fairness for completion. It omits concurrent backup updates, publication retries, divergent contents, pruning and tampered files.

## Copy marker and late announcements

**Counterexample at `f86e1935`.** [CopyMarker.tla](../verification/tla/CopyMarker.tla) checks whether a single durable add can reappear after a reader removes it, with no second user edit adding it. TLC reproduced the [marker problem](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id), including a backup taken after the original announced the add but before recording success.

The more revealing trace starts with the original offline. The copy checks the bucket before renumbering. To test whether a second check would help, the `check` configuration explores only publications where the original segment is still absent at that instant.

1. Back up A with its add at seq 41 pending and recorded announcement through 40.
2. B opens the backup. No segment holds A:41. B renumbers the add to B:1 and publishes it while A is still offline.
3. A uploads and announces A:41. B left A's status alone, so there is no competing status write.
4. A reader discovers A:41 first, removes the edge, then discovers B:1. Its removal killed only A's tag. The same user edit makes the edge visible again.

This failure needs neither stale reads nor two different operations at the same ID. It is compatible with every reader eventually agreeing on the resurrected edge. Even the [tag pruning proof](#merge-semantics) can hold because B creates a different tag.

The `hold` control never publishes the inherited add under a second ID. It passed the safety check in 23 states but can wait forever if A never uploads. This is a control for the single-add model, not a recovery protocol. The model omits edits after copying, remote loss, renumbering references, mismatched payloads and progress.

## Progress when the original stays offline

**Proved in Lean at `4d60902f` for decisions based only on silence.** [Silence.lean](../verification/lean/Silence.lean) takes any deterministic policy whose input is the history of observations of the original segment, present or absent. If the copy eventually publishes the inherited add under a fresh tag when A never returns, take the first such publication and let A publish one step later. The observations through the decision are identical. Both tags then exist. Removing just one leaves the other live. No choice of timeout avoids this outcome.

This argument assumes the original remains able to publish and publication is permanent. It leaves open preserving the original tag, preventing the original from publishing, or obtaining independent evidence.

**A bounded alternative.** [InheritedPrefix.tla](../verification/tla/InheritedPrefix.tla) tests a hypothetical user-requested recovery. B keeps A's first two operations with their original IDs, writes its own new edits under a fresh ID outside this model, and tries to publish A's prefix as history. A may have a third operation and may return at any point or never. The experiment changes what a copy does with inherited operations. The [restore rule](storage-sync-next/devices-and-the-directory.md#statuses-that-restores-and-unions-write) already allows operations of another device that were never announced.

| Configuration | Result |
|---|---|
| `absent` | Waiting for A fails eventual publication. An execution where A stays offline forever is fair. |
| `inherit` | Across 298 states, inherited bytes eventually become readable, a returning A eventually reaches head 3, and every positive head has a segment ending there. |
| `reused` | If seq 2 differs, both checks can succeed before either upload. A uploads 1–3 and raises the head to 3. B then uploads 1–2. The conflicting bytes are already visible under head 3 **before B attempts a status write**. |

The positive result assumes identical operations throughout the overlapping prefix. Each uploader gets one possible interruption, including a lost reply. A continuously enabled engine step eventually runs. Only head increases change the status, the directory and status exist from the start, and objects cannot disappear. There is one segment per uploader. No key changes, retirement, out-of-order deliveries to readers or compaction are modeled.

The [durability barrier](storage-sync-next/local-database.md#durability) before A uploads does not establish that an earlier file copy contained only durable operations. If A rolled back a pending change and reused its seq, B has no proof of shared history. The positive model therefore gives no general permission to upload an arbitrary copied suffix.

## Same-id conflicts with a working marker

**Counterexamples under the local-copy and union rules with first-match readers.** [LocalHandoff.tla](../verification/tla/LocalHandoff.tla) checks seq-1 rollback on local graph A with a detected file copy B. Owner decisions let B [keep seq 1 under A](storage-sync-decisions.md#the-operation-log-as-the-definitive-copy), compare only existing overlaps at merge preflight, and raise A's live status under [D10](storage-sync-decisions.md#devices-and-discovery-batch-5). Both readers apply the first eligible segment in one fixed ascending name order (`firstTag`).

**Same graph (`handoff-same-bytes`, `handoff-same-readers`).** With `x` sorting first, the shortest TLC trace runs `CopyB` on unflushed `x` (`synchronous = NORMAL`), `PowerLossA` rolling back that write and letting A reuse seq 1 for `y`, `AStart`, `ACreateZero` publishing live head 0, `BPreflight` passing on empty `ops/v1/<A>/` under that live status, `AUpload`, `AAnnounce` publishing `y` at head 1, the first `Read` seeing `y`, then `BUpload` landing `x` at a distinct content tag and the second `Read` seeing `x`. B's PUT was already prepared or in flight before A's, and a late B status write is unnecessary. The two PUTs alone produce a conflict before either head update (`handoff-same-bytes`).

**Third graph and alternatives.** When A and B both run `join --merge` into an explicitly different third graph, both preflights pass on an empty prefix before either uploads, and readers still split in sorted order (`handoff-third-readers`). Retiring A first via `If-Match` fails when A's outstanding PUT lands after `BRetireA` (`handoff-retire-put`). Matching ops (`handoff-match`) and an assumed durable fence before exposure (`handoff-fence`) pass, while an older-backup restore retaining A's marker bypasses that fence (`handoff-backup`). Arbitrary OS copies have no app barrier, and a durable fence remains an open proposal.

**Ideal oracle commitment and limits.** Storing the exact logical value in status lets fresh readers agree (`handoff-digest-readers`), but leaves conflicting bytes in `ops/v1/<A>/` (`handoff-digest-bytes`), leaves B's already-committed local graph disagreeing when A wins head 1 (`handoff-digest-local`), and does not prevent compaction's `copy diverged` halt. This oracle omits hash design and trimming invariance, and a raw-byte digest would distinguish valid forms of one operation. V1 readers ignore status elements past index 7, so appending a field would not protect existing readers. The model omits hardware durability proofs, atomic live WAL copies, and compaction.

**Several seqs, different cuts and restarts.** [BranchUnion.tla](../verification/tla/BranchUnion.tla) gives A and B a common seq 1 and different operations from seq 2 on. Two control shapes have matching operations. Both merge into a third graph and run the own-remote check at each start.

| What happens | Result |
|---|---|
| B's 2 lands after A's 2–3 was read | One reader has A's 2 and 3, another has B's 2 and A's 3, and both unions report success (`branch-split`). |
| The same with one segment per seq, and a reader that stops between two of them | No one ever fetches two different operations for one seq. The readers differ, and nothing reports it (`branch-crash`, `branch-quiet`). |
| B creates A's status first, retired at 2 | A's differing 2 sits in a segment that ends above the head, so readers can't see it (`branch-hidden`). |
| A crashes after announcing 3 and before recording it | It finds B's operation, takes itself for a copy and would renumber edits that it has just announced (`branch-reply`). |
| B raises A's head past A's last seq | A takes itself for a copy (`branch-raise`). |
| A difference at a seq that A has recorded as announced | The check finds it, and no rule says what to do (`branch-recorded`). |
| B restarts and compares again | It can find a difference after its local step, when it can no longer refuse (`branch-resume`). |

Refusing to apply anything when a fetch shows a difference avoids splits that a reader can see, but stops readers for good (`branch-stop`). The own-remote check of B looks only under B's new id, so it can't find a conflict under A's. Matching histories agree and catch up (`branch-agree`, `branch-match`), with one exception. If A uploads 2–3 and disappears, B counts 2 as present and announces head 2. Readers can't fetch a segment that ends above the head, so they wait for good (`branch-blocked`). This is [the restored head inside a segment](storage-sync-next/devices-and-the-directory.md#statuses-that-restores-and-unions-write), caused by a union. They catch up if A starts again (`branch-repairing`).

The model fixes the first segment in name order as the reader's choice, while a reader that sees both [now stops](storage-sync-next/writing-and-applying-changes.md#receiving). It has three seqs and three readers, and no deletions, compaction, loss or rejoining.

## A missing operation behind a surviving snapshot

**Proved in Lean at `1a1d13ee`.** A check against the surviving [snapshot](storage-sync-next/compaction-and-snapshots.md#snapshots) can detect some disagreements but cannot authenticate an arbitrary missing part of the history. [LostRange.lean](../verification/lean/LostRange.lean) exhibits two histories for the same existing node. Each write is a separate segment with inline data, the same times and the same tag in both histories.

| Evidence | One possible history | Another possible history |
|---|---|---|
| Missing segment 1 | Writes red | Writes blue |
| Surviving segment 2 | Writes green, replacing tag 1 | Writes green, replacing tag 1 |
| Head and vector | 2 | 2 |
| Snapshot through 2 | Green at tag 2 | Green at tag 2 |
| Offered backup of seq 1 | Red | Red |

The first content is gone from the live versions and its tombstone is covered. All other snapshot fields coincide. The second write names a tag and carries no evidence of the replaced content. A restorer with only the evidence shown must make the same decision in both cases. Authorizing red whenever it reconstructs the snapshot would silently change history in the second case, even though the current graph stays green.

The proof assumes the surviving evidence contains no independent record of the first content and that a reused seq is possible. It does not apply to a source independently known to hold the original history. This is distinct from [a different current state after restoration](storage-sync-next/choices-made-by-agents.md#divergence-over-lost-range).

## Committing to an announced prefix

**What could make two readers agree when only one of two conflicting uploads is visible?** A head says how far to read. It doesn't say which upload it announced. [Same-id conflicts](#same-id-conflicts-with-a-working-marker) and [paged listings](#a-conflict-split-across-pages) show both readers going on without an error. Comparing everything visible doesn't help a reader that sees only the wrong upload.

**Proved in Lean, for a candidate.** [PrefixDigest.lean](../verification/lean/PrefixDigest.lean) lets a status carry a digest chained over every operation from seq 1 through the head, each reduced to what all its valid forms share. Assume an ideal hash with no collisions at all, which no fixed-size hash is, and that each writer checked the prefix it extends. Then two readers that accept statuses at different times agree on every seq they share, up to that reduced form (`readers_agree`). With one encoding per operation, the reduced form is the bytes. In small examples, a higher head alone lets an old operation be replaced, and the wrong operation fails the digest check.

**The owner chose not to require this in version 1** ([decision](storage-sync-decisions.md#devices-and-discovery-batch-5)). [Agreement depends](storage-sync-next/copies-and-device-identity.md) on no `(device, seq)` ever naming two operations. The rest of this section records what the alternative would have taken. A commitment added later protects only readers that know it.

**Two ways to build it.** Both would need every reader to require a new status element.

| | Digest over operations | Chain of segment receipts |
|---|---|---|
| The status binds | The bytes of each operation | The names of the segments that were announced, which already depend on their content |
| Lasting rules | One encoding of each operation for good, or a fixed reduced form once trimming exists | For every deleted segment, a kept link from its name to a checked replacement |
| Compaction | Unaffected | Must write the links before deleting |
| A gap or an operation it can't read | Blocks everything after the last checked point | Blocks that segment's range |
| Owner decisions it reopens | [Nothing authenticates an operation by a hash of its bytes](storage-sync-next/operations.md#comparing-operations), [purging stays open, and version 1 freezes nothing about it](storage-sync-decisions.md#the-operation-log-as-the-definitive-copy), filling a gap with empty operations later, the status elements | The status elements |

The receipts come from an Astra review, which proved the matching agreement property with the links assumed correct. Neither has been designed far enough to choose. With either, a device without the full log and every snapshot would have to store a checked digest or receipt for each prefix.

**Two gaps that a safer scan leaves.** These follow from reading the rules. No model runs either one end to end.

- **A snapshot can carry the wrong operation.** After [a rollback behind a file copy](#same-id-conflicts-with-a-working-marker), copy B's committed log can hold x at A's seq 1 while A announces y (`handoff-digest-local`). B builds [snapshots](storage-sync-next/compaction-and-snapshots.md#snapshots) from its own rows, and no stated step compares them with the segments. A device that loads one never lists a segment that its vector covers during discovery, so it sees no conflict there. If it keeps the full log, its backfill can still meet both. A commitment in the status would help only if snapshots were checked against it too. A builder could compare its rows with every visible segment before it uploads the manifest. That catches a difference that is already visible. It misses one that lands later, when B raises A's head over x, builds, and A uploads y afterwards. So it would bring snapshots to what readers of segments notice, and no further.
- **A head can fall inside the right segment.** Suppose A uploaded 1–16 without announcing it, and a union that holds 1–8 raises A's head to 8. Readers skip the segment that ends above the head. A conflicting 1–8 that lands later is then the only one they use. Reading [crossing segments](#a-restored-head-inside-a-block) through the head would avoid this.

**What neither can do.** If the status itself is lost or replaced by an old copy, a new history can start from there. A new reader can't tell that from a history that never had the lost part. Only a reader that kept its own evidence can notice. Neither one merges the losing writer's edits, or removes its segments.
## Compaction with delayed writes

**Proved in Lean.** [Compaction.lean](../verification/lean/Compaction.lean) fixes one writer, seq and minimum reduced form under the [draft deletion rule](storage-sync-next/compaction-and-snapshots.md#deleting-segments), which is [still open](storage-sync-next/open-questions.md#compaction-design-base). For any finite interleaving of inserts and deletes, a deletion may rely on a previously observed segment even if a different pass already deleted it. Coverage persists if all such justifications fit a single strict order on eligible names. The proof includes reinsertion. It works independently for each seq, so different operations can use different witnesses.

`ranked_coverage` supplies that order for larger spans or strictly greater reduction across the same range. The draft now allows only a larger span with equal bytes, which is a special case. The proof assumes fixed plaintext per name, witnesses holding the same operation at that seq, readable objects, no external deletion and no fall in the head. It proves that a qualifying segment survives. It doesn't guarantee that a particular scan will find it or that compaction will run or reduce storage.

**Whole passes, in random interleavings.** [test_compaction.py](../verification/test_compaction.py) runs up to three passes beside a writer, a copy that uploads other operations from some seq on, and an interrupted upload of history. It scales the blocks down to powers of 2 and 4 and follows the draft's rules for [building](storage-sync-next/compaction-and-snapshots.md#building-a-block) and [deleting](storage-sync-next/compaction-and-snapshots.md#deleting-segments) with byte equality.

- In 1,500 runs of each variant, no pass removed the last segment of an operation, or the last one that ends at or below the head. Afterwards, at most three passes in a row still changed anything.
- When no operations differ and all 16 seqs are announced, one merged segment remains.
- No merged block held an operation of the copy. The writer has uploaded everything through the head, so a pass that lists its segments sees the difference and builds nothing.
- Requiring each witness to end at or after the segment it replaces changed none of this.

**What each rule is for.** Without byte equality or the larger span, passes delete the only copy of an operation. Without the head limit, readers lose one they could fetch. Without "something new", passes never stop. Three more changes lose nothing in 1,500 runs each, but blocks with the copy's operations appear: merging above the head, ignoring overlapping segments that are larger than the block instead of refusing it, and merging segments that disagree.

**A compactor has the same paging problem as a reader.** A writer has uploaded 1–2 and 3–4, and a copy uploads 2–4 with a different 3 and 4. A pass lists 1–2 and the copy's 2–4. Before its next page, another pass writes 1–4 and deletes 3–4. The new name sorts before the pass's cursor. The first pass sees no difference and writes a second 1–4 with the copy's 3 and 4. No operation is lost. Reading all names with one end together, as in the [grouped scan](#scanning-complete-end-groups), prevents it (`test_paged_listing`).

**Limits.** Random runs aren't exhaustive. They leave out sizes, segments that don't open, a head that falls, retries and snapshots. The model deletes by the deletion rule alone. The [draft](storage-sync-next/compaction-and-snapshots.md#building-a-block) also says that a pass deletes none of the inputs of a block it refuses because they differ, even if another segment could justify it.

## A restored head inside a block

**Counterexample.** Writing a segment through the restored head does not by itself keep a readable prefix. [RestoredHead.tla](../verification/tla/RestoredHead.tla) starts after a compactor read head 16 and opened 1–8 and 9–16. The status disappears. The compactor publishes 1–16. A restorer has only 1–8 and recreates the missing status at 8 with a matching prefix segment present. The compactor still uses its earlier head of 16 and deletes 1–8. The only surviving copy of the prefix now ends at 16.

TLC found a fair execution in which a new reader never reaches 8 under the [whole-segment rule](storage-sync-next/discovery-and-upload.md#discovery), even if restoring the prefix and publishing its status are atomic. The same end state is possible when an older status is copied back. The compactor never deletes the last physical copy.

**Candidate only.** Opening a crossing segment and applying only through the announced head reached 8 and never applied beyond it in all 22 states. The reader can lose a listed segment between listing and fetching, then list again. The restore and continuously enabled reads eventually run. Only one stale pass runs and the restored head stays fixed. The specification [keeps whole segments](storage-sync-next/devices-and-the-directory.md#statuses-that-restores-and-unions-write).

**Proved in Lean.** With a stable listing, [ReadPrefix.lean](../verification/lean/ReadPrefix.lean) proves a fresh reader can reach the head exactly when every seq through it has an eligible segment, provided no operation has to wait for an upgrade or the clock. Starting at any earlier vector entry, at most one advancing fetch per missing seq is needed. For whole-segment readers the eligible listing excludes all segments ending above the head. A block 1–16 plus a singleton 8 has an object ending exactly at head 8 but still cannot supply seq 1 to such a reader.

Both results assume valid, readable segments that agree at every overlap. Fetching a crossing segment also exposes an unannounced suffix. A reader must be able to verify the whole object, skip that suffix and trust the identity of the prefix. A differently written prefix in an interrupted upload is outside these checks.

## A conflict split across pages

**Counterexample to comparing everything seen in one listing.** Even while the announced operation always has a live copy, a complete scan can see only a different operation at the same seq. This requires a conflicting upload, such as a [missed VM clone](storage-sync-next/copies-and-device-identity.md#copy-marker). When all overlaps agree, missing a matching segment can instead look like a gap.

Consider this input to [CrossingScan.tla](../verification/tla/CrossingScan.tla). The original has announced 998 singletons. Copy its database with 999–1001 pending. Both engines pass their own checks before either uploads again. The original sends 999–1001 as one cut, then X for 1002–1008 and announces 1008. The copy makes a single cut and sends B for 999–1008 in one delayed PUT. The first three operations agree. Operation 1002 differs. All 16 operations of the last block fit together. The [segment names](storage-sync-next/object-storage.md#layout) sort by end, then start, then tag.

| Order at end 1008 | Range | Operation at 1002 |
|---|---|---|
| Y, the merged block | 993–1008 | Original |
| B, the delayed upload | 999–1008 | Copy |
| X, the last input | 1002–1008 | Original |

1. A compactor reads 1008 and opens all inputs before B lands. B then arrives. The copy need never win a status write.
2. A reader starting at 0 lists and opens page one, **998 + 1 + B = 1,000 names**. X is on the far side of the cursor.
3. The compactor publishes Y from the inputs it opened and deletes those inputs, including X. Y has larger span, agrees on every input and ends at the head the compactor read. The conflict check in [building a block](storage-sync-next/compaction-and-snapshots.md#building-a-block) never saw B.
4. A continuation after B returns nothing. Y sorts before B. All GETs succeeded, so no 404 triggers a fresh listing. The only value seen at 1002 comes from B (`scan-pages`). A reader starting afterwards sees Y first.

**Two possible heads.** At head 1008 a whole-segment reader can use B. Alternatively, before B arrives, the status disappears. A Mac that applied through 1002 and stopped partway through X restores that head, comparing before B lands. X still exists, so restore sends nothing there. A whole-segment reader then stops at 1001. The proposed crossing reader meets the same race at 1002. The model checks the choice at that one seq given access to the segments. It assumes the cuts, compactor's earlier view and visible head. It doesn't simulate their creation.

**Controls.** A single atomic listing (`scan-atomic`) and two scans retaining both sets of observations (`scan-twice`) both detect the conflict with this one merge. The latter says nothing about repeated races. Even in a static listing, picking the first or last name can disagree with the announcing writer (`scan-first`, `scan-last`). Comparing both can stop (`scan-conflict`). After external loss the same lone B can be genuine or a stray upload (`scan-single`, `scan-lost`). Independent evidence of the expected operation allows a match or a wait (`scan-known`, `scan-hold`, `scan-prior`). A head alone supplies no such evidence.

**Candidate with a proof.** Require a covering segment for each deletion to sort strictly *later by name* as well as [outranking the input](storage-sync-next/compaction-and-snapshots.md#deleting-segments). Then X stays (`scan-forward`). [Scan.lean](../verification/lean/Scan.lean) proves that a scan has either checked a matching name or still has a live one ahead (`reach_found`). Every earlier matching name has a live replacement at least as far along, even when a deletion relies on a stale witness. At completion, agreement among the checked segments carrying that seq implies that they all hold the original operation (`end_value`). Agreement here means equal values, which [comparing bytes](storage-sync-next/operations.md#comparing-operations) gives. This extra condition would often keep the rightmost input of a block, because the larger block with the same end sorts earlier.
**Limits.** Immutable plaintext per name, fixed operation identity, at least one matching object at the start of the scan and no outside loss for the proof. Each page observes the then-live names in its interval. The reader checks all relevant names and retains their results before deciding, or starts over if fetching fails. The proof covers arbitrary finite runs with insertions, deletions and restarts. The run has to begin early enough to include every witness that a pending deletion relies on. It assumes a scan past every live segment, so a reader that stops at a head needs [a second status read](#scanning-complete-end-groups). It doesn't guarantee completion. TLC uses weak fairness for reading, one possible merge and a continuation by last name. This is a listing model, with no claim about a particular provider's pagination during writes.

**Swift reproduction.** `ScanTests.swift` uses the same ordering with a page size of three. The first page holds 1, 2 and B (2–16). A hook puts Y (1–16) and deletes 1, 2 and X (3–16) between the engine's requests. The in-memory store (`InMemoryObjectStore.swift`) resumes after the last name. Opening every listed segment finds just B's operation 3. A subsequent scan finds Y's and B's.

Two real prototype engines reach 16 with no error and different nodes at 3. The reader crossing the merge has B's node. A fresh reader has Y's. They agree on every other node. With identical operations both produce the expected set. The engine applies as it reads and skips segments already covered, so even a reader that finished before the merge could have taken B first. The manual listing in the test also checks the stronger candidate that examines every listed overlap. The test supplies the segments and compaction by hand. The prototype has no status gate.

## Scanning complete end groups

**Not adopted** (see [plain-paged-listings](storage-sync-next/choices-made-by-agents.md#plain-paged-listings)). Requiring a replacement to sort later by name (`scan-forward`) often keeps the rightmost input of a merged block. The larger block has the same end and sorts earlier. Grouping names by their end could let the compactor delete that input.

The proposed reader keeps its observations and compares all relevant operations before applying one. It advances only across complete groups sharing a padded segment end. On a truncated page carrying ends 4 and 16, it checks only group 4, drops group 16, and lists again after `00000000000000000015.`. `.` sorts after `-` and before digits, so listing starts at end 16. If an entire truncated page has one end, the reader surfaces a stall instead of continuing by last name.

**Checks and failure modes.** [GroupScan.tla](../verification/tla/GroupScan.tla) checks seq 12 across ten configurations. Naive continuation by last name (`group-naive`) and falling back to last-name continuation on an oversized single-end page (`group-oversized-unsafe`) both fail `Safe`. Stalling halts safely on an oversized first page (`group-stall-safe`, 6 states) and transient page fills (`group-transient-safe`, 935 states), while failing `Completes` (`group-stall-progress`, `group-transient-progress`). A group of `PageSize` names followed by a later end also truncates as one end and stalls. In two runs with larger pages, scans complete across repeated backward replacements, later-end merges, stale compactors, one repeated PUT, 404 restarts, and static or dynamic conflicts (`group-complete` in 1,047 states, `group-dynamic` in 3,452 states).

**Witness end guard.** Deletion needs an outranking witness with the same operation and the same or a later segment end. Rank alone fails in `group-earlier`, where `X0` (12–13) is deleted via delayed or resplit uploads `E` (1–12) and `S` (13–16). Both seqs have larger replacements. The original value at 12 stays available (`RankCovered`), but the replacement at end 12 can land behind cursor `12.`. Adding the end check prevents this deletion. The reader then either completes safely or stalls (`group-guard`).

**Proof and limits.** [Scan.lean](../verification/lean/Scan.lean) (`Scan.Grouped`) proves `reach_found` and `end_value` for arbitrary finite runs without proving completion. Fix one expected operation. The proof assumes at least one live copy initially, immutable plaintext per name, no outside loss and a strict order on deletion witnesses. Every replacement of a copy must carry that operation and preserve or increase the end. Each completed page checks all then-live names in its interval of groups, or the reader restarts. Other uploads can conflict. The run includes any earlier witness that a pending deletion relies on. TLC abstracts other inputs, scales down `PageSize` and bounds writes. Whether a real provider gives such pages during writes remains unverified.

**The head has to be read again after the scan.** A reader has applied 1–9 and starts at head 16. The bucket holds X (1–16). The head rises to 32, and a compactor lists the segments. Only then does a copy's late upload B (10–16) arrive, which conflicts with X. The compactor hasn't seen B, so it writes 1–32 and deletes X, within every rule above. The reader stops after end 16, has seen only B, and finds no gap and no disagreement. [Scan.lean](../verification/lean/Scan.lean) contains this run for a single seq. The numbers here are only for illustration, since a real block has at least 256 operations. The fix is a loop. The reader checks every segment that ends at or below the head it knows, then reads the status again. If the head rose, it checks the segments up to the new head and reads the status once more. It stops only when the head it reads is one that it has already checked through.

**Listing a segment isn't checking it.** Suppose the head rises and the merge finishes before the first page. That page then lists B and 1–32, and nothing comes after them. A reader that [skips 1–32](storage-sync-next/discovery-and-upload.md#discovery) as above head 16 has checked only through 16, although its listing has ended. On reading head 32 it must fetch 1–32 from the names it kept, or list again from 17.

**Proved for one seq.** For the head read last, `end_checked_below` shows that the reader has checked a segment with the original operation that ends at or below it. If all the segments it checked up to that head agree, they hold the original operation (`end_value_below`). Segments above the head may conflict. The proof assumes that heads never fall and that a segment with the original operation ended at or below that head when the run began. A [head restored inside its only segment](#a-restored-head-inside-a-block) breaks the second assumption even if no head falls during the scan. The proof doesn't show that the loop ends while the head keeps rising.

**Checked with a head that rises.** [HeadScan.tla](../verification/tla/HeadScan.tla) raises the head from 16 to 32 to 64 while passes merge behind it, with one conflicting upload at end 16 and one at end 64.

| What the reader does | Result |
|---|---|
| Stops after checking through the first head | Can accept the conflicting operation alone (`headscan-once`) |
| Reads the status again and compares it with the end of its listing | The same (`headscan-listing`) |
| Counts only what it checked, and lists again from there | Finds the original or reports the conflict, and finishes (`headscan-relist`) |
| Keeps the names it skipped and fetches them when the head rises | The same (`headscan-keep`) |
| Lists again, but the head was restored inside 1–32 before the scan, or falls during it | Can accept the conflicting operation alone (`headscan-fallen`, `headscan-falls`) |
| Opens every segment that holds a seq at or below the head, wherever it ends, uses it through the head, and lists the whole prefix | Finds the original or reports the conflict, and finishes, even if the head falls before or during the scan (`headscan-cross`, `headscan-cross-fallen`, `headscan-cross-falls`) |

**Opening crossing segments has a price.** It makes the result independent of the head. `end_value` in [Scan.lean](../verification/lean/Scan.lean) covers it as it stands, because such a reader passes every live name. But a conflicting upload that nobody announced then stops readers too (`headscan-cross-stop`). A reader that skips it goes on correctly (`headscan-relist`). This is why [readers never open such a segment](storage-sync-next/devices-and-the-directory.md#statuses-that-restores-and-unions-write).

A 404 restarts the scan in each. The head rises twice at most and falls once at most, and a page returns complete end groups. The [GroupScan](../verification/tla/GroupScan.tla) runs check how to get such pages, with a fixed head.

**One page, proved in Lean.** [GroupPage.lean](../verification/lean/GroupPage.lean) takes any fixed listing sorted by end and full pages of P > 0 names. A continuing page keeps exactly the objects with ends from the cursor up to the dropped end, and the next call starts at that end (`more_refines`). These are the facts about a page that `Scan.Grouped` consumes. A page stalls exactly when it is truncated and its P names share one end (`stall_iff`). If no end has more than P names, and every end below the last has fewer than P, the scan finishes within one page more than the number of objects (`runScan_complete`). A group of exactly P followed by a later end stalls. The proof excludes concurrent writes, truncated pages with fewer than P names, and other keys in the prefix.

**Can real listings stall?** This is an estimate from the rules, with no measurement. The [16-aligned cuts](storage-sync-next/discovery-and-upload.md#upload) allow at most 16 ordinary starts for one end, and compaction adds at most one block per level. That is far below the 1,000 names of an S3 or R2 page. Nothing in the format enforces it. Someone with a bucket credential and no key can write 1,000 junk names at one end. The reader would stall before opening any of them, where [today's rule](storage-sync-next/object-storage.md#segments) skips junk with a notice. A provider that returns short truncated pages can split even two names. Compaction would need to keep ordinary continuation, since it is what shrinks an oversized group. Adopting this scan needs a rule for a stall that isn't just reporting it.

**Swift tests.** `ScanTests.swift` runs a test-local version of this reader over the in-memory store. It covers the compaction between pages with matching and differing operations, dropping a trailing group of three names, stalls on the first and on a later page with no verdict, an exactly full last page, and a 404 on the second page that restarts from the beginning. Dropping only the last name, or keeping the cursor after a 404, each made one of these tests fail. The prototype engine doesn't use this scan.

## Merge semantics

**Proved in Lean** for [tag membership](../verification/lean/Tags.lean). Incremental replay of any finite list yields exactly the created tags minus all killed tags, with every kill recorded. Permuting changes preserves this result, including kills before adds and self-kills. Each input supplies its sets of created and killed tags. This assumes stable tag identities and leaves payloads and decoding outside the proof.

`snapshot_correct` proves that a prefix with covered tombstones removed followed by incremental replay agrees with interpreting the entire log, comparing live tags and tombstones outside the covered set. The suffix must never create a covered tag. It may kill one. Whether [identity changes](storage-sync-next/copies-and-device-identity.md#taking-a-new-identity) preserve that premise remains unchecked.

**Proved in Lean** for [node time accumulation](../verification/lean/Times.lean). For one node, folding optional contributions gives the earliest known creation and latest known modification in any order. An empty or entirely unknown input gives unknown. Extending a cached prefix agrees with replay. The proof assumes a consistent time ordering and takes clamping, import flags and which actions touch the node as inputs. It works for any choice of those rules that gives each operation fixed contributions.

## Combining operation forms

**For designing trimming later.** Version 1 has [one encoding per operation](storage-sync-next/operations.md#comparing-operations) and combines nothing, so nothing here applies to it. A program that [trims](storage-sync-next/compaction-and-snapshots.md#trimming) could treat two encodings as one operation when each action is equal or is the other without its inline content.

**Proved in Lean.** [Forms.lean](../verification/lean/Forms.lean) checks that rule for byte-identical fields outside key 5 and equal-length action arrays.

**Which form wins?** For any nonempty finite collection whose encodings agree pairwise, there is one most reduced form (`mostReduced`). At each index the output action comes from an input at that index. The whole result needn't occur in any input. Identical inputs remain unchanged. The proof needs only idempotence of trimming one action. Removing a consistent key 4 twice has the same result as removing it once. The trim function leaves other actions alone, including a key 4 with the wrong hash or length.

**What must a decoder preserve?** [Deferring an unknown operation](storage-sync-next/unknown-and-invalid-operations.md#unknown-operations-wait) postpones its application. A program that trims could still combine its forms before learning a newer field. Suppose a hypothetical new field makes an operation valid only when some action carries inline content.

| Two set-data actions | Action 1 | Action 2 | Hypothetical validity |
|---|---|---|---|
| First input | Inline | Omitted | Valid |
| Second input | Omitted | Inline | Valid |
| Most reduced form | Omitted | Omitted | Invalid |

Both inline values agree with their hashes and sizes. The hypothetical field and all other bytes apart from the omissions and map counts agree. A reader applying an input would see actions. A reader applying the result as invalid would see none. Lean checks this example on the two presence bits. This is a test for a future extension. No current validation rule requires such a field. The example assumes both inputs are available to compare. It does not show how a writer would produce the pair.

`observe_iff_one` gives a test for any proposed interpretation. It agrees on all same-operation pairs exactly when dropping one consistent inline value at one position always preserves the observation, over **all** arrays, including invalid ones. Possible observations include validity and logical effects. Encoded size, cache state and blob requests are outside the intended guarantee. What a trimming program does with fields it doesn't know is [left to its design](storage-sync-next/compaction-and-snapshots.md#trimming).

**How to compare many inputs.** Two actions match if equal or if one is the trim of the other. This is transitive exactly when two different actions that both change under trimming never trim to the same action (`same_trans_iff`). For consistent inline values this would require excluding distinct bytes of equal length with the same hash and all other fields identical. No theorem here assumes that about SHA-256. In a toy example X and Y both trim to T. Comparing X with T and then only T with Y misses that X and Y differ.

`scan_correct` and `Spans.pairwise` check a one-pass comparison per index. Start both representatives at the first input. Compare each next input with the **least** reduced representative and keep both extremes. Either the scan fails on incompatible actions, or the result witnesses pairwise agreement and gives the most reduced action to keep. No hash uniqueness assumption is needed, and neither is storing the least reduced form of the entire operation.

**Scope.** The proof abstracts the action bytes and assumes the trim function above. It does not implement CBOR, compute hashes, judge when it is safe to remove inline content, guarantee blob availability or compare unreadable action arrays.

## Clock order and drift

**Proved in Lean at `8620360f`.** [Clock.lean](../verification/lean/Clock.lean) models the [hybrid clock](storage-sync-next/identifiers-and-clocks.md#the-hybrid-logical-clock) as a pair with a 32-bit counter. Every tick and receive strictly exceeds the previous pair. Receive also exceeds the received pair. By induction on finite chains of local and observed steps, a cut containing an effect contains each cause, for any device tiebreak (`cut_closed`). An observed step can also take a [snapshot maximum](storage-sync-next/compaction-and-snapshots.md#snapshot-format-1) at least as large as every covered valid timestamp.

**Counterexample to a strict resulting clock bound.** With both input walls at most `now + maxDrift`, the output wall of a receive is at most one millisecond further ahead. It exceeds the limit exactly when either input at the limit has a full counter (`exceeds_iff`). This is a one-step bound. It cannot simply be assumed again at the next step.

| Counter received at exactly `now + 60000` | Clock after receipt from zero | Next local write at the same physical time |
|---|---|---|
| 4294967295 | `(now + 60001, 0)` | `(now + 60001, 1)` |
| 4294967294 | `(now + 60000, 4294967295)` | `(now + 60001, 0)` |

Both cases passed the prototype store test (`StoreTests.swift`) `carryAtTheDriftLimitDelaysTheNextEdit`. A second device with the same physical clock waits one millisecond for the new write. This tests accepted inputs, without estimating the frequency of a full counter in practice.

There is no strictly later pair with the same wall at the maximum counter (`no_capped_successor`). A device tiebreak cannot order all such pairs correctly. For a candidate strict limit, `receive_when` and `tick_when` give the earliest allowed physical times for unchanged inputs. This could block local edits after clock correction. The steps [stay as they are](storage-sync-next/choices-made-by-agents.md#clock-counter-carry).

The proof assumes a clock step for every observation, a truthful snapshot maximum, durable clock state and results that fit the wall field. It permits a nonmonotone physical clock. It leaves out crashes, sequence reuse, invalid changes, deferred storage, numeric overflow of the 63-bit wall and whether a device can obtain every causal predecessor from its surviving log.

## Who created the directory?

**The first write and the restart are separate checks.** [FirstDirectory.tla](../verification/tla/FirstDirectory.tla) starts after the local [`ge sync add` step](storage-sync-next/local-database.md#modes). Each copy has the same graph id and can use the graph's one key. The question is whether it may clear `first_sync_pending` and start the ordinary engine. Admission alone doesn't imply a successful status write or an upload.

**A counterexample at `a66952c4` (`first-member`).** No lost reply, crash or reused device id is needed.

1. B is a [detected copy of local A](storage-sync-next/copies-and-device-identity.md#copies-of-a-local-graph). It keeps A's operations, then writes new ones under B. Both can use the same Keychain item under the [first-sync rule](storage-sync-next/encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged).
2. B wins the conditional create. A's prefix listing finds an object.
3. B publishes the shared history, adding A's id to the directory [as a union does](storage-sync-next/devices-and-the-directory.md#statuses-that-restores-and-unions-write).
4. A opens the directory, sees A and clears its gate. A never even sent a create.

The same test can admit A after a restart. The model ends at admission. By [the own-remote rule](storage-sync-next/copies-and-device-identity.md#the-own-remote-check), a retired status already written by B would retire A. A user-requested [rejoin](storage-sync-next/retiring-pausing-and-rejoining.md#rejoining) could then publish A's branch in B's graph without going through the merge checks. Between the directory addition and retirement, A's status may still be absent. The model doesn't check either consequence or [how to resume shared history](storage-sync-next/rebuilding-and-recovery.md#resuming-uploads-of-history) after the gate clears.

**How much can the ids say?** [Directory.lean](../verification/lean/Directory.lean) assumes an initial singleton, distinct device ids, arbitrary additions and no removals or outside loss. Only the resulting set and the engine's own id are known. Every member is a possible creator (`possible_iff`). On a nonempty set the most permissive safe test is exactly the engine's own singleton (`sole_safe`, `safe_le_sole`). No such test also recovers every real creator (`no_safe_recovery`). A list sorted by id gives no more evidence.

| Evidence after a lost reply | Result in the model |
|---|---|
| Own id alone | Excludes the losing original after B adds it (`first-sole`). Can stop the winner if another device joins before it rereads (`first-expand`). Two attempts using the same id can both enter (`first-clone`). |
| Evidence of each exact sealed request, saved before sending | Distinguishes separate attempts even under one device id, assuming distinct bytes (`first-body`). A directory addition changes the bytes and can strand the winner (`first-changed`). |
| Distinct attempt id saved locally and preserved in every directory rewrite | Distinguishes attempts after a join, with shared history or under one device id (`first-stamp`, `first-shared-stamp`, `first-distinct`). If all requests of an attempt share the id, it also passes with failed and late requests, with shared history or an unrelated join (`first-stamp-late`, `first-stamp-join`). A copy made after the id was saved recognizes the other's create as its own (`first-stamp-copied`). [The Lean variant](../verification/lean/Directory.lean) covers a preserved creator id when device ids already distinguish attempts. |

**A late commit.** The first create times out. A read sees nothing and the engine prepares a fresh request. Now the first commits and the second loses. Checking only the latest envelope can strand the winner (`first-latest`). Keeping evidence of every request until the outcome is settled passed with failures before or after commit (`first-body-retry`) and with late commits (`first-late`). These runs allow two copies and publication of shared history by the winner. The runs with saved envelopes exclude unrelated joins.

The [chosen test](storage-sync-next/encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged) is the first one. The other two assume local evidence survives restart and belongs to one attempt. A copy that takes a new identity while its gate is set would therefore have to draw a new attempt id. Losing the evidence is outside the checks. No directory format, recovery method or in-place rewrite of a lost directory is assumed to preserve it in the actual design.

**Other checks.**

- Without outside loss, conditional creation admits just one writer of the initial object (`first-cas`). Overwriting after a list permits two (`first-overwrite`). With only a volatile gate, a crash can start ordinary work before any create (`first-volatile`).
- A failed request before commit can leave an empty remote. Reporting `graph-already-exists` on that observation is wrong (`first-absent`). Listing again before a conditional retry passed for a single writer (`first-retry`) and two with shared history and the singleton test (`first-combined`). The latter excludes unrelated joins.
- A pre-existing stray object blocks creation (`first-stray`). The directory condition doesn't lock the whole prefix against an object copied back after the list (`first-restore`). Deletion of the directory between attempts can allow two creates (`first-loss`).
- When the engine waits for its Keychain item, testing eligibility before checking the Keychain can leave it waiting through arbitrarily many discovery intervals (`first-gated`). The [chosen order](storage-sync-next/encryption.md#finding-the-key) resumes without a foreground event (`first-due`).

**Bounds.** At most two attempts, one process restart and one ambiguous response per attempt. A failure is before commit or hides a committed write. The late cases permit the timed-out request to arrive later, with no guarantee it ever arrives. Each attempt's envelopes are identified by the attempt and a local request number. Matching an envelope is abstracted as recognizing that pair while the directory is unchanged. Weak fairness schedules each engine's work. In the Keychain cases the item eventually arrives. The join case permits one addition as soon as the directory exists. Loss, copy-back and shared history are separate scenarios. No provider, cryptography, Keychain implementation, power failure or status propagation is modeled.

## Retrying a conditional write

**Counterexamples at `b0491f95`.** A [conditional write](storage-sync-next/object-storage.md#conditional-writes) is protected by the ETag of a version the writer has read. [StatusRetry.tla](../verification/tla/StatusRetry.tla) tests an ambiguity in “after reading the object again”. If the writer copies just the ETag into the retry and sends its old body, the condition can succeed even though the body ignores someone else's write.

1. The phone prepares to announce head 120. The Mac prepares to retire the phone at head 100. Both read the same live status.
2. The phone's first PUT fails before it commits. The Mac's PUT commits, retiring the phone.
3. During retry the phone reads the retired status but uses only its ETag. Its prepared live status at 120 now passes the condition and undoes retirement (`retry-revive`). This violates the [permanent retirement rule](storage-sync-next/devices-and-the-directory.md#who-writes-a-status).

The other direction matters too. The phone announces 120. The Mac's attempt fails before reaching the store. Reusing the prepared retirement with the fresh ETag lowers the head to 100 (`retry-lower`). Even checking the retirement bit alone misses the change (`retry-retired`). A correct [retirement](storage-sync-next/retiring-pausing-and-rejoining.md#retiring-another-device) would preserve 120.

If the phone's announcement **commits but the response is lost**, the Mac can read the new head after a 412 and retire the phone there. Refreshing only the ETag on the phone can still undo that retirement (`retry-committed`). For concurrent [directory additions](storage-sync-next/devices-and-the-directory.md#the-directory), the same mistake can drop an id (`retry-directory`). A later listing could restore it.

**What can the command report?** Consider just the first retirement attempt, with no competing write. If it failed before commit, the retiring writer has no success to report (`retry-force-before`). If it committed and the response was lost, the status already says retired in the very next state (`retry-force-after`). Both leave the writer in the same local state. Its phase says retry, its failure flag is set and its read and ETag are unchanged. The difference is in the remote status. The same ambiguity applies to [retiring this device with `--force`](storage-sync-next/retiring-pausing-and-rejoining.md#retiring-this-device). The model represents the retirement bit, regardless of who set it.

**Retry policies.** With only success and 412, reevaluating the read after 412 suffices (`retry-412`). With ambiguous outcomes, both of these preserve all committed facts and terminate in the model.

- Keep the original condition with the original body. A changed object gives a 412 when the condition is evaluated. This can cost another round trip (`retry-same`, `retry-replay`).
- The [engine choice](storage-sync-next/choices-made-by-agents.md#conditional-write-failures) is to reread. With an unchanged ETag and the write still allowed, retry the original proposal. On a change, process what came back before using its ETag. This can require changing the body or stopping altogether. For example, rebuild a retirement from the new head, stop a live write if retired, or add an id to the directory now present (`retry-checked`, `retry-union`).

**Proved in Lean.** [Status.lean](../verification/lean/Status.lean) considers the head and retirement bit of a readable status. A read is sufficient for **every** modeled proposal to preserve the current facts exactly when it covers at least the current head and already reflects any current retirement. A retirement preserves a stale low head, and a live announcement can lose a retirement. The proposals are an announcement, a retirement, and a restore that raises a head, sets a lost retirement again, or both. For arbitrarily many successful conditional writes made from matching reads, the head never falls and a retirement stays set, assuming equal ETags for this object imply equal values of both fields. This includes a successful PUT whose response never arrives.

**Scope.** TLC has two writers, one object, distinct ETags per write, one possible ambiguous outcome per writer before or after commit, and otherwise successful operations or a failed condition. Every non-stuttering run has finitely many steps, so weak fairness of the next step suffices. A previously written matching head already confirms the phone's exact segment in this example. The checks don't cover other status fields, local pruning, conflicting copies, the [rejoin boundary](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id), key loss, missing objects or rollback. The errors model outcomes without assuming how any provider chooses an HTTP code.

## Recreating a missing status

**Checked against `8c355748`.** [MissingStatus.tla](../verification/tla/MissingStatus.tla) starts with a directory entry, no status, `uploaded_seq` = 2 and a cut through 3. The device still has operation 3. A full log also has 1 and 2. Each segment holds one operation. The checks distinguish three questions.

**Does a new head describe readable history?** Recreating 2 before the [own-remote check](storage-sync-next/copies-and-device-identity.md#the-own-remote-check) can leave a gap (`own-rush`). Repairing first and finishing the upload passed for every initial subset of the three segments (`own-full`). With rows 1 and 2 pruned, checking the whole prefix would also let the writer switch ids on any detected gap instead of writing a live status (`own-transit`, `own-switch`). The model stops at that decision.

- With 1 and 3 present, a segment ending above 2 doesn't establish that 2 is present (`own-later`). Checking for a segment **containing** 2 catches this (`own-tail`).
- With just 2 present, that check passes. The writer can finish announcing 3 while a new reader still lacks 1 (`own-limited`, `own-middle`). The [owner accepts](storage-sync-decisions.md#the-operation-log-as-the-definitive-copy) that a device without a full log can miss a loss in the middle. Neither test covers [a segment crossing the chosen head](#a-restored-head-inside-a-block).

**Does a racing restore win?** An unconditional PUT can replace a live head of 3 with 2 or erase a restored retirement (`own-raise`, `own-revive`). Conditional creation, rereading on failure and respecting the restored status passed (`own-etag`, `own-stop`). These cases assume the status stays present after the first successful write.

**Does recreation preserve what was lost?** This is stronger than respecting a status that still exists.

1. A writer announces 3 and loses the reply. Its status and segment 2 disappear. Segment 3 still matches its log. It repairs 2.
2. The [repair step](storage-sync-next/copies-and-device-identity.md#when-the-remote-lacks-own-operations) suggests creating at 2. The [confirmation rule](storage-sync-next/copies-and-device-identity.md#the-own-remote-check) would also announce 3. A retirement between these writes fixes the lower head in the retired status (`own-retire-window`). Ordinary uploads then stop. A later restore or union could still raise it.
3. Creating directly at 3 after repair passed with or without concurrent retirement (`own-repair-confirm`). Even without a gap at 2, creating at 2 can lower a lost head of 3 (`own-lower`, `own-confirm`).
4. If segment 3 was lost too, uploading it **after** recreation eventually catches up without interference, but exposes head 2 temporarily (`own-resume`, `own-transient`). Uploading it before recreation avoids that drop in this example (`own-stage`). The example has just one pending operation, already cut and available.

Respecting a recorded retirement stops the writer. Ignoring it can revive the id (`own-known`, `own-forget`). When it never saw that retirement and no evidence survives, the observations are identical to losing a live status (`own-unseen`). Even a full log doesn't help. Refusing all recreations can stall a live writer forever (`own-wait`).

**Proved in Lean.** [Absent.lean](../verification/lean/Absent.lean) asks when a single live recreation could preserve *every* possible prior status. Fix a bound N on heads, the recorded announcement k ≤ N, a set of possible statuses and which operations can be made readable together. A robust head must cover k and every possible previous head without gaps, and must preserve every possible retirement. `robust_iff` proves such a live head exists exactly when all possibilities are live and every required prefix can be supplied. The least such head is the maximum of k and the possible heads (`robust_iff` shows that it works and `least_min` that no lower one does). The first assumes that whether a seq is readable doesn't depend on the head written. With readers that [skip a segment crossing the head](#a-restored-head-inside-a-block), 1–2 alone makes seq 1 readable at head 2 and not at head 1. The maximum is then still a lower bound, but it may not be enough. This is a criterion for a chosen set of possibilities. It cannot infer them from a listing. For example, a device may have its whole log through 100 and find a matching prefix. If a different copy once announced 120 and no evidence of 101 through 120 remains, this device cannot both preserve that earlier head and make its prefix readable. This last example uses the Lean model, outside the single-writer TLC cases.

**Limits.** TLC allows one restart, at most one racing creation or retirement in the relevant cases and weakly fair work. Matching contents, accessible blobs, successful storage after the initial losses and no second deletion are assumptions. No competing copy, directory rollback or repair of another device is modeled.

## A later cut during an upload

**At `620e3a6b`.** A [cut](storage-sync-next/discovery-and-upload.md#upload) records how far the log has been made durable for upload. A later cut can move that number. The acknowledged head says how much was actually announced. [ActiveCut.tla](../verification/tla/ActiveCut.tla) tests implementation errors that would confuse them.

1. A writer sends a segment through 1. Another edit and a durable cut through 2 follow.
2. Reading `cut_seq` again to choose the status can publish head 2 with no segment for 2 (`cut-head`).
3. Even if the status correctly announces 1, reading the new cut when recording the response can raise `uploaded_seq` to 2 (`cut-record`). A writer that deletes announced rows then discards its only copy of 2 (`cut-loss`). The later edit can arrive between the status write and this transaction.

Announcing only through a completed segment, then recording exactly the acknowledged head, passed with a fixed active cut (`cut-freeze`), optional earlier announcements (`cut-early`) and finite extension (`cut-extend`). At most three durable edits, one segment each, one possible restart, no concurrent status writers, no remote loss and weak fairness of work. On restart the writer confirms the contiguous prefix, which exactly matches its log. The checks at `23e94e81` cover lost replies to a segment or a status write. They assume working credentials, valid operations and available blobs.

**Can later edits delay the announcement?** The [scheduling choice](storage-sync-next/choices-made-by-agents.md#active-cut) fixes the end for this upload. [Cut.lean](../verification/lean/Cut.lean) counts successful service steps for one active upload with no early announcements. Each step sends one segment if any remain, otherwise it writes the status. Count additional segments admitted to this cut just before each step. `published_iff` proves that a status has been written by step n exactly when some prefix of the first n steps is longer than the total segment work admitted through that prefix, initial work included.

- Holding the active end fixed until a status is written costs exactly N + 1 steps for N segments (`frozen`). Admitting at most B extra segments costs at most N + B + 1 (`bounded`).
- Admitting one new segment before every step keeps the backlog constant (`chasing`). Each step succeeds and no status is written during that stretch. This gives delays limited only by available seqs in this example. The proof uses natural numbers and assumes a fixed split. It gives no wall-time or crash bound.

**Prototype check.** The Swift test (`RevisedEngineTests.swift`) `anUploadAcknowledgesOnlyWhatItSent` adds a second edit and records a cut through 2 inside the first segment's PUT, after storage but before the response. The prototype records only 1, keeps 2 and sends exactly that suffix on the next pass. It has no remote status for this test to check.

## Resuming a history upload

**Checked against `8f984d93`.** A [switch to synced](storage-sync-next/local-database.md#modes) can include changes from other ids. The user authorized those uploads. The [ordinary engine](storage-sync-next/processes-on-one-device.md#what-the-engine-reconciles) only repairs its own operations automatically. [ResumeHistory.tla](../verification/tla/ResumeHistory.tla) separates the question of **which work is authorized** from **how far it has got**.

**Switch.** R inherits A:1 and A:2 from a local copy. The first directory create succeeds. R has no own edits. The target lacks A's status.

| Restart policy | Result |
|---|---|
| Clear `first_sync_pending`, keep the rest in memory | A crash can leave no work scheduled (`resume-none`). Recording the job in a later transaction leaves the same window (`resume-later`). |
| Infer work from retained foreign rows whose segments are absent | A crash after both segments exist leaves them without a status (`resume-absent`). |
| Infer work from every retained foreign row | Finishes the switch (`resume-guess`). An ordinary full-log device after outside loss would also upload A without a request (`resume-infer`). |
| Upload such rows only above the cached head | Finishes a new switch and skips an ordinary Mac with A:2 cached (`resume-above`, `resume-cached`). After seeing a status copied back at 0, the Mac can have both rows applied and retained, a lower cached head and both segments missing. It uploads A without a request (`resume-rolled`). A saved job check leaves that Mac alone (`resume-passive`). |
| Treat no scheduled work as permission to prune | With full history off, a restart can discard the last local copies before upload (`resume-prune`). This is an implementation error. The [log rule](storage-sync-next/local-database.md#the-log) protects rows in transit. |
| Stop tracking once the segments exist | A crash strands both files without a status (`resume-segments`). |
| Finish on sending the status | The request can fail before commit. A crash can leave no retry, and a device keeping only operations in transit can discard A before announcement (`resume-sent`, `resume-discard`). |
| Start after a successful create with the request already recorded, retain rows until confirmation, then clear the request | Passed for a device keeping only operations in transit and for one keeping the full log. An ordinary device without a request sent nothing (`resume-switch`, `resume-full`, `resume-idle`). |

The last policy needs no separate progress counter in this model. A restart checks for matching segments and the directory entry, then checks the status. An outstanding conditional create may finish after a retry. Here both propose the same retirement and head. These tests assume the source rows and the target are still the ones the user chose. Inferring authorization from a lost prefix alone is unsafe even if a device with additional durable information could tell the cases apart.

**Union.** [Step 3](storage-sync-next/rebuilding-and-recovery.md#merging-graphs) could assign own operations through the last seq at the local step to the history upload. The specification uploads them last instead, and saves no such boundary. Suppose R:1 existed then, a client adds R:2, and a later cut covers 2. Reconstructing the boundary from the latest cut includes R:2 in history (`resume-latest`). A local source can even have no recorded cut yet. Reading that as 0 excludes R:1 (`resume-nocut`). These are errors in such a split. Neither example establishes data loss. If R has already published its own status, repeating the initial refusal because the target now knows R can strand A's work (`resume-known`). With a saved boundary and resuming after the local step, both prefixes finish (`resume-union`, `resume-local`).

[Origin.lean](../verification/lean/Origin.lean) proves when exact recovery of a value from stored evidence is possible. Any two histories that look the same must require the same value (`exact_iff`). For n own operations, **if** all n + 1 splits before and after the local step can lead to the same remaining fields, the distinguishing information must encode n + 1 possibilities (`boundaries`). Saving the end suffices for this number. The theorem doesn't require a new column or decide whether a different split would also work.

**Restarting SQLite.** [The tests](../verification/test_history_resume.py) close the database after each statement of the candidate transactions. With either full-log setting, recording the job when the mode changes keeps it present on both sides of the directory gate. Recording it in the same transaction that clears the gate also closes the immediate restart window, but needs some other protection for in-transit rows before then. Splitting either the handoff or the final release of in-transit rows across commits exposes an intermediate state.

For a union, let 0, 1 or 2 of two own edits precede the local step and record a later cut through 2. The test compares every row of `meta`, `op`, `op_chunk`, `version_vector`, `deferred`, `deferred_chunk` and `sync_state`, and the schema version. All three cases agree. Adding the end to the local transaction distinguishes all three. This compares the named fields only. The fixtures use opaque operations, omit materialized facts and open no files outside the test databases.

**Limits.** One foreign writer, two matching segments, at most one process restart and one ambiguous conditional create. The create can fail before commit, succeed with a lost response or arrive late. Work and outstanding requests have weak fairness. The union's own upload is one abstract step, with one optional later cut. No loss during a job, target change, divergent operations, competing status writers, renumbering or new foreign arrivals. The model starts after a successful directory create or committed merge. It leaves out a refused gate, failures of later own operations and power loss.

### Which rows a restart may upload

**A saved job doesn't say which rows it covers.** After a merge or a switch, `op` holds the source's rows of other devices. Discovery and backfill of the target add more. The user asked for the first kind to be uploaded. [HistoryScope.tla](../verification/tla/HistoryScope.tla) lets the target lose an operation or has a head put back by one, restarts the engine while `history_upload` is set, and compares ways to find the work again.

| How the restart finds its rows | When the target may be downloaded | Result |
|---|---|---|
| Every `op` row of another device | After the upload, with the job still recorded | The engine applies B:1 from the target, the target loses it, and the restart uploads it again without a request (`scope-union-loss`, `scope-backfill-loss`). A status that went back is raised again too (`scope-union-rollback`). |
| The same | At any time, for a switch | The same unrequested upload (`scope-switch-loss`) |
| The same | Only once the job is cleared | Passes (`scope-union-cleared`, `scope-switch-cleared`, `scope-hole-scan`) |
| Rows through a saved largest seq per device | After the upload, with the job still recorded | A source with A:1 and A:3 uploads the target's A:2 (`scope-hole-max`) |
| Rows through a saved gapless prefix per device | Only once the job is cleared | A:3 is never uploaded, with no fault needed (`scope-hole-prefix`) |
| Exactly the rows held at the commit | At any time | Passes (`scope-hole-freeze`) |

A complete source can have such a gap. A full-log device backfills 1 and 3 under a snapshot while 2 is lost, then rebuilds from a remote that has only 1. Its log is complete for its vector, and 3 stays in `op`. [Step 3](storage-sync-next/rebuilding-and-recovery.md#merging-graphs) uploads 3, while the head stays at 1.

**The simplest rule that passed** needs no list of rows. Don't download from the target, by discovery or by backfill, until the transaction that clears `history_upload`. [Merging graphs](storage-sync-next/rebuilding-and-recovery.md#merging-graphs) already puts the downloads after the statuses, and [the specification](storage-sync-next/rebuilding-and-recovery.md#resuming-uploads-of-history) has this rule for merges and switches. The cost is that a device sees nothing new from the target during a long upload.

**Limits.** One target operation, one fault and one restart. The model assumes a saved job for a switch, as [the text has it](storage-sync-next/rebuilding-and-recovery.md#resuming-uploads-of-history). With an exact list, the check for unrequested uploads holds by construction, so that run only shows that the work finishes. Deferred rows, other restorers and the uploader's own rows are left out.

## Concurrent merges and foreign status creation

**Two races on an absent status.** The rule that a union never retires a live device applies to an existing live status ([statuses that restores and unions write](storage-sync-next/devices-and-the-directory.md#statuses-that-restores-and-unions-write)). Neither race changes an existing live status to retired. Both start with A's status missing. Two writers try to create it using `If-None-Match: *` in [ForeignCreate.tla](../verification/tla/ForeignCreate.tla).

**Concurrent merges.** A writes A:1. A [local copy](storage-sync-next/copies-and-device-identity.md#copies-of-a-local-graph) keeps A:1 under A's id and takes id B for new edits. A writes A:2. Both pass [merge preflight](storage-sync-next/rebuilding-and-recovery.md#merging-graphs) in a third graph which knows neither id. A commits locally with `uploaded_seq` at 0. If B creates a retired status for A at head 1 before A's startup [own-remote check](storage-sync-next/copies-and-device-identity.md#the-own-remote-check), A stops in five steps at `OwnCheck` without uploading seq 2 (`foreign-race`).

If A passes `OwnCheck` first, uploads seqs 1 and 2, and meets B's retired status at `AWrite`, A stops permanently under id A, leaving seq 2 above head 1 (`foreign-bytes`, kept under [D8](storage-sync-decisions.md#devices-and-discovery-batch-5)). Head-0 creation right after commit still loses (`foreign-early`), and overwriting retirement breaks the permanent rule (`foreign-revive`).

**Merge controls and costs.** The announced prefix stays readable, the first retirement state is preserved and both commands reach a terminal state, which can include stopping (`foreign-valid`). Serializing the two commands lets A finish or refuse before committing (`foreign-original`, `foreign-copy`).

Trying to claim a live status at 0 before the local step avoided stopping after commit (`foreign-claim`). A is then visible in the target before committing (`foreign-orphan`). The model shows that window. A crash there could leave an orphaned status and block a retry (the device [stops with its merge unfinished](storage-sync-next/rebuilding-and-recovery.md#resuming-uploads-of-history) instead).

**Restore racing a union.** A third device knows A live with seqs 1 and 2, A is in the directory, and A's status is missing. A concurrent [restore](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote) and union B holding seq 1 reach head 2 (`foreign-restore`), while the first creator decides live or retired (`foreign-live`, `foreign-retired`).

**Proved in Lean.** `ForeignStatus` in [Status.lean](../verification/lean/Status.lean) uses atomic `Option State` updates abstracting conditional writes for a restore knowing no retirement and a union (`Status.Writes` covers existing statuses only). On an existing status, every order and repeat keeps retirement and gives the exact maximum head (`apply_keeps`, `run_some`, `run_some_congr`). When the status is absent, reversing two updates gives the same result exactly when their retirement bits agree (`commute_iff`). The first update fixes retirement and the head reaches the maximum (`run_none_cons`).

**Assumptions and limits.** `ForeignCreate.tla` tracks only A's history and status, assumes matching seq 1 bytes, and merges B's commit, upload, and directory write into one step, and A's upload and directory write into another. It omits errors, lost replies, claim-to-commit crashes, stale directories, ETag retries, other foreign ids, rejoin, and the [own-remote check](storage-sync-next/copies-and-device-identity.md#the-own-remote-check) branch announcing confirmed seq 1 if B uploads before creating A's status. `ForeignStatus` assumes confirmed matching prefixes and atomic updates, and omits restores that set a retirement again, [unknown-id exports](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote), explicit retirements, live writes, loss, and [restored heads inside a segment](storage-sync-next/devices-and-the-directory.md#statuses-that-restores-and-unions-write).

### Rejoining with an unfinished merge

**Counterexample to rejoining as written.** [RetiredMerge.tla](../verification/tla/RetiredMerge.tla) continues the first race above. A's merge is committed, `uploaded_seq` is 0, and B's union has created A's status as retired at head 1. B's graph had deleted the edge that A:1 added, and that deletion names the tag A:1. A also holds a row of C, a device of its old remote that the target doesn't know, and A:3 written after the merge. The user then runs `ge sync rejoin`.

| What A does | Result |
|---|---|
| Renumber everything above `uploaded_seq` | A:1 becomes N:1 under the new id. The deletion doesn't name it, so the edge comes back (`merge-text`). |
| Read the retired head, and renumber above it in the next local transaction | Passes while no other union touches A (`merge-head`). If a third copy holding A:2 raises the retired head later, that edit exists twice (`merge-head-raised`). |
| The same, but `history_upload` ends with the old identity | C's history never arrives (`merge-head-lost`). |
| The same, but the user never rejoins | The committed merge stays unfinished (`merge-head-stay`). |
| Finish the union first, raising A's own retired head like any other id's, then record that head and stop | Passes with the third copy, with and without a rejoin (`merge-finish`, `merge-finish-stay`). Without one, A also records the head and drops the job. |
| The same, but the last own seq at the local step isn't saved | After a restart a local source with no cut resumes at 0 and the duplicate returns (`merge-finish-unsaved`). |

**What finishing first would change.** The status stays retired, and rejoining still waits for the user. It needs an exception to the rules that a [retired device](storage-sync-next/retiring-pausing-and-rejoining.md#a-retired-device) uploads nothing above its retired head, doesn't write its status and stops syncing, and to the permanent rule that a union writes statuses [for other devices](storage-sync-next/devices-and-the-directory.md#who-writes-a-status). A can't tell a union's retirement from one that a person asked for, so it would also finish a merge after a deliberate retirement. The owner [chose to stop](storage-sync-next/rebuilding-and-recovery.md#resuming-uploads-of-history), and to [finish the merge from an export](#finishing-the-merge-from-an-export) in a new directory.

**Limits.** Every overlap agrees and every upload can succeed. The third copy holds nothing beyond the local step. No status goes back. If the retired head fell after A recorded it, A:2 would be missing under both ids for new readers, as in [a rejoin that renumbers](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id).

**When something blocks the union.** [BlockedMerge.tla](../verification/tla/BlockedMerge.tla) adds one obstacle to that story and asks whether A can ever rejoin. The text now refuses to rejoin while the merge is unfinished, so these runs compare designs that it doesn't use.

| Rule | Obstacle | Result |
|---|---|---|
| Finish the union first | A blob that can't be read, an invalid own operation, or a different operation in the target | A can never rejoin (`blocked-own`, `blocked-foreign`, `blocked-invalid`, `blocked-clash`). |
| Renumber above the retired head | A blob of C can't be read | A's edits get out, and C's history waits (`blocked-foreign-head`, `blocked-foreign-job`). |
| The same | A's own blob can't be read | A's later edits wait behind it under the new id too (`blocked-own-head`). |
| The same | C deleted A:2 earlier | The deletion misses the new tag (`blocked-removed`). |
| The same | A:2 is restored later | The edit exists twice (`blocked-late`). |
| Trust the number of a head whose operations differ | A different A:2 | The merge reports success, and A's edit is never announced (`blocked-number`, `blocked-blind`). When renumbering, splitting after the last operation that agrees avoids this (`blocked-match`). |

No rule that was tried works in every case. That supports stopping and letting the user finish by hand, as the owner chose.

### Finishing the merge from an export

[ExportMerge.tla](../verification/tla/ExportMerge.tla) follows [the route in the text](storage-sync-next/rebuilding-and-recovery.md#resuming-uploads-of-history): export the log, restore it into a new directory, merge that, then remove the old directory.

| Variant | Result |
|---|---|
| The export stops at `uploaded_seq`, as that of any other synced graph does | The local step has set `uploaded_seq` to 0, so the export holds none of the device's own operations. Removing the old directory loses them (`export-text`). The text makes an exception for this device. |
| Programs still write in the old directory after the export | Those edits are lost (`export-late`). |
| Nothing carries the blobs across | Blobs that only the old directory holds are lost with it (`export-blobs`). If it is kept until the target has everything, the route never ends (`export-stuck`). |
| The whole own log and the blobs are carried across, and the old directory is removed only once the target has everything | Passes, also if edits arrive late, by exporting again (`export-fix`). |

The last row needs a way to [bring the blobs across](storage-sync-next/rebuilding-and-recovery.md#log-exports) and a check that the target has everything, including what was written since the export. The model has one device id, matching operations and no other faults.

## Whole engines against one bucket

[test_protocol.py](../verification/test_protocol.py) runs the rules together, where the other checks isolate one each. Two to four devices edit, upload, discover, rebuild, take new ids, rejoin and restore against one bucket, while others compact it and build snapshots. Any engine can stop at any request or local transaction and start again. A write can fail, lose its reply, or land long after its engine gave up on it. At the end every device restarts, every device with the full log runs a restore if the bucket lost anything, and one more device joins. All of them must then show exactly the facts that were added and not removed.

In the tables of runs from here on, "as the text says" means the specification at `177dd93c`: a device renumbers its pending changes when it takes a new id, flushes edits only before an upload, and lets a restore count only what the restoring device holds. The specification has since adopted the [three rules](#when-only-a-conflict-renumbers), and changes behind a lost one wait. A restore still needs a complete log or an export.

With no loss, copy or retirement, 24,000 runs as the text says passed. No device took itself for a copy. The other rows also cover 24,000 runs each.

| Faults | Rule for a new id | Runs that failed |
|---|---|---|
| Retirement and rebuilds | Split at `uploaded_seq`, as the text says | 37, with an edit that exists twice |
| The same | Split at the old id's head if that is higher | 0 |
| Loss of segments and statuses | As the text says | 14, the same way |
| The same | Split at the old id's head, then retire the old id | 4, the same way |
| The same | Retire the old id, then split at its head | 0 |
| Copied or restored databases, all caught by the copy marker | As the text says | 3,325, the same way |
| The same | [Pending changes keep their id](#pending-changes-that-keep-their-id) | 0 |

**Where an edit gets two ids.** One way starts with a status write whose reply is lost. The device recorded nothing, its head is up, and someone retires it. On rejoining it gives the announced edit a second id. It then removes the edit, but the removal names only the new tag. Everyone who had read the old id still shows the edit. A stop between the write and recording it has the same effect. This is the first case of [a rejoin that renumbers](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id).

**Splitting before the head is fixed.** A device that lost changes it no longer holds [goes on under a new id](storage-sync-next/copies-and-device-identity.md#when-the-remote-lacks-own-operations). Its last status write can still be on its way. If that lands after the split, it announces the changes under the old id as well. Retiring the old id first makes the late write fail. Now the changes wait under the old id, so a late write does no harm.

**Statuses that come back too low.** This needs a status to be lost while the restoring device was behind, and the owner of that status to be retired. The changes above the restored head then stay in the bucket, and nobody may read them. With every fault but copies, 24,000 runs gave these results. All of them retire the old id first and split at its head.

| Rules added | Runs that failed |
|---|---|
| A restore also counts [what the bucket holds up to the last head it read](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote) | 5 |
| A retired device [raises its own head](storage-sync-next/retiring-pausing-and-rejoining.md#a-retired-device) to what it had recorded as announced | 37 |
| Both | 0 |

These counts let every device with the full log restore at the end. If only the first one does, both rules together still fail in some runs. In the one examined, a retired device had rejoined and alone still held the lost change.

**Changes that wait.** Some changes wait on some devices, as they do [for the clock or an upgrade](storage-sync-next/writing-and-applying-changes.md#applying-a-change), and the same device's later changes wait behind them. With rebuilds and retirement, 24,000 runs passed. With every fault but copies and both rules above, one failed. A device had lost a change that it no longer held, and its status was lost too. It therefore had nothing to retire and [renumbered at once](storage-sync-next/copies-and-device-identity.md#when-the-remote-lacks-own-operations), and a restore then announced the same changes under the old id.

**The rarest failures.** With both rules, 3 of 120,000 longer runs failed. Each needed at least two faults together.

- A restore wrote a head [inside a segment](storage-sync-next/devices-and-the-directory.md#statuses-that-restores-and-unions-write) of the bucket. This also happens without damage to the segments, when a change waits on the restoring device and the change before it doesn't. Making a segment end at the new head fixed one of the two runs. In the other, readers then got the change, but one device had already applied a later one that the restored head no longer covers.
- A device's status was lost, and the write that would create it again was delayed. The device then found that it lacked a lost change. It had no status to retire, so it renumbered its pending changes, and the delayed write announced them under the old id too. Creating a retired status with head 0 first makes the delayed write fail.
- A status write whose reply was lost, then the loss of that status, a restore from a device that was behind, and a retirement. No remaining record shows that the change was announced. Neither fix helps.

With pending changes that keep their id, 1 of 119,540 runs with waiting changes and power failures failed, and none of 110,339 runs without losses. If databases are copied too, about 1 run in 5,000 with losses fails.

**Limits.** These are random runs, so a pass is not a proof. Timestamps, keys, the directory and paging are left out. [Blobs](#blobs-with-whole-engines) and [operations that a program can't use](#operations-that-a-program-cant-use) have runs of their own. Blocks hold powers of 4. The bucket never loses the only copy of a segment, and it loses a retired status only if the restoring device has read it. Without that last limit, a restore can bring the status back as live and too low after the device has rejoined, and an announced edit stays hidden. A review ran that case, and neither added rule covers it. Except [where it is stated](#rebuilds-that-catch-up), the runs use an older rebuild, which ignores rows kept of other devices and begins again after an interruption. They also let a retired device finish its rebuild before it rejoins, which the text leaves open.

### Rebuilds that catch up

With `rebuild="catch up"`, [test_protocol.py](../verification/test_protocol.py) follows the [specification's rebuild](storage-sync-next/rebuilding-and-recovery.md#rebuilding). A device goes back to an empty graph or a snapshot. It then applies changes by the ordinary rules, from the rows that it kept and from the bucket. An interrupted rebuild goes on where it stopped. A rebuild refuses, or asks, if the bucket went back. Pending changes keep their id, every edit is flushed, and a restore counts all that the bucket holds. Changes behind a lost one wait. Each row covers 24,000 runs.

| Faults | Runs that failed |
|---|---|
| Rebuilds | 0 |
| Rebuilds, copies, retirement and waiting changes | 0 |
| Rebuilds and losses | 0 |
| Every fault at once | 0 |
| The same, and some devices never come back | 0 |
| Each of these again, with tables that a bug damages before each rebuild that the user starts | 0 |
| Every fault at once, but changes behind a lost one get a new id | 53, with a deleted edit that comes back |

The last row is the [cost of renumbering](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id), not of the rebuild. The older rebuild fails 67 there. With damaged tables, a rebuild that never finishes shows up as a failure. In the row with every fault, rebuilds waited 18,955 times, for a restore or an upgrade, and refused 21,579 times.

- **A rebuilding device has to read its own changes past its head.** A restore can write a phone's head too low while the phone rebuilds. If that happened earlier, the rebuild refuses first and the ordinary check raises the head. The phone doesn't keep the full log, so its announced changes are only in the bucket, partly above that head. If the rebuild fetches them only through the head, it can't finish. It can't raise the head either, since a rebuilding engine writes nothing. The phone then stays read-only (`test_rebuild_reads_past_its_own_head`). With older rules for restores, 62 of 24,000 runs ended like this or with a wrong graph, and none if the rebuild reads its own changes through the last one that it recorded as announced. The rebuild has to do that whatever the head says.
- **A phone that can't read its own pending change can't finish a rebuild.** The rebuild from the log [refuses first](storage-sync-next/rebuilding-and-recovery.md#rebuilding) in that case. The one from a snapshot has no such check. It empties the tables and then waits for the upgrade, and the phone is read-only until then.

**Limits.** Emptying the tables and the checks before it are one step. The clock, disk space and damaged rows are left out. The first device always holds what the bucket lost, except where devices never come back, so a rebuild that waits for good is rare in these runs.

### Before anyone restores

The runs above restore before they look. [test_without_restores.py](../verification/test_without_restores.py) ends every fault, lets all devices sync until nothing changes, and looks before anybody restores. Restores never ran in these runs until then.

**Without losses nobody has to do anything.** Retirement, rebuilds, copies, power failures, exports and waiting changes left nothing wrong in 24,000 runs. All devices agreed after each had synced three times at most.

**Losses.** In 24,000 runs, the bucket lost about 36,000 segments and statuses.

| | As the text says | The [three rules](#when-only-a-conflict-renumbers), renumbered at once | The three rules, and changes behind a lost one wait |
|---|---|---|---|
| Runs in which a device shows something wrong before a restore | 1,615 | 1,605 | 1,997 |
| Devices that are wrong and can't tell | 108 | 54 | 1,420 |
| Runs in which an edit is still missing after the first device restores | 0 | 0 | 0 |
| Runs in which a deleted edit comes back after it | 22 | 145 | 0 |

- **A small loss hides more.** In a run of the second column that shows something wrong, the bucket lacks 2 changes on average, and the device that misses most misses 7 edits. Later changes wait behind the gap. A lost removal shows as an edit that should be gone.
- **Waiting is mostly silent.** Other devices see no gap when a phone holds its changes back. Only the phone can say so. If the changes are renumbered at once, almost every wrong device sees a gap in what a head announces, and can ask for a restore.
- **Late restores bring back more deleted edits.** In the case examined, an upload was interrupted before its status write. The device renumbers those changes, and the restore announces them under the old id too, since it counts everything in the bucket. If the restore counts only up to the last head it read, none come back, but [that rule hides edits](#when-only-a-conflict-renumbers) with other faults. If the device first deletes its unannounced segments, 30 do. With every fault that made little difference, and cost one run an announced edit.
- **An engine that keeps running doesn't notice its own losses.** The [own-remote check](storage-sync-next/copies-and-device-identity.md#the-own-remote-check) looks for them at a start, and after a status write is refused. If the engines go on without a restart, 2,729 runs show something wrong instead of 1,605. So a running engine [checks again once a day](storage-sync-next/choices-made-by-agents.md#own-check-while-running).

The runs don't show how long this takes in hours, and nobody writes edits while the devices settle.

### Blobs with whole engines

[test_blobs.py](../verification/test_blobs.py) adds [blobs](storage-sync-next/blobs.md) to the engines. About half of the edits name a blob, some by copying a hash. At the end, every version that a device shows must have its blob in the bucket. Only the first device restores. Unless a row says otherwise, pending changes [keep their id](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id), and nothing evicts blobs, as in version 1. Each row covers 24,000 runs.

| Situation | Rule | Runs in which the bucket lacks a blob |
|---|---|---|
| Copied databases, retirement and rebuilds | As the text says, also for new ids | 0 |
| The same, and the copies come without the blobs beside the database | The same | 0 |
| The same | Pending changes keep their id | 362 |
| Copies with their blobs, and exports that hold pending changes | The same | 160 |
| The last two together | A device also checks the blobs of its own changes when it finds them in the bucket already | 0 |
| Losses of blobs, segments and statuses | Only the device that restores [repairs blobs](storage-sync-next/blobs.md#blobs-the-remote-lacks) | 2,437 |
| The same | Every device does so after a restore, for the blobs of current versions | 81 |
| The same | The same, for each blob that its log or its current versions name | 26 |
| The same | The same, for each blob that it holds | 0 |
| The same | Every device does so now and then, for the blobs of current versions | 0 |

- **A change without its blob.** If pending changes keep their id, a copy or an export can upload a change of the original. It doesn't have the blob, so it uploads the change without it. The original then finds its change in the bucket, counts it as sent, and never uploads the blob. The check in the fifth row closes this. If the changes are renumbered, each device uploads its own, blobs included.
- **Repairs that come too early.** The 26 and 81 runs have a device that repaired its blobs before it had received the version that names one of them. Uploading every held blob avoids that, but also uploads files that no version ever named. Repairing now and then needs neither that nor a request from the device that restored.
- **Blobs of replaced versions.** The table counts only versions that a device still shows. A second agent also looked at older ones, in 3,000 runs with losses and repairs now and then. In 374 runs, some device held the blob of an announced version that the bucket lacked, if repairs look only at current versions. If they also look at the log, 174 did, since a phone forgets which versions it wrote. If they upload every held blob, none did. Looking at the log has a cost once blobs are collected: collected blobs were back in the bucket at the end of 150 of 3,000 runs, and of 41 if only current versions count.
- **Eviction** is [left for later](storage-sync-next/blobs.md#collection-and-eviction). If a device may evict everything but the blobs of pending changes under its present id, 669 runs end with a blob that nobody holds any more. Sparing pending changes under earlier ids too leaves none. With losses, copies, retirement and rebuilds, 2,098 runs still do, because the bucket had lost the blob before the device evicted it. If the device first asks the bucket whether it has the blob, none do. So a later version [has to ask](storage-sync-next/choices-made-by-agents.md#evict-checks-bucket).

**Limits.** Junk, blob files that can't be read, sizes, wants and old copies of the bucket are left out. A device checks and evicts in one step. The bucket loses only blobs that some device holds at that time.

### Operations that a program can't use

These runs of [test_protocol.py](../verification/test_protocol.py) have copies, retirement and rebuilds, and pending changes [keep their id](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id). Each row covers 24,000 runs.

**An own operation that is invalid.** A program with a bug wrote it, about once per run. Its effect shows only on that device. The [question](storage-sync-next/unknown-and-invalid-operations.md#invalid-operations) is what the engine does when it finds it before uploading.

| Repair | Runs that failed |
|---|---|
| None. Uploads stop there, as the text says | 14,915 |
| Drop it, and give the later changes a new id | 33, with a deleted edit that comes back |
| Upload it as it is, and rebuild the tables of the device without its effect | 0 |

With every other fault too, and changes behind a lost one waiting, the second row fails 52 times and the third never. The third needs no new id, since [every reader applies an invalid operation as nothing](storage-sync-next/unknown-and-invalid-operations.md#invalid-operations). The engine has to look for invalid operations before the own-remote check. Otherwise a copy may have uploaded the operation already, and the device counts it as sent and keeps its effect. The runs assume that every program judges validity alike, and that the operation still has its identity and fits in a segment. A copied local graph also holds the invalid operations of the original, under the original's id. If the copy doesn't look for those, it goes on showing their effect.

**Own operations after a downgrade.** Some pending changes were written by a newer version of the program. It makes no difference to the final state whether the older one [uploads them as they are or waits](storage-sync-next/local-database.md) for the upgrade that every run ends with. Renumbering is the difficulty, since the program can't rewrite what it can't read. As the text says, that came up 2,104 times. If pending changes keep their id, it never did, and 44 times if the bucket also loses objects. These runs have no blobs.

An older program can't tell which blobs such a change names. [test_blobs.py](../verification/test_blobs.py) hides them from it (`unknown`). Each row covers 24,000 runs with waiting changes, and with the rebuild that catches up.

| What the older program does | Runs in which the bucket lacks a blob |
|---|---|
| It uploads the change without its blobs | 4,498 |
| It waits, but counts a change that it finds in the bucket | 39 |
| It first uploads every blob that it holds and the bucket lacks, then the change | 0 |

The third row also holds with copies, retirement and rebuilds, and with losses if every device [repairs blobs now and then](storage-sync-next/blobs.md#blobs-the-remote-lacks).

### Moving a graph to another bucket

[test_moving.py](../verification/test_moving.py) follows the [steps for moving a graph](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote). The other devices are paused, one device with the full log restores into the empty bucket, and the others change their settings one by one while everyone keeps editing. Each row covers 24,000 runs.

| Before the move | Rules | Runs that failed |
|---|---|---|
| The first device [may lack changes](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote) | As the text says | 8,773 |
| The same, with losses | The [three rules](#when-only-a-conflict-renumbers) | 11,612 |
| The others aren't paused, with losses | The three rules | 16,022 |
| The first device has downloaded everything | As the text says | 31, with an edit that comes back |
| The same, and the others change their settings [only after the restore](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote) | As the text says | 0 |
| The first device has downloaded everything, but some changes [wait for the clock or an upgrade](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote) | The three rules | 5,700 |
| The same, and the restore uploads waiting changes too | The three rules | 0 |

The text warns about devices that aren't paused. It doesn't say that the first device must be up to date. Changes that only the old bucket holds then never reach the new one.

**A move that never failed.** The first device holds the complete log and has applied everything. The others change their settings only after its restore has finished. Then 0 of 24,000 runs fail, also with changes that waited, under the text's rules and under the three rules if changes behind a lost one are renumbered at once. With losses before and after the move, 2 and 5 of 24,000 still bring a deleted edit back.

**When the others change their settings.** Under the specification's rules, the others needn't wait for the first restore. The first device has applied everything from the old bucket in these runs.

| Faults | Runs per cell | Changes behind a lost one wait, settings changed at any time | The same, only after the restore | Renumbered, at any time | Renumbered, only after the restore |
|---|---|---|---|---|---|
| None | 120,000 | 0 | 0 | 204 | 0 |
| Changes that wait for the clock or an upgrade | 24,000 | 0 | 0 | 40 | 0 |
| Losses | 24,000 | 0 | 0 | 65 | 18 |
| Copies, retirement and rebuilds | 24,000 | 0 | 0 | 26 | 0 |

The price of not waiting is a new id: without faults, about 13,000 were taken in 120,000 runs, against 6.

**A status that the old bucket lost.** The first device can't tell that it lacks a device's changes if the old bucket lost that device's status. Then 173 of 24,000 runs with such losses fail, and edits are missing in the new bucket, whether or not the others wait. None fail if the first device also restores the old bucket before it moves, since that restore counts all segments there (`test_lost_status_before_a_move`). With every other fault too, 72 fail without that restore and none with it.

With an up-to-date first device, it doesn't matter whether devices [forget the statuses](storage-sync-next/choices-made-by-agents.md#old-remote-bookkeeping) that they had read in the old bucket. With the three rules, 24,000 runs pass either way. The runs cover no blobs and no directory.

### Pending changes that keep their id

When a device takes a new id, its pending changes could be renumbered, or [keep their id](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id), which the text now says. The device leaves them under the old id, publishes them there as history and raises that id's head, as a restore does. Only what it writes afterwards gets the new id. This is what a [copy of a local graph](storage-sync-next/copies-and-device-identity.md#copies-of-a-local-graph) does already.

| Faults | Renumbering | Keeping the ids |
|---|---|---|
| Copies | 3,325 of 24,000 | 0 |
| Retirement, loss and rebuilds | fails as above | 0 with the restore rule above |
| Copies, retirement, loss and rebuilds | not run | 5, with the restore rule above |
| [Merges of graphs](#merging-graphs-with-whole-engines), copies, retirement and rebuilds | fails with copies alone | 0 |
| Copies whose original then loses an edit that the copy holds | 2,938, with an edit that exists twice | 1,365, mostly with devices that disagree for good |

The five failures need a copy, a lost status and a lost change together. One was examined. A device that lacked a lost change found no old status to retire, so it renumbered at once, and another copy announced the same changes under the old id later.

The device must count only segments that end at or below the head it writes. One run had a segment that crossed that head, uploaded by the original before it left for another graph. Readers skipped it, so an announced edit stayed hidden. This is [the restored head inside a segment](#a-restored-head-inside-a-block) again.

**Every order of steps, on a small case.** [KeptIds.tla](../verification/tla/KeptIds.tla) lets an original and one copy send up to three pending changes under the original's id, split into any segments, while someone may retire the id. Engines can stop anywhere, and replies can be lost. If every edit is flushed, readers never see two changes at one seq or a gap below the head (`kept-ids`), and with two changes all of them get out (`kept-ids-all-sent`). If a segment that crosses the new head counts, readers can meet a gap (`kept-ids-cross`). If edits are flushed only before an upload, a power failure can leave two different changes at one seq (`kept-ids-undone`). The model has no loss, compaction or second copy.

Two exceptions still renumber. A device that lacks own changes that the bucket lost can't publish past the gap, so it retires the old id and splits at its head. [Waiting instead](#when-only-a-conflict-renumbers) does better. A device that finds a different operation in the bucket under one of its pending seqs renumbers from there on.

The last row is the weak point. An original can lose its last edit in a power failure after it was copied, and then write another edit under the same seq. Both copies can upload before either sees the other. This is [two segments for one seq](storage-sync-next/writing-and-applying-changes.md#receiving), which copies of local graphs can meet too. The runs roll back an edit in more than half of all copies, which is far more often than a real power failure would.

### When only a conflict renumbers

These runs have every fault at once: retirement, loss, rebuilds, copied databases, log exports, power failures, old copies of the bucket put back, removals that name tags read earlier, and changes that wait. Three rules together leave no failure if changes behind a lost own change wait, which has costs of its own.

1. **Ids.** Nothing renumbers a change unless the bucket holds a different one under the same seq. Pending changes [keep their id](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id). If the device lacks own changes that the bucket lost, the later ones [wait or are renumbered](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id).
2. **Flushing.** [Every edit reaches stable storage](storage-sync-next/local-database.md#durability) before its command returns.
3. **Restores.** A restore [counts whatever the bucket holds](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote) without a gap, announced or not, for every id that has segments there. It publishes an id that it doesn't know as live.

In the last column, some devices never come back at the end. The others must then agree, and show everything that was ever announced.

| Rules | Runs that failed | Some devices never return |
|---|---|---|
| All three, and changes behind a lost own change wait | 0 of 240,000 | 0 of 240,000 |
| Such changes are [renumbered at once](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id) | 51 of 24,000 | 41 of 24,000 |
| They are renumbered at once, and remove themselves under the old id | 20 of 24,000 | 18 of 24,000 |
| Edits are flushed only before an upload, and exports leave out pending changes | 27 of 24,000 | 13 of 24,000 |
| A restore counts only what the restoring device holds | 287 of 24,000 | 707 of 24,000 |
| A restore also counts the bucket up to the last head it read | 192 of 24,000 | 533 of 24,000 |

In the last three rows such changes wait. Only devices with a complete log restore in the last two, and any device in the others. The specification has the first row's rules, but lets [only a device with a complete log](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote) restore. With that and the [specification's rebuild](#rebuilds-that-catch-up), 0 of 24,000 runs fail in either column. Nor do any with damaged tables, or with new versions of a node's data and forgotten tombstones. Under the text's older rules, about 2,900 of 24,000 fail with these faults and a restored disk.

**Waiting or renumbering at once.** Every failure of the two renumbering rows is an edit that comes back after it was removed. In the last column, 2 of 60,000 runs with changes that remove themselves also lack an announced edit. In 480,000 further runs of the first renumbering row, with new versions of a node's data and forgotten tombstones too, 986 failed. In each of them a deleted edit came back, all devices agreed, and no edit was lost. Waiting has costs that the counts don't show.

- If the waiting device is lost, no other device ever shows the edit, although its bytes may be in the bucket (`test_waiting_phone_is_lost`). The last column asks only for what was announced.
- If nobody has the lost change any more, the user has to let the device renumber after all. An edit that was removed meanwhile then comes back, unless the device sends a second removal (`test_giving_up_on_lost_changes`). A later restore can also announce the change under its old id. So the device always has to remove the old one too.
- Until then, other devices can show an older version of a node's data beside the newest one.

Changes that remove themselves have costs too. If the old tag is already dead on the device, the change must remove its new tag as well, or devices disagree for good. It must cover the tags of nodes, not only of edges and data. After a disk was restored and the bucket lost the evidence, it can hide a different edit that has the same tag.

**Giving up on lost changes.** If nobody holds the lost change any more, the user may want what waits behind it [sent under the current id](storage-sync-next/open-questions.md#giving-up-on-lost-changes). In these runs (the fault `"give up"`), a device does that in one transaction. It renumbers every waiting change behind the gap that isn't announced as far as it knows, and no other change is rewritten. Each renumbered change also removes what it made under the old id, and its own new tag if the old one is already dead here. Restores come later than in the other runs, so that changes do wait. Each row covers 24,000 runs, with the specification's other rules. The second column counts the runs in which the command sent something. In every failure a deleted edit comes back.

| Faults | The command sent something | Failed | Failed if a dead edit's new tag stays | Failed if nothing removes the old tag |
|---|---|---|---|---|
| Losses | 255 | 0 | 99 | 147 |
| Losses, retirement, rebuilds, exports, power failures and waiting changes | 77 | 2 | 17 | 31 |
| Every fault at once | 50 | 5 | 16 | 27 |
| The same, and some devices never come back | 48 | 4 | 11 | 20 |

- **What still fails.** Five of the failures were traced, and all have one cause: a device that hasn't received the new name deletes the edit under its old one. In three, a restore had announced the old name. In two, the device was a copy that waited with the same change. The user can delete the edit again (`test_sending_what_waits`).
- **The old id must stop waiting.** If the device goes on listing it, its next rebuild waits for the lost change for good, and the graph is read-only (`test_phone_rebuilds_after_giving_up`).
- **Not covered:** the command during a rebuild that already waits, a lost change of the current id, and waiting changes that are invalid.

**A copy can wait in either case.** Suppose an old phone is lost with an edit that it hadn't sent, and its backup goes onto a new phone. If the bucket has lost an earlier change of the old phone that nobody else has, the edit waits on the new phone. It needs a notice and a command to send the edit under the new id.

**Why it works, for any number of devices.** [OneName.lean](../verification/lean/OneName.lean) proves rules 1 and 2 enough for one claim. Databases, buckets, exports and old copies may hand each other any part of what they hold, in any order, with or without heads, and lose any part of it. As long as only one place at a time writes under an id, and no written seq is taken back, one seq names one change everywhere (`one_name`). Devices that applied the same prefixes then show the same (`same_view`). If a power failure can take back an edit that was already copied, two changes can share a seq (`undone_edit_conflicts`). The proof assumes that a copied database always notices, and says nothing about whether changes arrive.

**Why a restore can count everything.** If pending changes are renumbered, a change in the bucket may have been renumbered by a retired device that rejoined. Rule 1 ends that. What remains above a head is then an edit that somebody made, from an upload that stopped halfway. With renumbering, counting everything fails 217 of 24,000 runs even without copies.

**What becomes simpler.** Restores need no complete log. Exports may hold pending changes, so they need no cap at `uploaded_seq`. If changes behind a lost one wait, a new id needs no rule for where to split either.

**Every order of steps, on a small case.** [BucketRestore.tla](../verification/tla/BucketRestore.tla) adds one fault and a restore to [KeptIds](#pending-changes-that-keep-their-id), with up to two changes. The status loses its head or goes back to an older version, and a restorer that holds nothing raises it from the bucket alone. Both writers may stop for good. Readers never see a conflict or a gap, and whatever was announced is announced again for good (`bucket-restore`). A restorer that counts only its own empty log leaves it hidden (`bucket-restore-none`). Without the flush, a conflict can be announced (`bucket-restore-undone`).

**Breaking the engines on purpose.** With the three rules and waiting, 29 changes to the engine code ran 24,000 times each, in the two columns above and with copies, retirement and rebuilds.

- Eight are caught. Among them are a device that doesn't repair its lost changes, a retirement that isn't conditional, a restore that writes a head over a gap, and a removal or a snapshot that leaves no tombstones.
- Readers and compaction that ignore heads are not caught, although [the text's rules](#whole-engines-against-one-bucket) fail without heads. Every change in the bucket is then a real edit under its only id, so reading one early does no harm here. Heads still tell readers what is missing.
- A retired device that repairs nothing, and doesn't [raise its own head](storage-sync-next/retiring-pausing-and-rejoining.md#a-retired-device), isn't caught either. The restore does that work, but only when the user runs it.
- The checks before publishing under an old id aren't caught by these runs. [KeptIds](#pending-changes-that-keep-their-id) covers the one about segments that cross the head.

**Another way to rule 3.** A restore could count only up to the highest head it ever read, if each device also goes on repairing the statuses of the ids that it gave up. That leaves 0 of 60,000 runs failing if every device returns, but 428 of 48,000 if some never do.

**Forgetting tombstones.** Devices may later [delete old tombstones](storage-sync-next/writing-and-applying-changes.md#tombstones). In 24,000 runs each, that changed no outcome: not under the text's rules with retirement, rebuilds or copies, nor under the three rules with every fault. The text keeps the tombstones of own changes that aren't announced yet. Leaving out that exception, or extending it to changes under earlier ids, made no difference either.

[Merges of graphs](#merging-graphs-with-whole-engines) and [moves](#moving-a-graph-to-another-bucket) pass with the three rules too, also with losses, if changes behind a lost one wait. If they are renumbered at once, a deleted edit comes back in 33 and 80 of 24,000 runs. The merges had losses, copies, retirement, rebuilds, moved databases, and devices that are retired in their old graph before they leave it. That is more than under the text's rules, 11 and 41, since restores count more of what the bucket holds.

**Two restores at once.** Each may hold half of what the bucket lost. Each then has to list the bucket again after its uploads and before it writes a status, or the head can stay too low until someone restores again (`test_two_restores_at_once`).

**A pass that started before the restore.** Compaction may have listed merged segments that the bucket then lost. If a restore uploads the smaller ones again, the pass deletes them as already merged. When every pass that was under way finished only after the last restore, history was missing afterwards in 33 of 24,000 runs with losses, and in 4 if the pass listed the device's segments again before each deletion. Another restore repairs it.

**What this doesn't show.** All runs end with restores, and together they fill every gap. [Other runs](#before-anyone-restores) look before that. The user also rejoins every retired device. The faults leave out [disks restored from a backup](#copies-that-the-marker-misses), with which 120 of 24,000 fail if changes wait and 166 if they are renumbered. New versions of a node's data, which replace earlier ones, don't change the picture. With them, the first row still has no failure in 24,000 runs in either column, and the second row has 50 and 36. A restorer has to download and check the segments it counts.

### Copies that the marker misses

The [copy marker](storage-sync-next/copies-and-device-identity.md#copy-marker) misses a whole disk that is restored from a backup on the same Mac. The device then goes back to an older state, and only the [own-remote check](storage-sync-next/copies-and-device-identity.md#the-own-remote-check) can notice. Edits that nobody ever received don't count here. Each row covers 24,000 runs, with about 8,000 such restores or 15,700 copies.

| Situation | As the text says | The [three rules](#when-only-a-conflict-renumbers), and changes behind a lost one wait |
|---|---|---|
| A restored disk | 1,196 fail | 0 |
| A restored disk, retirement and rebuilds | 697 fail | 77 |
| A restored disk and losses in the bucket | 1,287 fail | 98 |
| Two copies in use that both miss the marker, as with a cloned virtual machine | 3,661 fail | 1,687 |
| The same, with retirement and rebuilds | 1,457 fail | 847 |

If changes behind a lost one are renumbered at once, the first two rows stay the same, and 136 fail in the third.

Three things decide the second column.

- **The comparison has to come with the new id.** The device compares all that it holds with the bucket in the transaction that takes the new id, and renumbers from the first difference on. A first version left the comparison to the next upload, and 494 of 24,000 runs failed with a restored disk. The device had downloaded its own old changes in between, and they removed its new edit.
- **Removals that name [tags read earlier](#tags-that-a-user-read-earlier) still miss.** With them, 92 of 120,000 runs fail. A conflict is the one case in which a tag still changes.
- **A client that opens a copy offline** can't compare. The first conflict that it meets later renumbers the changes, but a removal that it sent under the new id still names the old one. That takes a restored disk and a copy that is noticed.
- **Two restores of one disk** can renumber the same edit twice. With new versions of a node's data, 1 of 24,000 runs failed that way.
- **The remaining failures** need a second fault, such as a retired device whose disk was restored, or a bucket that lost the evidence of the older changes.

For two copies in use at once, nothing here is a solution. Both can upload different changes under one seq before either sees the other.

### Old copies of the bucket

The user may [copy a saved copy of the bucket back](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote) into its place. That replaces newer statuses with older ones. A head can fall, and a retired id can look live again. In these runs the old ETag comes back with the old status, and the first device restores afterwards.

| Other faults | Rules | Runs that failed |
|---|---|---|
| None, or rebuilds | As the text says | 0 of 12,000 each |
| Retirement | As the text says | 434 of 12,000 |
| Retirement | The [two rules for low statuses](#whole-engines-against-one-bucket) | 73 of 12,000 |
| Retirement | [Only a conflict renumbers](#when-only-a-conflict-renumbers) | 0 of 40,000 |

A retired device repairs its status once, and an old copy can undo that later. The runs in the last row have each device look again, before and after it rejoins. A restore that counts everything in the bucket does the same without that.

### Log exports

Any device with the full log can write [an export](storage-sync-next/rebuilding-and-recovery.md#log-exports), and any device can restore the bucket from it later, whether or not anything was lost. A restore can also follow the loss of all that the first device holds. Each row covers 24,000 runs.

| Faults besides exports | Rules | Runs that failed |
|---|---|---|
| None | As the text says | 0 |
| Retirement | As the text says | 160, with a removed edit that comes back |
| Retirement and rebuilds | Split at the old id's head if that is higher | 0 |
| The same | The same, but exports hold pending changes | 31 |
| The same | [Pending changes keep their id](#pending-changes-that-keep-their-id), and exports hold them | 0 |
| Copies | The same | 0 |

So as long as devices renumber, the cap at `uploaded_seq` is needed. Exports also make a wrong split more likely to matter, since a restore announces the old copies again.

Restores rarely met an id that only the export knew, in 3 to 156 cases per row, so these runs say little about [export-unknown-ids](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote). Every export came from a device with a complete log.

### Power failures

The database [doesn't flush every commit](storage-sync-next/local-database.md#durability), so a power failure can undo the last ones. In these runs a failure puts one device back to some earlier commit since its last flush. Edits that were undone and that nobody else had received don't count. There were about two failures per run.

| Situation | When commits are flushed | Runs that failed |
|---|---|---|
| Rebuilds | Before an upload, as the text says | 0 of 24,000 |
| Rebuilds and retirement | The same | 0 of 24,000 |
| Every fault but copies, with the two rules for low statuses | The same | 0 of 24,000 |
| No other fault | Never | 10,283 of 24,000 |
| Copies, and [pending changes keep their id](#pending-changes-that-keep-their-id) | Before an upload | 32 of 24,000 |
| The same | [Also after every edit](storage-sync-next/local-database.md#durability) | 0 of 24,000 |
| Copies, and renumbering | Before an upload | 3,426 of 24,000 |
| The same | Also after every edit | 3,509 of 24,000 |

So the flush before an upload is needed, and it is enough for a database that nobody copies. In the runs with losses, the bucket loses only what the first device holds in stable storage. Otherwise the bucket and the device could lose the same change, and no rule helps.

A commit of one small row took 0.1 ms with `synchronous = NORMAL` and 3.6 ms with `FULL` and `fullfsync`, at the median of 300 on a MacBook with an M5 Max, SQLite 3.54.1. The slowest took 6 ms.

### Tags that a user read earlier

A user can look at an edge, and remove it only after the database has taken a new id. The removal then [names the tags as they were](storage-sync-next/local-database.md#connections-and-transactions). With retirement, rebuilds and the split at the old id's head, which otherwise never fail, 119 of 24,000 runs then show an edit that was removed. If pending changes keep their id, none do, with retirement or with copies. If the bucket also loses objects, 7 of 24,000 still fail, because a device that lost its own changes renumbers in either case.

### Merging graphs with whole engines

[test_merging.py](../verification/test_merging.py) uses the same engines on two buckets. The source graph is local or synced with its own bucket. One of its devices [merges its log](storage-sync-next/rebuilding-and-recovery.md#merging-graphs) into the target and goes on as a device of the target, while the devices of both graphs keep working. At the end the target must show what the source's device knew, together with everything done in the target.

| Faults | Rule for a new id | Runs that failed |
|---|---|---|
| Rebuilds | As the text says | 0 of 24,000 |
| Rebuilds and retirement | Split at the old id's head | 0 of 24,000 |
| The databases move to another disk or phone, once or more | As the text says | 1,226 of 24,000, with an edit that a removal misses |
| Moves, copies, retirement and rebuilds | [Pending changes keep their id](#pending-changes-that-keep-their-id) | 0 of 24,000 |

Of 312 failures looked at more closely, 74 had a device that took a new id during its merge. That is [renumbering what the old remote announced](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id) or one of the ordinary cases of [renumbering after a copy](storage-sync-next/copies-and-device-identity.md#changes-that-wait-under-an-earlier-id). The runs don't tell them apart.

**Changes that wait at the merge** must be either uploaded or forgotten. If the merge kept them without uploading them, 288 of 24,000 runs would apply changes that the target never got (`test_waiting`). [The rule](storage-sync-next/rebuilding-and-recovery.md#merging-graphs) uploads them, which [other runs](#leaving-a-bucket-exports-and-lost-changes) cover. The runs in this section forget them, and don't count them as expected.

Keeping the rows about the old remote's statuses did no harm in 12,000 runs ([what the specification keeps](storage-sync-next/choices-made-by-agents.md#old-remote-bookkeeping)). Nothing was lost in those runs, and a stale head matters mostly when a restore uses it. With losses and [the three rules](#when-only-a-conflict-renumbers), another 24,000 runs passed.

A device whose id was [retired in the source](storage-sync-next/rebuilding-and-recovery.md#merging-graphs) can keep that id in the target or take a new one first. Both passed 24,000 runs, 6,071 of which merged such a device.

**With losses.** Here the target's bucket also loses segments that its first device holds, and statuses of any device. With [the three rules](#when-only-a-conflict-renumbers), 0 of 24,000 runs fail, also together with moves, copies, retirement, rebuilds and changes that wait. As the text says, 11 of 24,000 fail with losses alone. If only the ids are kept and a restore counts only the restorer's own log, 185 of 24,000 fail with losses and moves.

Each source merges once. A device isn't retired before its merge has finished, which [other models](#concurrent-merges-and-foreign-status-creation) cover. The source's bucket loses nothing.

### Rules for restores, merges and renumbering

Two agents checked the rules that they settled for [restores, merges, moves and renumbering](storage-sync-next/choices-made-by-agents.md#rebuild-after-renumbering) with the engines above. Each count in this table is from the second agent's runs, with the specification's other rules. Those scripts aren't in the repository.

| Runs | Rule left out | Rule kept |
|---|---|---|
| Restored disks, and removals that [name tags read earlier](storage-sync-next/local-database.md#connections-and-transactions) | 15 of 16,000 fail | 1 of 16,000 |
| Moves, with changes that [wait](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote) on the first device | 2,639 of 12,000 | 0 of 12,000 |
| Moves from a bucket that lost statuses, [restored first](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote) or not | 149 of 24,000 | 0 of 24,000 |
| The same with every fault, restored first | not run | 0 of 24,000 |
| Merges with every fault, own operations [last](storage-sync-next/rebuilding-and-recovery.md#resuming-uploads-of-history), and heads that count the bucket | 0 of 12,000, but 4 heads stuck inside a segment | 0 of 24,000, and none stuck by a union |

Without removals of tags read earlier, none of 16,000 runs with restored disks fail. The one failure that is left wasn't traced.

**A renumbered change that is dead here.** A phone's edit 2 waits, and the phone deletes it under its new id. Then the bucket holds a different edit 2. If only the tombstone moves, the phone and the others differ. After [a rebuild](storage-sync-next/copies-and-device-identity.md#when-the-bucket-holds-a-different-change) they agree. The edit is back everywhere, and the other edit 2 is hidden everywhere. If the phone had also deleted it under the old id, letting the change remove its own new tag isn't enough: the phone alone shows the other edit 2. A rebuild fixes that too.

**A restore from an export on the device that wrote it.** A phone without the full log has announced 1 to 5, and the bucket loses 2. If the restore leaves the phone's own id to the own-remote check, it ends without a word, 2 is still missing, and a new device stops at 1. So [a restore covers its own id](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote) through `uploaded_seq`.

**What these runs leave out:** exports of waiting changes, the names and vectors of statuses, the report of a gap, files that can't be read, stored ETags, and switches to synced.

**The parts that nobody had run.** [test_recovery_rules.py](../verification/test_recovery_rules.py) runs them with all the rules of the text that the engines know. Each rule also has a control without it. One agent wrote and ran these.

| Runs | Without the rule | With it |
|---|---|---|
| Clones in use that the marker misses, retirement and rebuilds: devices end up different, and no conflict in the bucket says why | 23 of 20,000 | 0 of 20,000 |
| The same, if a crash [forgets `rebuild_needed`](storage-sync-next/copies-and-device-identity.md#when-the-bucket-holds-a-different-change) | 14 of 20,000 | 0 of 20,000 |
| The same, if the end of a rebuild clears the mark that was set during it | 3 of 20,000 | 0 of 20,000 |
| Only a phone restores, from an export, and the restore [covers its own id](storage-sync-next/rebuilding-and-recovery.md#restoring-a-remote) while others write | 1,766 of 12,000, with a gap below a head | 0 of 12,000 |
| Merges in which an own change can never go up, and [the history of others goes first](storage-sync-next/rebuilding-and-recovery.md#resuming-uploads-of-history) | 561 of 12,000, with history that the target lacks | 0 of 12,000 |
| Merges with every fault | not run | 0 of 12,000 |
| One graph with every fault | not run | 0 of 12,000 |

- **Lost edits remain with clones.** In the runs of the first row, 5 of 20,000 lose an edit on every device with the rule. A removal already written under the new id names the old tag, which then belongs to the other history's edit.
- **Deleting the `device` rows after a merge.** Random runs pass with and without it. A small case shows its use: a device of the old graph has a status and never wrote anything. If its row is kept, a later restore writes it a status in the target (`test_silent_devices_stay_behind`).
- **A restore while a rebuild waits.** A phone without the full log rebuilds, and the bucket has lost one of its own changes. The rebuild waits for a restore, but [no recovery starts](storage-sync-next/rebuilding-and-recovery.md#running-a-recovery) during a rebuild. In 1,000 of 12,000 runs with rebuilds, the phone therefore never used the export. If it may restore while the rebuild waits, none of 12,000 fail, nor any of 12,000 with more faults. The engine runs the two one after the other, so a rebuild that ends during the restore isn't covered. Neither is a retired device.
- **A rebuild during a merge.** The merging device rebuilds only [from its own log](storage-sync-next/rebuilding-and-recovery.md#resuming-uploads-of-history). In merges with a change that never goes up, and with moves, copies, retirement and rebuilds, 4 of 12,000 then leave out history of others. If it could also rebuild from the bucket, 24 did. The one of the 4 that was looked at had a program downgraded in the middle of a rebuild. Nothing is lost there, and the merge goes on after the upgrade.

These merges forget the changes that wait, as in the [other runs of merges](#merging-graphs-with-whole-engines). No device is retired or rejoins during its merge.

### Waiting changes that differ from the bucket's

A reader holds one history's changes 5 and 6 behind a gap at 4, and the bucket then exchanges them for another history's. [test_waiting_changes.py](../verification/test_waiting_changes.py) tries every order of up to seven events with one reader: uploads and deletions of both histories, the arrival of 4, discoveries and restarts. Then 4 arrives, and the reader discovers three times. The counts are end states, which compare the rules but aren't probabilities.

| Rule | Differs from a new reader without a notice | The waiting change is neither with the reader nor in the bucket | Applies both histories mixed |
|---|---|---|---|
| Apply without comparing | 96 | 0 | 0 |
| Compare once per run of the engine, take the bucket's | 58 | 205 | 71 |
| Compare whenever the listed segments change, take the bucket's | 18 | 250 | 74 |
| The same, but [apply nothing from the difference on](storage-sync-next/writing-and-applying-changes.md#receiving) | 18 | 0 | 0 |

- **The 18 that stay silent** applied a change while the bucket held nothing at its seq. The different one came later, which no comparison before applying can see.
- **The price** is that the reader waits in 96 end states although the bucket's history is whole. It shows a notice, and a rebuild from the remote ends the wait.
- **The engine has to remember where it stopped.** If a discovery skips the comparison because the listed segments are the same, and forgets the earlier result, it applies the changes after all. Then 214 end states differ in spite of a notice, instead of 8.

Whole engines with a cleanup by hand never reached this case in 60,000 runs, so they say nothing about the rule. The same stop in a rebuild from the own log wasn't run.

### An announced change that loses against another history

A device announces its change 2, edit X. An older copy of the bucket comes back, and a copy of the device that nothing noticed announces its own change 2. The [cleanup by hand](storage-sync-next/copies-and-device-identity.md#two-histories-in-the-bucket) then keeps the copy's history and rebuilds every device from the bucket. [test_announced_difference.py](../verification/test_announced_difference.py) runs this with whole engines and a simplified cleanup.

| The device's changes under its old id | The copy also announced a change 3 | It didn't |
|---|---|---|
| Only the waiting ones move to the new id, as the text says | X is gone on every device | X is gone on every device |
| The announced ones that differ move too, as `test_protocol.py` does | X survives | X is gone on every device |

It makes no difference whether the device has a waiting change. The text says that the other databases have sent their changes again, which isn't true for announced ones. The device shows a notice before the cleanup. These are four cases, not random runs.

### Leaving a bucket, exports and lost changes

Two agents ran these rules with the engines above. The counts are the second agent's, with other seeds. The scripts aren't in the repository, and none of them model files, keys or real listings.

| Runs | Without the rule | With it |
|---|---|---|
| Merges that [upload waiting changes](storage-sync-next/choices-made-by-agents.md#waiting-changes-as-log), with and without a loss in the old bucket: target graphs that lack edits | 139 of 6,000 | 0 of 6,000 |
| A [last look at the old bucket](storage-sync-next/choices-made-by-agents.md#look-before-leaving): merges of synced graphs with unsent changes, and with announced ones never read | 206 and 99 of 566 | 0 and 0 |
| A new graph [from an export](storage-sync-next/choices-made-by-agents.md#export-into-new-directory) with waiting changes: graphs that lack edits if those aren't uploaded | 202 of 492 | 0 of 492 |
| Compaction that [lists again before each deletion](storage-sync-next/open-questions.md#compaction-design-base), with a merged segment and its parts deleted during a pass and then restored: history missing | 7 of 868 | 0 of 810 |

**A gap that nobody can fill.** A Mac has applied a foreign device's 1 to 5, 6 is lost, and 7 to 10 wait. After its merge, the target's head for that device stands at 5. The Mac, a device of the target and one that joins later show the same, also after rebuilds. When a second Mac that holds 6 merges too, the head rises to 10 and all of them show everything.

**Changes made in the old graph after the merge.** A new device joined the old graph and was merged as well. None of 1,519 such runs failed.

**An export while a phone is left.** Without other faults, the phone's later edits waited behind a gap in 331 of 404 runs, since it had announced more than the export held.

**An [announcement confirmed only in part](storage-sync-next/choices-made-by-agents.md#divergence-over-lost-range).** Uploading again and taking a new id gave the same result with losses alone and with restored disks alone, 0 of 1,200 each. With both faults, 13 and 12 of 4,000 failed. In the run that differs, uploading again loses an announced edit.

**Going on without a lost change.** One announced segment was deleted from the bucket and from every log, in 587 runs without other faults. Then the user [gave up on it](storage-sync-next/open-questions.md#giving-up-on-lost-changes), either by renumbering what waits or by filling the lost seqs with empty changes.

| Afterwards | Nothing | Renumber | Fill |
|---|---|---|---|
| Devices differ | 569 | 510 | 346 |
| If all then rebuild from the bucket, a fact that some device showed is gone | 550 | 485 | 258 |
| If all then rebuild, a device stays read-only | 587 | 175 | 0 |
| Changes in the bucket that some device can't apply | 575 | 575 | 0 |

The rebuilds make these worst cases, not rates. Filling was run from a device with the full log.

## Changes named by their hashes

**The specification doesn't say this yet.** The owner has approved the direction. A tag names a place in a device's log, and two databases can put different edits into one place. A removal can then hide an edit that its writer never saw. In the whole engines, 246 announced removals did that in 20,000 runs with copies that nothing noticed. (The script that counted them isn't in the repository.) Here a change is named by a hash of its bytes, so that a log is a set of changes and nothing is ever renumbered. The docstring of [test_change_sets.py](../verification/test_change_sets.py) states the rules.

The runs check that devices end with the same changes and the right facts, and that no step of a program destroys the last copy of a change. Each count is out of 20,000 runs. Repeat them with `python3 verification/test_change_sets.py 20000`.

| With a bucket that keeps everything | Runs that fail |
|---|---|
| Copies that nothing notices, disks that go back, power failures, late writes, retiring, joining, changes that wait, segments with something unreadable in them | 0 |
| Without the daily listing of all names | 1,087 |
| A reader skips a whole segment if one change in it has no id | 5,142 |

- **The daily listing** is needed because a refused upload leaves its segment behind. A reader that goes by positions can take it for the announced one, or never see it.
- **Random bytes** in each change are needed. Without them, the same edit made again after a restored disk can get the id of the first one, if the device's clock state is ahead of the time. A removal of the first then hides the second. The test repeats this by hand.

**Losses and the repair.** The bucket loses something, and devices disappear. Then each device, and each older copy of a database that someone opens, once uploads what a complete listing lacks. Meanwhile devices write and repair. In every run, every edit that any of them held was in the bucket after that round, and all devices agreed.

| Loss | Joins that lacked something | The joining device didn't notice |
|---|---|---|
| Segments | 19,978 | 0 |
| Segments, with copies | 17,290 | 12 |
| The same, if a status names only what its device sent | 17,290 | 51 |
| The same, if it goes by missing positions alone | 17,290 | 661 |
| Statuses | 0 | – |
| An older copy of the bucket came back | 17,906 | 2,572 |
| The bucket was emptied | 19,083 | 3,390 |

It notices when a change or a status names a change that it can't find. Sometimes nothing in the bucket names it, as when the devices that hold it haven't written a status since. Then only those devices can tell.

**Merging graphs.** A device that synced another graph merges it into this one. Its changes were sent elsewhere, so they aren't marked as not sent. If it writes a status or sends anything before its repair has found what the bucket lacks, other devices report a loss that isn't one, in 722 of 6,000 runs. If it waits, none do. No edit is lost either way.

**Later features.** Version 1 merges no segments, deletes nothing and has no snapshots. The same runs with them:

| Feature | Runs that fail |
|---|---|
| Merging, with or without deleting | 0 |
| The same, with losses and one round of repairs | 0 |
| Snapshots | 0 |
| Snapshots that may cover changes that their builder hasn't sent | 265 |
| Snapshots, with losses and one round of repairs | 123 |

- With snapshots, a device that joined from one shows edits whose bytes it hasn't received yet, and then the last bytes are lost.
- With merging that deletes, a second model needed a second round of repairs in 13 of 60,000 runs. A merge deletes a segment after the one that replaces it was lost. (That model isn't in the repository.) These runs stop the merges that began before the repair, so they don't reach it.
- Leaving the tombstones of missing changes out of snapshots didn't fail. So these runs don't show that the rule is needed.

**Merging.** [test_set_merging.py](../verification/test_set_merging.py) visits every state of two compactors over two or three segments, with late writes and at most one loss from outside, and without repair. No change is lost, and one more quiet pass leaves one segment. Deleting by the range of positions loses a change, and so does deleting without listing again. Checking that the other segment is there and deleting are one step in this model. A loss between the two can still cost a change.

**Requests.** [segment_requests.py](../verification/segment_requests.py) counts them for a synthetic year of 124,000 changes in 72,926 uploads by four devices. The times assume 85 ms for each request, and no time for the transfer.

| | Listings | Fetches | With 6 at once | With 16 at once |
|---|---|---|---|---|
| A new device, nothing merged | 75 | 72,926 | 17 minutes | 7 minutes |
| A new device, merged | 4 | 117 | 2 s | 1 s |
| A new device, merged without deleting | 75 | 117 | 8 s | 7 s |
| A day offline, nothing merged | 4 | 199 | 3 s | 1 s |

In the third row a merged segment lists the names of all segments that it holds, about 3 MB for the year, so that a reader counts them as read. A block isn't merged again if one of its segments already holds the others. Otherwise each pass writes a new segment.

**Limits.** At most 12 devices and backups, and about 170 steps before the end. Changes hold no real bytes. The [vectors for change ids](storage-sync-vectors/README.md#change-ids) check the hash and the encoding. The daily listing always runs at the end.

## Two copies that sync for the first time

[test_first_sync.py](../verification/test_first_sync.py) follows the rules for [the first sync](storage-sync-next/encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged). Two copies of a local graph are added to one empty place, with one key or two. It visits every state, at most 367,550, with an `add` that can't look into the bucket, failed, late and unanswered creates, engines that start again at any step, a third device that joins, a disk that goes back to before `add`, and a copy made after it.

- Both copies never go on without a merge, and no device goes on with another key than the directory's.
- From every state, some steps lead to a bucket with the edits of both.
- If the copies kept their device id, both would go on. If the directory were created without a condition, two keys would meet.
- **The own id among others** would be enough to go on. No run needs the rule that the directory lists no other device, since `add` draws a new id.

**Limits.** A merge is one step, and the directory's key has always arrived. If the bucket loses the directory between its creation and the first status, both copies can go on.

## Moving a graph while programs stop

[test_moving_a_graph.py](../verification/test_moving_a_graph.py) follows the rules for [moving](storage-sync-next/rebuilding-and-recovery.md#moving-a-graph) and [merging](storage-sync-next/rebuilding-and-recovery.md#merging-graphs) on one device. The configuration entry and the database can't change in one step. The user edits the entry by hand, also to a wrong bucket, asks for a repair, and merges. Programs stop at any step, and an engine can go on with an old entry. It visits all 7,547 states.

- Nothing is sent to a bucket that the user didn't ask for, no status names a change that its bucket lacks, and from every state some steps lead to all changes in the new bucket.
- **The request must name its bucket.** The model records what the entry named when the user asked for the repair. Without that, a request made before the entry was mistyped sends the graph to the wrong bucket.
- **Marking all changes as not sent, and waiting for the repair,** each prevent a false status alone. Without both, a status names changes that the bucket lacks.
- **`merge_remote`** isn't needed for these checks. Without it, the engine finds another bucket in the entry than in the database, and stops.

**Limits.** At most two changes of the entry by hand and one merge. The other devices don't act, and the bucket loses nothing.

## The Swift engine with random faults

[verification/engine](../verification/engine/swift/main.swift) runs several databases and engines of `GraphKit` against one bucket in memory. It uses only edits, passes of the engine and copies of the files, and compares the nodes and data that devices show, so it stays valid when changes get other names. The system's random sources are replaced, so a seed repeats its run exactly. The rows start at the seeds 110000, 120000, 130000 and 140000. At the end every engine starts again without faults, and a new device joins and fetches the data.

| Faults | Runs | Runs that fail | Of those, without a stop or a report |
|---|---|---|---|
| Failed requests, crashes at a request, other devices acting between two requests, copies, restored directories | 800 | 0 | – |
| The bucket loses segments and statuses | 300 | 0 | – |
| A database goes back or is cloned, and the engine can't notice | 300 | 168 | 0 |
| The first two rows' faults together, and devices disappear | 300 | 4 | 2 |

- **Clones and databases that go back:** each failing run has a device that stopped because its waiting changes differ from the bucket's. The engine can't renumber them, since that was never written.
- **Losses with devices that disappear:** nobody uploads another device's changes again. Two runs fail without a report. In one (seed 140001), the bucket had lost a segment and also the status that names it. In the other (seed 140204), a device sent an edit and went back to an older copy, which gave it a new id. Then the bucket lost the status under the old id, and no device shows the edit any more.
- With names from hashes and a repair on request, the last two rows should have no failures.

**Limits.** Passes of two devices interleave at requests, one inside the other. Nothing here makes a power failure undo a transaction. There are no labels, retired devices or changes from a newer program.

## Commands on two devices at once

[test_commands.py](../verification/test_commands.py) runs pairs of `rn`, `mv`, `dd`, `mg` and splitting on two devices that start from the same small graph and then exchange changes. It tries every such pair on graphs with nodes 0 to 2, labels `a`, `b` and `a1`, and at most three edges. The other [commands that rearrange facts](storage-sync-next/commands-that-rearrange-facts.md), and those that write or delete data, appear only in single examples. It looks for nodes and contents that can no longer be reached from node 0 after both commands, although each command alone leaves them reachable.

- **The chapter's tables hold.** The rows for `rn` and `mg` that were tried leave the stated edges visible. The test compares edges, not their tags.
- **[Destination edges](storage-sync-next/commands-that-rearrange-facts.md#rn-cl-mv-cp-and-dd).** Skipping an edge that already exists loses nodes between `rn`, `mv` and `dd`. Two opposite renames are enough. Always adding avoids these losses, and leaves those of the next two points.
- **[Two moves under each other](storage-sync-next/data-conflicts-in-use.md#nodes-that-dropped-out-of-view).** One device moves node 1 under node 2 and the other moves 2 under 1. Each move is fine alone. Together they leave a cycle that nothing leads to, whatever rule is used for destination edges.
- **A move under a node that is merged away.** The moved node ends up under the stub, as [the text says](storage-sync-next/commands-that-rearrange-facts.md#mg).
- **[Merging with `--keep`](storage-sync-next/commands-that-rearrange-facts.md#data-in-mg) and different data.** If two devices merge the same nodes and each keeps the data of another one, the survivor shows both contents as a conflict. An edit made during the merge conflicts with the kept data too.
- **[Deleting a node without data](storage-sync-next/merge-semantics.md#deleting-a-node).** The deletion writes no version, so an edit made at the same time stands alone. The node is then alive and can't be reached, and no conflict points to it. The same holds if the node's data had been deleted before. If the node had data, the edit and the deletion are in conflict.
- **[Splitting](storage-sync-next/commands-that-rearrange-facts.md#split).** Since `split` leaves `merged-into` edges on the original, an old id still leads to one node. If they were copied, it would lead to two. When two devices split the same conflict, each content stays reachable and no node is in conflict afterwards.

The model has one command per device, no labels as nodes, no numbered twins and no third device. So it doesn't cover index entries or plain labels, which `split` also treats specially.

### Several merges one after another

The same file also lets three devices merge nodes, add edges and sync in random order. It asks whether nodes that were once merged stay connected by `merged-into` edges, and whether everything can still be reached.

- **Keeping the smallest id forms no cycle.** With or without `--keep`, no run had a cycle. As long as arguments were resolved to their survivors first, none lost a node, or its data without `--keep`.
- **[A stub that a path reaches](storage-sync-next/commands-that-rearrange-facts.md#a-node-that-was-already-merged).** If the merge takes only the nodes it reached, 5,226 of 20,000 runs end with nodes apart that a user had merged, although nobody chose to separate them. If the nodes that the stub leads to all join, none do, but then [settling a fork](storage-sync-next/commands-that-rearrange-facts.md#stubs) pulls in the node that the user didn't choose. If `mg` refuses until one of those nodes is named, 1 does with the next rule. There, two devices settled two forks at the same time. Merges that gave up a redirect to settle a fork don't count here.
- **[A redirect that exists already](storage-sync-next/commands-that-rearrange-facts.md#mg).** If `mg` leaves it alone, two devices can settle the same fork in opposite directions, and each removes the redirect that the other one relied on (`test_opposite_settlements`). With the refusal, 11 of 20,000 runs end with nodes apart, and in 3 of them a node can no longer be reached. If the redirect is written again, 1 and none do.

With `--keep`, the data of the other nodes is discarded on purpose, so the random runs don't check it. Every pair of merges on three nodes with data keeps what each device chose to keep (`test_data_that_a_merge_keeps`).

## Collecting blobs later

[BlobFence.tla](../verification/tla/BlobFence.tla) asks whether [the version-1 writer rule](storage-sync-next/choices-made-by-agents.md#blob-collection-fence) leaves room for `ge blob gc`. P replaces the only version that uses a blob and later deletes the blob. Q copies it to another node by its hash.

| What P waits for | Result |
|---|---|
| Q's status covers the change that stopped using the blob, as [the text says](storage-sync-next/blobs.md#collection-and-eviction) | P deletes the only bytes. Q had copied the hash before it saw the change, and hasn't announced the copy yet (`blob-stated`). |
| Also, P has applied everything that Q's status counts as Q's own | Passes if Q never held the blob (`blob-own`). Otherwise Q can check that the blob is there, P deletes it, and Q evicts its copy after announcing (`blob-own-holds`). |
| Also, P keeps the bytes, writes one more change, and drops them only when Q's status covers that change under the same condition. If a use has turned up, P uploads the blob again | Passes in both cases (`blob-keep`, `blob-keep-holds`). |

The last rule uses nothing that version-1 writers and statuses don't already provide. A device's own entry in its version vector counts operations that it hasn't announced. The rule does not protect the edits of a retired device that later rejoins (`blob-retired`). A blob that no one uses does get deleted (`blob-gone`).

**With whole engines.** The [engines with blobs](#blobs-with-whole-engines) run the same three rules. The first device collects blobs, and every device evicts blobs that the bucket has. Of 24,000 runs, the first rule loses the only bytes in 58 and leaves the bucket without a blob that it needs in 379 more. The second does so in 3 and 30, and the third in none and 2. In the case examined, a device hadn't written its first status yet, so the collector didn't know that it still showed the old version. If the collector refuses while the directory lists an id without a status, none fail, also with copies, devices that join on the way and waiting changes. With retirement, 43 and 11 runs fail even so.

The TLA+ model has one blob, two devices and one copy. In both, a reader can find the blob missing for a while, until P uploads it again. That bends [the promise](storage-sync-next/blobs.md) that a version's blob is in the bucket.

**A device that joins afterwards isn't covered.** Suppose a new phone replays the log with a slow clock. It applies the old version and [holds back the replacement](storage-sync-next/writing-and-applying-changes.md), because its time lies too far ahead. The deleted blob's hash is then current on the phone, and the user can copy it to another node. The copy has no bytes anywhere. A review worked this out from the text, and the engines confirm it (`test_collection_and_a_slow_clock`).

## Checking both stores

[compare.py](../verification/stores/compare.py) holds the two stores of this design, Swift's `GraphLogStore` and the one in `ge`, to a small Python model. [The model](../verification/graph_log.py) was written from the spec alone, and passes the [shared operation vectors](storage-sync-vectors/README.md) that come as whole bytes. Three kinds of random runs found no difference between either program and the model:

- **Reading operations.** Of 500,000 random operations, many of them damaged, both programs accept, hold back and reject the same ones as the model.
- **Receiving and writing.** In 5,000 runs, a Swift graph receives 107,633 changes of up to three other devices, with gaps, repeats, low heads, clocks far ahead, and changes that are invalid or need a newer program. It makes 18,216 changes of its own in between. After every step, its tables, log, waiting changes and their reasons, clock and counters are those of the model. Each of its changes has the actions that [Merge semantics](storage-sync-next/merge-semantics.md) asks for. In some runs, `ge` makes some of the changes in the same database (1,298 in all), beside changes that wait. In the 3,557 runs with a full log, `ge`'s code also replays the log into empty tables, with the same result.
- **Using each other's changes.** In 700 runs, two devices edit one graph, each through both `ge` and the Swift store, and exchange their 5,025 changes. After every edit, the tables are what the model gets from the log. A command that `ge` refuses writes nothing, except system nodes that the graph still lacks. In the end both devices have the same tables, `ge` lists the same edges on both, and a Swift rebuild changes nothing.

As a control, eight mistakes were put into the model one at a time, such as counting a label as touched or letting the clock's counter overflow. Each made the comparison fail.

**Limits.** `ge` doesn't apply other devices' changes, so only the Swift store is tested on receiving. The runs change `mode` to `local` before they rebuild, because only a local graph can be rebuilt yet. The Swift edits go to the store directly, not through the app. The model checks what `ge`'s commands write only against the rules for every change, not that a command did what the user asked. There are no uploads, crashes, copies of a database or missing blobs.

## Checking the prototypes

These checks ran on the SQLite prototype, which the implementation of this design replaces. They are historical evidence, and the files are at `809106c0`. The [checks of both stores](#checking-both-stores) replace the tag checks.

**Protocol boundary.** The Swift object store (`ObjectStore.swift`) exposes unconditional writes and listings with names and sizes. The prototype engine (`SyncEngine.swift`) calls `markUploaded` after each segment PUT and discovers devices from prefixes. The Haskell CLI (`Sync.hs`) delegates remote work to the engine. The [status retry checks](#retrying-a-conditional-write) therefore test the design. When the store supports conditions, replay both races against an in-memory store that can fail before or after commit, and test that two processes using the same ETag cannot both change the same file-backed status.

**Tag membership.** Compare the stored tags against the set definition in [Tags.lean](../verification/lean/Tags.lean). Agreement among replicas alone would miss a bug that loses the same tag everywhere. The two tests implement the predicate independently. Neither runs Lean or uses the materialized tables to decide which tags to expect.

- Swift (`TagReplayTests.swift`) checks live node and edge rows, including their facts, tombstones and the version vector against the contiguous delivered prefix per writer. The script includes a kill before an add, an add and kill together, a concurrent add, duplicates, gaps and two rebuilds from the delivered bytes. Random histories (`ConvergenceTests.swift`) also check tag rows against the union of the writers' logs after delivery.
- Haskell (`SyncSpec.hs`) checks the node, edge and tombstone tags against the decoded log of a synced graph after local writes and a simulated copy. A single removal names tags on both sides of the upload boundary. This checks internal consistency after renumbering. It cannot establish that it was safe to renumber in the first place.

Both checks assume known operations, stable meanings within each comparison and a log covering all the expected tags. Neither exercises data versions, pruning or the proposed full-log rebuild. The prototype has untagged last-writer-wins data. The Haskell CLI leaves remote application to the Swift engine.

## Work queue

| Order | Property to check | Next experiment |
|---|---|---|
| 1 | Rebuild and replay give the same graph | Once the [order of the own-remote check](storage-sync-next/choices-made-by-agents.md#own-check-during-rebuild) is chosen, run it with the [SQLite restart tests](#restarting-a-snapshot-load) and a new identity taken during maintenance. |
| 2 | Readers agree on the operation at each announced ID | Add copies of a database file to the [engine runs](#whole-engines-against-one-bucket), with readers that [stop at a conflict](storage-sync-next/writing-and-applying-changes.md#receiving). |
| 3 | Compaction preserves readable history | Run the real passes with outside losses between [listing again](#leaving-a-bucket-exports-and-lost-changes) and deleting, and check restored heads inside merged blocks. |
| 5 | Pending uploads eventually progress | Add blob files that can't be read, and junk, to the [runs with blobs](#blobs-with-whole-engines). |
| 6 | Both stores agree with the models | Extend the [checks of both stores](#checking-both-stores) to uploads, crashes and pruning when implemented. Replay the counterexamples in the [implementation tests](storage-sync-next/implementation-plan.md#test-vectors-and-tests). |

## How to add evidence

1. Name the property and the spec revision it tests. Separate owner decisions, proposed rules and assumptions about the environment.
2. Write a short failure history and a positive control. Check the history in TLC when event order matters. In Lean, isolate the claim that should hold at every size and spell out its hypotheses.
3. Link the trace and its limits from the affected rule or open question. Have a second reader check the decisive premise against its source, including any case the model excludes. Follow [the docs process](CLAUDE.md) for decisions.
4. After a decision, keep the failing configuration as a regression example and identify which configuration represents the adopted rule. Translate the same history into an implementation test with an independent expected result, as in the [tag checks](#checking-the-prototypes).

## Reproduce

From the repository root, use Python 3.9 or newer with SQLite 3.37 or newer, GNU `timeout`, Lean 4.32.2 and Java 17 with the [TLA+ 1.7.4 release](https://github.com/tlaplus/tlaplus/releases/tag/v1.7.4) jar (TLC 2.19, SHA-256 `936a262061c914694dfd669a543be24573c45d5aa0ff20a8b96b23d01e050e88`).

```sh
export TLA2TOOLS=/absolute/path/to/tla2tools.jar
bash verification/check.sh
```

[The suite](../verification/check.sh) checks the docs, runs each standalone Lean file with warnings treated as errors, runs the Python checks for [row moves](../verification/test_history_rows.py), [history restarts](../verification/test_history_resume.py) and [snapshot restarts](../verification/test_snapshot_restart.py), the [compaction runs](../verification/test_compaction.py), the [engine runs](../verification/test_protocol.py), those [with blobs](../verification/test_blobs.py) and [without restores](../verification/test_without_restores.py), the [merging runs](../verification/test_merging.py), the [recovery rules](../verification/test_recovery_rules.py), the [waiting changes](../verification/test_waiting_changes.py), the [lost announced change](../verification/test_announced_difference.py), the [change sets](../verification/test_change_sets.py) and [their merging](../verification/test_set_merging.py), and the [pairs of commands](../verification/test_commands.py), then runs TLC. Each Lean file gets one thread, 640 MB and 30 seconds. Each TLC configuration gets one worker, a 256 MB Java heap and 60 seconds. Deadlock checking is off because a finished protocol can have no work left. Where progress matters, the model specifies it separately.

[The TLC runner](../verification/tla/check.sh) reports passed checks and reproduced violations separately. For each expected violation, it checks the exit code and either the invariant's name or the single configured temporal property. A successful suite **can reproduce a defect**. Positive controls must complete without a violation. Unexpected results print the log. Missing case registrations and filters that select nothing are errors.

```sh
# Docs and proofs only
bash verification/check.sh --lean-only

# One model, or the full trace for just one configuration
MODEL=RestoredHead bash verification/tla/check.sh
CASE=head-split TRACE=1 bash verification/tla/check.sh
```

The [checks of both stores](#checking-both-stores) aren't part of the suite, since they need a Mac and both programs built. `compare.py` lists its commands.

```sh
(cd cli && stack build)
python3 verification/stores/compare.py build
python3 verification/stores/compare.py verdicts 500000
python3 verification/stores/compare.py receive 5000
python3 verification/stores/compare.py together 700
```

To repeat the prototype checks, check out `809106c0` in a workspace of its own, on a Mac with the repository's Swift and Stack toolchains. The Haskell test is under `takeNewIdentity`. The Swift checks include 24 seeds in `ConvergenceTests`. Expect two known issues in `TagReplayTests` at `ca6e007c`, in `fixedRemovalBeforeRenumberedAdd` and the `true` case of `originalAddAfterRenumbering`. Each accepts only the [specific discrepancy](#renumbering-a-pending-add) shown above. In `GraphSyncTests` expect one known issue in the `true` case of [listingAcrossACompaction](#a-conflict-split-across-pages).

```sh
(cd cli && stack test --ta '-p SyncSpec')
(cd Nodal/GraphKit && swift test --filter GraphStoreTests)
(cd Nodal/GraphKit && swift test --filter GraphSyncTests)
```
