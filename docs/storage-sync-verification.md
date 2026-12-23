# Storage and sync verification

The [specification](storage-sync-next.md) owns the rules. This tracker records evidence and outstanding work. The first checks target the design at `7a465e129`. A proof covers only its definitions and assumptions. [Prototype tests](#checking-the-prototypes) exercised the subset that the prototype's Haskell and Swift stores implement. The prototype is being replaced, so those results are historical. Its files and tests are named here as they are at `809106c0`.

**Two designs.** Changes are now [named by their hashes](#changes-named-by-their-hashes). Earlier checks assume a device id and a position (seq) in its log instead, with version vectors, renumbering and restores. What concerned only that design was removed, with its models. It is in the parent of the commit "Remove the checks of the old naming". Of the sections that remain, those from "Moving chunked rows" to "Leaving a bucket, exports and lost changes" still use the old terms, and some of the rules they name are no longer in the specification.

Version 1 uses [one fixed key per graph](storage-sync-decisions.md#encryption). The earlier rotation and key-dependent deletion experiments are archived in revision `b60a616d` under `verification/` and in that revision's copy of this tracker.

[Before building](#what-to-decide-before-building) · [Run the checks](#reproduce) · [Work queue](#work-queue) · [How to add evidence](#how-to-add-evidence)

| Area | Evidence |
|---|---|
| Recovery | [Moving a graph](#moving-a-graph-while-programs-stop), [chunks](#moving-chunked-rows) |
| Identity | [Changes named by their hashes](#changes-named-by-their-hashes), [the Swift engine with random faults](#the-swift-engine-with-random-faults), [renumbering](#renumbering-a-pending-add) |
| Storage | [First sync of two copies](#two-copies-that-sync-for-the-first-time), [who created the directory](#who-created-the-directory), [conditional retries](#retrying-a-conditional-write), [missing statuses](#recreating-a-missing-status), [whole engines](#whole-engines-against-one-bucket), [blobs](#blobs-with-whole-engines), [power failures](#power-failures), [leaving a bucket and lost changes](#leaving-a-bucket-exports-and-lost-changes), [collecting blobs](#collecting-blobs-later) |
| Applying changes | [Commands on two devices](#commands-on-two-devices-at-once), [Tags and node times](#merge-semantics), [clock order and drift](#clock-order-and-drift), [both stores](#checking-both-stores), [prototype tests](#checking-the-prototypes) |

## What to decide before building

The [implementation gates](storage-sync-next/implementation-plan.md#gates) and [open questions](storage-sync-next/open-questions.md) govern the release. These findings affect the most code:

1. **Name changes by their hash.** A reader needs a [complete listing](#changes-named-by-their-hashes) once a day, skips only the change that has no id, and never goes by positions. Compare the ids and the removals of both stores with the [vectors](storage-sync-vectors/README.md#change-ids).
2. **Send nothing before the repair has marked what the bucket lacks,** and record [which bucket a repair is for](#moving-a-graph-while-programs-stop).
3. **Create the directory with a condition,** and draw a new device id when a graph [is first added](#two-copies-that-sync-for-the-first-time).
4. **Retry a conditional write only after reading again.** An old proposal with a fresh ETag [can undo a retirement](#retrying-a-conditional-write).

**Acceptance test.** Run the [Swift engine with random faults](#the-swift-engine-with-random-faults) after the switch. Clones, databases that go back, and seed 140204 must not fail. Loss of the only copy of a change must be reported whenever something in the bucket names it.

## Moving chunked rows

**SQLite checks at `02859fc9`.** [The tests](../verification/test_history_rows.py) execute the [schema](storage-sync-next/local-database.md#schema) for `op`, `deferred`, their two chunk tables and `version_vector`. The bytes stand for checked operations. The checks follow the stored chunks in order against the source bytes, accounting for the actual length of each chunk. At the [item cap](storage-sync-next/operations.md#limits) of 4,128,768 bytes and one byte below, the parent holds the bytes. One byte over, its bytes column is NULL. Replacing three chunks by two, then by inline storage, preserves the neighbouring seq and device. A control replacing only the parent leaves three stale chunks. Deleting a deferred parent alone leaves two.

Two storage transactions illustrate moving a waiting row and keeping covered history. The first admits only the next seq after the other checks have succeeded. The second transfers all deferred rows covered by a two-device snapshot, including through a gap, leaving later rows and a third writer alone. Neither assumes the snapshot supplies missing operation bytes. Interrupting each SQL step before commit and rolling back restored the original rows and vector. Retrying succeeded and repeating the transfer made no further change. An existing history row made the plain insert fail and roll back. The test assumes a separate comparison would be needed there.

The tests use one in-memory connection, separate from the prototypes. They don't decode CBOR, validate clocks, apply a graph, test WAL durability or simulate loss of power. Long values are compared by size and SHA-256.

## Renumbering a pending add

**Proved in Lean at `ca6e007c`.** [Tags.lean](../verification/lean/Tags.lean) gives sufficient conditions for renumbering pending operations. Replaying the new log gives the renamed live tags and tombstones if both conditions hold.

- Distinct tags anywhere in the history still have distinct images. Include tags that appear only in removal or replaces lists.
- The renaming fixes every tag mentioned by the operations whose bytes stay unchanged. In the pending operations it renames both creations and references.

This is a theorem about membership in a complete finite history. It assumes a deterministic tag mapping. It says nothing about time ordering, unknown actions, changes still to arrive, or whether the old identity can publish the same operations later.

**Counterexample even without an announcement.** [The format](storage-sync-next/operations.md#tags-and-lists-of-tags) admits references to absent tags. Consider a synthetic, valid removal from R naming `(D, 1, 0)` before D creates that tag. [Remove-edge](storage-sync-next/merge-semantics.md#edges) and [remove-node writers](storage-sync-next/commands-that-rearrange-facts.md#rmnf) name tags they saw. The example tests the reader on a fabricated input. A normal writer would need to have seen that tag elsewhere, as can happen with two databases using one id.

1. D applies the removal, then writes a pending add of node N at that tag. The [tombstone](storage-sync-next/writing-and-applying-changes.md#tombstones) keeps N dead. D has never uploaded the add.
2. D takes a new identity E. It renumbers the add and moves the tombstone to `(E, 1, 0)`. N stays dead locally.
3. A fresh reader applies R's unchanged removal and the renumbered add. R kills only the old tag. N is live. The Swift test (`TagReplayTests.swift`) reproduces exactly this difference. `fixed_kill_misses_moved_add` proves it in the tag model.

**Which live tags can diverge immediately?** Assume every moved tag is a pending creation, nothing fixed adds it, no fixed operation mentions its destination, and the mapping is injective on the history. `replay_rename_moved_iff` proves an exact test for the live set. For every moved tag that's dead before the change, some pending operation must kill it. If no pending one does, only a fixed operation can have killed it, and the moved add escapes. Check this from pending operations and tombstones, provided none of those tombstones are missing. [Local pruning](storage-sync-next/writing-and-applying-changes.md#tombstones) protects unannounced own tags. This test concerns tags, even when another tag keeps the same fact visible.

**What about later delivery?** Suppose D both adds the tag and removes it locally. R's removal list can be empty or also name this tag. Both histories give the same pending operations and live and dead sets. The moved tag stays dead in both. After renumbering, replay kills the old tag only in the second history. The old id's vector entry drops to `uploaded_seq`, so this matters if a later operation adds the old tag. `cannot_move_from_sets` and `old_add` prove that no function of the sets with this fixed pending log can reproduce both results. Keeping the foreign removal or a record of which pending tags it killed would distinguish this pair.

`originalAddAfterRenumbering` exercises the later case with real store writes. A second store receives the original add and may remove it too. After renumbering, a fresh reader and the copy agree the node is gone. Delivering just the original add brings it back on the copy. If the second store removed it, the node stays gone on the fresh reader. Without that second removal both bring it back. The test drives delivery directly. It makes no assumption that the engine would schedule that history.

The immediate case affects devices even with a complete log. Late delivery creates an additional problem for devices that discarded the fixed operations.

## Merge semantics

**Proved in Lean** for [tag membership](../verification/lean/Tags.lean). Incremental replay of any finite list yields exactly the created tags minus all killed tags, with every kill recorded. Permuting changes preserves this result, including kills before adds and self-kills. Each input supplies its sets of created and killed tags. This assumes stable tag identities and leaves payloads and decoding outside the proof.

`snapshot_correct` proves that a prefix with covered tombstones removed followed by incremental replay agrees with interpreting the entire log, comparing live tags and tombstones outside the covered set. The suffix must never create a covered tag. It may kill one. Whether identity changes preserve that premise remains unchecked.

**Proved in Lean** for [node time accumulation](../verification/lean/Times.lean). For one node, folding optional contributions gives the earliest known creation and latest known modification in any order. An empty or entirely unknown input gives unknown. Extending a cached prefix agrees with replay. The proof assumes a consistent time ordering and takes clamping, import flags and which actions touch the node as inputs. It works for any choice of those rules that gives each operation fixed contributions.

## Clock order and drift

**Proved in Lean at `8620360f`.** [Clock.lean](../verification/lean/Clock.lean) models the [hybrid clock](storage-sync-next/identifiers-and-clocks.md#the-hybrid-logical-clock) as a pair with a 32-bit counter. Every tick and receive strictly exceeds the previous pair. Receive also exceeds the received pair. By induction on finite chains of local and observed steps, a cut containing an effect contains each cause, for any device tiebreak (`cut_closed`). An observed step can also take a snapshot maximum at least as large as every covered valid timestamp.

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

1. B is a detected copy of local A. It keeps A's operations, then writes new ones under B. Both can use the same Keychain item under the [first-sync rule](storage-sync-next/encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged).
2. B wins the conditional create. A's prefix listing finds an object.
3. B publishes the shared history, adding A's id to the directory as a union does.
4. A opens the directory, sees A and clears its gate. A never even sent a create.

The same test can admit A after a restart. The model ends at admission. By the own-remote rule, a retired status already written by B would retire A. A user-requested [rejoin](storage-sync-next/retiring-pausing-and-rejoining.md#rejoining) could then publish A's branch in B's graph without going through the merge checks. Between the directory addition and retirement, A's status may still be absent. The model doesn't check either consequence or how to resume shared history after the gate clears.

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

**Scope.** TLC has two writers, one object, distinct ETags per write, one possible ambiguous outcome per writer before or after commit, and otherwise successful operations or a failed condition. Every non-stuttering run has finitely many steps, so weak fairness of the next step suffices. A previously written matching head already confirms the phone's exact segment in this example. The checks don't cover other status fields, local pruning, conflicting copies, the rejoin boundary, key loss, missing objects or rollback. The errors model outcomes without assuming how any provider chooses an HTTP code.

## Recreating a missing status

**Checked against `8c355748`.** [MissingStatus.tla](../verification/tla/MissingStatus.tla) starts with a directory entry, no status, `uploaded_seq` = 2 and a cut through 3. The device still has operation 3. A full log also has 1 and 2. Each segment holds one operation. The checks distinguish three questions.

**Does a new head describe readable history?** Recreating 2 before the own-remote check can leave a gap (`own-rush`). Repairing first and finishing the upload passed for every initial subset of the three segments (`own-full`). With rows 1 and 2 pruned, checking the whole prefix would also let the writer switch ids on any detected gap instead of writing a live status (`own-transit`, `own-switch`). The model stops at that decision.

- With 1 and 3 present, a segment ending above 2 doesn't establish that 2 is present (`own-later`). Checking for a segment **containing** 2 catches this (`own-tail`).
- With just 2 present, that check passes. The writer can finish announcing 3 while a new reader still lacks 1 (`own-limited`, `own-middle`). The [owner accepts](storage-sync-decisions.md#the-operation-log-as-the-definitive-copy) that a device without a full log can miss a loss in the middle. Neither test covers a segment crossing the chosen head.

**Does a racing restore win?** An unconditional PUT can replace a live head of 3 with 2 or erase a restored retirement (`own-raise`, `own-revive`). Conditional creation, rereading on failure and respecting the restored status passed (`own-etag`, `own-stop`). These cases assume the status stays present after the first successful write.

**Does recreation preserve what was lost?** This is stronger than respecting a status that still exists.

1. A writer announces 3 and loses the reply. Its status and segment 2 disappear. Segment 3 still matches its log. It repairs 2.
2. The repair step suggests creating at 2. The confirmation rule would also announce 3. A retirement between these writes fixes the lower head in the retired status (`own-retire-window`). Ordinary uploads then stop. A later restore or union could still raise it.
3. Creating directly at 3 after repair passed with or without concurrent retirement (`own-repair-confirm`). Even without a gap at 2, creating at 2 can lower a lost head of 3 (`own-lower`, `own-confirm`).
4. If segment 3 was lost too, uploading it **after** recreation eventually catches up without interference, but exposes head 2 temporarily (`own-resume`, `own-transient`). Uploading it before recreation avoids that drop in this example (`own-stage`). The example has just one pending operation, already cut and available.

Respecting a recorded retirement stops the writer. Ignoring it can revive the id (`own-known`, `own-forget`). When it never saw that retirement and no evidence survives, the observations are identical to losing a live status (`own-unseen`). Even a full log doesn't help. Refusing all recreations can stall a live writer forever (`own-wait`).

**Proved in Lean.** [Absent.lean](../verification/lean/Absent.lean) asks when a single live recreation could preserve *every* possible prior status. Fix a bound N on heads, the recorded announcement k ≤ N, a set of possible statuses and which operations can be made readable together. A robust head must cover k and every possible previous head without gaps, and must preserve every possible retirement. `robust_iff` proves such a live head exists exactly when all possibilities are live and every required prefix can be supplied. The least such head is the maximum of k and the possible heads (`robust_iff` shows that it works and `least_min` that no lower one does). The first assumes that whether a seq is readable doesn't depend on the head written. With readers that skip a segment crossing the head, 1–2 alone makes seq 1 readable at head 2 and not at head 1. The maximum is then still a lower bound, but it may not be enough. This is a criterion for a chosen set of possibilities. It cannot infer them from a listing. For example, a device may have its whole log through 100 and find a matching prefix. If a different copy once announced 120 and no evidence of 101 through 120 remains, this device cannot both preserve that earlier head and make its prefix readable. This last example uses the Lean model, outside the single-writer TLC cases.

**Limits.** TLC allows one restart, at most one racing creation or retirement in the relevant cases and weakly fair work. Matching contents, accessible blobs, successful storage after the initial losses and no second deletion are assumptions. No competing copy, directory rollback or repair of another device is modeled.

## Whole engines against one bucket

[test_protocol.py](../verification/test_protocol.py) runs the rules together, where the other checks isolate one each. Two to four devices edit, upload, discover, rebuild, take new ids, rejoin and restore against one bucket, while others compact it and build snapshots. Any engine can stop at any request or local transaction and start again. A write can fail, lose its reply, or land long after its engine gave up on it. At the end every device restarts, every device with the full log runs a restore if the bucket lost anything, and one more device joins. All of them must then show exactly the facts that were added and not removed.

In the tables of runs from here on, "as the text says" means the specification at `177dd93c`: a device renumbers its pending changes when it takes a new id, flushes edits only before an upload, and lets a restore count only what the restoring device holds. The specification has since adopted the three rules, and changes behind a lost one wait. A restore still needs a complete log or an export.

With no loss, copy or retirement, 24,000 runs as the text says passed. No device took itself for a copy. The other rows also cover 24,000 runs each.

| Faults | Rule for a new id | Runs that failed |
|---|---|---|
| Retirement and rebuilds | Split at `uploaded_seq`, as the text says | 37, with an edit that exists twice |
| The same | Split at the old id's head if that is higher | 0 |
| Loss of segments and statuses | As the text says | 14, the same way |
| The same | Split at the old id's head, then retire the old id | 4, the same way |
| The same | Retire the old id, then split at its head | 0 |
| Copied or restored databases, all caught by the copy marker | As the text says | 3,325, the same way |
| The same | Pending changes keep their id | 0 |

**Where an edit gets two ids.** One way starts with a status write whose reply is lost. The device recorded nothing, its head is up, and someone retires it. On rejoining it gives the announced edit a second id. It then removes the edit, but the removal names only the new tag. Everyone who had read the old id still shows the edit. A stop between the write and recording it has the same effect. This is the first case of a rejoin that renumbers.

**Splitting before the head is fixed.** A device that lost changes it no longer holds goes on under a new id. Its last status write can still be on its way. If that lands after the split, it announces the changes under the old id as well. Retiring the old id first makes the late write fail. Now the changes wait under the old id, so a late write does no harm.

**Statuses that come back too low.** This needs a status to be lost while the restoring device was behind, and the owner of that status to be retired. The changes above the restored head then stay in the bucket, and nobody may read them. With every fault but copies, 24,000 runs gave these results. All of them retire the old id first and split at its head.

| Rules added | Runs that failed |
|---|---|
| A restore also counts what the bucket holds up to the last head it read | 5 |
| A retired device [raises its own head](storage-sync-next/retiring-pausing-and-rejoining.md#a-retired-device) to what it had recorded as announced | 37 |
| Both | 0 |

These counts let every device with the full log restore at the end. If only the first one does, both rules together still fail in some runs. In the one examined, a retired device had rejoined and alone still held the lost change.

**Changes that wait.** Some changes wait on some devices, as they do [for the clock or an upgrade](storage-sync-next/writing-and-applying-changes.md#applying-a-change), and the same device's later changes wait behind them. With rebuilds and retirement, 24,000 runs passed. With every fault but copies and both rules above, one failed. A device had lost a change that it no longer held, and its status was lost too. It therefore had nothing to retire and renumbered at once, and a restore then announced the same changes under the old id.

**The rarest failures.** With both rules, 3 of 120,000 longer runs failed. Each needed at least two faults together.

- A restore wrote a head inside a segment of the bucket. This also happens without damage to the segments, when a change waits on the restoring device and the change before it doesn't. Making a segment end at the new head fixed one of the two runs. In the other, readers then got the change, but one device had already applied a later one that the restored head no longer covers.
- A device's status was lost, and the write that would create it again was delayed. The device then found that it lacked a lost change. It had no status to retire, so it renumbered its pending changes, and the delayed write announced them under the old id too. Creating a retired status with head 0 first makes the delayed write fail.
- A status write whose reply was lost, then the loss of that status, a restore from a device that was behind, and a retirement. No remaining record shows that the change was announced. Neither fix helps.

With pending changes that keep their id, 1 of 119,540 runs with waiting changes and power failures failed, and none of 110,339 runs without losses. If databases are copied too, about 1 run in 5,000 with losses fails.

**Limits.** These are random runs, so a pass is not a proof. Timestamps, keys, the directory and paging are left out. [Blobs](#blobs-with-whole-engines) and operations that a program can't use have runs of their own. Blocks hold powers of 4. The bucket never loses the only copy of a segment, and it loses a retired status only if the restoring device has read it. Without that last limit, a restore can bring the status back as live and too low after the device has rejoined, and an announced edit stays hidden. A review ran that case, and neither added rule covers it. Except where it is stated, the runs use an older rebuild, which ignores rows kept of other devices and begins again after an interruption. They also let a retired device finish its rebuild before it rejoins, which the text leaves open.

### Blobs with whole engines

[test_blobs.py](../verification/test_blobs.py) adds [blobs](storage-sync-next/blobs.md) to the engines. About half of the edits name a blob, some by copying a hash. At the end, every version that a device shows must have its blob in the bucket. Only the first device restores. Unless a row says otherwise, pending changes keep their id, and nothing evicts blobs, as in version 1. Each row covers 24,000 runs.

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

### Power failures

The database [doesn't flush every commit](storage-sync-next/local-database.md#durability), so a power failure can undo the last ones. In these runs a failure puts one device back to some earlier commit since its last flush. Edits that were undone and that nobody else had received don't count. There were about two failures per run.

| Situation | When commits are flushed | Runs that failed |
|---|---|---|
| Rebuilds | Before an upload, as the text says | 0 of 24,000 |
| Rebuilds and retirement | The same | 0 of 24,000 |
| Every fault but copies, with the two rules for low statuses | The same | 0 of 24,000 |
| No other fault | Never | 10,283 of 24,000 |
| Copies, and pending changes keep their id | Before an upload | 32 of 24,000 |
| The same | [Also after every edit](storage-sync-next/local-database.md#durability) | 0 of 24,000 |
| Copies, and renumbering | Before an upload | 3,426 of 24,000 |
| The same | Also after every edit | 3,509 of 24,000 |

So the flush before an upload is needed, and it is enough for a database that nobody copies. In the runs with losses, the bucket loses only what the first device holds in stable storage. Otherwise the bucket and the device could lose the same change, and no rule helps.

A commit of one small row took 0.1 ms with `synchronous = NORMAL` and 3.6 ms with `FULL` and `fullfsync`, at the median of 300 on a MacBook with an M5 Max, SQLite 3.54.1. The slowest took 6 ms.

### Leaving a bucket, exports and lost changes

Two agents ran these rules with the engines above. The counts are the second agent's, with other seeds. The scripts aren't in the repository, and none of them model files, keys or real listings.

| Runs | Without the rule | With it |
|---|---|---|
| Merges that [upload waiting changes](storage-sync-next/choices-made-by-agents.md#waiting-changes-as-log), with and without a loss in the old bucket: target graphs that lack edits | 139 of 6,000 | 0 of 6,000 |
| A [last look at the old bucket](storage-sync-next/choices-made-by-agents.md#look-before-leaving): merges of synced graphs with unsent changes, and with announced ones never read | 206 and 99 of 566 | 0 and 0 |
| A new graph [from an export](storage-sync-next/choices-made-by-agents.md#export-into-new-directory) with waiting changes: graphs that lack edits if those aren't uploaded | 202 of 492 | 0 of 492 |
| Compaction that lists again before each deletion, with a merged segment and its parts deleted during a pass and then restored: history missing | 7 of 868 | 0 of 810 |

**A gap that nobody can fill.** A Mac has applied a foreign device's 1 to 5, 6 is lost, and 7 to 10 wait. After its merge, the target's head for that device stands at 5. The Mac, a device of the target and one that joins later show the same, also after rebuilds. When a second Mac that holds 6 merges too, the head rises to 10 and all of them show everything.

**Changes made in the old graph after the merge.** A new device joined the old graph and was merged as well. None of 1,519 such runs failed.

**An export while a phone is left.** Without other faults, the phone's later edits waited behind a gap in 331 of 404 runs, since it had announced more than the export held.

**An [announcement confirmed only in part](storage-sync-next/choices-made-by-agents.md#divergence-over-lost-range).** Uploading again and taking a new id gave the same result with losses alone and with restored disks alone, 0 of 1,200 each. With both faults, 13 and 12 of 4,000 failed. In the run that differs, uploading again loses an announced edit.

**Going on without a lost change.** One announced segment was deleted from the bucket and from every log, in 587 runs without other faults. Then the user gave up on it, either by renumbering what waits or by filling the lost seqs with empty changes.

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
| 1 | The engine follows the rules for changes named by their hashes | Run the [Swift engine with random faults](#the-swift-engine-with-random-faults) once it is switched, then add the repair to it. |
| 2 | Losses can be repaired in the engine | Remove segments, statuses and blobs, then run the repair on every device. |
| 3 | Merging segments loses nothing | Only if version 1 or a later one [merges](storage-sync-next/open-questions.md#merging-in-version-1): run it with losses between listing again and deleting. |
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

[The suite](../verification/check.sh) checks the docs, runs each standalone Lean file with warnings treated as errors, runs the Python checks for the [change sets](../verification/test_change_sets.py) and [their merging](../verification/test_set_merging.py), the [first sync](../verification/test_first_sync.py), [moving a graph](../verification/test_moving_a_graph.py), [pairs of commands](../verification/test_commands.py), [row moves](../verification/test_history_rows.py), and the [older engine runs](../verification/test_protocol.py), those [with blobs](../verification/test_blobs.py) included, then runs TLC. Each Lean file gets one thread, 640 MB and 30 seconds. Each TLC configuration gets one worker, a 256 MB Java heap and 60 seconds. Deadlock checking is off because a finished protocol can have no work left. Where progress matters, the model specifies it separately.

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

To repeat the prototype checks, check out `809106c0` in a workspace of its own, on a Mac with the repository's Swift and Stack toolchains. The Haskell test is under `takeNewIdentity`. The Swift checks include 24 seeds in `ConvergenceTests`. Expect two known issues in `TagReplayTests` at `ca6e007c`, in `fixedRemovalBeforeRenumberedAdd` and the `true` case of `originalAddAfterRenumbering`. Each accepts only the [specific discrepancy](#renumbering-a-pending-add) shown above. In `GraphSyncTests` expect one known issue in the `true` case of listingAcrossACompaction.

```sh
(cd cli && stack test --ta '-p SyncSpec')
(cd Nodal/GraphKit && swift test --filter GraphStoreTests)
(cd Nodal/GraphKit && swift test --filter GraphSyncTests)
```
