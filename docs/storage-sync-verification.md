# Storage and sync verification

The [specification](storage-sync-next.md) owns the rules. This tracker records evidence and outstanding work. The first checks target the design at `7a465e129`. A proof covers only its definitions and assumptions. [Prototype tests](#checking-the-prototypes) exercised the subset that the prototype's Haskell and Swift stores implement. The prototype is being replaced, so those results are historical. Its files and tests are named here as they are at `809106c0`.

**Two designs.** Changes are now [named by their hashes](#changes-named-by-their-hashes). Earlier checks assume a device id and a position (seq) in its log instead, with version vectors, renumbering and restores. What concerned only that design was removed, with its models. It is in the parent of the commit "Remove the checks of the old naming". Of the sections that remain, those from "Merge semantics" to "Leaving a bucket, exports and lost changes" still use the old terms, and some of the rules they name are no longer in the specification.

Version 1 uses [one fixed key per graph](storage-sync-decisions.md#encryption). The earlier rotation and key-dependent deletion experiments are archived in revision `b60a616d` under `verification/` and in that revision's copy of this tracker.

[Before building](#what-to-decide-before-building) · [Run the checks](#reproduce) · [Work queue](#work-queue) · [How to add evidence](#how-to-add-evidence)

| Area | Evidence |
|---|---|
| Recovery | [Moving a graph](#moving-a-graph-while-programs-stop), [pausing and recoveries](#pausing-and-recoveries), [the service as separate processes](#the-sync-service-as-separate-processes), [backups](#backups-with-a-command) |
| Identity | [Changes named by their hashes](#changes-named-by-their-hashes), [the Swift engine with random faults](#the-swift-engine-with-random-faults), [power failures](#power-failures) |
| Storage | [First sync of two copies](#two-copies-that-sync-for-the-first-time), [who created the directory](#who-created-the-directory), [conditional retries](#retrying-a-conditional-write), [missing statuses](#recreating-a-missing-status), [whole engines](#whole-engines-against-one-bucket), [changes and their files](#changes-and-their-files), [blobs](#blobs-with-whole-engines), [leaving a bucket and lost changes](#leaving-a-bucket-exports-and-lost-changes), [collecting blobs](#collecting-blobs-later) |
| Applying changes | [Commands on two devices](#commands-on-two-devices-at-once), [Tags and node times](#merge-semantics), [clock order and drift](#clock-order-and-drift), [both stores](#checking-both-stores), [importing node files](#importing-node-files), [prototype tests](#checking-the-prototypes) |

## What to decide before building

The [implementation gates](storage-sync-next/implementation-plan.md#gates) and [open questions](storage-sync-next/open-questions.md) govern the release. These findings affect the most code:

1. **Name changes by their hash.** A reader needs a [complete listing](#changes-named-by-their-hashes) once a day, skips only the change that has no id, and never goes by positions. Compare the ids and the removals of both stores with the [vectors](storage-sync-vectors/README.md#change-ids).
2. **Send nothing before the repair has marked what the bucket lacks,** and record [which place a move or a merge leads to](#moving-a-graph-while-programs-stop).
3. **Create the directory with a condition,** and draw a new device id when a graph [is first added](#two-copies-that-sync-for-the-first-time).
4. **Retry a conditional write only after reading again.** An old proposal with a fresh ETag [can undo a retirement](#retrying-a-conditional-write).

**Acceptance test.** Run the [Swift engine with random faults](#the-swift-engine-with-random-faults) after each change of the engine. Clones and databases that go back must not fail, and they don't. No loss may go unreported, as one did in seed 140204 with the old engine. Loss of the only copy of a change must be reported whenever something in the bucket names it.

## Merge semantics

**Proved in Lean** for [tag membership](../verification/lean/Tags.lean). Incremental replay of any finite list yields exactly the created tags minus all killed tags, with every kill recorded. Permuting changes preserves this result, including kills before adds and self-kills. Each input supplies its sets of created and killed tags. This assumes stable tag identities and leaves payloads and decoding outside the proof.

`snapshot_correct` proves that a prefix with covered tombstones removed followed by incremental replay agrees with interpreting the entire log, comparing live tags and tombstones outside the covered set. The suffix must never create a covered tag. It may kill one. Whether identity changes preserve that premise remains unchecked.

**Proved in Lean** for [node time accumulation](../verification/lean/Times.lean). For one node, folding optional contributions gives the earliest known creation and latest known modification in any order. An empty or entirely unknown input gives unknown. Extending a cached prefix agrees with replay. The proof assumes a consistent time ordering and takes clamping, import flags and which actions touch the node as inputs. It works for any choice of those rules that gives each operation fixed contributions.

## Clock order and drift

These check the [clock's rule](storage-sync-next/identifiers-and-clocks.md#the-hybrid-logical-clock) at `0ec38480`: no change waits, and a device leaves out times that are more than `maxDrift` ahead of its own clock.

**Proved in Lean.** [Clock.lean](../verification/lean/Clock.lean) takes the steps of all devices in the order in which they really happen. Each starts from the results of earlier steps: the device's own state, a change that arrives, or the state in a database that was copied or went back. Suppose that no clock ever shows a time more than `maxDrift` before one that any clock, its own included, showed earlier. Then every change is later than each change that it could have seen, and a cut that holds an effect holds each cause (`cut_closed`). It is enough that every clock is always within half of `maxDrift` of the real time (`half_is_enough`).

- **The bound is exact.** With one millisecond more, an effect can come before its cause (`one_more_fails`).
- **Differences and setbacks add up.** It isn't enough that any two clocks differ by less than `maxDrift` and that each is set back by less than it (`apart_and_set_back_fails`). A shows 50 s and B shows 0. A writes a change. Then both are set back by 50 s. A's change is 100 s ahead of B's clock, so B leaves its time out, and B's answer is dated before it.
- **A full counter** needs no exception as long as all devices together make fewer than 2^32 steps. A time is then never later than a clock that was read (`wall_was_read`).

The proof leaves out walls that no longer fit 63 bits, and times that no clock showed, such as those of a faulty program.

**Whole engines with wrong clocks.** The [Swift engine](#the-swift-engine-with-random-faults) ran with clocks that are set again and again: right, up to 5 minutes off, or up to 10 years off, in both directions. Local states were rebuilt at any time and at the end. All rows but the last have crashes and copies. The first column of runs is `496cd81f`, the second `7d4f0435`, whose engine has later fixes.

| Also | Runs | Runs | Runs that fail |
|---|---|---|---|
| Failed requests, outages and repairs | 300 | 120 | 0 |
| Losses in the bucket, and databases that go back | 200 | 80 | 0 |
| Databases that go back, and repairs | 200 | 80 | 0 |
| Moves to another bucket | 200 | 80 | 0 |
| Merges | 200 | 80 | 0 |
| First sync of two copies, and joins | 300 | 120 | 0 |
| Retirements, rejoins and pauses | 300 | 120 | 0 |
| Right clocks, with rebuilds and repairs | 100 | 40 | 0 |
| Clocks within half a minute, and some a year off (`drift`) | 100 | 100 | 0 |
| Retirements, while a file can't be read at first (`hidden`) | 200 | 100 | 0 |

- Every device ends with every edit, apart from those whose only copy the faults destroyed. No rebuild changes edges, nodes, data, node times or tombstones, and these are the same on all devices.
- Each edit is dated 0 to 60 seconds after its device's clock. So no wrong year reaches another edit. With `drift`, an edit is also dated after everything that its device had read, except what is far ahead.
- **Controls,** 30 runs or more in each row: a device that keeps a state far ahead of its clock, and a change from far ahead that waits, are found by every row with the large errors. A state that isn't recorded after receiving, an edit that always takes the device's time, and a received time far ahead that is kept are found only by `drift`, the last in 2 of 100 runs.
- **Limits:** `ge`, the app and imports were not part of these runs. Those with the largest clock errors say nothing about the order of edits, which only holds within the bound above.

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

The [chosen test](storage-sync-next/encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged) goes by the device's own id, alone or among others. That is enough because `ge sync add` draws a new id, which these runs don't model (see [Two copies that sync for the first time](#two-copies-that-sync-for-the-first-time)). The other two assume local evidence survives restart and belongs to one attempt. A copy that takes a new identity while its gate is set would therefore have to draw a new attempt id. Losing the evidence is outside the checks. No directory format, recovery method or in-place rewrite of a lost directory is assumed to preserve it in the actual design.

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

[test_protocol.py](../verification/test_protocol.py) runs whole engines of the design with positions: they edit, upload, rebuild, take new ids, rejoin and restore, while others compact. It stays as the base of the [runs with blobs](#blobs-with-whole-engines). Each edit needed one lasting id: renumbering waiting changes failed in 3,325 of 24,000 runs with copied databases, and keeping their ids in none. Losses together with copies still failed in about 1 run in 5,000. [Changes named by their hashes](#changes-named-by-their-hashes) have no failure of either kind.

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

### Leaving a bucket, exports and lost changes

Before a device leaves its bucket in a merge, it [looks at it once more](storage-sync-next/choices-made-by-agents.md#look-before-leaving). Without that, 206 of 566 merges of synced graphs with unsent changes lacked edits in the target, and so did 99 of 566 with announced changes that the device had never read. With it, none did. Two agents ran this with the engines above. The counts are the second agent's, and the scripts aren't in the repository. Files, keys and real listings aren't modelled.

## Changes named by their hashes

In the earlier design, a tag names a place in a device's log, and two databases can put different edits into one place. A removal can then hide an edit that its writer never saw. In the whole engines, 246 announced removals did that in 20,000 runs with copies that nothing noticed. (The script that counted them isn't in the repository.) Now a change is named by a hash of its bytes, so that a log is a set of changes and nothing is ever renumbered. The docstring of [test_change_sets.py](../verification/test_change_sets.py) states the rules.

The runs check that devices end with the same changes and the right facts, and that no step of a program destroys the last copy of a change. Each count is out of 20,000 runs. Repeat them with `python3 verification/test_change_sets.py 20000`.

| With a bucket that keeps everything | Runs that fail |
|---|---|
| Copies that nothing notices, disks that go back, power failures, late writes, retiring, joining, edits on a device that hasn't read everything yet, merging a synced graph, changes that wait, segments with something unreadable in them | 0 |
| Without the daily listing of all names | 1,096 |
| A reader skips a whole segment if one change in it has no id | 4,730 |

- **The daily listing** is needed because a refused upload leaves its segment behind. A reader that goes by positions can take it for the announced one, or never see it.
- **Random bytes** in each change are needed. Without them, the same edit made again after a restored disk can get the id of the first one, if the device's clock state is ahead of the time. A removal of the first then hides the second. The test repeats this by hand.

**Losses and the repair.** The bucket loses something, and devices disappear. Then each device, and each older copy of a database that someone opens, once uploads what a complete listing lacks. Meanwhile devices write and repair. In every run, every edit that any of them held was in the bucket after that round, and all devices agreed.

| Loss | Joins that lacked something | The joining device didn't notice |
|---|---|---|
| Segments | 19,985 | 0 |
| Segments, with copies | 17,424 | 19 |
| The same, if a status names only what its device sent | 17,424 | 71 |
| The same, if it goes by missing positions alone | 17,424 | 286 |
| Statuses | 0 | – |
| An older copy of the bucket came back | 17,660 | 2,652 |
| The bucket was emptied | 18,918 | 3,050 |

It notices when a change or a status names a change that it can't find. Sometimes nothing in the bucket names it, as when the devices that hold it haven't written a status since. Then only those devices can tell.

**A lost status.** A device writes its status again at once if it is missing or junk. The new count [goes on](storage-sync-next/choices-made-by-agents.md#count-after-lost-status) from the last position among the segments of its log that it has read, or from the count that it last knew if that is higher. With the daily listing, no run fails, whatever the new count is. The count decides how many changes wait for that listing. These are the runs out of 20,000, without any daily listing, in which some device misses a change at the end, counting only logs that still have a writer:

| The bucket loses | New count from 0 | From the end of the log | From the higher of both |
|---|---|---|---|
| Statuses | 19,093 | 815 | 815 |
| Statuses, with copies | 17,896 | 465 | 465 |
| Statuses, each with the end of its log | 16,011 | 6,568 | 717 |
| The same, with copies | 16,393 | 7,642 | 4,226 |
| Everything, with copies | 9,603 | 7,427 | 3,179 |
| What is newer than an older copy of it, with copies | 7,424 | 6,503 | 5,015 |

- **Names don't count.** Somebody with a credential for the bucket, but without the key, can delete a status and put junk under the highest position that a name can have. If the count went on from any name, a device could never upload again in 17,702 of 20,000 runs. As it is, none fails, also when segments can't be fetched for a while.
- One cause of the rest is a late write: a device's first status arrives after the loss, and its count is too low.
- Nobody writes a new status for a log whose device has retired or taken another id. In the first row, 4,859 more runs miss only changes of such logs.

**Editing while joining.** New devices edit before they have read the whole log, 14,536 times in the runs of the first row. Nothing is lost and all devices agree, so joining read-only only protects the user from [editing without seeing what is there](storage-sync-next/rebuilding-and-recovery.md#new-devices).

**Merging graphs.** A device that synced another graph merges it into this one. Its changes were sent elsewhere, so they aren't marked as not sent. If it writes a status or sends anything before its repair has found what the bucket lacks, other devices report a loss that isn't one, in 4,241 of 20,000 runs. If it waits, none do. No edit is lost either way.

**Segments of a newer format.** Devices with a newer program write segments that the others can't read, and the others are updated later. While such a segment is listed, a device reports no change as missing. All 20,000 runs pass, and so do 20,000 with losses and repairs. If devices report anyway, 2,124 of 20,000 runs report a loss that isn't one.

**Later features.** Version 1 merges no segments, deletes nothing and has no snapshots. The same runs with them:

| Feature | Runs that fail |
|---|---|
| Merging, with or without deleting | 0 |
| The same, with losses and one round of repairs | 0 |
| Snapshots | 0 |
| Snapshots that may cover changes that their builder hasn't sent | 207 |
| Snapshots, with losses and one round of repairs | 68 |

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

### Power failures

In the runs above, an edit is flushed only before it is uploaded. A failure undoes an edit that a copy of the database may already hold. The same runs without any flush can also undo what was sent, back to several edits earlier:

| Faults, without any flush | Edits undone after they were sent | Runs that fail |
|---|---|---|
| All faults of the first table | 5,176 | 0 of 20,000 |
| Power failures alone | 42,373 | 0 of 20,000 |

So devices agree whatever is undone: the device finds its own changes in the bucket and reads them again. In the design with positions, 32 of 24,000 runs failed unless every edit was flushed. What the [flush of every edit](storage-sync-next/local-database.md#durability) still gives is that an edit survives which the user saw succeed. An undone edit that nobody else holds is lost, and these runs don't count it. Flushing files, the configuration and a new device id isn't modelled.

A commit of one small row took 0.1 ms with `synchronous = NORMAL` and 3.6 ms with `FULL` and `fullfsync`, at the median of 300 on a MacBook with an M5 Max, SQLite 3.54.1. The slowest took 6 ms.

## Two copies that sync for the first time

[test_first_sync.py](../verification/test_first_sync.py) follows the rules for [the first sync](storage-sync-next/encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged). Two copies of a local graph are added to an empty place, or to two in different buckets. Each device has its own Keychain. An `add` stores a new key if there is none, and may stop then, and keys arrive at the other device at any time. It visits every state, at most 3,511,886, with an `add` that can't look into the bucket, failed, late and unanswered creates, engines that start again at any step, a third device that joins, a disk that goes back to before `add`, and a copy made after it.

- Both copies never go on without a merge, and no device goes on with another key than the directory's.
- From every state, some steps lead to one where the edits of both are in a bucket.
- **Of several keys,** `add` can take the one with the smallest id. If it refused instead, two copies that each stored a key and stopped could never be added again.
- If the copies kept their device id, both would go on. If the directory were created without a condition, two keys would meet.
- **The own id among others** is enough to go on, since `add` draws a new id.
- **Leaving without a look** is right for a graph that the check has stopped: the directory there is never its own. While the check hasn't ended, it can be, and others may have joined and sent edits. So a move or a merge has to wait for the check. If the check can't end, the graph can move to the other place, and all of the above still holds.

**Limits.** A merge is one step, and the directory's key can always still arrive. If the bucket loses the directory between its creation and the first status, both copies can go on.

## The first step of a repair

[test_repair.py](../verification/test_repair.py) follows the rules for [the repair](storage-sync-next/rebuilding-and-recovery.md#the-repair) and visits every state. Devices repair one bucket, up to two at once, or two copies that share a device id. They list segment by segment while others upload, segments are lost, engines crash, and users ask again. In every state of the four worlds, at most 390,412:

- **A repair leaves nothing out.** When it ends, the bucket has every change that the device held at the last request. What gets lost once the last listing has shown it needs another request.
- **Added segments** needn't hold up the first step. It then takes two listings however many uploads run beside it, if nothing is lost and nobody asks again. If two listings had to be the same, each upload could add one.
- **A request during the first step** must start it again. Otherwise a segment that was lost just before that request stays lost, and the repair reports that nothing was lacking.
- **Two listings** aren't needed for this. It also holds if a segment that is gone since the last listing doesn't hold up the step.

**Limits.** A listed segment is read at once, files aren't modelled, and each world has at most three requests, two losses and one crash.

## Retiring and rejoining

[test_retiring.py](../verification/test_retiring.py) follows the rules for [retiring and rejoining](storage-sync-next/retiring-pausing-and-rejoining.md), with uploads, the first-sync check and the repair, and visits every state. A database edits, is copied, loses its original, and is asked to repair, to retire itself with or without `--force`, and to rejoin. Another device retires it at any time. Writes fail, lose their answer or land late, and the bucket loses a change, a file or a status. In at most 3,146,273 states of a world:

- **No edit or file is lost.** The bucket can always get every change and file that a database holds, after rejoining if need be.
- **A retired id stays retired** while its status is there, and a database that has read its retirement never writes a live status under that id. If the bucket loses the status first, a copy that hasn't read it goes on, as [the text says](storage-sync-next/devices-and-the-directory.md#who-writes-a-status).

This needs two rules, which the text states:

- **Retiring this device waits for a repair** that is asked for or under way. If it waits only until no change is marked as not sent, the device can retire while the bucket still lacks a file that the repair was about to upload.
- **Rejoining waits for the first-sync check.** Otherwise the engine creates the directory, loses the answer, and takes a new id. The directory then lists only the old one, and the check stops the device's own first sync with `graph-already-exists`. Nothing is lost, and merging is a way on.

As controls, four mistakes fail: sending an old proposal with a new ETag, rejoining under the old id, clearing the marks of unsent changes, and forgetting the retirement.

**Limits.** Each world has at most two databases, three ids and two losses. With copies, there are at most four edits and requests, and the three steps of an upload before the status are one. A device that is still joining is modelled beside one other device, not with copies: it writes a status only when it retires itself or has read the history, and goes on reading after a rejoin. Paused devices and older copies of the bucket aren't modelled.

**A request ends with its command.** [test_requests.py](../verification/test_requests.py) follows [that rule](storage-sync-next/retiring-pausing-and-rejoining.md#requests-end-with-their-command) for one or two commands that ask to retire the same device. Programs are killed at any step, the computer sleeps for long, the write fails or loses its answer, and the user sets the clock once. In all of at most 11,496 states, no status write is sent 2.5 minutes or more after the last command ended, and every command that waits gets an answer. This needs two details:

- **The engine checks the time before each attempt of the write,** not only before the first. Otherwise a write that fails, and is tried again after the computer has slept, retires the device hours later.
- **The engine notes in the database that it begins to write.** Otherwise a command that takes its request back during the write says that the device isn't retired, and then it is.

Two cases remain in which a device can retire late. The computer sleeps in the instant between the check and the write, or a command is killed and the clock is then set back by about the time that has passed, while no engine looked at the request in between.

## Changes and their files

[test_files_of_changes.py](../verification/test_files_of_changes.py) asks whether a change can reach a bucket while its [file](storage-sync-next/blobs.md#uploading) is nowhere, without anyone saying so. Two devices share a bucket and can move to another one, as in a merge. Files disappear or can't be read for a while, the bucket loses a file or a change, and a copy of the database can come without its files. At most two such faults occur in one history. Requests of the two devices interleave. It visits every state, at most 166,763.

- **If the notice covers only a device's own changes, yes.** After `ge sync add`, a merge or a copy, the device has a new id, so the changes that it wrote before don't count as its own. It then sends them without their files and says nothing. If it says so for any change that it sends, no case is left.
- **A file that can't be read** must hold its change back. Otherwise the change arrives without it, although the file still exists.
- **The look before leaving** a bucket is needed once devices evict files. Without it, a change arrives in the new bucket, and only the old one has its file.
- **Before evicting,** asking the bucket is enough. The rule that a device also keeps the files of changes that it hasn't sent adds nothing.
- After a repair on every device, the bucket has each file that any of them holds.

**Limits.** One change and one file, which is still current. Damaged objects, newer programs' changes and sizes are left out. A device that says a file is lost can be wrong, if another device still has it.

## Moving a graph while programs stop

[test_places.py](../verification/test_places.py) follows the rules for [the place of a graph](storage-sync-next/rebuilding-and-recovery.md#the-place-of-a-graph), [moving](storage-sync-next/rebuilding-and-recovery.md#moving-a-graph), [merging](storage-sync-next/rebuilding-and-recovery.md#merging-graphs) and [joining](storage-sync-next/rebuilding-and-recovery.md#new-devices) in one directory, at `2e4889fb`. The graph is synced, local, retired, or stopped by `graph-already-exists`. Programs are killed at any step. After a power failure, the configuration file and the database are each as last flushed or newer. A backup is made at any moment and put back at any later one, and then the directory that was there before can come back too. An engine can go on with an old entry, and the start of one can fail to write the file. It visits every state, up to 529,689 for each start. From each, the user resumes the graph and does what the messages say.

- **No graph syncs unnoticed with a place that its directory has left,** no change counts as sent that the bucket lacks, and in the end the graph syncs and its bucket has every change that it holds. A move, a merge or a join that was interrupted needs only `ge sync resume` or the next start, or for a join the same command again.
- **Each of these rules is needed:** the entry names the graph; the origin names where it leads; the start holds the file's lock from reading the entry until the origin is removed, and flushes the entry before the transaction; `join` writes and flushes its entry before it creates the graph; `add` looks again after its question; a graph that is local, retired or stopped is sent to `join --merge`, also if only the bucket differs; and if the graphs differ, the message names both ways out. Without one of the last two, a message names a command that refuses, or only the way back to a graph that was left.
- **Marking all changes as not sent, and waiting for the repair,** each prevent a false status alone. Without both, changes count as sent that the bucket lacks.
- **If the origin stays,** because the file can't be written, nothing goes wrong either. A backup that is put back then goes to the new place without a question.
- **`ge sync add` for another graph than the entry names** can ask or always refuse. Both pass.

**Limits.** One move or merge, and at most one of these: an edit and a directory that is moved away, a pause, or an entry that is mistyped by hand. Other devices don't act, what the look at the old bucket finds isn't modelled, and neither is a second path for the same graph.

## Pausing and recoveries

[test_recovery_marks.py](../verification/test_recovery_marks.py) follows the rules for [running a recovery](storage-sync-next/rebuilding-and-recovery.md#running-a-recovery), [the place of a graph](storage-sync-next/rebuilding-and-recovery.md#the-place-of-a-graph) and [pausing](storage-sync-next/retiring-pausing-and-rejoining.md#pausing) at `2e4889fb`. Two commands (`pause`, `resume`, `add`, a rebuild, merges and moves) run beside the service, each step by step. Any of them can be killed at any step or give up waiting, and the service is killed once and starts again. It visits every state.

- **Only `resume` ends the user's pause,** and no engine begins to sync after `pause` has said that the graph is paused.
- **The service must look again after an engine that it stopped has ended,** and after one that let go because of a pause. Otherwise a single rebuild that gives up while the engine still flushes leaves the graph stopped, and nothing says so.
- **A start must hold the file's lock** from reading the entry until it has removed the origin. Otherwise it writes over a pause or another command's change.
- **A move and a merge must hold it** from their check until the entry is written, and `add` on a local graph must refuse while one waits. Otherwise `add` can change the graph in between, and the entry and the database end at different places.
- **`add` must look again after its question.** Otherwise a yes takes back a merge that has come since.
- **One flag for the pause and the recoveries isn't enough.** A rebuild that waits then takes the user's pause for its own and ends it. The [separate processes](#the-sync-service-as-separate-processes) did this too.

The entry and the database differ in the end only if `add` named another bucket, or a backup was put back and nobody has followed the message. A `resume` that began just before a pause can end it, which is accepted.

**Limits.** Power loss, edits of the configuration by hand, iOS, `join` and `retire` aren't modelled. The [real programs](#the-sync-service-as-separate-processes) and the [engine's random runs](#the-swift-engine-with-random-faults) don't follow the rules for the origin yet, since they aren't built.

## The sync service as separate processes

The real service and the real commands ran as separate programs at `3057942f`, with buckets in a directory, or behind a small S3 server on the same Mac. Edits went on all the time. The scripts aren't in the repository.

| What happens | Runs | Result |
|---|---|---|
| Two devices; `add`, `join`, `pause`, `resume`, `repair`, `rebuild`, merges and moves, with commands and services killed at random moments | 4 long rounds, after 37 at `765d80ea` | No edit lost, nothing stuck |
| Two of these commands at once on one graph | 127 pairs, and 128 at `765d80ea` | Each ends as [the rules](storage-sync-next/rebuilding-and-recovery.md#running-a-recovery) say |
| A pause while a rebuild, merge or move runs or waits, some of them interrupted | 66 | After `pause` has ended, no engine runs, and only `resume` ends the pause |
| A pause while this device or another one retires it, or while it rejoins | 45 | A device retires or rejoins only if the command says so |
| A pause directly followed by `cp -R` | 50 copies, and 500 at `765d80ea` | None damaged, but 4 of the 500 were half rebuilt, by a fault that is gone |
| Three devices move to a bucket with other credentials, with missing and wrong ones first, a move that is killed, and old credentials that no longer work | 5 rounds, 14,165 edits | No edit lost, and nothing is sent to the old bucket after the last move |
| All devices get [another key](storage-sync-next/encryption.md) through a new graph, also with one or two devices lost | 4 rounds | Nothing lost, and nothing is written under the old key |

- **`pause` stops syncing, and nothing else.** The database can still be written for up to 30 ms after `pause` has ended, when the last program closes it. A copy by hand isn't safe because of that. [`ge backup`](#backups-with-a-command) is.
- **Beside a merge of a local graph, `ge sync add` with another bucket** can leave a graph whose configuration names the other bucket. Nothing is sent then, and both the command and the status say so.
- **A bucket that doesn't answer** holds up commands about every graph, since `add` and `join` keep the configuration to themselves while they ask it. A `pause` of another graph then waited for 60 seconds.

As a control, an edit that was deleted from one database was reported.

**Later runs,** at `fbe6505f`, and two of them again at `829036f6`:

| What happens | Runs | Result |
|---|---|---|
| The bucket is slow, hangs, breaks off transfers or doesn't answer, while commands and services are killed in merges, moves and repairs | 16 rounds, 62,341 edits; with an Azure server, at `08eb37ee`, 8 rounds, 24,943 edits | No edit lost, nothing stuck |
| The disk of one device is full again and again, on a small disk image, sometimes with the service's own files on it | 7 rounds, 11,568 edits; at `89686e31`, 3 more rounds | The service goes on when there is space, and nothing is lost |
| An app with [the service inside it](storage-sync-next/processes-on-one-device.md) is killed at the calls that change a file or a lock, in a merge, a move or a rebuild, then starts again | 1,206 kills | It finishes what was interrupted, removes the marks and leaves the user's pause |
| The app's background time runs out during uploads, or iOS suspends or ends it | 9 rounds, 7,918 edits | It ends within 0.3 s, holds no lock and no open transaction, and loses nothing |
| Segments of another device vanish from the bucket and come back one by one, at `89686e31` | 16 rounds with 1 to 14 hidden | `ge sync status` gives the right number of missing changes at each step, and no notice stays |
| Whether `ge sync status` says "everything is sent" too early, at `0f14d158` | 30 rounds with edits, 130 kills of the service and a repair, a move, a merge or files that come back; 257 such moments | a new device that joins from a copy of the bucket has every change and file that this device held. What the bucket itself loses shows only at the next complete listing or repair |

- **With a very bad bucket, a move can take long.** It ends only when this device holds every file, and each file that failed waits before it is tried again. With an edit every 15 ms on another device it didn't end within 400 s. With a bucket that worked again, each command ended within 47 s.
- **A late end of the background time** stopped the service, and the next start didn't notice. A full disk was reported without the word "disk is full". Both are fixed at `829036f6`.
- **The app here is a small program for macOS** that calls the service as the app does. iOS itself wasn't there.
- **Azure Blob Storage** was a small server written from its documentation, with short and empty pages, and SAS of four versions. At `89686e31`, two devices went on after a policy was deleted, had expired or had lost rights: the device with that policy said so within 28 seconds, the other one went on, and a new SAS or policy brought the rest.

**Limits.** Not covered: real object storage and power loss.

## Backups with a command

[`ge backup`](storage-sync-next/rebuilding-and-recovery.md#backups) at `1e06575a` ran as a real program, beside the Swift store, `ge` and the sync service with a small S3 server. The scripts aren't in the repository.

| Question | Runs | Result |
|---|---|---|
| Backups beside writers that don't pause | 43, with 22,933 files | each at one moment, no file missing; the longest edit of `ge` took 1.9 s, against 1.0 s without backups |
| Backups beside a sync engine | 31, with 17,295 files | the same |
| Backups that are stopped | 264 | nothing or a whole backup at the target |
| Several at once to one target, or a target that appears meanwhile | 20 | one succeeds, and nothing is overwritten |
| A full target disk | 6 | `disk-full`, and nothing is left |
| A copy beside the original, and a third device | 6 rounds, 3,673 edits | nothing lost, nothing twice |
| Graphs being joined or rebuilt, paused, or with a merge or move begun | 1 or 2 each | the copies become whole |

At `af7061e4`, after faults that these runs found:

- **A damaged database** is noticed in the finished copy, in 5 of 5 places of the damage. The copy is kept, and the exit status is 1. Before, a copy with damage where the command doesn't read was made without a word.
- **After a backup is put back** by the printed steps, no edit is missing, in 8 rounds with 2,652 edits. Before the steps named `ge sync add` for the old directory too, the 13 to 60 edits of each round that weren't sent were only there.
- **Files that can't be read** because `blobs/` can be listed but not entered are named, with status 1. A missing file in a local graph is an error too. A pipe is left out, and no longer waited for.

At `89686e31`, a script ran exactly the commands that `ge backup` prints, with a second device and with unsent edits in the old directory:

- **Twice on one day,** every edit was on both devices.
- **A backup from before a move or a merge** isn't synced by `ge sync add` alone, which names the ways out. With `ge sync repair` after a move, and `ge sync join --merge` after a merge, every edit was on both devices, those made in the backup too. At `0f14d158`, `ge sync repair` after a merge asks first and names `ge sync join --merge`. If the user goes on, the merge still brings all edits together.
- **`ge sync repair` after a merge** put the old graph beside the merged one, and its edits reached no other device until `join --merge` ran. The status named only the repair. The [rules](storage-sync-next/rebuilding-and-recovery.md#moving-a-graph) now ask for both ways out.

The checks notice a missing file, a changed byte, a missing row, and a database from a later moment than the files.

**The prototype.** Before that, a prototype in Python followed the text at `ab055a2c`: the database with SQLite's online backup in one step, then the files. It ran beside the real store and service of that commit.

- **No file was missing** in 40 backups during constant edits, with 108,801 files checked. With the files copied before the database, all of 10 backups lacked some. A later version that evicts or collects files must spare a running backup.
- **A copy beside the original loses nothing.** In 14 rounds with 11,200 edits, 8 of them with a backup during the first sync, a third device got every edit and file once.
- **Others can go on writing.** Beside a writer that never stopped, the slowest commit took 0.2 seconds with a database of 3 GB. That one backup took 155 seconds, against 9 without the writer, and the write-ahead log grew to 590 MB.
- **A backup must not be copied over the old directory.** The old write-ahead log stays there, and SQLite applies it to the new database. This damaged 13 of 20 graphs. The service also doesn't notice a directory that is put in the place of another until `ge sync add` runs. The text says how to put a backup back.
- **Copying by hand while an editor runs** damaged 24 of 25 copies with `cp -R`. With `ditto` and `cp -Rc`, all of 50 opened but lacked files.

**Limits.** Time Machine, Finder, iCloud Drive, other volumes, power loss and a really full disk weren't tried. A graph during a merge or a rebuild was set up by hand.

## Keeping all files on a device

[`ge sync all-files`](storage-sync-next/commands-and-configuration.md) at `a0b91cb7` ran with the real sync service, two devices and a bucket on the same Mac. The files that the log names were read with [the model](../verification/graph_log.py).

- **Turned on late,** it downloads every file that the log names, those of replaced versions and deleted nodes included, and goes on with the files of later changes. The numbers that it shows first are right. A backup made afterwards lacks nothing.
- **Stopped and killed** six times while it downloaded, in three rounds, it was complete afterwards.
- **Files that the bucket lacks** are named in the status, and the others come. Once the files were back, they came without a restart.
- **Turned off,** it deletes no file and fetches no new one.
- **Turned off and on again** while files are still being downloaded, also with a restart of the service in between, it fetches the rest (at `3057942f`). Before `50679c75` and `5e794563`, the rest didn't come.

Not tried: a full disk, changes that wait for an update, and the switch in the app. The scripts aren't in the repository.

## The Swift engine with random faults

[verification/engine](../verification/engine/swift/main.swift) runs several databases and engines of `GraphKit` (at `91a8de45`) against one bucket in memory. It uses only edits, cycles of the engine and copies of the files, and compares the nodes and data that devices show, so it doesn't depend on how changes are named. The system's random sources are replaced, so a seed repeats its run exactly. The rows start at the seeds 110000, 130000, 140000, 150000, 160000 and 180000.

At the end the faults stop. After four ordinary cycles of each device, the devices are compared for the first time. Then the clock moves on by days, so that complete listings run, a new device joins and fetches the data, and all are compared again.

| Faults | Runs | Runs that fail | Of those, without a report | Differed until a complete listing |
|---|---|---|---|---|
| Failed requests, crashes at a request, other devices or an upload of files acting between two requests, copies, databases that go back | 800 | 0 | – | 0 |
| Copies and databases that go back | 300 | 0 | – | 0 |
| The first row's faults, and devices disappear | 300 | 0 | – | 1 |
| The first row's faults, and the bucket loses statuses and the directory | 300 | 0 | – | 1 |
| The first row's faults, and somebody without the key deletes statuses and puts junk under the highest position | 300 | 0 | – | 1 |
| Only the statuses and the directory go back to an older copy | 200 | 0 | – | 4 |

- **Copies and databases that go back:** nothing tells the engine about either. In the design with positions, 168 of 300 such runs failed.
- **The runs that needed a complete listing:** an upload stops after a segment and before its status. Then that database goes back, so it doesn't send these changes again, and devices that have read further don't see the segment. The [daily listing](#changes-named-by-their-hashes) is there for this. Such seeds are 140046, 150207 and 160287. It also happens between copies without a database that goes back: one is stopped after a segment and before its status, and its repair then finds the segment in the bucket. If another copy raises the count itself, it doesn't list the log, and misses that segment until the daily listing (27017, with the options for clocks).
- **After the statuses went back,** the listing is needed in two more cases. A device that has nothing more to send leaves its low status as it is, so devices that hadn't read further don't see its last segments (180076). Or it sends again, and as [Upload](storage-sync-next/discovery-and-upload.md#upload) says, the new segment starts after the low count. Then others read that segment, but not the older ones above it (180091). Nothing is lost.
- **A change that waits for its file** can be lost. In four runs of the first row, a later change is sent, and then the database goes back to before both. All devices agree, and go on reporting the missing change.

As a control, ten mistakes were put into earlier versions of the engine one at a time (at `5e18bf6d` and `6ab80708`). All are found:

- after the complete listing: no such listing, files that aren't uploaded, and losses that aren't reported;
- only before it: a status written without its condition, changes that count as sent before the status is written, a device that skips what a copy wrote into its log, a lost status that isn't written again (1 of 200 runs), and a count that starts from 0 after a loss;
- both before and after it: a new count that goes on from any name in the bucket;
- only before it, when just the statuses go back: ignoring a count that fell (1 of 200 runs, seed 180041, which passes without the mistake).

The harness reports runs that differed only before the complete listing in a line of their own, and doesn't count them as failures. A status whose count is one too low shows only there, at `496cd81f` in 21 to 30 of 30 runs of each row.

**Losses and the repair** (at `91a8de45`). The bucket loses something at some time, and at the end every device runs the repair once. Then all devices agree, and the bucket has every change and file that some device or the bucket still held. When a repair ends, the bucket has every file that the device held when it was asked for, except those lost since. The rows start at the seeds 120000, 170000, 190000, 210000, 220000, 140000 and 230000.

| What the bucket loses | Runs | Runs that fail |
|---|---|---|
| Segments, statuses and the directory | 300 | 0 |
| What is newer than an older copy, which replaces it | 300 | 0 |
| Everything | 300 | 0 |
| The ends of logs | 300 | 0 |
| Files | 300 | 0 |
| Segments, statuses and the directory, with failed requests, crashes, other devices between two requests, copies, databases that go back and devices that disappear | 300 | 0 |
| All of the above except everything at once, with the same faults except devices that disappear, and with repairs at any time, 1,507 of them asked for while another ran | 500 | 0 |

- **Removed nodes can come back.** If the bucket lost a removal that no device holds any more, or its device went back to before it, a repair by a device that still holds the node brings it back. This happened to 133 nodes in 2,300 runs.
- **A file can be gone for good.** In one run (seed 230246), a database and the bucket went back and the bucket lost files. At the end, no device and no bucket held one of the files any more, and devices report it.

Three mistakes in the repair are found: marking nothing, not looking for files, and ending while files are still on their way. Three others are found only by the package's own tests: keeping what was known about files before the request, stopping after one listing, and marking despite a new request (not tried in these runs).

**First sync and joining** (at `123168b6`). The graph begins as two copies of a local one. Both are added to the empty bucket at some time, and other devices join, also during the first sync. In none of 1,700 runs do both copies go on. Nothing of the refused one is sent, it loses nothing, and every join ends with all edits that were in the bucket when its last cycle began. The rows start at the seeds 250000 to 290000.

| Faults | Runs | Runs that fail |
|---|---|---|
| None | 300 | 0 |
| Each device has its own Keychain, and keys arrive late | 300 | 0 |
| Failed requests, crashes in an add, a join or a first sync, and other devices acting between two requests | 300 | 0 |
| All of these, copies made at any time, databases that go back, also to before the add, and devices that disappear | 500 | 0 |
| Crashes, other devices between two requests, and cycles in which half of the requests fail | 300 | 0 |

Of five mistakes that were put into this part at `45f81ab3`, four are found: a directory that is created without its condition, any valid directory taken for the own one, no check at all, and an `add` that keeps the device id. The fifth, a join that ends although segments are unread, isn't found by these runs, but by two of the package's own tests.

**Merging, moving and retiring** (at `814a6b97`). For a move, the devices begin in another bucket, and each moves at some time. For a merge, some begin with a graph of their own, in another bucket or in the same one, and each merges it into the first graph. Before each step, the device looks at the old bucket, while other devices go on writing there. Every row has failed requests, crashes, other devices acting between two requests, and copies, unless it says otherwise. At the end, every device shows every edit and nothing that was removed, no id whose retirement was reported is live again in the bucket where that happened, and a new device can fetch the data. The rows start at the seeds 600000 to 690000, ten thousand apart, in the order of the table.

| What happens | Runs | Runs that fail |
|---|---|---|
| Moves to another bucket, also with cycles in which half of the requests fail | 200 | 0 |
| Merges from another bucket, the same | 200 | 0 |
| Merges within one bucket, the same | 200 | 0 |
| Moves, with edges | 150 | 0 |
| Merges within one bucket, with edges | 150 | 0 |
| Moves, with retirements, rejoins and pauses | 200 | 0 |
| Merges from another bucket, the same | 200 | 0 |
| Merges within one bucket, the same | 150 | 0 |
| Retirements, rejoins and pauses, and devices disappear, without failed requests | 200 | 0 |
| Retirements, rejoins and pauses, with edges, cycles in which half of the requests fail, and databases that go back | 150 | 0 |

- **The last device in the old bucket.** In 11 of the 550 runs with moves or merges and retirements, the last device in the old bucket sent its edits there, retired with nothing left to send, and was erased. No device was left to bring them along. The text now says [what the user can do](storage-sync-next/rebuilding-and-recovery.md#moving-a-graph), and the table is from runs in which this device isn't erased. A new device that joins in the old bucket and then moves or merges does bring the edits and their files, in a test of its own for each.
- **A removed node can come back** if its device had seen it only through its data, since the change that adds it hadn't arrived. The runs count this as right, as [the rule for removals](storage-sync-next/merge-semantics.md) says. The same holds for edges.
- **A move followed by a database that goes back** isn't in these runs. A removal can then be only in the old bucket, as the text says of [a backup from before a move](storage-sync-next/rebuilding-and-recovery.md#backups).

Nine mistakes were put into this part, with 60 runs each. Six are found: a look that doesn't wait for the repair or downloads no files, a merge that is resumed without its new configuration, a retired status that is replaced by a live one (1 of 60 runs), changes that count as sent after rejoining, and a command that always says that nothing is unsent. Three aren't: a repair that marks nothing as not sent after a move, a merge that keeps the device id, and a retirement that doesn't wait for the changes, after which the command still says how many aren't sent. Each of these three makes several of the package's own tests fail.

**Requests that end with their command** (at `7d318ccc`). Commands ask to retire a device or to rejoin, and wait as [the rule](storage-sync-next/retiring-pausing-and-rejoining.md#requests-end-with-their-command) says. Some are killed, some wait while the computer sleeps for an hour or the graph is paused, and a second command can ask for the same thing. A device is erased only if the command named nothing that is only there. Beyond what the runs above check, no device retires or rejoins unless some command has said within the last minute that it waits, and none does after its command said that nothing was done. The rows start at the seeds 800000 to 870000, ten thousand apart.

| Faults beside the retirements and rejoins | Runs | Runs that fail |
|---|---|---|
| Failed requests, cycles in which half of them fail, crashes, copies, pauses | 200 | 0 |
| The same, with edges and databases that go back | 200 | 0 |
| Crashes, copies, pauses, and devices that disappear | 200 | 0 |
| The bucket loses segments, statuses and files, with repairs, failed requests and crashes | 200 | 0 |
| Moves, with failed requests, crashes, copies and pauses | 150 | 0 |
| Merges from another bucket, the same | 150 | 0 |
| Merges within one bucket, the same | 150 | 0 |
| Pauses only | 100 | 0 |

In all rows, other devices act between two requests. Of seven mistakes in this part, with 100 runs each, three are found: requests that never expire, a check only before the first attempt of the write (1 of 100 runs), and a command that leaves its request behind. The other four are found by the package's own tests: no note that the write begins, files that are here again but don't count as unsent (if such a file can't be read, `hidden` finds it, in 1 of 200 runs), a request to retire that stays after a rejoin, and a retirement while a repair still reads the bucket.

**A backup from before a move** (at `7d318ccc`, a direct test). A device adds a file and removes a node, sends both to the old bucket, moves, and is replaced by an older copy before it syncs with the new one. If the copy first syncs with the old bucket and then moves, every device has the edit, its file and the removal. If its configuration is changed by hand and the old bucket is never read, both are missing without a notice, as [the text](storage-sync-next/rebuilding-and-recovery.md#backups) says.

**Merged segments** (at `3057942f`). A [later program](storage-sync-next/compaction-and-snapshots.md#what-the-format-keeps-open) writes segments that hold the changes of several others, also in another order, and puts objects under `merged/`. It deletes some or all of the others, now or later, also between two requests of a device. The rows start at the seeds 81000 to 86000.

| Faults beside that | Runs | Runs that fail |
|---|---|---|
| Other devices act between two requests | 200 | 0 |
| Failed requests, crashes, other devices between two requests, copies | 300 | 0 |
| The same, and databases that go back | 300 | 0 |
| The bucket loses segments, statuses and the directory, with repairs, failed requests and crashes | 200 | 0 |
| Repairs at any time and rebuilds, with failed requests, crashes and copies | 200 | 0 |
| Retirements, rejoins and pauses, with failed requests and crashes | 200 | 0 |

No device reports a loss or asks for an update because of them. If a merged segment lacks one of the changes, devices report it, in 41 of 60 runs. In the others every edit was still there. If the engine doesn't know the directory `merged/`, it asks for an update. A mistake that isn't found: an engine that doesn't list a log again at once when a listed segment is gone. The next cycles read the merged one.

**Again at `00703aaf` and `9fc36a59`,** with new seeds from 901000 and 1001000: 5,600 and 1,852 runs in 29 rows, with the faults of the tables above, [marks of recoveries](#pausing-and-recoveries), clocks that are off and files that are away for a while. The engine fails none. Six runs at `00703aaf` were reported because of two mistakes in the checks. A refusal of one copy ended the wait of another with the same device id, and a graph that went back to before it was added counted as one that had sent nothing. With both corrected, the six pass, and all runs at `9fc36a59` do.

**Limits.** Cycles of two devices interleave at requests, one inside the other. One segment is fetched and one file uploaded at a time. Nothing here makes a power failure undo a transaction. There are no labels or changes from a newer program.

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

## The formats before the freeze

The owner froze the format as version 1 on 2026-12-26. These checks were for the gate [before the freeze](storage-sync-next/implementation-plan.md#gates). A fault that is found in the format from now on is the owner's to decide.

- **The text is enough.** For the format before that change, an agent wrote the formats in Python from the specification alone, without seeing code, vectors or generators. Its code agrees with all the [shared vectors](storage-sync-vectors/README.md) of changes, ids, segments, statuses, the directory, envelopes, names, key codes, clocks and label texts in 1,006 of 1,009 comparisons. The other three are objects of another graph, for which it wasn't given the graph id to compare with.
- **The present format.** An agent of another provider wrote the formats again from the text at the change to program versions and zones. Its code, unchanged, agreed with all the vectors at `70057552` that concern what it implements. Then the list of held segments was taken [out of the format](storage-sync-next/object-storage.md#segments), and out of that code too, by hand. The code, `GraphKit` and `ge` agree with the vectors at `6b7f9cf2`. Of 125 mistakes planted in a corrected copy, 120 are noticed. The other five can't show in a vector file or need a writer's test.
- **The vectors catch mistakes.** Before that change, another agent broke 69 rules of decoding, ids, names and the key code one at a time, and the vectors caught each. They miss a key code reader that knows fewer kinds of white space or accepts other dashes, and one case of the clock: a received time beyond the drift limit but below the own clock.
- **Long files.** The longest envelope that a test compares has 5 chunks. A file of 312 chunks, sealed by `GraphKit` at `123168b6`, has the same bytes as the Python code's. The vector `blob-many-chunks` has 17 MB, in more than 255 chunks.

- **Merging.** `merge.json` holds 47 small sets of changes, with results that were also written by hand, and four random ones of 30 changes. The Swift store at `f18d4f1d` and `ge` give the same edges, node tags, versions, tombstones and times for each, in three orders. The order in which they list versions wasn't compared. Of 13 mistakes that were put into the model one at a time, each makes the generator fail.
- **System nodes.** `system-nodes.json` is written from the chapter and not from `shared/system-nodes.json`, which both programs read. A new graph of either program has exactly its edges and texts.

No vector pins the limits of 4 GiB for a segment and 1 MiB for a status or the directory. A test of each reader's length check is enough for them.

Only `GraphKit` implements encryption, statuses, the directory and key codes. `ge` checks those vectors with code that exists only in its tests.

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

**A device that joins afterwards isn't covered.** Suppose a new phone has applied the old version, but not the replacement: it hasn't downloaded that change yet, or the change [waits for an upgrade](storage-sync-next/unknown-and-invalid-operations.md). The deleted blob's hash is then current on the phone, and the user can copy it to another node. The copy has no bytes anywhere. The engines confirm it with a replacement that waits (`test_collection_and_a_slow_clock`). There it waits for a slow clock, as changes did under an earlier rule. That cause is gone, and the other two follow from the text and weren't run.

## Checking both stores

[compare.py](../verification/stores/compare.py) holds the two stores of this design, Swift's `GraphLogStore` and the one in `ge`, to a small Python model. [The model](../verification/graph_log.py) was written from the spec alone, and agrees with every change and id of the [shared vectors](storage-sync-vectors/README.md). Four kinds of random runs found no difference between either program and the model (`ge` at `e3091fa5`, GraphKit at `d30d5ec4`). Shorter runs of all four at `f18d4f1d`, whose graphs begin with `system-edges`, found none either (100,000 changes, and 1,000, 100 and 3 runs). At all these versions, a change whose time was more than a minute ahead still waited. [None waits](storage-sync-next/identifiers-and-clocks.md#the-hybrid-logical-clock) by the present rule. With both programs at `55c7c9b0`, which follow it, 500,000 changes and 2,300, 340 and 3 runs of the four kinds found no difference. Nor did 100,000 changes and 1,000, 60 and 3 runs at `6b7f9cf2`, where no segment lists others any more, but some hold the changes of several others. The numbers below are those of the earlier runs:

- **Reading changes.** Of 600,000 random changes (500,000 of them with `ge` at `8a23b6eb`), many of them damaged, both programs accept, hold back, reject and skip the same ones as the model, and give each the same id.
- **Receiving and writing.** In 5,000 runs, a Swift graph gets 88,780 changes from up to three other devices, in any order, in segments that may repeat or list others. 51,914 of them are repeats. It makes 19,080 changes of its own in between, and `ge` makes 1,936 in the same database. After every step, its tables, the rows of its changes and segments, its clock and its last own change are those of the model. Each of its own changes has the actions that [Merge semantics](storage-sync-next/merge-semantics.md) asks for. At the end of each run, `ge`'s code applies the log to empty tables in the order of the ids, with the same result.
- **Using each other's changes.** In 700 runs, two devices edit one graph, each through both `ge` and the Swift store, and exchange their 5,066 changes in any order. After every edit, the tables are what the model gets from the log, and each change names the one before it. A command that `ge` refuses writes nothing, except system nodes that the graph still lacks. In the end both devices have the same tables, `ge` lists the same edges on both, and a Swift rebuild changes nothing.
- **Commands over many edges.** In 12 runs, `cp *` copies 96,100 edges on one device, and `mv *`, `rmnf` or `mg` changes the same edges on another. Each command writes one change that is larger than the item cap. The devices exchange them and are compared as before.

How often the special cases came up in the 5,000 runs:

| Case | Times |
|---|---|
| A valid change arrives after a removal of its facts | 2,521 |
| An invalid change does | 110 |
| A change that needs a newer program does | 67 |
| A change still waits for the clock at the end of a run | 7,470 |
| A change that waited for an upgrade is looked at again | 2,107 |
| A change has the clock of another | 6,327 |
| A received change is larger than the item cap | 154 |
| An own change is | 119 |
| The tables are rebuilt from the log | 4,933 |

**Graphs from before `system-edges`.** In 100 runs, two devices share a graph that programs of `91a8de45` made. New programs, `ge` or the Swift store, then open it on both before they exchange changes, or one device stays with the old program. Both end with the same tables, with one `system-edges` node, the six labels under it and the six old edges, and opening the graph again writes nothing.

As a control, 14 mistakes were put into the model one at a time, such as counting a label as touched, forgetting a removal that came before its add, or keeping the tombstones of an invalid change. Each made the comparison fail.

**Limits.** `ge` doesn't apply other devices' changes, so only the Swift store is tested on receiving. An upgrade is imitated by marking a change that waits for the clock as one that waits for a newer program. In half of the runs, the Swift store divides changes into rows from 200 bytes on instead of the item cap, so that many are stored in parts. The Swift edits go to the store directly, not through the app. The model checks what `ge`'s commands write only against the rules for every change, not that a command did what the user asked. There are no uploads, crashes, copies of a database or missing blobs.

## Importing node files

[verification/import](../verification/import/README.md) makes random graphs of node files, imports each with `ge`, and compares the result with a second implementation of the [import's rules](storage-sync-next/imports-types-and-migration.md#importing-node-files), written from the text without the importer's code. `ge` at `3c3bf452`:

- **Same result.** In 6,150 random graphs, both refuse the same ones (about two in five) and name the same causes. Of the others, every node, edge, data value and time is as the rules say, and the source is unchanged. The same holds for one graph of 50,240 nodes, which took 4 minutes beside other work.
- **Stopped at any moment.** In 336 imports that were interrupted, terminated, killed or lost the reader of their output, the target was either missing or complete, and the same command then worked or said `target-exists`. Only a kill that can't be caught left the hidden directory that the text describes.
- **A source that changes meanwhile** is refused with `source-changed`, and the files are named: data swapped by `ge`, written again, cut off, renamed or deleted, and node files added or deleted. An earlier import took such data over without a word, some of it under another node.
- **Two imports at once** to one target give one complete graph and one refusal.

As a control, differences are planted in every third graph and have to be noticed.

**Attempts to break it.** Two agents tried, one by running `829036f6` and one by reading and running `89686e31`: 500 more random graphs, a disk that fills up at any step, signals, exFAT, FAT32 and HFS+, a disk that is pulled out, links, pipes and files over 4 GiB. No node, edge or data value of an ordinary graph was lost without a word. What does go wrong needs unusual graphs: the type of a file whose names have separate accents (NFD), a tag that shares its name with `sequence-ids`, system nodes used as dates, and hand-made edges out of `mime-types` and `file-extensions`. Extended attributes of data files, such as Finder tags, aren't imported, and nothing says so. With 24,000 files over 1 KiB, an unoptimized build on a busy Mac hadn't finished after 10 minutes.

**Types.** The second implementation then got [the present rules for types](storage-sync-next/imports-types-and-migration.md#how-a-type-is-found), again from the text. `ge` at `411ff0f0` agrees with it in 4,300 random graphs and in one of 51,458 nodes. Many of them have types and extensions made by hand, also above types that have no node, texts of up to 200 kB whose end decides, fixed ids in use, ids that differ in capitals, system nodes used as dates, and days with two parents. About half are refused, each for the reasons that the rules give. Interruptions, changing sources and odd targets came out as before. At `c243eab6`, 700 more graphs agree. In one import of 7,238 real files (610 MB, at `dc62f196`), every type is as the rules say, and `check-types` lists none.

Of 13 mistakes planted in the rules at `776e91ee`, 11 were noticed. The other two matter only for a type without a node whose more general type the user made by hand, which the graphs had too rarely then. About 1,200 random commands (`tag`, `mv`, `cp` and `--dry-run`) that name a type in a path chose, made and refused types as the rules say.

**Correcting types.** About 2,100 random commands at `dc62f196` (`sd`, `swd`, `vi`, tags, `check-types` and the commands that it prints, also with files that aren't on the device) left the types that a model of [the rules](storage-sync-next/imports-types-and-migration.md#who-writes-types) gives. Two devices that changed the same 70 files at once, in four rounds, ended with the same types, and `check-types` listed the right files on both. After a conflict was solved, no type was changed, and a type that didn't fit was named.

**Large files.** At `c243eab6`, `:import`, `sd`, `swd` and `vi` take less than two seconds for photos of 8 to 20 MB and a film of 56 MB, and up to 4.3 seconds for 13 MB of text that isn't UTF-8. Characters that lie across a border of the 4 KiB pieces in which a text is read don't change its type (108 files).

**Limits.** Files that iCloud Drive hasn't downloaded, power loss, and changes that keep a file's name, size, date and inode weren't tried, and no real graph was imported. The scripts for correcting types aren't in the repository.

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
| 1 | The sync service and `ge sync` keep the rules as separate processes | Repeat the [runs](#the-sync-service-as-separate-processes) with real object storage. |
| 3 | Merging segments loses nothing | Only when a later version [merges](storage-sync-next/compaction-and-snapshots.md): run it with losses between listing again and deleting. |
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

[The suite](../verification/check.sh) checks the docs, runs each standalone Lean file with warnings treated as errors, runs the Python checks for the [change sets](../verification/test_change_sets.py) and [their merging](../verification/test_set_merging.py), the [first sync](../verification/test_first_sync.py), the [first step of a repair](../verification/test_repair.py), [retiring and rejoining](../verification/test_retiring.py), [requests that end with their command](../verification/test_requests.py), [the place of a graph](../verification/test_places.py), [pausing and recoveries](../verification/test_recovery_marks.py), [changes and their files](../verification/test_files_of_changes.py), [pairs of commands](../verification/test_commands.py), and the [older engine runs](../verification/test_protocol.py), those [with blobs](../verification/test_blobs.py) included, then runs TLC. Each Lean file gets one thread, 640 MB and 30 seconds. Each TLC configuration gets one worker, a 256 MB Java heap and 60 seconds. Deadlock checking is off because a finished protocol can have no work left. Where progress matters, the model specifies it separately.

[The TLC runner](../verification/tla/check.sh) reports passed checks and reproduced violations separately. For each expected violation, it checks the exit code and either the invariant's name or the single configured temporal property. A successful suite **can reproduce a defect**. Positive controls must complete without a violation. Unexpected results print the log. Missing case registrations and filters that select nothing are errors.

```sh
# Docs and proofs only
bash verification/check.sh --lean-only

# One model, or the full trace for just one configuration
MODEL=RestoredHead bash verification/tla/check.sh
CASE=head-split TRACE=1 bash verification/tla/check.sh
```

The [checks of both stores](#checking-both-stores) and [of the import](#importing-node-files) aren't part of the suite, since they need a Mac and built programs. `compare.py` and the README of `verification/import` list the commands.

```sh
(cd cli && stack build)
python3 verification/stores/compare.py build
python3 verification/stores/compare.py verdicts 500000
python3 verification/stores/compare.py receive 5000
python3 verification/stores/compare.py together 700
python3 verification/stores/compare.py large 12
```

To repeat the prototype checks, check out `809106c0` in a workspace of its own, on a Mac with the repository's Swift and Stack toolchains. The Haskell test is under `takeNewIdentity`. The Swift checks include 24 seeds in `ConvergenceTests`. Expect two known issues in `TagReplayTests` at `ca6e007c`, in `fixedRemovalBeforeRenumberedAdd` and the `true` case of `originalAddAfterRenumbering`. Each accepts only the specific discrepancy that this design no longer has: a removal that arrives before an edit gets its second id. In `GraphSyncTests` expect one known issue in the `true` case of listingAcrossACompaction.

```sh
(cd cli && stack test --ta '-p SyncSpec')
(cd Nodal/GraphKit && swift test --filter GraphStoreTests)
(cd Nodal/GraphKit && swift test --filter GraphSyncTests)
```
