# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

## Before the format is frozen

A wrong answer here needs a new format version. Some of these need only a yes, and some are sync rules that go with a format question, such as what a rotated-out device does, which goes with rotation.

### rotation-confirmation

- **Question:** Should key records that list older keys, supersession records, rotation that only goes forward, and one iCloud Keychain item per key be part of version 1 as described? If two rotations leave two eligible keys, every device that gets both takes the larger key id. The owner asked to understand rotation better before the format is frozen.
- **The text assumes:** yes, all of it.
- **Details:** [encryption, Keys in the bucket](../storage-sync-drafts/encryption-v2.md#keys-in-the-bucket-new-section-after-encryption), [rotation explainer](../storage-sync-drafts/encryption-rotation-explainer.md#how-replacing-a-graphs-key-works) (with the corrections in encryption-v2, Part 10)

### name-key-check

- **New:** Suggest 1, with rotation, since readers must agree on which key records are valid
- **Question:** What should a reader check about name keys when a key record lists older keys with different name keys? This happens if a lost key is found after a restore under a new key, or if two restores each start a name key. The next rotation then makes a record that the current check calls junk, and no device can use its key.
- **The text assumes:** the check as drafted, with this problem stated. There is no recommendation.
- **Details:** [encryption, Key records](../storage-sync-drafts/encryption-v2.md#keys-in-the-bucket-new-section-after-encryption) and [Part 9, item 3](../storage-sync-drafts/encryption-v2.md#part-9-problems-found-in-the-specification-and-other-drafts-not-spec-text)

### undecodable-operations

- **New:** Narrowed to unknown operations. Consider with [known invalid operations](#merging-invalid-operations) and [comparison across versions](#cross-version-comparison) before the format freeze.
- **Question:** May a compactor merge a block containing an operation whose identity it can read but whose fields, kinds or version it doesn't fully know?
- **The text assumes:** Yes, tentatively. The [reason for allowing this](../storage-sync-decisions.md#blobs-and-evolution-batch-6) assumes verbatim copying. That works for a single form. With different forms a compactor may have to [combine them](../storage-sync-verification.md#combining-operation-forms), even if it never initiates a trim.
- **Alternative:** Skip blocks containing unknown operations. They wait for a compactor that understands them. This can be relaxed later without a format change. The rule for comparing forms would still matter outside compaction.
- **Details:** [Building a block](compaction-and-snapshots.md#building-a-block), [what an old reader can change](#meaning-across-forms).

### merging-invalid-operations

- **New:** Split from [undecodable operations](#undecodable-operations). The reader knows every field in this case.
- **Question:** May a compactor merge blocks containing operations it knows are invalid?
- **The text assumes:** Yes, as in [the compaction proposal, question 7](../storage-sync-drafts/compaction-v2.md#7-compacting-operations-a-device-cannot-decode-and-what-comparisons-may-assume-of-future-versions-old-question-9-decision-66-is-tentative). The [owner's tentative answer](../storage-sync-decisions.md#blobs-and-evolution-batch-6) mentions only operations the device cannot decode. A [known invalid operation](unknown-and-invalid-operations.md#invalid-operations) has an identity and applies as empty. A compactor would keep it in the history and never initiate a trim of it.
- **Alternative:** Skip such blocks. This can be relaxed later without a format change. Unlike an unknown field, a known error won't be fixed by upgrading. One invalid operation could keep every block containing it unmerged indefinitely.
- **Details:** [Building a block](compaction-and-snapshots.md#building-a-block), [comparison when the actions can't be read](operations.md#forms-of-an-operation).

### cross-version-comparison

- **New:** Suggest 1. A version-1 reader can continue comparing future operations after a new format ships.
- **Question:** Should the comparison of two encodings of an unknown format version read the action fields it uses today?
- **The text assumes:** Yes, which fixes the action array at operation key 5, action kinds at key 0, and kind 5's hash, size and inline content at keys 2, 3 and 4. Readers need all three to tell whether the content can be left out of a comparison.
- **Alternative:** Compare only the bytes of unknown versions. A difference could mean two legitimate forms of the same operation, so an old reader would need to leave the case unresolved until upgrade. This affects copy detection, restores and backfill even if compaction skips unknown operations.
- **Details:** [Every use of the comparison](operations.md#forms-of-an-operation), [what waits until upgrade](unknown-and-invalid-operations.md#unknown-operations-wait), [what structural agreement alone misses](#meaning-across-forms).

### meaning-across-forms

- **New:** Suggest 1. Once older programs can combine representations, an upgrade cannot tell which inputs they saw.
- **Question:** Should we restrict new fields so that omitting consistent inline content can never change validity or logical effects?
- **The text assumes:** The [decision on new fields](../storage-sync-decisions.md#blobs-and-evolution-batch-6) leaves their meaning unrestricted because old readers defer unknown operations. But [keeping the most reduced form](../storage-sync-decisions.md#labels-as-nodes) can change the bytes before the upgrade. Suppose a new field requires at least one of two actions to carry inline bytes. Two valid inputs omit opposite values. Their combined form has neither and fails that test.
- **Recommendation:** Narrow the decision on new fields by requiring the same validity and logical effects across forms. Check every new field against [the single-action test](../storage-sync-verification.md#combining-operation-forms). This excludes the hypothetical rule. A convention for what a writer sends can still depend on size.
- **Alternative:** Narrow the owner's decision on keeping the most reduced form to operations the reader fully understands. Leave different forms of unknown operations unresolved until upgrade, including within version 1. An old program could no longer reliably propagate a later trim. A program that knows the new field would also need to know whether the two forms still count as one operation.
- **Details:** [Lean proof, example and limits](../storage-sync-verification.md#combining-operation-forms), [changing the format](unknown-and-invalid-operations.md#changing-the-format-later), [forms of an operation](operations.md#forms-of-an-operation).

### directory-contents

- **Question:** What is the plaintext format of the directory object (`devices/v1/directory`), and how does a later version extend it?
- **The text assumes:** It lists device ids and should name the graph id. Its encoding is left open. There is no recommendation beyond naming the graph id.
- **Details:** [encryption, Part 9, item 19](../storage-sync-drafts/encryption-v2.md#part-9-problems-found-in-the-specification-and-other-drafts-not-spec-text)

### directory-retirements

- **Question:** Does the directory mark retired ids? If so, is that written before or after the retired status?
- **The text assumes:** A retirement writes the directory. What it changes there, and the order of the two writes, are left open. There is no recommendation.
- **Details:** [encryption, Part 9, item 19](../storage-sync-drafts/encryption-v2.md#part-9-problems-found-in-the-specification-and-other-drafts-not-spec-text)

### directory-id-removal

- **Question:** Are ids ever removed from the directory?
- **The text assumes:** It lists every device id that ever announced, retired ones included. Whether ids can be removed is left open. There is no recommendation.
- **Details:** [encryption, Part 9, item 19](../storage-sync-drafts/encryption-v2.md#part-9-problems-found-in-the-specification-and-other-drafts-not-spec-text)

### head-across-object-formats

- **New:** Suggest 1, since it decides what a version-1 head promises
- **Question:** When a later program needs a new object format, for example `ops/v2/` for a larger item cap, where does it announce the operations that only that format can hold? The rule that every seq through an announced head is in some segment under `ops/v1/<D>/` is permanent. A device whose operation 100 fits only in `ops/v2/` breaks it if it raises its status's head to 100, and version-1 readers then report changes missing from the remote instead of an upgrade.
- **The text assumes:** nothing. One option is that a status's head counts only `ops/v1/`, and a later format announces its operations in a field or object that version-1 readers ignore; the status format would then need to allow that field now. Another is that a version-1 reader that finds a newer format directory reports a gap as an upgrade, not as a loss.
- **Details:** this specification, Object storage: Segments and Compaction and snapshots: History is complete; raised by an Astra review, not checked against the drafts.

### concurrent-restore-key-cycle

- **New:** Suggest 1, with `rotation-confirmation`
- **Question:** Should every maker of a new key fix both its older and lost keys before exposing its new key to any other device, then preserve both lists for retry?
- **The text assumes:** The current-key rule relies on there being no cycle. Reading the lists at publication can include the pending item itself, or two restores can list each other as older. Fixing only the older keys still allows a cycle. B receives A's new item and lists A as older. B publishes first. A cannot open B's record and lists B as lost. Even after all items arrive, neither key is current. Reconstructing the lists after a crash has the same problem. Fixing them only for restores still allows a rotation and a restore to replace each other.
- **Recommendation:** Fix both lists and retain the sealed record with the pending id. This needs durable local storage and can miss a concurrent key. Breaking cycles at read time instead needs a common rule for supersession and transitive replacement. Even without cycles, [key-based deletion](#stable-segment-rank) has a separate problem.
- **Details:** [Interleavings and proof](../storage-sync-verification.md#concurrent-rotations-and-restores), [starting a key](encryption.md#starting-to-use-a-key), [key records](encryption.md#key-records). Astra review, round 1, finding 7, independently checked in round 3.

### concurrent-first-keys

- **New:** Suggest 1, with `add-existing-graph`
- **Question:** Two databases with the same graph id (copies of a local graph) that both switch to synced into one empty prefix both see no key records, and both write a first key. Each conditional create succeeds, since key ids differ, so the graph has two chains with different name keys. Should the first key be elected at one fixed name with a conditional create, so that the loser adopts the winner's key or stops before uploading?
- **The text assumes:** that an engine must not write a second first key if records exist, which a race doesn't catch.
- **Details:** Astra review, round 1, finding 23. Its premise was confirmed by a second review (Astra, round 3) against the specification, the decision log and the drafts, not against code or a model.

### first-name-key-recovery

- **New:** Suggest 2 (no format version change needed; field 3 already carries any 32-byte name key and field 4 lists unrecorded keys)
- **Question:** When a restore starts a new key because records were lost, but the graph never rotated and the restorer holds its first key, should it derive the first key's name key again and find the old blobs, instead of counting them as held by no device? The first name key is derived from the first key and the graph id, so it can be recovered without its record. A key item doesn't say whether it is the first key, so the restore would derive a name key from each held key and try each.
- **The text assumes:** that blobs under the old names are not found again.
- **Details:** Astra review, round 1, finding 19. Its premise was confirmed by a second review (Astra, round 3) against the specification, the decision log and the drafts, not against code or a model.

### snapshot-shape-classification

- **New:** Suggest 1, since envelope kinds 7 and 8 are permanent
- **Question:** Should the shape of a snapshot (a manifest and parts of at most 4 MiB) stay an agent's choice? Agents may choose only what changes without a new format version, and changing this shape takes a new snapshot format (`snapshots/v2/`), though old readers would replay the log instead of failing. Two of the choice's reasons against one object no longer hold: a reader already fetches large objects with ranged requests into a cache file and decodes them through a window, so one object needs neither much memory on iOS nor a decoder of its own, and an interrupted download resumes. Parts still let a load use short transactions and a retried upload reuse what it uploaded.
- **The text assumes:** the agent's choice `snapshot-shape`.
- **Details:** Neon review, round 1, finding 16. Its premise was confirmed by a second review (Astra, round 3) against the specification, the decision log and the drafts, not against code or a model.

## Before real data syncs

No format change, but devices could disagree, or data could be lost. Some of these need only a yes before such operations enter real history.

### deleted-node-times

- **Question:** Are creation and modification times kept for every node that any applied operation touched, or dropped when a node no longer exists? If they are dropped, devices can show different times for a node that reappears.
- **The text assumes:** they are kept for every touched node.
- **Details:** [compaction question 2](../storage-sync-drafts/compaction-v2.md#2-node-times-for-nodes-that-no-longer-exist-new-from-t2-and-the-snapshot)

### deletion-leaves-a-mark

- **Question:** Does deleting a node always write a deletion version of its data, even when the node has no data? Otherwise, an edit made concurrently on another device can leave the node alive but unreachable, with no conflict shown. Nodes that survive a deletion would then be found by a query, and no notice would be stored.
- **The text assumes:** yes, always, even when the only current versions are deletions. The last part was worked out from the case in the review: if the second deletion wrote nothing, a concurrent edit would replace the old deletion and no conflict would show. The text keeps the stored notice, which is decided, and marks where the query would replace it. The recommended query lists every node that exists, has a deletion among its current versions, and has no live edge leading to it, and nothing is stored or dismissed.
- **Details:** [review question 8](../storage-sync-drafts/review-findings-questions.md#8-finding-nodes-that-survived-a-deletion)

### label-touched-by-add

- **New:** Suggested
- **Question:** Does adding an edge with a label change the label node's modification time? The decision says that removing an edge counts for both endpoints and not for its label, and otherwise that every action touching a node counts. It doesn't say whether an add-edge touches its label. All devices must use the same rule.
- **The text assumes:** it doesn't, so adding and removing an edge touch the same two nodes.
- **Details:** [decision log, entry T2, under Clocks and times](../storage-sync-decisions.md#clocks-and-times-batch-4-and-the-date-tree-redesign)

### creation-time-without-add-node

- **New:** Suggested
- **Question:** What creation time does a node have when no add-node action ever named it, for example when only an edge names it? Is it unknown, or does it come from the first operation that named the node? Correct writers add each new node, so this arises only with a faulty writer, for an id that only labels edges, or until a missing operation arrives.
- **The text assumes:** nothing. It says that the rule isn't settled. All devices must use the same rule. The compaction draft mentions both answers in passing, in the example of its question 2.
- **Details:** [compaction question 2](../storage-sync-drafts/compaction-v2.md#2-node-times-for-nodes-that-no-longer-exist-new-from-t2-and-the-snapshot), [decision log, Clocks and times](../storage-sync-decisions.md#clocks-and-times-batch-4-and-the-date-tree-redesign)

### check-change-when-written

- **Question:** Does a writer decode and validate each change before committing it, or is a change checked only before it is uploaded? What does the engine do if its own check still fails? It is asked before real data syncs because otherwise a local graph can build months of changes on an invalid operation, and then be unable to sync.
- **The text assumes:** Writers validate at commit and roll back on failure. The engine also checks before uploading, and stops uploads if that fails.
- **Details:** [groups question 10](../storage-sync-drafts/groups-v2.md#10-validating-own-changes-when-they-are-written-new-refined-2026-11-14-was-part-8-item-9)

### restore-needs-complete-log

- **Question:** Does a restore need a complete log or an export? A restore from part of a log writes heads that are too low.
- **The text assumes:** It needs a complete log or `--from`. Otherwise it refuses.
- **Details:** [operation log question 3](../storage-sync-drafts/oplog-v2.md#3-what-a-restore-needs-and-how-it-runs), part A

### writes-during-restore

- **Question:** Can clients write while a restore runs, or does the restore hold writes until its upload ends?
- **The text assumes:** Clients may go on writing, and an interrupted upload resumes from `history_upload`.
- **Details:** [operation log question 3](../storage-sync-drafts/oplog-v2.md#3-what-a-restore-needs-and-how-it-runs), part B

### recovery-pause-flag

- **Question:** Do a recovery and the user's pause share one flag, cleared by `ge sync resume`?
- **The text assumes:** There is one `paused` flag, and `resume` clears it, also when a recovery that didn't finish left it set. A recovery refuses on a paused graph.
- **Details:** [operation log question 3](../storage-sync-drafts/oplog-v2.md#3-what-a-restore-needs-and-how-it-runs), part C

### missing-blob-uploads

- **Question:** Does every engine repair blobs that the remote lacks? What starts that on devices other than the one that ran the restore, and which references count? An iPhone that holds the only copy finds nothing wrong with its own operations, and has no `ge`, so none of the local triggers starts the repair there. The draft's option (c), a request that a restore writes into each device's status, would reach it, at the cost of a status element and a cross-device request.
- **The text assumes:** A restore, `remote repaired` or `ge sync repair-blobs` starts a repair on the device where it runs. The trigger on other devices is missing. Uploads of history also upload their blobs first, so restores keep this rule although the question says their separate blob step could go.
- **Details:** [operation log question 4](../storage-sync-drafts/oplog-v2.md#4-uploading-blobs-the-remote-lacks-during-restores-only-or-as-a-standing-duty)

### partial-exports

- **Question:** May a device with an incomplete log export it?
- **The text assumes:** A device with an incomplete log refuses without `--partial`.
- **Details:** [operation log question 5](../storage-sync-drafts/oplog-v2.md#5-exports-of-an-incomplete-log-and-what-an-export-holds-besides-segments)

### export-device-records

- **Question:** Does an export hold only segment files, or also each device's name and retirement as the exporting database knew them? It is asked before real data syncs because it sets the layout of exports, which are kept as backups.
- **The text assumes:** Exports hold segment files only.
- **Details:** [operation log question 5](../storage-sync-drafts/oplog-v2.md#5-exports-of-an-incomplete-log-and-what-an-export-holds-besides-segments)

### export-unknown-ids

- **Question:** What does a restore from an export write for an id that only the export knows?
- **The text assumes:** A retired status, at the last seq that the database and the export hold for that id without a gap, the rule for every other head a restore writes. (The draft's "last seq uploaded" would announce across a gap in a partial export: an export holding seqs 1 to 4 and 9 to 10 would give head 10, and every reader would wait at 5 for good.) The recommendation's claim that a live device retired this way can rejoin without losing anything isn't always true (see `retired-head-mismatch`).
- **Details:** [operation log question 5](../storage-sync-drafts/oplog-v2.md#5-exports-of-an-incomplete-log-and-what-an-export-holds-besides-segments)

### add-existing-graph

- **Question:** What does `ge sync add` do when the remote already holds a graph with this id? In particular, what can the original do if its copy synced first, since neither adding nor merging works then?
- **The text assumes:** nothing
- **Details:** [operation log question 10](../storage-sync-drafts/oplog-v2.md#10-switching-to-synced-when-the-remote-already-holds-a-graph-of-that-id)

### full-log-off-deletes

- **New:** It is in group 4 as part of operation log question 1; suggest 2, since it can lose data
- **Question:** When a device stops keeping the full log, does it delete the history it holds, or does deleting take a separate command? If the remote has lost some of it unnoticed, this may be the only copy.
- **The text assumes:** it deletes the history after a confirmation, as recommended.
- **Details:** [operation log question 1](../storage-sync-drafts/oplog-v2.md#1-the-full-log-setting-its-name-its-controls-and-turning-it-off)

### durable-before-handing-on

- **Question:** Must an export make a local graph's operations durable? A power loss could otherwise roll them back and lead to other operations under the same seqs. The recommended durable commit before reading doesn't cover changes that another process writes between that commit and the start of the read transaction. A commit that changes no row may flush nothing (not tested).
- **The text assumes:** Every operation the export reads is durable before the first file is written. The exact method is missing. Copies of a directory still have no barrier.
- **Details:** [review question 13](../storage-sync-drafts/review-findings-questions.md#13-operations-handed-on-before-they-are-durable)

### export-into-new-directory

- **New:** It is in group 4 as half of operation log question 7; suggest 2
- **Question:** Does `ge sync restore <new dir> --from <export>` make a local graph? If so, how does it handle gaps, operations ahead of the clock or waiting for an upgrade, and devices that are alive and had announced more than the export holds? A local graph has no engine to retry deferred changes. Syncing it can leave out operations and publish heads that are too low, so this failed the conditions for an agent choice.
- **The text assumes:** It makes a local graph with a new device id, replays the export, and can be synced with `ge sync add`. The rules for the cases above are missing.
- **Details:** [operation log question 7](../storage-sync-drafts/oplog-v2.md#7-graphs-without-a-remote-rebuilding-and-restoring-a-local-graph)

### merge-leaves-old-remote

- **New:** Operation log question 9, listed in group 4; suggest 2
- **Question:** Before a synced source merges, does it upload its pending changes to its old remote, retire there, or do neither? The recommendation retires its id there and keeps using the id in the target. That breaks the decided rule that a device that has read its own status as retired never writes a live status under that id again. Doing nothing leaves its unannounced changes out of the old graph, so this failed the conditions for an agent choice.
- **The text assumes:** nothing
- **Details:** [operation log question 9](../storage-sync-drafts/oplog-v2.md#9-what-a-merge-does-to-the-remote-the-graph-leaves)

### merge-retired-source

- **New:** Suggest 2, with merge-leaves-old-remote
- **Question:** What does `join --merge` do if the source's own device id is already retired in its old remote? The merge writes a live status under that id in the target, but a device that has read its own status as retired never does that. The merge could refuse until the device rejoins, or take a new identity first.
- **The text assumes:** nothing
- **Details:** [operation log, merging graphs](../storage-sync-drafts/oplog-v2.md#111-merging-graphs-new-subsection-after-restoring-a-remote-replaces---merge-in-sync-configuration), [decision log, Devices and discovery](../storage-sync-decisions.md#devices-and-discovery-batch-5)

### snapshot-deferred-history

- **New:** Suggest 2
- **Question:** Should a device keeping the full log preserve covered deferred operations as history when finishing a snapshot load?
- **The text assumes:** It discards them. The snapshot retains their effect but backfill cannot recover their bytes if the remote lost them. Moving them into `op` without applying them would preserve the bytes. This would need to include chunk rows in the same transaction and handle any existing row at the same seq. If copies diverged, coverage alone cannot establish which bytes the snapshot represents.
- **Details:** [Model, counterexample and bounds](../storage-sync-verification.md#snapshot-recovery), [starting from a snapshot](compaction-and-snapshots.md#starting-from-a-snapshot), [divergence over a lost range](#divergence-over-lost-range).

### rebuild-retained-operations

- **New:** Suggest 2
- **Question:** When a snapshot or remote rebuild finds a missing operation of another device at or below its head, does it apply the retained `op` row for that seq?
- **The text assumes:** The reader keeps the row. Only the fallback for its own operations is explicit. Without fallback for other devices, a subsequent local replay can restore facts the remote rebuild omitted. Using retained rows preserves the prefix when identities are stable, but cannot detect a different history over a lost range.
- **Details:** [Rebuilding twice](../storage-sync-verification.md#rebuilding-twice), [divergence over a lost range](#divergence-over-lost-range).

### replay-past-gap

- **New:** Suggest 2
- **Question:** When a full log holds rows of another writer beyond the applied vector, where does an offline rebuild stop for that writer?
- **The text assumes:** Replaying every row in order is possible only where the next-seq rule and head limit allow it. With head 4 and only rows 2–4 left after a remote rebuild through a gap, no first step can apply 2. Stopping at the first gap through the head would keep those rows for recovery. Replaying through the pre-rebuild vector instead would distinguish reconstruction from new catch-up. It needs a trustworthy vector and a durable copy of the limit, since a restart finds the vector empty or only partly rebuilt.
- **Details:** [Rebuilding twice](../storage-sync-verification.md#rebuilding-twice), [replay limits and restart](../storage-sync-verification.md#which-prefix-can-an-offline-reader-rebuild), [applying a change](writing-and-applying-changes.md#applying-a-change).

### replay-unknown

- **New:** Suggest 2
- **Question:** Should an offline rebuild refuse before clearing the tables if a row it must replay requires an upgrade?
- **The text assumes:** A complete log suffices. A full-log Mac can load a snapshot through 4 and backfill all four operations even when only the builder knows a field on operation 1. The snapshot can hold its entire effect. Replaying the bytes on the Mac then waits at 1. Finishing without that writer's changes hides visible facts until an upgrade and catch-up or replay. Waiting in maintenance blocks writes. A preflight costs another pass but keeps the tables usable until an upgrade. A downgrade after an interruption can still require a compatible engine to finish.
- **Details:** [ReplayBoundary, including interrupted replay](../storage-sync-verification.md#which-prefix-can-an-offline-reader-rebuild), [snapshot example](compaction-and-snapshots.md#starting-from-a-snapshot), [classification](unknown-and-invalid-operations.md#how-a-reader-classifies-an-operation).

### replay-rolled-back-head

- **New:** Suggest 1 if reconstruction may exceed the head, otherwise 2
- **Question:** Should offline replay refuse if the applied vector for another device exceeds its last readable head?
- **The text assumes:** A reader never applies above the head and never lowers its vector on seeing an older status. After a backup puts back head 2, a Mac can still have 4 applied. Replaying through 2 loses two visible changes. Refusing before clearing preserves them but the Mac cannot repair its tables offline until the head is restored. Replaying through 4 would qualify the permanent head limit by exempting reconstruction. That would need the owner's answer before the format freeze. Refusing needs no change to that rule.
- **Details:** [Status rule](devices-and-the-directory.md#the-status-object), [the two replay targets](../storage-sync-verification.md#which-prefix-can-an-offline-reader-rebuild), [rebuilding](rebuilding-and-recovery.md#rebuilding).

### replay-waiting-row

- **New:** Suggest 2
- **Question:** Where should a full-log reader keep a row already in `op` that must now wait in `deferred`?
- **The text assumes:** The remote's operation replaces the old row on a difference during `--from-remote`. If it is 61 seconds ahead, it must wait one second. Both tables could hold the bytes, provided local replay skips the waiting row and retry reconciles both copies and their chunks. Moving it to `deferred` alone simplifies replay but leaves a log export without those bytes. Keeping it only in `op` misses the ordinary retry. A row can also wait for an upgrade or behind a gap.
- **Details:** [The two rebuilds and retry](../storage-sync-verification.md#a-replacement-waiting-for-the-clock), [applying a change](writing-and-applying-changes.md#the-steps), [keeping deferred history](#snapshot-deferred-history).

### rebuild-missing-own-operations

- **New:** Suggest 2
- **Question:** A rebuild from a snapshot or from the remote must apply the device's own announced operations before its unannounced ones. What does it do when one of them is in neither the remote nor `op`, for a device that doesn't keep the full log? Taking a new identity in the middle of the rebuild would renumber own operations that the tables don't hold yet, and set the old id's version vector entry above what was applied.
- **The text assumes:** nothing. A gap in its own operations stops every later own operation from being applied, the announced ones in the remote and those in `op` alike, so the unannounced ones can't be applied first. Options include taking a new identity that renumbers the rows still pending, sets the old id's version vector entry at the last seq actually applied, and replays them under the new id; or leaving the rebuild unfinished, with `maintenance` set and a notice, until a restore brings the operations back.
- **Details:** this specification only; raised by a Neon review of the rebuild's catch-up step.

### marker-renumbers-announced

- **New:** Suggest 2, since deleted facts come back and the duplicated operations stay in the history for good
- **Question:** A copy that the marker catches renumbers every own operation above its `uploaded_seq` when it opens, before it looks at the remote. Some of them may already be announced: by the original after the copy was made, or because the response to the original's status write was lost before `uploaded_seq` was recorded. Every reader then gets the same change under two ids, and a removal that another device made of the old tag doesn't reach the new one, so the fact comes back. Example: A commits seq 41, a backup is taken, A announces 41, the backup is restored on a new phone, which renumbers 41 as its own seq 1; an iPad that had removed the edge 41 added sees it again.
- **The text assumes:** renumbering at the marker check, with the safety condition "no other device has seen the old operations", which this case breaks. `copy-before-first-announcement` is the special case `uploaded_seq` = 0. No recommendation. A [checked execution](../storage-sync-verification.md#copy-marker-and-late-announcements) shows why waiting for a remote check or renumbering only absent operations is insufficient. The original can first upload after the copy has already published. [No timeout based only on absence](../storage-sync-verification.md#progress-when-the-original-stays-offline) can guarantee both a single tag and eventual fresh publication. Preserving the inherited IDs during an explicit recovery can make progress if both copies still agree on every shared seq. A file copy alone does not prove that.
- **Details:** found independently by an Astra review and the [upload and identity model](../storage-sync-drafts/upload-identity-model/model.py) (its output: [output.txt](../storage-sync-drafts/upload-identity-model/output.txt)).

### two-segments-one-seq

- **New:** Suggest 2
- **Question:** What does a reader do when two valid segments of one device hold different operations at one seq at or below the head? Two copies that the marker missed can each upload their seq, and the loser of the status write leaves its segment in the bucket. Readers apply whichever they list first. If the loser's sorts first, other devices apply the loser's operation, which the loser then renumbers and announces again, so it is applied twice, while only the winner itself holds the winner's, and the devices differ for good. The same-operation rule is said to cover "readers that meet two segments holding one seq", but nothing says which one a reader applies.
- **The text assumes:** nothing beyond the marker, which is the stated defence. Compaction refuses such a block and adds `copy diverged`. A [checked race](../storage-sync-verification.md#progress-when-the-original-stays-offline) shows that even a second writer that never announces can put conflicting bytes below an existing head. No recommendation.
- **Details:** the [upload and identity model](../storage-sync-drafts/upload-identity-model/model.py), violations `announced-conflict` and `reader-conflict` in its [output](../storage-sync-drafts/upload-identity-model/output.txt); also an Astra review. It also covers an own operation that differs from the remote at or below `uploaded_seq`, which no rule handles.

### copy-before-first-announcement

- **New:** Operation log question 13, listed in group 4; suggest 2
- **Question:** If a copy is detected after a graph switches to synced but before its first announcement, is its whole log renumbered, or is that log shared history? Suppose the original deletes an edge after the copy. The deletion kills the old id's tag, but the copy's renumbered tag stays live, so the edge comes back on every device. The duplicated operations can't be removed later. Under the alternative, the copy may publish a retired status for a live original. This failed the conditions for an agent choice.
- **The text assumes:** The ordinary rule, which renumbers everything above `uploaded_seq`, and its consequence that deletions can be undone.
- **Details:** [operation log question 13](../storage-sync-drafts/oplog-v2.md#13-a-copy-detected-before-a-switched-graphs-log-is-announced-new-refined-2026-11-14-from-groups-v2-part-8-item-14)

### renumbering-announced-operations

- **New:** Suggest 2
- **Question:** What happens if a merging device takes a new identity before its first announcement in the target? The merge resets `uploaded_seq` to 0, so the device also renumbers operations that its old remote announced. Example: an iPad deleted edge E, which the Mac added as `(mac, 10)`. The Mac applied that deletion and then merges. If it becomes a new id, E's add becomes `(new, 10)`. The Mac's tables have E's tag dead. Other devices apply `(new, 10)`, which the iPad's deletion doesn't name, so they show E. The same is true of replaces lists.
- **The text assumes:** The sources' rules, with this problem stated. How to avoid it is missing.
- **Details:** [operation log, merging graphs, step 2](../storage-sync-drafts/oplog-v2.md#111-merging-graphs-new-subsection-after-restoring-a-remote-replaces---merge-in-sync-configuration) and [groups, taking a new identity](../storage-sync-drafts/groups-v2.md#copies-of-a-database-taking-a-new-identity-amends-the-second-and-third-bullets)

### retired-head-mismatch

- **New:** Suggest 2
- **Question:** What does a retired device do before it rejoins if its retired head differs from `uploaded_seq`? Example 1: a status write raised the head to 600, its response was lost, and another device then retired it. Its `uploaded_seq` is still 500, so rejoining renumbers 501 to 600, which others may already have applied. Example 2: a restore from an old export retires the id at 500, but the device had announced through 600. Rejoining renumbers only operations above 600. Operations 501 to 600 reach nobody unless a complete log restores them.
- **The text assumes:** The old id uses `uploaded_seq` as the boundary, as in the sources, with both cases stated. The answer is missing.
- **Details:** [devices, rejoining](../storage-sync-drafts/devices.md#a-retired-device) and [operation log question 5](../storage-sync-drafts/oplog-v2.md#5-exports-of-an-incomplete-log-and-what-an-export-holds-besides-segments)

### invalid-own-operation-repair

- **New:** Suggest 2, since uploads stop until it is repaired
- **Question:** How is an own operation repaired that the engine finds invalid before uploading it? Replacing it under the same seq looks safe, because no other device has synced it. That premise fails for a local graph that was exported or copied as a file before it was switched to synced: the export or copy keeps the old bytes under the same `(device, seq)`, and a later restore or merge would meet two histories and refuse. Later own operations may also list the invalid one's tags, and the tables hold its effect.
- **The text assumes:** uploads stop and the error is recorded. There is no repair, and no recommendation. One option is to take a new identity for the operations from the invalid one on, renumbering them without it, as for a copy; another is to replace only operations that no export holds, which the database can't know.
- **Details:** this specification only; raised by an Astra review. Not checked against the drafts.

### resuming-history-upload

- **New:** Suggest 2
- **Question:** What must a device record to resume an upload of history after a crash? `history_upload` doesn't hold the union's last own seq at the local step. A switch to synced with shared history doesn't record that upload at all.
- **The text assumes:** `history_upload` only starts a restore or union again. What else is needed is missing.
- **Details:** [operation log, schema](../storage-sync-drafts/oplog-v2.md#15-schema-amendments) and [merging graphs](../storage-sync-drafts/oplog-v2.md#111-merging-graphs-new-subsection-after-restoring-a-remote-replaces---merge-in-sync-configuration)

### remote-change-bookkeeping

- **New:** Suggest 2
- **Question:** If a graph moves or merges into another remote, what happens to the state recorded for the old one? This includes `status_etag` and the heads and ETags in `device`. A head kept from the old remote may be above the new remote's, so the device could apply operations that aren't announced there. But a restore or union still needs the names and retirements in `device`.
- **The text assumes:** Only that a merge resets `uploaded_seq` and `uploaded_key`. Otherwise nothing.
- **Details:** [operation log, moving a graph](../storage-sync-drafts/oplog-v2.md#110-restoring-a-remote-replaces-re-seeding-a-lost-remote-the-join-of-a-re-seeded-remote-and-its-five-steps) and [merging](../storage-sync-drafts/oplog-v2.md#111-merging-graphs-new-subsection-after-restoring-a-remote-replaces---merge-in-sync-configuration) and [devices, local database](../storage-sync-drafts/devices.md#7-local-database-amendments-to-schema)

### lost-operations-trigger

- **New:** Suggest 2; needs only a yes
- **Question:** If a status write is refused and the head there equals `uploaded_seq`, does the engine first check for lost own operations? Decision D10 (owner, 2026-11-29) says it does when the head is at or below `uploaded_seq`. The decision on a device that no longer holds its lost operations leaves the exact trigger open and links here. If D10's wording is the answer, this entry closes.
- **The text assumes:** It also checks when they are equal, before writing its status, as D10 says. This only adds a check.
- **Details:** [decision log, the operation log](../storage-sync-decisions.md#the-operation-log-as-the-definitive-copy) and [who writes statuses](../storage-sync-decisions.md#devices-and-discovery-batch-5)

### unreadable-blob-in-history

- **New:** Suggest 2
- **Question:** In an upload of history, if a local blob file can't be read and the operation that needs it belongs to another device, does the segment wait, or go without the blob? The decision covers only the device's own data.
- **The text assumes:** Own operations wait with `upload blocked`. Nothing for other devices' operations.
- **Details:** [decision log, unreadable blobs](../storage-sync-decisions.md#blobs-and-evolution-batch-6) and [operation log, blobs](../storage-sync-drafts/oplog-v2.md#113-blobs-amendments)

### own-operations-after-downgrade

- **New:** Suggest 2
- **Question:** After a downgrade, what does an engine do with its own operations in `op` that have a format version, kind or key it doesn't know? Does it upload them or wait? A check that they are valid can't pass, but they aren't invalid either. The same question arises when it takes a new identity, because it can't find and rewrite all the references in them. The decided rule for a newer own segment takes a new identity, which a downgrade can also cause, so it leads straight to this case. The sources cover only that segment and received operations.
- **The text assumes:** nothing
- **Details:** [decision log, newer-format segments](../storage-sync-decisions.md#devices-and-discovery-batch-5) and [unknown operations](../storage-sync-decisions.md#blobs-and-evolution-batch-6) and [groups, invalid operations and unknown data](../storage-sync-drafts/groups-v2.md#invalid-operations-and-unknown-data-amendments)

### restore-under-new-key

- **Question:** When every copy of a graph's keys is lost and a restore starts a new key, should it keep the objects sealed with the lost keys, delete them, or require an empty remote?
- **The text assumes:** it keeps them, readers pass over them, and compaction leaves the blocks they overlap unmerged.
- **Details:** [encryption question 3](../storage-sync-drafts/encryption-v2.md#3-a-restore-under-a-new-key-the-objects-sealed-with-the-lost-keys-new)

### supersession-from-readable-keys

- **New:** Suggest 2, alongside `rotation-confirmation`. The writer changes which records it publishes. Readers already understand them.
- **Question:** Should a new key's supersession records be written from every older key the engine can read with, or only from held keys?
- **The text assumes:** Only held keys. Suppose a Mac has received K2 before K1 through Keychain, so it can read K1 through K2's record but does not hold K1. A phone has only K1 and missed K1's now-deleted supersession record. If the Mac rotates to K3 and only publishes a notice from K2, the phone can keep writing with K1.
- **Recommendation:** Publish from every readable key listed as older. One extra small write from K1 lets the phone learn of K3 even before another item reaches it. A phone that never checks again or loses this notice too can still miss the rotation.
- **Premise:** Delivery in this order is unverified. The macOS 27 SDK's `Security/SecItem.h`, lines 219–256 on `kSecAttrSynchronizable`, gives no ordering rule. If a device that holds K2 always holds K1 here, the two policies send the same notices.
- **Details:** [The two publication rules](../storage-sync-verification.md#which-device-can-use-a-key), [supersession records](encryption.md#supersession-records), [starting a key](encryption.md#starting-to-use-a-key). Neon review, round 1, finding 21.3, independently checked by Astra in round 3.

### newest-key-record-gone

- **Question:** What evidence of a replacement should survive locally when a key record or supersession record disappears?
- **The text assumes:** The engine remembers only the id of the key it last wrote with and stops if that record disappears. A phone can learn that K2 replaced K1 while its last write was still with K1. If the supersession record disappears before K2 arrives, the engine can select K1 again at its next key check, with or without a restart. That conflicts with the decision that a rotated-out device stops uploading. Stopping on every unrecorded item misses the same case and can block forever on an abandoned setup.
- **Recommendation:** Keep authenticated evidence of replacement across restarts, even before the first write using the new key. This needs durable state, including a rule for several concurrent replacements. It can't tell a device about a rotation it never observed.
- **Details:** [Checked executions and scope](../storage-sync-verification.md#losing-evidence-of-rotation), [finding the keys](encryption.md#finding-the-keys), [rotated-out devices](../storage-sync-decisions.md#encryption).

### resume-after-key-loss

- **New:** Suggest 2
- **Question:** When an engine stops because K2's record is missing, what evidence permits it to resume automatically with a new key?
- **The text assumes:** No rule yet. The proposed last-written check alone can leave a phone blocked even when a Mac restores with K3 and K3 explicitly replaces K2. The phone may now read with K2 but still lacks K2's record.
- **Recommendation:** Resume on a verified replacement of the missing key. Otherwise keep uploads stopped pending explicit recovery. A legitimate restore can miss K2 if the Mac never received its item and its record was gone. Publication order alone cannot distinguish that restore from an earlier plan delayed until after the loss.
- **Alternative:** Also list ids from surviving object headers when preparing K3. This can link more restores, but the Mac cannot authenticate a header without its key, and sometimes no hint survives.
- **Details:** [Blocking trace and indistinguishable plans](../storage-sync-verification.md#losing-evidence-of-rotation), [key records](encryption.md#key-records), [keys in a restore](encryption.md#keys-in-a-restore), [envelope](encryption.md#envelope).

### unrelated-current-keys

- **New:** Suggest 2 for a rule using the existing records
- **Question:** Should the engine keep choosing the larger id when two eligible keys start different chains and neither replaces the other?
- **The text assumes:** Yes. A Mac restoring without keys lists every remaining key record as lost. If the old record O was already missing, that procedure omits O from the new record N. When O returns from a backup, even after both devices receive both items, O wins if its id sorts higher. That can resume writes with a key the restore was meant to leave behind.
- **Alternatives:** Refusing to seal until explicit recovery avoids choosing by chance but could stop both devices. A surviving object header can suggest O's id at restore, with the [limitations above](#resume-after-key-loss). Distinguishing a first key from a restore with no predecessors by a new field would need a decision before the format freeze.
- **Details:** [One-way delivery and a returning record](../storage-sync-verification.md#which-device-can-use-a-key), [current key](encryption.md#finding-the-keys), [competing first keys](#concurrent-first-keys).

### status-key-during-rotation

- **New:** Suggest 2. A writer can get stuck with unannounced changes after a restart, even when the key and network are back. Retrying an unannounced upload needs no change to the envelope.
- **Question:** If the current key changes during a cut, which already uploaded but unannounced segments should the engine upload again before writing its status?
- **The text assumes:** No retry rule yet for a mid-cut key change. Suppose a phone uploads under K1, crashes before announcing, then receives K2. The engine should announce the matching segment before continuing. Requiring the same key for both writes without retrying can leave it stuck.
- **Recommendation:** Keep matching uploads and use the current key for the status. An ordinary rotation to K2 includes K1. Two concurrent rotations from K0 can leave neither key able to open the other's segments. A reader that has only K2 may then [wait for K1](encryption.md#objects-that-need-a-key).
- **Alternatives:** Retry every mismatch, or check which segments K2 and its record can open and retry only the rest. Both can spare that wait for newly announced segments. This helps the reader advance only if it can already get through the earlier prefix, for example when it has applied it. A gap at an earlier K1 segment still blocks it. How often the extra PUTs help is unmeasured. A benefit limited to this cut seems insufficient to justify either the extra uploads or the additional key checks.
- **Details:** [Checks and limits](../storage-sync-verification.md#rotation-during-an-upload), [retrying the same name](object-storage.md#content-named-objects-and-bookkeeping-objects), [checking a partial upload](copies-and-device-identity.md#the-own-remote-check), [the proposed current-key rule](encryption.md#rotating-the-key).

### missing-own-status

- **New:** Suggest 2. Publishing a head across missing history can block later edits.
- **Question:** When a writer confirms that its own status is missing, including after a 404, should it check for lost own operations before recreating the status?
- **The text assumes:** Yes. If the head was 120 but segments 101 to 120 were lost as well, writing the status back first can announce operations that no segment holds. A device that has them repairs the remote. One that has pruned them must take a new id if it detects the loss. A conditional create protects against another writer recreating the status meanwhile.
- **Details:** [Lost own operations](copies-and-device-identity.md#when-the-remote-lacks-own-operations), [conditional writes](object-storage.md#conditional-writes), [when a reader waits for missing history](discovery-and-upload.md#missing-operations). This assumes the loss is detected. A device without a full log can miss a gap in the middle.

### compaction-design-base

- **New:** Suggest 2, before any engine merges or deletes segments; it needs only a yes
- **Question:** Are the main choices of the compaction design right? They are: build blocks only from segments opened in the same pass; delete a segment only when segments that outrank it hold all its operations in forms at least as reduced; require every input's key; build snapshots from a log in a scratch database. The decision log says they are carried into the draft "but not decided", and they are not a numbered question. A wrong deletion rule could lose history.
- **The text assumes:** all of them. (The fan-in, and how and by whom snapshots are built, are separate choices. The 4 MiB cap and the replaced-key case have their own questions.)
- **Checked:** the [compaction model](../storage-sync-drafts/compaction-model/model.py) ([output](../storage-sync-drafts/compaction-model/output.txt)) found two ways the draft's deletion rule lost history, both raised first by an Astra review. Three segments of one range, trimmed at different operations, each outranked the others when "strictly more reduced at some operation" was enough, so one pass deleted all three; and a segment above the head, from an interrupted upload of history, justified deleting the only segment readers fetch. The text requires a same-range witness to be at least as reduced everywhere, and every witness to end at or below the head. With both, the model found no loss in exhaustive checks of one range and in random runs with trimmers, stale passes, crashes and mixed fan-ins. It doesn't model keys, diverged copies or the trimming conditions. A head below the end of a surviving merged segment, which a restore that writes a lost status or a copied-back old status can leave, still strands readers under any rule (`restored-head-inside-segment`).
- **Details:** [compaction, Part 1](../storage-sync-drafts/compaction-v2.md#part-1-specification-text) and [Part 4](../storage-sync-drafts/compaction-v2.md#part-4-failure-and-concurrency-for-what-is-new)

### stable-segment-rank

- **New:** Suggest 2, before any compactor can delete segments
- **Question:** When two names hold the same range and forms, should a compactor ever delete one solely because the other uses a replacing key?
- **The text assumes:** Yes. A [five-step counterexample](../storage-sync-verification.md#compaction-with-delayed-writes) loses both segments, even if key replacement has no cycles and each delete checks its target's ETag. A delayed upload changes the key on the object that justified the first deletion. Keys 1 and 3 share a name key, key 2 with a different name key sits between them in replacement order, and a late write uses key 1.
- **Recommendation:** Drop that reason for deletion. This leaves duplicate objects from some restores until a larger segment or a more reduced form covers them. Requiring the replacement to also have a larger object name would safely remove some duplicates but adds a comparison. Either restriction can be relaxed later without changing the format if another safe rule is found.
- **Details:** [Deleting segments](compaction-and-snapshots.md#deleting-segments), [allowed overwrites](object-storage.md#content-named-objects-and-bookkeeping-objects), [keys in a restore](encryption.md#keys-in-a-restore), [model assumptions and proof](../storage-sync-verification.md#compaction-with-delayed-writes).

### restored-head-inside-segment

- **New:** Suggest 2: new devices can be held back without end
- **Question:** A restore can write a head that falls inside a merged segment. For example, the bucket lost a status but kept its segments, and the restorer holds less than the bucket. Readers don't fetch a segment that ends above the head, and the restore uploads nothing because the operations are already there. New devices then stop before that segment. Copying an old status back has the same effect. Should a restore upload the operations up to the head again as their own segment, or should readers fetch a segment that spans the head and apply only the operations through it? What about copied-back statuses?
- **The text assumes:** readers never fetch a segment that ends above the head, so these devices wait until the head is raised past the segment's end. There is no other rule. [A stale compactor can delete a restored prefix](../storage-sync-verification.md#a-restored-head-inside-a-block) even if the restorer ensured a segment ended at the new head. Opening a crossing segment would permit catch-up when all overlapping operations agree. It would also make an interrupted upload a possible source for the prefix.
- **Details:** [compaction, History is complete](../storage-sync-drafts/compaction-v2.md#object-storage-compaction-and-snapshots-replaces-compaction-not-in-version-1-of-the-implementation) and [Discovery after compaction](../storage-sync-drafts/compaction-v2.md#discovery-after-compaction-amendment-to-discovery)

### restored-status-fields

- **New:** Suggest 2
- **Question:** What should the required fields of a status written by a restore or a union contain when the writer lacks the values? This covers the version vector, the name, the program text, and the time and device of the retirement. The vector matters for a live status, because it feeds the conditions for trimming and collection. A union writes retired statuses for ids it may know nothing about, such as a local copy's original.
- **The text assumes:** names and retirements from the writer's `device` table, and the decided program text for a restore. It leaves the version vector unspecified, and for unknown devices the name, the retirement fields and a union's program text.
- **Details:** [devices, section 2](../storage-sync-drafts/devices.md#2-the-status-object-new-subsection-under-object-storage), [decision log, Devices and discovery](../storage-sync-decisions.md#devices-and-discovery-batch-5)

### restore-while-rotated-out

- **New:** Suggest 2, together with restore-under-new-key
- **Question:** Which key should a restore use when every key item of this device has a listed record, but it has no current key? The usual case is a rotated-out device: its keys are replaced, and the new one has not arrived. Should the restore wait, refuse, or start a new key?
- **The text assumes:** nothing. The draft's three cases don't cover this one.
- **Details:** [encryption, Restoring a remote](../storage-sync-drafts/encryption-v2.md#restoring-a-remote-encryption-paragraphs-replaces-the-encryption-amendments-to-re-seeding-a-lost-remote)

### divergence-over-lost-range

- **New:** Suggest 2, since devices end up with different data for good
- **Question:** What happens when a restore, a merge or a device's own repair brings a different history of a device id over a range that the remote has lost, but that other devices applied before it was lost? For example, the remote lost a device's operations from seq 96 on while its head says 100, and a power-loss rollback left a copy with other operations at 96 to 100. The restore or merge compares only seqs that both sides hold, finds no difference and uploads its own 96 onward. Devices that applied the old 96 to 100 skip the new ones as duplicates and apply 101 onward on top of the old history, while a device that joins later gets the new ones.
- **The text assumes:** nothing detects or prevents it. The refusal at two histories of one device id covers only seqs that both sides hold. The same holds between two restores that run at once from logs that differ over the lost range: each compares only with the remote, both may upload their own operation at 96, and a reader takes whichever segment it lists first, even if no device had applied the old 96. A snapshot built before the loss also keeps the old state: a new device that loads it and backfills the restored 96 holds a log that replays to a different state from its tables. Even a [matching snapshot](../storage-sync-verification.md#a-missing-operation-behind-a-surviving-snapshot) can hide a change to an earlier, replaced version. The own-remote check meets the same case when its status's head is above the operations that valid segments confirm: the device can't tell its own announcement whose segment was lost, which it should upload again, from a copy's, which other devices may have applied.
- **Details:** [Rebuilding and recovery: Restoring a remote](rebuilding-and-recovery.md#restoring-a-remote) (step 2) and [Merging graphs](rebuilding-and-recovery.md#merging-graphs) (step 1), [Copies of a local graph](copies-and-device-identity.md#copies-of-a-local-graph), [Receiving](writing-and-applying-changes.md#receiving), [decision log, Groups question 8](../storage-sync-decisions.md#the-operation-log-as-the-definitive-copy), [analysis of 2026-12, C](../storage-sync-drafts/groups-questions-2026-12.md#c-what-detecting-two-histories-downloads)

### rollout

- **Question:** What must the first version that syncs real data be able to do with a compacted remote, and in what order are snapshot building and merging added? It is a question of order, not of design.
- **The text assumes:** The first version can read a compacted remote. Building snapshots comes next, and then merging and deleting segments.
- **Details:** [compaction question 11](../storage-sync-drafts/compaction-v2.md#11-rollout-old-question-13)

### mg-creation-time

- **Question:** When two nodes are merged, does the survivor take the earlier of the two creation times? `mg` would write an add-node with the merged node's time, which stays on the survivor for good. This also settles what is written when that time is unknown. It needs only a yes, before such operations enter real history.
- **The text assumes:** Yes. `mg` writes one add-node with the merged node's creation time, or none if the time is unknown.
- **Details:** [T10 and review finding 26](../storage-sync-drafts/review-findings-questions.md#already-covered-by-an-open-question)

### mg-keep-write

- **New:** Suggest 2, since it can lose data
- **Question:** With `--keep`, does `mg` also write the survivor's own value again, so that two opposite merges end in a conflict instead of leaving neither node with data? The `mg` drafts do this, and a recorded item says it was kept, but there is no explicit answer. It needs an exception to the rule that data isn't set to the value it already has. A concurrent edit of the survivor then conflicts with its own unchanged value. For twins, merging in opposite directions with `--keep` also removes both membership edges, so writing the text again is not enough. Refusing `--keep` for twins would be.
- **The text assumes:** it isn't written, with the loss stated. The drafts recommend writing it. Nothing is recommended for twins.
- **Details:** [mg (Opus), sections 3.2](../storage-sync-drafts/mg-opus.md#32-d2-copying-plus-a-stub-decided) and [5](../storage-sync-drafts/mg-opus.md#5-concurrent-cases-as-the-model-computed-them), [mg (Fable), section 3.1](../storage-sync-drafts/mg-fable.md#31-candidate-2-copy-plus-stub-decided-33), [batch 3 (Opus), section 5.4](../storage-sync-drafts/batch3-opus.md#54-data), and [the decision log, `mg` on conflicted data](../storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3)

### mg-on-conflicted-data

- **Note:** Ask with `mg-keep-write`. An agent chose this first, but the decision log assumes another answer until the owner confirms it, so it needs the owner.
- **Question:** What does `mg` do when the data of one of its nodes is in conflict? The decision log assumes that it refuses unless `--keep` settles the conflict, but there is no explicit answer.
- **The text assumes:** `mg` fails with `data-conflict`, with or without `--keep`, and the user resolves the conflict with one `sd` first. It is one rule with no exceptions, can't discard an edit the user hasn't seen, and can be relaxed later without a format change.
- **Other options:** Refuse unless `--keep` settles it (the log's assumption): one step instead of two, but it depends on what `--keep` writes (`mg-keep-write`), `--keep` doesn't choose among a survivor's own versions, and it would discard edits from other devices that the user may not have seen. Copy every version to the survivor: no refusal, but more to resolve afterwards, and another rule for data in `mg`.
- **Details:** [conflicts question 12](../storage-sync-drafts/conflicts-opus.md#10-open-questions-for-the-owner) and [the decision log, `mg` on conflicted data](../storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3)

### explicit-destination-edges

- **Question:** Do `rn` and `mv` add their destination edge with a fresh tag even if that edge exists? If not, one device's rename and another device's removal of the destination can together leave no edge. It needs only a yes, before such operations enter real history.
- **The text assumes:** Yes, as `cl`, `cp` and `mg` do.
- **Details:** [decision log, Commands that rearrange facts](../storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3)

### system-node-ids

- **New:** Suggested
- **Question:** What are the fixed ids of the new system nodes: the label index, `plain-labels`, the system labels, the scheme node and the hierarchy's plain labels? Programs with different tables would write different nodes into one graph.
- **The text assumes:** nothing
- **Details:** [labels (fable) v2, section 3](../storage-sync-drafts/labels-fable-v2.md#3-system-nodes-and-the-hierarchy) has ids for seven nodes of a different hierarchy, and says they may be replaced; [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes)

### member-label-name

- **New:** Suggested
- **Question:** What is the member label's canonical name, which also keys its index entry? Programs with different names would write different index entries into one graph.
- **The text assumes:** nothing
- **Details:** [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes)

### https-hierarchy-label

- **New:** Suggested
- **Question:** Is the scheme node's `https` label one of the hierarchy's plain labels, with a fixed id? Programs that disagree would write different label nodes into one graph.
- **The text assumes:** nothing
- **Details:** [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes), [decision log, URL imports](../storage-sync-decisions.md#url-imports-and-file-hashes-from-34)

### vi-final-newline

- **New:** Suggest 2
- **Question:** Should `vi` drop a final newline that the editor added? Without this, the first edit of a label with vim leaves a label that no typed text finds. With it, a newline that the user meant to add is lost, and so is a final byte 0x0A added to binary data. It is half of review question 10, taken out of group 4 because it can change or lose data.
- **The text assumes:** `vi` drops a final newline unless the data ended in one before the edit.
- **Details:** [review question 10](../storage-sync-drafts/review-findings-questions.md#10-what-bytes-count-as-a-labels-text-when-it-is-edited-by-hand)

### nfc-unassigned-code-points

- **New:** Suggest 2
- **Question:** Is it acceptable that two implementations may normalize a text differently, if one doesn't know some of its code points yet? They would store different labels for one typed text. It is part of review question 10, taken out of group 4 because it affects stored data and devices could differ.
- **The text assumes:** It is accepted.
- **Details:** [review question 10](../storage-sync-drafts/review-findings-questions.md#10-what-bytes-count-as-a-labels-text-when-it-is-edited-by-hand)

### label-deleted-while-used

- **New:** Suggest 2
- **Question:** One device deletes a plain label while another adds an edge with it. Should the surviving edge be allowed to lose its label's text? Only the log would still hold the text. This is review question 9, taken out of group 4 because text is lost from the graph's state.
- **The text assumes:** It is accepted, and using a label writes nothing more.
- **Details:** [review question 9](../storage-sync-drafts/review-findings-questions.md#9-rmnf-of-a-label-against-a-concurrent-use)

### dd-destination-edges

- **New:** Suggest 2
- **Question:** Does `dd` add its numbered edges with fresh tags even if they exist? One source recommends this, and another recommends writing only the missing ones. If it writes only missing ones, a concurrent removal can lose a connection.
- **The text assumes:** nothing beyond removals and adds
- **Details:** [Opus, sections 1.2](../storage-sync-drafts/batch3-opus.md#12-destinations-are-explicit-adds-recommended-amendment) and [4](../storage-sync-drafts/batch3-opus.md#4-dd-dedup) and [Fable, sections 2.1](../storage-sync-drafts/batch3-fable.md#21-actions) and [4](../storage-sync-drafts/batch3-fable.md#4-dd)

### split-structural-edges

- **New:** Suggest 2
- **Question:** `split` copies every edge of a node. What should it do with `merged-into` edges, a plain label's membership edge, and index entries? Copying them makes a fork of every stub into the node, leaves the new node without a membership of its own, or makes typed names ambiguous.
- **The text assumes:** It copies every edge, as the decision says. Nothing about these edges.
- **Details:** [Node data and conflicts: 2.4](../storage-sync-decisions.md#node-data-and-conflicts-batch-2-and-the-conflict-syntax)

### imported-version-times

- **New:** Suggest 2
- **Question:** How does a reader know that a version's time is unknown because it was imported? The import flag is on the operation, but the rows of versions, in the tables and in snapshots, don't have it. Review question 18 wants to show "imported" instead of a time.
- **The text assumes:** The time is unknown, and nothing records that.
- **Details:** [review question 18](../storage-sync-drafts/review-findings-questions.md#18-split-on-a-node-without-a-conflict-and-the-order-of-imported-versions)

### lost-key-restore-statuses

- **New:** Suggest 2, with `restore-under-new-key`
- **Question:** A restore under a new key can't read the statuses and the directory, which are sealed with the lost key. It can't tell whether a device was retired, or how far its head stood. Leaving them gives new devices no readable head; rewriting them may undo a retirement or lower a head. What does such a restore write for other devices?
- **The text assumes:** that a restore writes the statuses that are lost or behind what it knows, and keeps the retirements it knows of. Nothing says what it writes for a device whose status it can't open.
- **Details:** Astra review, round 1, finding 5. Its premise was confirmed by a second review (Astra, round 3) against the specification, the decision log and the drafts, not against code or a model.

### system-label-typed-by-name

- **New:** Suggest 2
- **Question:** Every program ensures an index entry for each system label, keyed by its canonical name, and a construction with a bare text picks the one indexed label. So typing `merged-into` in a new edge may pick the system label and create a redirect, although the decision log says an edge a user writes with that text never redirects anything. Should construction never pick `merged-into` (or every system label) by its text, or is only an edge with a plain label of that text promised to be inert?
- **The text assumes:** both rules, which may conflict.
- **Details:** Astra review, round 1, finding 25; [decision log, `merged-into` is a system label](../storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3). Its premise was confirmed by a second review (Astra, round 3) against the specification, the decision log and the drafts, not against code or a model.

### twin-output-round-trip

- **New:** Suggest 2
- **Question:** `ge` writes a plain label as `text@P`, with `P` the first of its twins, when an indexed label shares its text. An edge whose label is another twin then prints a selector that doesn't reach it, so output typed back can act on the wrong edge. Should the output name the twin that labels each edge, or should `text@P` select every twin?
- **The text assumes:** the first twin, and that output can be typed back.
- **Details:** Astra review, round 1, finding 26. Its premise was confirmed by a second review (Astra, round 3) against the specification, the decision log and the drafts, not against code or a model.

### captured-tags-after-new-identity

- **New:** Suggest 2
- **Question:** `vi` and the app list the versions they read before the user acted. If the database takes a new identity meanwhile, those tags may name renumbered operations, and the write kills nothing it meant to, or kills another copy's unrelated fact. Should a write that captured tags before its transaction check that the device id hasn't changed, and refuse (keeping the edited text) or translate them?
- **The text assumes:** nothing about it.
- **Details:** Astra review, round 1, finding 14. Its premise was confirmed by a second review (Astra, round 3) against the specification, the decision log and the drafts, not against code or a model.

### blob-collection-fence

- **New:** Suggest 2, since the writer rule is meant to let collection be added later
- **Question:** Is the version-1 writer rule (refer to a hash only when holding the blob or when it is current) enough for `ge blob gc` later? A device can copy a current hash by reference, then see the original version removed and publish a status that covers the removal before it announces its copy; a collector could then delete the only bytes. Does version 1 need a stronger rule now, or can collection add its own fence later?
- **The text assumes:** the writer rule as stated, with collection designed later.
- **Details:** Astra review, round 1, finding 10; Neon review, round 1, finding 6. Its premise was confirmed by a second review (Astra, round 3) against the specification, the decision log and the drafts, not against code or a model.

## Before the owner's graph is migrated

The migration writes the answer into history.

### type-tree-shape

- **Question:** How are media types and extensions stored: a node for each type with the files as its members, or the type as a label on an edge that leads to the file? The migration writes the shape into history.
- **The text assumes:** One node for each type and each extension, with its files as members, as for tags.
- **Details:** [types and extensions question 1](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

### normalized-type-values

- **Question:** Are types and extensions normalized before they are stored, or stored as found?
- **The text assumes:** They are in lowercase. Types have no parameters. Extensions have no dot, and are what follows the last dot.
- **Details:** [types and extensions question 2](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

### import-types

- **Question:** What does an import write for a file: a type, an extension, or both? Does it write an extension when the source names none?
- **The text assumes:** Always a type. An extension only if the source names one that agrees. A reused node gets only what it lacks entirely.
- **Details:** [types and extensions question 3](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

### migration-typing

- **Question:** Does the import of the owner's graph inspect every file and write its type? If it doesn't, 25,542 files have no type, and a device without the content can't tell what they are.
- **The text assumes:** Yes, in the import's own change. Until then, imports on node-file graphs write no types.
- **Details:** [types and extensions question 4](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

### import-type-source

- **Question:** If a file's content, its `Content-Type` and the extension in its name disagree, which one decides the type?
- **The text assumes:** The content decides. `Content-Type` is used only when the content gives a generic type. An extension that disagrees is not written.
- **Details:** [types and extensions question 6](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

### import-text-data

- **Question:** Does the migration give plain text a type? Most of it is bookmarks and descriptions, and new ones written by hand get no type.
- **The text assumes:** Yes, like any other data, as `text/plain`.
- **Details:** [types and extensions question 5](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

### reuse-by-hash

- **Question:** Which existing node may an import reuse if it has the same content? The owner's tentative answer is a node with a matching media type. It is to be asked again after the type questions. A type corrected by hand no longer matches, so each later import of that file would make a new node.
- **The text assumes:** Only a node with the same hash and the type that the import detects, and never one in conflict. The smallest id wins. Node-file graphs keep `@file-hashes`.
- **Details:** [review question 7](../storage-sync-drafts/review-findings-questions.md#7-which-nodes-an-import-may-reuse-by-hash)

### import-creation-times

- **Question:** A node can have several times in the date tree. Does the import write only the earliest as its creation time, or all of them? If it writes all, what do the others do to its modification time, and how are times finer than a millisecond converted?
- **The text assumes:** The creation time is the earliest one, which is decided. The formula in Merge semantics counts every time field for the modification time, so the latest would become it if all were written. Nothing about whether the others are written, or the conversion.
- **Details:** [decision log, T8 under Clocks and times](../storage-sync-decisions.md#clocks-and-times-batch-4-and-the-date-tree-redesign)

### hierarchy-label-edits

- **Question:** May users edit the hard-coded plain labels that spell the names of system nodes? Do the import and constructions use them, rather than a twin, for an edge with the same text?
- **The text assumes:** Data writes to system nodes with fixed ids are refused, and ensure writes never overwrite. A text's id never changes its text. The import and constructions use the hard-coded label.
- **Details:** [review question 11](../storage-sync-drafts/review-findings-questions.md#11-editing-the-hard-coded-plain-labels-of-the-hierarchy)

### nfc-url-labels

- **New:** Suggest 3
- **Question:** Is it acceptable that the rest of a URL is normalized to NFC, so a URL with other raw characters is stored changed? The migration writes it, and nobody has counted such URLs in the owner's graph. It is part of review question 10.
- **The text assumes:** It is accepted, and such URLs are counted at the migration.
- **Details:** [review question 10](../storage-sync-drafts/review-findings-questions.md#10-what-bytes-count-as-a-labels-text-when-it-is-edited-by-hand)

### url-splitting

- **New:** Suggest 3
- **Question:** How exactly is a URL split into its domain and the rest? Examples are an empty path or one that is only `/`, the slash before the path, a user name, and a query without a path. The migration writes the result as label texts.
- **The text assumes:** The rest starts after the slash, as in the example. Nothing about the other cases.
- **Details:** [URL imports: `@import-urls` shape](../storage-sync-decisions.md#url-imports-and-file-hashes-from-34)

### converted-tree-remnants

- **New:** Suggest 3
- **Question:** What does the import keep of a year, month or day node that also has other edges or data, or of anything else under `import-dates` or `file-hashes` that `ge` didn't write? The date tree drafts keep it under `import-dates`, which the owner removes completely.
- **The text assumes:** nothing
- **Details:** [date tree drafts: Opus, section 8](../storage-sync-drafts/datetree-opus.md#8-migration) and [Fable, section 6](../storage-sync-drafts/datetree-fable.md#6-migration)

## Can change at any time, but not chosen

These can change at any time, without a format change or a migration, so agents may decide them under the conditions in Choices made by agents. These have no recommendation or design yet, came up while this document was written, or need the owner because they would replace an earlier decision.

### idempotence-requirement

- **Question:** Must applying an action twice have the same effect as applying it once? The reason was that operations were applied again after an upgrade, which no longer happens. That actions don't depend on their order stays in any case.
- **The text assumes:** nothing, and only order independence is required. It affects the text, not the format, so it isn't needed before the freeze.
- **Recommendation (an agent's, not yet chosen):** Don't require it. Version 1 never applies an operation twice: the version vector advances in the transaction that applies it, and a rebuild empties the tables first. Version-1 actions are idempotent only while every tombstone is kept. Once covered tombstones are pruned (see Writing and applying changes: Tombstones), applying an add again brings back a fact that a removal killed. So a requirement would forbid pruning, or need a second rule saying when it applies. Changing this later costs nothing stored.
- **Checked:** [merge model](../storage-sync-drafts/merge-model/model.py), function `idempotence`. Over 300 random histories of 3 to 4 devices, applying 20 operations a second time changed nothing with tombstones kept, and changed the live facts in all 300 after covered tombstones were pruned. Its [output](../storage-sync-drafts/merge-model/output.txt).
- **Details:** [decision log, 6.5 under Blobs and evolution](../storage-sync-decisions.md#blobs-and-evolution-batch-6)

### new-identity-notice

- **New:** Suggest 4
- **Question:** When a copy takes a new identity, does the user get a notice, and what kind is it? A review question assumes one exists. The design renamed `copy detected` to `copy diverged`, but that name covers another case, where two operations have one `(device, seq)`. The new-identity case was left without a kind.
- **The text assumes:** `copy diverged` only for different operations under one seq. No notice for a new identity because of a copy.
- **Details:** [operation log, schema](../storage-sync-drafts/oplog-v2.md#15-schema-amendments) and [review question 16](../storage-sync-drafts/review-findings-questions.md#16-ids-a-device-used-to-hold)

### clock-counter-carry

- **New:** Suggest 4. The policy can change without altering stored timestamps, but qualifying decision 4.1 needs the owner's answer.
- **Question:** When a counter overflows at the drift limit, should the device wait until the resulting clock also fits?
- **The text assumes:** The device tests only the incoming wall time. A change exactly 60 seconds ahead with counter 2^32 − 1 passes, then the receiver's clock is 60.001 seconds ahead. With counter 2^32 − 2, the next local edit can cause the same carry. The stated clock bound in decision 4.1 therefore needs clarification. Keeping the steps as written preserves causal order and can delay that edit on a peer. A strict bound would also require guarding local writes, with a potentially longer wait if the physical clock moved back. Clamping the clock can break causal order.
- **Details:** [Proof and prototype cases](../storage-sync-verification.md#clock-order-and-drift), [clock rule](identifiers-and-clocks.md#the-hybrid-logical-clock), [decision 4.1](../storage-sync-decisions.md#clocks-and-times-batch-4-and-the-date-tree-redesign).

### invalid-count-after-replay

- **New:** Suggest 4
- **Question:** Does a rebuild that applies invalid operations again add them to `invalid_ops` and to the notices again?
- **The text assumes:** nothing
- **Details:** [operation log, rebuilding](../storage-sync-drafts/oplog-v2.md#19-rebuilding-new-devices-and-backfill-replaces-rebuilding)

### label-text-wait-spelling

- **New:** Suggest 4
- **Question:** How does a user ask a query to download missing label texts and wait for them? The option is decided, but its spelling isn't, and no source recommends one.
- **The text assumes:** nothing
- **Details:** [Typing and matching labels](../storage-sync-decisions.md#typing-and-matching-labels)

### label-listing-details

- **New:** Suggest 4
- **Question:** In what order are labels listed, and does `ge` mark a label whose name is in conflict? The app shows a badge for it.
- **The text assumes:** Labels are sorted by shown text, then by label id and target id, with labels that have no text last. `ge` writes a label whose name is in conflict with its id, and adds a note.
- **Details:** [labels (Fable) v2, section 4.4](../storage-sync-drafts/labels-fable-v2.md#44-output), [labels (Fable) v3, section 1.2](../storage-sync-drafts/labels-fable-v3.md#12-one-behaviour-while-the-text-is-unknown), [labels (Opus) v2, section 8](../storage-sync-drafts/labels-opus-v2.md#8-app), and [conflicts (Opus), section 6](../storage-sync-drafts/conflicts-opus.md#6-labels)

### naming-a-stub

- **New:** Suggest 4
- **Question:** How does a user name a stub itself, when its typed id means its survivor? `mg` must accept it to finish a merge. A user must also be able to reach a stub's data, for example to resolve a conflict, and a typed id in a path that walks to it also means the survivor.
- **The text assumes:** In `mg`, a stub's id means the stub if another argument is its survivor or a candidate. Nothing for other commands.
- **Details:** [Commands that rearrange facts](../storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3)

### node-file-url-imports

- **New:** Suggest 4
- **Question:** On node-file graphs, a URL import is a change of its own and stays if its command fails. Does that change too, until the migration? The owner's answers don't say.
- **The text assumes:** nothing
- **Details:** [URL imports: U2](../storage-sync-decisions.md#url-imports-and-file-hashes-from-34)

### sd-output

- **New:** Suggest 4
- **Question:** When `sd` resolves a conflict, does it print each content that it replaced? It replaces every current version, including one that arrived after the user last listed them.
- **The text assumes:** yes, as both conflict drafts recommended for the command that `sd` replaced. The exact output is not specified.
- **Details:** [conflicts (Opus), section 4.3](../storage-sync-drafts/conflicts-opus.md#43-choose) and [conflicts (Fable), section 4.5](../storage-sync-drafts/conflicts-fable.md#45-keep-pv)

### url-reuse-opt-in

- **Note:** No recommendation
- **Question:** How does a user ask `ge` to reuse the node of an earlier URL import without downloading it again? Only the spelling is open.
- **The text assumes:** nothing
- **Details:** [URL imports: U3](../storage-sync-decisions.md#url-imports-and-file-hashes-from-34)

### pinning-commands

- **Note:** No design
- **Question:** What commands does `ge` have for pinning blobs, and what controls does the app have? They still have to be designed. Only calls in GraphKit exist.
- **The text assumes:** nothing
- **Details:** [decision log, 6.10 under Blobs and evolution](../storage-sync-decisions.md#blobs-and-evolution-batch-6)

### mg-default-survivor

- **New:** 4, but it needs the owner, since it would replace an earlier decision
- **Question:** Without `--keep`, a system node or twins, which node does `mg a b` keep? The decision log (3.3) says `mg a b` moves `a` onto `b` and adds `a -merged-into-> b`. The chapter says that the first node of the first argument survives, which keeps `a`, and so does `mergeTargets` in `cli/src/Graph/Command.hs`. Two implementations reading the chapter's two sentences could move data in opposite directions.
- **The text assumes:** the chapter's rule, which the code follows, and `mg a b` keeping `b` in its opening sentence. There is no recommendation.
- **Details:** [Commands that rearrange facts](../storage-sync-decisions.md#commands-that-rearrange-facts-and-mg-batch-3); raised by an Astra review and checked against the code.

### build-order

- **New:** Suggest 4
- **Question:** In what order is the work built? The sources give constraints, such as building the format changes together, but no order for all the work.
- **The text assumes:** Only the constraints that the sources give.
- **Details:** [implementation plan rows of the spec audit](../storage-sync-drafts/spec-audit.md#implementation-plan)

### snapshot-builders

- **New:** 4, but it needs the owner, since it would replace an earlier decision
- **Question:** Which devices build snapshots? The owner decided that iOS builds them in a background task, before full logs existed, and the decision log now marks that as contested.
- **The text assumes:** Only a device whose full log is complete builds snapshots, iOS included. This is not the recommendation, which also lets other devices build when no device that is neither retired nor paused keeps the full log. A status says neither whether a device keeps the full log nor whether it is paused. Under the text, a graph where no device has a complete log gets no new snapshots. Under the recommendation, a builder with an incomplete log starts from what it built last, otherwise from the newest usable snapshot that passes its checks, or else empty. It takes the operations above that from listed segments, and measures by their listed sizes.
- **Details:** [compaction question 5](../storage-sync-drafts/compaction-v2.md#5-who-builds-snapshots-and-from-what-old-question-7-reshaped)

### damaged-snapshot-part

- **New:** Suggest 4
- **Question:** A snapshot counts as usable for building and pruning when its manifest opens and its parts are listed. A part that is present but fails to open makes every load of that manifest fail, and the load then tries another snapshot or replays the log. But builders treat the snapshot as present and build none at that version vector, and pruning may keep it as one of the two newest and delete an older one that loads. Should an engine that finds such a part mark the snapshot unusable, so that a builder writes the part again? A missing key or a failed request must not count as damage.
- **The text assumes:** the check by listing alone.
- **Details:** Astra review, round 1, finding 24. Its premise was confirmed by a second review (Astra, round 3) against the specification, the decision log and the drafts, not against code or a model.

### segment-cap

- **New:** Suggest 4. Readers accept any segment up to 4 GiB, which is permanent, so this binds only writers and compactors and needs no format change. It needs the owner: writers aim for 4 MiB by the owner's decision, and the decision log lists the cap among the proposed permanent points.
- **Question:** How large may a merged segment be, 4 MiB or 16 MiB?
- **The text assumes:** 4 MiB for the whole plaintext of any segment with more than one operation.
- **Details:** [compaction question 6](../storage-sync-drafts/compaction-v2.md#6-fan-in-and-cap-old-question-3), the cap only



## Reserved for the owner

These could change at any time too, but the owner has said they want to think about them.

### star-for-member

- **Question:** Should `*` become the spelling that creates or names a child as a member? Both `*` and `.` stay for now.
- **The text assumes:** Both spellings stay, and only `.` constructs a member.
- **Details:** [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes)

### hierarchy-shape

- **Question:** What should the hierarchy of system nodes look like once the parts that carry meaning are designed?
- **The text assumes:** Today's shape: `system-nodes` links directly to each system node, apart from two nested cases. The migration writes this shape into history, so a later redesign changes it with new operations, and the old shape stays in the history.
- **Details:** [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes)

### hierarchy-root-token

- **Question:** Which token does `ge` use for the root of the hierarchy of system nodes? It must not read as the start of an id, a label or the current node.
- **The text assumes:** nothing; system nodes are written by their ids until it is chosen
- **Details:** [review question 20](../storage-sync-drafts/review-findings-questions.md#20-how-ge-names-a-system-node)
