# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

## Before the format is frozen

A wrong answer here needs a new format version. Some of these need only a yes.

No question is left in this group.

## Before real data syncs

No format change, but devices could disagree, or data could be lost. Some of these need only a yes before such operations enter real history.

**Conversations.** These are the sittings to ask this group in, in order. An agent proposed the grouping. Later ones may change as answers settle their questions.

1. **What the runs of whole engines still assume.** [renumber-after-lost-changes](#renumber-after-lost-changes), [restored-head-from-bucket](#restored-head-from-bucket), [restore-needs-complete-log](#restore-needs-complete-log).
2. **The other answers that the verification waits for.** [two-segments-one-seq](#two-segments-one-seq), [invalid-own-operation-repair](#invalid-own-operation-repair), [missing-blob-uploads](#missing-blob-uploads), [own-operations-after-downgrade](#own-operations-after-downgrade).
3. **When a device's own part of the bucket is lost.** [missing-own-status](#missing-own-status), [lost-operations-trigger](#lost-operations-trigger), [recreated-head](#recreated-head), [lost-operations-retire-first](#lost-operations-retire-first).
4. **Two histories under one id, and compaction.** [divergence-over-lost-range](#divergence-over-lost-range), [restored-head-inside-segment](#restored-head-inside-segment), [compaction-design-base](#compaction-design-base), [fixed-removal-before-renumbering](#fixed-removal-before-renumbering), [captured-tags-after-new-identity](#captured-tags-after-new-identity), [rollout](#rollout).
5. **Restoring the bucket.** [restore-waiting-changes](#restore-waiting-changes), [writes-during-restore](#writes-during-restore), [recovery-pause-flag](#recovery-pause-flag), [restored-status-fields](#restored-status-fields).
6. **Exports.** [partial-exports](#partial-exports), [export-device-records](#export-device-records), [export-unknown-ids](#export-unknown-ids), [export-into-new-directory](#export-into-new-directory).
7. **Adding, merging and moving graphs.** [add-existing-graph](#add-existing-graph), [merge-leaves-old-remote](#merge-leaves-old-remote), [merge-retired-source](#merge-retired-source), [move-from-synced-device](#move-from-synced-device), [switch-after-restore](#switch-after-restore), [remote-change-bookkeeping](#remote-change-bookkeeping).
8. **Unfinished uploads of history.** [history-upload-downloads](#history-upload-downloads), [resuming-history-upload](#resuming-history-upload), [unreadable-blob-in-history](#unreadable-blob-in-history).
9. **Upgrades and safety margins.** [check-change-when-written](#check-change-when-written), [full-log-off-deletes](#full-log-off-deletes), [blob-collection-fence](#blob-collection-fence), [nfc-unassigned-code-points](#nfc-unassigned-code-points).

### check-change-when-written

- **Question:** Does a writer decode and validate each change before committing it, or is a change checked only before it is uploaded? What does the engine do if its own check still fails? It is asked before real data syncs because otherwise a local graph can build months of changes on an invalid operation, and then be unable to sync.
- **The text assumes:** Writers validate at commit and roll back on failure. The engine also checks before uploading, and stops uploads if that fails.
- **Details:** [groups question 10](../storage-sync-drafts/groups-v2.md#10-validating-own-changes-when-they-are-written-new-refined-2026-11-14-was-part-8-item-9)

### restore-needs-complete-log

- **Question:** May a device restore the bucket if it doesn't keep the full history, without an export?
- **The text assumes:** No. It refuses without a complete log or `--from`.
- **Example:** You have only an iPhone and an iPad. Neither [keeps the full history](local-database.md#the-full-log-setting) by default. The bucket loses the iPhone's status. Neither device can restore it without an export.
- **Recommendation:** Yes, if a restore [counts whatever the bucket holds](#restored-head-from-bucket). Its heads then cover what the bucket and the device hold together without a gap. Otherwise keep the text's rule, since a restore from part of a log would write heads that are too low.
- **What it gives up:** A device with little history may restore first and report success, while another one could have filled a gap. The report has to name the gaps that remain. A later restore from the other device still fills them.
- **Alternative:** Keep refusing. A graph without a Mac then needs an export to restore anything.
- **Decisive premise:** In 480,000 [runs with every fault at once](../storage-sync-verification.md#when-only-a-conflict-renumbers), any device could restore, and none failed if changes behind a lost one wait. A second agent repeated 48,000 of them. It found that two such restores at once can leave a head too low, unless each lists the bucket again before it writes a status.
- **Details:** [operation log question 3](../storage-sync-drafts/oplog-v2.md#3-what-a-restore-needs-and-how-it-runs), part A

### restore-waiting-changes

- **New:** Suggest 2. A restore can leave out changes that the device holds.
- **Question:** Does a restore also upload changes that the device has downloaded but can't apply yet?
- **The text assumes:** No. It uploads what the [log](local-database.md#the-log) holds. Changes that wait for an upgrade or for the clock are kept in another table.
- **Example:** The iPhone runs a newer version and sends 3 changes that the Mac can't read yet. The Mac downloads them and keeps them for its next upgrade. Then the bucket loses them. You restore from the Mac, which uploads everything but those 3, and doesn't say that it has them.
- **Recommendation:** Yes. It compares them with the bucket, uploads them unchanged, and counts them for the head, as it does with the rest.
- **What it gives up:** If one waiting change differs from what the bucket holds, the whole restore refuses, as it does for any other difference. The device also uploads changes that it can't read itself. It can't tell which blobs they need, and the report has to say so. Changes in a segment of an unknown format version are never kept, so they stay lost. [Exports](rebuilding-and-recovery.md#log-exports) and [merges](rebuilding-and-recovery.md#merging-graphs) leave out waiting changes as well, which this doesn't change.
- **Alternative:** Leave them out, and name them in the report. You then have to upgrade the Mac and restore again.
- **Decisive premise:** Received changes that can't apply yet are [kept in `deferred`, not in `op`](local-database.md#the-log). In 24,000 [runs of moves](../storage-sync-verification.md#moving-a-graph-to-another-bucket) with such changes, 5,700 fail without this rule and none with it. A second agent found the case, repeated the counts and confirmed the current text.
- **Details:** [the runs](../storage-sync-verification.md#moving-a-graph-to-another-bucket).

### restored-head-from-bucket

- **New:** Suggest 1. Edits that are still in the bucket can stay hidden for good.
- **Question:** When a restore writes or raises a head, does it also count changes that only the bucket holds?
- **The text assumes:** No. The head stands at the last seq that the restoring device's own log holds without a gap.
- **Example:** The iPhone announced 8 changes and was then lost. The bucket loses its status, but keeps the 8 changes. The Mac had downloaded only 1 of them, and restores the status with head 1. The other 7 are in the bucket, but no device may read them.
- **Recommendation:** Yes, all of them. The restore reads every segment in the bucket, checks it, and counts as far as there is no gap and no conflict. It does so for every id that has segments there, also one that it doesn't know. It publishes such an id as live, like every status that it writes for another device, and lists it with the command to retire it. A live device that found itself retired would stop syncing. In return, a retired id whose status the restorer never read looks live until you retire it again. The restore lists the bucket again just before it writes a status, since another restore may have uploaded meanwhile.
- **What it gives up:** The restore can announce an edit from an upload that stopped halfway, before its writer does. That is an edit somebody made, so it only arrives earlier. The restore also has to download what it counts.
- **Alternative:** Keep the rule, and have the restore report where the bucket holds more than it announced. Nothing is then announced early, but only a device or export that holds the changes can bring them back.
- **Decisive premise:** A change in the bucket has one name for good, since pending changes [keep their id](copies-and-device-identity.md#changes-that-wait-under-an-earlier-id), so announcing it early can't duplicate it. If a user has waiting changes [sent under the new id after all](#renumber-after-lost-changes), that relies on each also removing itself under the old id. A second agent separated the two rules in 1,500 runs each: counting only the restorer's log fails 31, and counting everything none, with complete logs either way. Whole-disk restores aren't in these runs. In [runs with every fault at once](../storage-sync-verification.md#when-only-a-conflict-renumbers), counting everything never failed. Counting only the restorer's own log failed 287 of 24,000, and 707 if some devices never came back. Changes behind a lost one waited in these runs. If they are [renumbered instead](#renumber-after-lost-changes), a deleted edit came back in 51. A second agent checked the premise and repeated the counts. It found that retiring unknown ids stops live devices, and that two restores at once need the second listing.
- **Details:** [the runs](../storage-sync-verification.md#when-only-a-conflict-renumbers).

### writes-during-restore

- **Question:** Can clients write while a restore runs, or does the restore hold writes until its upload ends?
- **The text assumes:** Clients may go on writing, and an interrupted upload resumes from `history_upload`.
- **Checked:** Devices edit while restores run in all the [runs of whole engines](../storage-sync-verification.md#whole-engines-against-one-bucket) that lose objects. With the recommended rules for restores and new ids, none of 24,000 fail.
- **Details:** [operation log question 3](../storage-sync-drafts/oplog-v2.md#3-what-a-restore-needs-and-how-it-runs), part B

### recovery-pause-flag

- **Question:** Do a recovery and the user's pause share one flag, cleared by `ge sync resume`?
- **The text assumes:** There is one `paused` flag, and `resume` clears it, also when a recovery that didn't finish left it set. A recovery refuses on a paused graph.
- **Details:** [operation log question 3](../storage-sync-drafts/oplog-v2.md#3-what-a-restore-needs-and-how-it-runs), part C

### missing-blob-uploads

- **Question:** Does every engine repair blobs that the remote lacks? What starts that on devices other than the one that ran the restore, and which references count? An iPhone that holds the only copy finds nothing wrong with its own operations, and has no `ge`, so none of the local triggers starts the repair there. The draft's option (c), a request that a restore writes into each device's status, would reach it, at the cost of a status element and a cross-device request.
- **The text assumes:** A restore, `remote repaired` or `ge sync repair-blobs` starts a repair on the device where it runs. The trigger on other devices is missing.
- **Example:** The bucket loses a photo's blob. Only the iPhone still has the file. You restore from the Mac, which has never downloaded the photo. Nothing tells the iPhone to upload it.
- **Recommendation:** Yes, every engine, as part of the [occasional format check](discovery-and-upload.md#the-occasional-format-check) and not only after a restore. It lists the bucket's blobs and uploads those that it holds, that the bucket lacks, and that its log or a current version names. It doesn't do this during a rebuild. No device then has to learn that another one restored. The restore, the notice and the command go on starting a repair at once on their own device.
- **What it gives up:**
  - A blob that only the iPhone holds comes back at the iPhone's next check, not right after the restore. A retired or paused device doesn't check at all.
  - A phone without the full log no longer knows which old versions it wrote. If the bucket loses the blob of a replaced version, the phone doesn't upload it, even if it still has the file.
  - Once `ge blob gc` exists, a Mac with the full log would upload a collected blob again if it still has the file. That costs only space, and the command would need a rule for it.
  - Each check costs one request per 1,000 blobs. Damaged objects stay unnoticed, since the listing shows only names.
- **Alternatives:** Count only current versions. Collected blobs then stay away, but more blobs of old versions stay lost. Or upload every blob that the device holds. No version is then missed, but files that nothing names go up too. Or let a restore write a request into its status, which every engine answers once. That is faster, but needs a new status element, which [may be lost after a downgrade](devices-and-the-directory.md#the-status-object).
- **Decisive premise:** Another device than the restorer can hold the only copy. In 24,000 [runs that lose blobs](../storage-sync-verification.md#blobs-with-whole-engines), the bucket still lacked the blob of a current version in 2,437 if only the restorer repairs, in 26 if every device repairs once after a restore, and in none if every device does it now and then. A second agent checked this and found the costs for old versions and for `ge blob gc`. It also ran the recommended rule, which counts the log too: none of 1,500 runs lacked a blob at the end. The runs show that blobs come back, not how soon.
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
- **The text assumes:** A retired status, at the last seq that the database and the export hold for that id without a gap, the rule for every other head a restore writes. (The draft's "last seq uploaded" would announce across a gap in a partial export: an export holding seqs 1 to 4 and 9 to 10 would give head 10, and every reader would wait at 5 for good.) A live device retired this way can rejoin, but not always without losing anything (see [a rejoin](retiring-pausing-and-rejoining.md#rejoining)).
- **Recommendation:** Publish it as live, as [any other restore would](#restored-head-from-bucket), and list it with the command to retire it.
- **What it gives up:** An id that really was retired looks live, and holds back trimming until you retire it.
- **Checked:** In [runs with exports](../storage-sync-verification.md#log-exports), any device restores from exports of complete logs, and an unknown id is retired as the text says. No failure examined came from this, but the case was rare. A live device that is retired this way stops syncing until you rejoin it. [Publishing it as live](#restored-head-from-bucket) did no harm in the runs where pending changes keep their id.
- **Details:** [operation log question 5](../storage-sync-drafts/oplog-v2.md#5-exports-of-an-incomplete-log-and-what-an-export-holds-besides-segments)

### add-existing-graph

- **Question:** What does `ge sync add` do when the remote already holds a graph with this id? In particular, what can the original do if its copy synced first, since neither adding nor merging works then?
- **The text assumes:** `ge sync add` sets `sync_state.first_sync_pending`, checks that `<prefix>/<graph id hex>/` is empty before creating `devices/v1/directory` with `If-None-Match: *`, and stops durably with `graph-already-exists` if anything else is already there (including a winning copy's directory under another key or device id). What the user or losing copy can do next is missing. A directory that lists only the caller's id is its own. The real creator can still be stopped, for example [if another device joined after a lost reply](encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged).
- **Details:** [operation log question 10](../storage-sync-drafts/oplog-v2.md#10-switching-to-synced-when-the-remote-already-holds-a-graph-of-that-id), [Encryption: Keys when a graph is first synced, joined or merged](encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged)

### full-log-off-deletes

- **New:** It is in group 4 as part of operation log question 1; suggest 2, since it can lose data
- **Question:** When a device stops keeping the full log, does it delete the history it holds, or does deleting take a separate command? If the remote has lost some of it unnoticed, this may be the only copy.
- **The text assumes:** it deletes the history after a confirmation, as recommended.
- **Details:** [operation log question 1](../storage-sync-drafts/oplog-v2.md#1-the-full-log-setting-its-name-its-controls-and-turning-it-off)

### export-into-new-directory

- **New:** It is in group 4 as half of operation log question 7; suggest 2
- **Question:** Does `ge sync restore <new dir> --from <export>` make a local graph? If so, how does it handle gaps, operations ahead of the clock or waiting for an upgrade, and devices that are alive and had announced more than the export holds? A local graph has no engine to retry deferred changes. Syncing it can leave out operations and publish heads that are too low, so this failed the conditions for an agent choice.
- **The text assumes:** It makes a local graph with a new device id, replays the export, and can be synced with `ge sync add` (reusing a single existing valid Keychain item for that graph id if one is present, or refusing with `ambiguous-graph-key` if several exist). The rules for the cases above are missing. So is how blobs that only the old directory holds reach the new one, which matters when this [finishes a merge](rebuilding-and-recovery.md#resuming-uploads-of-history).
- **Details:** [operation log question 7](../storage-sync-drafts/oplog-v2.md#7-graphs-without-a-remote-rebuilding-and-restoring-a-local-graph)

### merge-leaves-old-remote

- **New:** Operation log question 9, listed in group 4; suggest 2
- **Question:** Before a synced source merges, does it upload its pending changes to its old remote, retire there, or do neither? The recommendation retires its id there and keeps using the id in the target. That breaks the decided rule that a device that has read its own status as retired never writes a live status under that id again. Doing nothing leaves its unannounced changes out of the old graph, so this failed the conditions for an agent choice. When merging into a new graph after total key loss, the source lacks the old graph's key and cannot upload to or retire in its old remote at all.
- **The text assumes:** nothing
- **Details:** [operation log question 9](../storage-sync-drafts/oplog-v2.md#9-what-a-merge-does-to-the-remote-the-graph-leaves)

### merge-retired-source

- **New:** Suggest 2, with merge-leaves-old-remote
- **Question:** What does `join --merge` do if the source's own device id is already retired in its old remote? The merge writes a live status under that id in the target, but a device that has read its own status as retired never does that. The merge could refuse until the device rejoins, or take a new identity first.
- **The text assumes:** nothing
- **Checked:** Both keeping the id and taking a new one first pass 24,000 [runs that merge graphs](../storage-sync-verification.md#merging-graphs-with-whole-engines). Agreement doesn't depend on this choice there, so it can be decided by which is simpler and whether the rule about a retired id holds for each remote or for all of them.
- **Details:** [operation log, merging graphs](../storage-sync-drafts/oplog-v2.md#111-merging-graphs-new-subsection-after-restoring-a-remote-replaces---merge-in-sync-configuration), [decision log, Devices and discovery](../storage-sync-decisions.md#devices-and-discovery-batch-5)

### fixed-removal-before-renumbering

- **New:** Rare now: a device renumbers pending changes only from a [difference in the bucket](copies-and-device-identity.md#when-the-bucket-holds-a-different-change) on. The copy and a reader replaying its operations can then permanently disagree on whether a node exists.
- **Question:** May a device renumber a pending add killed only by a removal it cannot rewrite?
- **The text assumes:** Move the tombstone with the add. A [valid removal](operations.md#tags-and-lists-of-tags) can name a waiting add that other devices haven't received yet.
- **Example:** The iPhone's edit 2 waits behind a gap. You delete it, and the iPhone announces the removal under its new id. Then the bucket turns out to hold a different edit 2, so the iPhone has to renumber its own. The announced removal still names the old number. The edit is gone on the iPhone, but shows on every other device, where the removal hides the other edit 2 instead.
- **Recommendation:** The renumbered change also removes its own new tag if that is already dead on this device. Then the edit stays deleted everywhere. The other edit 2 can still be hidden.
- **What it gives up:** One more rule for a case that needs two databases that wrote different changes under one seq.
- **Alternatives:** Accept the mismatch. Or stop the renumbering, which would prevent every write on that copy until a recovery procedure exists.
- **Checked:** A second agent produced the case with the engines. The recommended rule was run only for changes that [remove themselves](../storage-sync-verification.md#when-only-a-conflict-renumbers) after a loss, not for a difference in the bucket.
- **Details:** [Proof and Swift reproduction](../storage-sync-verification.md#renumbering-a-pending-add).

### two-segments-one-seq

- **New:** Suggest 2
- **Question:** What does a reader do when the bucket holds two different changes of one device id under one seq, at or below the head?
- **The text assumes:** Nothing beyond the copy marker, which is the stated defence. A compactor that sees both refuses the block and adds `copy diverged`.
- **How it can still happen:** Two databases have to be in use at once under one id. The marker catches ordinary copies, restored backups and moves to another device, and a restored disk leaves one database in use. What is left is a cloned virtual machine or volume where both sides are used, a file copy in the milliseconds before an edit is flushed followed by a power failure, a disk that loses what it reported as written, and a bug.
- **Example:** You clone a Mac virtual machine that has the graph, and use both. Each makes its own edit 41: "buy milk" and "call Anna". Your iPhone reads one of them. Your iPad may read the other, and then gets it twice, since the clone sends it again under a new id. The iPad never shows "buy milk".
- **Recommendation:** Go on, and say so. The reader applies the first valid segment in name order that covers the seq, and adds the existing `copy diverged` notice. A database that takes a new id because of the difference adds the same notice if the bucket holds both changes. That also covers an own change that differs at or below `uploaded_seq`: the database treats itself as a copy. The notice names the device and the seq, and suggests a rebuild from the remote on each device. Later edits go on syncing.
- **What it gives up:** The devices stay different until you rebuild them, and one of the edits may have to be made again. A reader that sees [only the wrong change](copies-and-device-identity.md) says nothing, which is accepted already. Compaction leaves that block unmerged for good.
- **Alternatives:** Say nothing, which needs no rule. Or stop applying that device's changes at the seq. That needs a way to go on, which doesn't exist, and devices still differ. Either can be added later without a format change.
- **Decisive premise:** Since every edit is flushed and pending changes keep their id, only two databases in use at once under one id can cause this, apart from faults outside the protocol ([`one_name`](../storage-sync-verification.md#when-only-a-conflict-renumbers), which assumes that a copy is noticed). An agent ran the engines with 4,000 runs per case: copies that the marker catches never led here, nor did restored disks. Clones in use led to a conflict in 513 runs, and to devices that differ for good in 152. The recommended notices appeared in all 152. Stopping instead left 201 runs with devices that differ.
- **Not checked:** The repair by rebuilding was reasoned through, not run. Nobody tested whether a cloned virtual machine keeps the marker. Those runs aren't in the repository.
- **Details:** [a conflict split across pages](../storage-sync-verification.md#a-conflict-split-across-pages), which only makes the notice less certain, and the [upload and identity model](../storage-sync-drafts/upload-identity-model/model.py).

### lost-operations-retire-first

- **Depends on:** It falls away if the changes [wait](#renumber-after-lost-changes).
- **New:** Suggest 2. The wrong order can duplicate edits.
- **Question:** When a device goes on under a new id because it no longer holds its own lost operations, does it retire its old id before it takes the new one?
- **The text assumes:** No. It takes the new id first and then retires the old one.
- **Example:** The iPhone sends a status with head 4 and gets no reply. It then finds that the bucket lost its change 1, which it no longer has. It moves changes 2 to 4 to a new id. The delayed status write arrives after that, and announces 2 to 4 under the old id too. If a device removes one of those edits having seen only one copy, the edit comes back.
- **Recommendation:** Yes. Record the intention, retire the old id, read the head it ended at, and then go on exactly as in a rejoin. A retired status makes the delayed write fail, so the head can't rise under the split. A separate step for retiring the old id afterwards is then not needed.
- **What it gives up:** The device keeps its pending changes waiting if it goes offline between finding the loss and retiring the old id. If the old status is missing, it first creates a retired one with head 0. Otherwise a delayed write could still create a live status that announces the old copies. The recorded intention must also be told apart from a retirement by the user, which never leads to an automatic rejoin.
- **Alternative:** Keep the order, and accept a rare duplicate.
- **Decisive premise:** A status write is conditional on the version that its writer read ([who writes a status](devices-and-the-directory.md#who-writes-a-status)), so a retirement makes every earlier unanswered write fail. A second agent confirmed this. A restore or merge may still raise the retired head later.
- **Details:** [whole engines against one bucket](../storage-sync-verification.md#whole-engines-against-one-bucket), [when the remote lacks own operations](copies-and-device-identity.md#when-the-remote-lacks-own-operations).

### invalid-own-operation-repair

- **New:** Suggest 2, since uploads stop until it is repaired
- **Question:** How is an own operation repaired that the engine finds invalid before uploading it? The repair can't write other bytes under the same seq, because an operation has [one encoding](operations.md#comparing-operations): an export or a file copy made earlier may hold the old bytes, and a later restore or merge would refuse. Later own operations may also list the invalid one's tags, and the tables hold its effect.
- **The text assumes:** uploads stop and the error is recorded. There is no repair.
- **Example:** A bug in `ge` writes an invalid change 7 on the Mac. The Mac shows its effect, but uploads nothing from 7 on, so the iPhone sees no more edits from the Mac.
- **Recommendation:** Upload it as it is, and rebuild the Mac's tables from its log, where an invalid change has no effect. Every reader already applies such a change as nothing, so all devices agree and the later edits go out at once. The user gets a notice that names the lost edit, as far as it can be read. The engine looks for such changes before anything else, since a copy may have uploaded one already. It checks every change that it uploads, also those that a [copied local graph](copies-and-device-identity.md#copies-of-a-local-graph) took over from the original.
- **What it gives up:** An iPhone without the full log has to rebuild from a snapshot, which needs the network. The invalid bytes stay in the history for good. It relies on every program judging validity alike, which is [permanent](unknown-and-invalid-operations.md#invalid-operations) in any case. A change whose version, device and seq can't be read, that names another device or seq, or that is too large for a segment can't be sent this way and still stops uploads, since it would make its whole segment invalid. The wrong effect stays visible until the rebuild has run, which can be [refused for a while](rebuilding-and-recovery.md#rebuilding).
- **Alternative:** Drop it and give the later changes a new id, as for a copy. Then a copy or an export can bring a deleted edit back.
- **Decisive premise:** A reader [applies an invalid operation as nothing](unknown-and-invalid-operations.md#invalid-operations), and the version vector advances past it. A second agent repeated the runs in small samples, also with the current rebuild. In 24,000 [runs with invalid changes](../storage-sync-verification.md#operations-that-a-program-cant-use), sending them never failed. Renumbering brought a deleted edit back in 33.
- **Details:** this specification and the runs. An Astra review raised it.

### resuming-history-upload

- **New:** Suggest 2. Shared edits can remain invisible, or the engine can upload another device's history without a request.
- **Question:** When a local graph with shared history switches to synced, how does a restart know the user still wants that history uploaded?
- **The text assumes:** The engine finishes the switch in the background. `history_upload` covers only restores and unions. If the engine clears the directory gate and crashes before publishing A's inherited edits, the [ordinary reconciliation rules](processes-on-one-device.md#what-the-engine-reconciles) don't schedule that work. Just looking for missing foreign segments would also repair an unrelated loss without permission.
- **Recommendation:** Set `history_upload` to `switch` in the same transaction that switches modes. Protect the source rows even before the gate clears. Still wait for the gate before uploading. On restart check the same target for those operations, directory entries and statuses. That costs reads but needs no progress counter if the source stays fixed. Clear the job only after confirmation. Recording it in a separate transaction after the gate leaves a crash window.
- **Cost:** If the gate stops at [`graph-already-exists`](#add-existing-graph), this keeps the rows and blocks turning off the full log until recovery. The SQLite check covers the local commits. The model of uploads starts after successful creation.
- **Details:** [Checked restarts and limits](../storage-sync-verification.md#resuming-a-history-upload), [switching](local-database.md#modes), [upload scope](discovery-and-upload.md#uploads-of-history).

### history-upload-downloads

- **New:** Suggest 2. A restart can upload another device's history that nobody asked it to.
- **Question:** Does a device wait to download from the target until `history_upload` is cleared?
- **The text assumes:** A merging device downloads the target's operations after it has written the statuses. Whether the job is cleared before that is not stated. Nothing orders a switch's upload against discovery, or against backfill if the user turns the full log on.
- **Recommendation:** Yes, for merges and switches, in one rule. The rows of other devices in `op` then stay exactly the source's until the job ends, and a restart can go by them. Clients can still add own rows, so [the source's own end](#union-history-boundary) is a separate question. The device sees no changes from the target during a long upload.
- **Alternatives:** Save the exact set of rows with the job, which allows downloading at once but needs more stored state. A largest seq or a gapless prefix for each device is not enough, because a source can hold 1 and 3 without 2.
- **Decisive premise:** Nothing stored tells the source's rows from rows downloaded later. `history_upload` holds only the kind of job ([sync state](local-database.md#sync-state)), and an `op` row has no field for where it came from ([schema](local-database.md#schema)). If the job recorded its rows, the wait wouldn't be needed. No second agent has checked this yet.
- **Not covered:** A restore runs on a device that already syncs its remote, so its rows can't be told apart this way.
- **Details:** [The checked rules](../storage-sync-verification.md#which-rows-a-restart-may-upload), [remembering a switch](#resuming-history-upload), [merging graphs](rebuilding-and-recovery.md#merging-graphs).

### switch-after-restore

- **New:** Suggest 2. A deleted edit can come back after a move. It needs only a yes.
- **Question:** When a graph moves to another bucket, do the other devices get their new settings only after the first restore into it has finished?
- **The text assumes:** nothing. Its [steps](rebuilding-and-recovery.md#restoring-a-remote) name the restore first, but don't say to wait for its end.
- **Example:** The iPhone's last upload to the old bucket succeeded, but you paused it before it learned so. It still counts the edit as unsent, and the Mac has it. The Mac is still uploading into the new bucket when you change the iPhone's settings. The iPhone finds that its earlier changes are missing there. It no longer holds them, so it takes a new id and sends the edit under that. The Mac then uploads the same edit under the old id. If you delete the edit on a device that has seen only one of the two, it comes back.
- **Recommendation:** Yes. The steps say so, and the restore's report ends with "you can now change the settings on your other devices".
- **What it gives up:** You wait for the first upload, which can take a while for a large graph. Nothing stops you from going ahead anyway.
- **Alternative:** Say nothing, and accept the rare case.
- **Decisive premise:** In 24,000 [runs of moves](../storage-sync-verification.md#moving-a-graph-to-another-bucket) from an up-to-date device, a deleted edit came back in 31 under the text's rules, and in none if the others waited. A second agent repeated the counts and found that all 31 had an upload whose success the device hadn't recorded.
- **Details:** [the runs](../storage-sync-verification.md#moving-a-graph-to-another-bucket).

### move-from-synced-device

- **New:** Suggest 2. Edits can go missing in an ordinary move.
- **Question:** Before a graph moves to another bucket, must the device that restores into the new one hold the complete log, and have applied everything from the old one?
- **The text assumes:** nothing. The [steps for moving](rebuilding-and-recovery.md#restoring-a-remote) say to pause the other devices, change the settings on one device and restore from it.
- **Example:** The iPhone sends 5 edits to the old bucket and is then paused. The Mac hasn't downloaded them, and moves the graph. The iPhone keeps only recent changes, so it no longer has the 5 edits. They are in the old bucket only. The iPhone still shows them, and the Mac never does.
- **Recommendation:** Yes, and let the program check it. When you change the settings on that device, it reads the old bucket once more, after the other devices have stopped. It reads every status, also those of retired devices, downloads and applies what it lacks, blobs included, and refuses to go on if it can't. A change that waits for the clock or an upgrade stops it too, unless [a restore uploads waiting changes](#restore-waiting-changes). The complete log is needed here even if [other restores do without](#restore-needs-complete-log), since the new bucket starts empty.
- **What it gives up:** With this check, you can't move away from a bucket that you can no longer reach, or that has lost changes or blobs for good. An option to go on anyway covers that, and says what may be missing.
- **Alternative:** Copy the objects to the new bucket with a tool, as when putting a copy back, and then change every device's settings. That needs no complete log and brings the blobs along, but it needs a tool outside the program.
- **Decisive premise:** A device that doesn't keep the full log [deletes changes once they are announced](local-database.md). In [runs of moves](../storage-sync-verification.md#moving-a-graph-to-another-bucket), 8,773 of 24,000 lose sight of edits if the first device may lack some. None fail with this rule, if the others also [change their settings only after the restore](#switch-after-restore). A second agent confirmed the case in the text. It added the blobs, since a restore [uploads only those that the device holds](rebuilding-and-recovery.md#restoring-a-remote). The runs leave them out. A further check found that changes that wait on the first device are missing too, in 5,700 of 24,000 runs.
- **Details:** [the runs](../storage-sync-verification.md#moving-a-graph-to-another-bucket).

### remote-change-bookkeeping

- **New:** Suggest 2
- **Question:** If a graph moves or merges into another remote, what happens to the state recorded for the old one? This includes `status_etag` and the heads and ETags in `device`. A head kept from the old remote may be above the new remote's, so the device could apply operations that aren't announced there. But a restore or union still needs the names and retirements in `device`.
- **The text assumes:** Only that a merge resets `uploaded_seq` and `uploaded_key`. Otherwise nothing.
- **Checked:** Both keeping and clearing the rows pass the [runs that merge graphs](../storage-sync-verification.md#merging-graphs-with-whole-engines) and the [runs that move one](../storage-sync-verification.md#moving-a-graph-to-another-bucket).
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

- **New:** Suggest 2. Ask it together with [invalid-own-operation-repair](#invalid-own-operation-repair).
- **Question:** When a newer version of a program writes a kind of change that older versions can't read, may the older versions on the same device still open that graph?
- **The text assumes:** Yes. What the older version then does with such a change that hasn't been sent yet is not stated.
- **Example:** On the Mac, `ge` is already the new version, and the sync service is still the old one. With `ge` you add a photo in a way that only the new version knows. The old service finds the change and can't read it. The same happens if you go back to an older version of the app before the device has synced.
- **Recommendation:** No. A program raises the database's schema version before it first writes a change with a new format version, kind or key. An older program then [refuses to open the graph](local-database.md) and says that it needs an update. So no program ever has to upload, judge, renumber or replay an own change that it can't read. Version 1 already refuses such a database, so it needs nothing new.
- **What it gives up:** After the new version has written such a change, the older programs on that device can't even read the graph until they are updated, and the device doesn't sync if one of them is the sync service. Going back to an older version means setting the device up again from the bucket. Other devices aren't affected: they [defer changes](unknown-and-invalid-operations.md) that they can't read.
- **Alternatives:** The older version uploads the change as it is. Then a bug in the change shows only after the upgrade, and the change can go out without its blob, so the program has to upload every blob that it holds, record which changes it sent unread, judge them later and rebuild. Or the older version waits, and nothing else that the device writes goes out either. Letting later edits go out alone can delete another device's edit.
- **Decisive premise:** A program [refuses a database whose `user_version` is newer than it knows](local-database.md). A second agent ran the alternatives: 151 of 4,000 runs ended with devices that disagree if the older program uploads changes that it can't judge, and in 293 of 1,500 the bucket lacked a blob if it uploads them alone.
- **Not checked:** The recommendation itself, which follows from that premise.
- **Details:** [the runs](../storage-sync-verification.md#operations-that-a-program-cant-use), [decision log, newer-format segments](../storage-sync-decisions.md#devices-and-discovery-batch-5).

### missing-own-status

- **New:** Suggest 2. Needs only a yes. Publishing a head across missing history can block later edits.
- **Question:** When discovery or a reread confirms that a device's own status is absent, including after a 404, does that trigger the check for lost own operations before it [recreates the status](devices-and-the-directory.md#who-writes-a-status)?
- **The text assumes:** Yes. The engine already checks at start. [D10](../storage-sync-decisions.md#devices-and-discovery-batch-5) covers a refused write with a readable head at or below `uploaded_seq`. Here there is no head to compare. A conditional create protects against a racing restore while its status stays present.
- **Example:** With 120 recorded but segments 101 to 120 gone, recreating at 120 first announces a gap. A device that still holds them repairs the remote. One that pruned them [changes id](../storage-sync-decisions.md#the-operation-log-as-the-definitive-copy) if it detects the loss. It can miss a loss in the middle. Even a complete local log through 100 cannot reveal that a different copy announced 120 if all evidence above 100 vanished.
- **Details:** [Checked cases](../storage-sync-verification.md#recreating-a-missing-status) `own-rush`, `own-full`, `own-transit`, `own-middle` and the last example in Absent.lean. [Lost own operations](copies-and-device-identity.md#when-the-remote-lacks-own-operations), [the equal-head case](#lost-operations-trigger).

### recreated-head

- **New:** Suggest 2. A retirement can preserve a lower head. A restore or union may raise it later. Rejoining can also send the same edits under a new id.
- **Question:** How far should the first live status after a loss announce when the writer has a cut beyond `uploaded_seq`?
- **The text assumes:** The [own-remote check](copies-and-device-identity.md#the-own-remote-check) announces confirmed operations, but the order matters. With 2 recorded, a lost reply for head 3 and segments 1 and 3 remaining, the [repair step](copies-and-device-identity.md#when-the-remote-lacks-own-operations) suggests recreating at 2 after replacing segment 2. A retirement between that write and announcing 3 can keep the retired head at 2.
- **Recommendation:** Change repair step 2 to recreate at the last contiguous matching operation confirmed after the repair, without waiting for further uploads. Announcing through 3 at once removes the window without a second status write.
- **Alternative:** Upload through the active cut before recreating. If segment 3 is missing too, this avoids exposing 2 temporarily, assuming this device holds every previously announced operation through the cut. It delays making 1 and 2 visible if a later upload stalls. No choice based on this writer's log alone recovers operations that only a different copy held.
- **Details:** [Checked interleavings and limits](../storage-sync-verification.md#recreating-a-missing-status), especially `own-retire-window`, `own-repair-confirm` and `own-stage`.

### compaction-design-base

- **New:** Suggest 2, before any engine merges or deletes segments; it needs only a yes
- **Question:** Are the main choices of the compaction design right? They are: build blocks only from segments opened in the same pass; delete a segment only when segments of a larger span hold all its operations; build snapshots from a log in a scratch database. The decision log says they are carried into the draft "but not decided", and they are not a numbered question. A wrong deletion rule could lose history.
- **The text assumes:** all of them. (The fan-in, and how and by whom snapshots are built, are separate choices. The 4 MiB cap has its own question.)
- **Checked:** the [compaction model](../storage-sync-drafts/compaction-model/model.py) ([output](../storage-sync-drafts/compaction-model/output.txt)) found two ways the draft's deletion rule lost history, both raised first by an Astra review. Three segments of one range, trimmed at different operations, each outranked the others when "strictly more reduced at some operation" was enough, so one pass deleted all three; and a segment above the head, from an interrupted upload of history, justified deleting the only segment readers fetch. The text requires every witness to have a larger span and equal bytes, which rules out the first, and to end at or below the head. The model ran an earlier rule that also allowed trimmed forms and same-range witnesses. The text allows only some of the deletions that rule allowed. [Random runs of whole passes under the text's rules](../storage-sync-verification.md#compaction-with-delayed-writes) lost nothing either. Each rule that was dropped in a control made something go wrong, though not always a loss. A compactor that lists by name can still miss a differing upload between two pages, so it would need the grouped scan too. With both fixes, the model found no loss in exhaustive checks of one range and in random runs with trimmers, stale passes, crashes and mixed fan-ins. It doesn't model keys, diverged copies or the trimming conditions. A candidate [grouped-end scan](../storage-sync-verification.md#scanning-complete-end-groups) also requires each deletion witness to have the same or a later segment end so rank alone cannot move a surviving copy behind the scan cursor, with real provider pagination during writes unverified. A head below the end of a surviving merged segment, which a restore that writes a lost status or a copied-back old status can leave, can strand readers that skip a segment ending above the head (`restored-head-inside-segment`).
- **Details:** [compaction, Part 1](../storage-sync-drafts/compaction-v2.md#part-1-specification-text) and [Part 4](../storage-sync-drafts/compaction-v2.md#part-4-failure-and-concurrency-for-what-is-new)

### restored-head-inside-segment

- **New:** Suggest 2: new devices can be held back without end
- **Question:** A restore can write a head that falls inside a merged segment. For example, the bucket lost a status but kept its segments, and the restorer holds less than the bucket. Readers don't fetch a segment that ends above the head, and the restore uploads nothing because the operations are already there. New devices then stop before that segment. Copying an old status back has the same effect. Should a restore upload the operations up to the head again as their own segment, or should readers fetch a segment that spans the head and apply only the operations through it? What about copied-back statuses?
- **The text assumes:** readers never fetch a segment that ends above the head, so these devices wait until the head is raised past the segment's end. There is no other rule. [A stale compactor can delete a restored prefix](../storage-sync-verification.md#a-restored-head-inside-a-block) even if the restorer ensured a segment ended at the new head. Opening a crossing segment would permit catch-up when all overlapping operations agree. It would also make an interrupted upload a possible source for the prefix, and one that conflicts would stop readers although nobody announced it. In return, [a reader that compares everything it finds](../storage-sync-verification.md#scanning-complete-end-groups) no longer depends on heads that never fall. [Agreement among all operations seen in one scan](../storage-sync-verification.md#a-conflict-split-across-pages) can miss [a conflicting upload](#two-segments-one-seq).
- **Checked:** It also happens in [runs of whole engines](../storage-sync-verification.md#whole-engines-against-one-bucket) when a change waits for the clock on the restoring device and an earlier one in the same segment doesn't. Uploading the operations again as a segment that ends at the head lets readers go on. In one of two runs that was enough. In the other, a device had already applied a later change that the restored head no longer covered.
- **Details:** [compaction, History is complete](../storage-sync-drafts/compaction-v2.md#object-storage-compaction-and-snapshots-replaces-compaction-not-in-version-1-of-the-implementation) and [Discovery after compaction](../storage-sync-drafts/compaction-v2.md#discovery-after-compaction-amendment-to-discovery)

### restored-status-fields

- **New:** Suggest 2
- **Question:** What should the required fields of a status written by a restore or a union contain when the writer lacks the values? This covers the version vector, the name, the program text, and the time and device of the retirement. The vector matters for a live status, because it feeds the conditions for trimming and collection. A union writes retired statuses for ids it may know nothing about, such as a local copy's original.
- **The text assumes:** names and retirements from the writer's `device` table, and the decided program text for a restore. It leaves the version vector unspecified, and for unknown devices the name, the retirement fields and a union's program text.
- **Details:** [devices, section 2](../storage-sync-drafts/devices.md#2-the-status-object-new-subsection-under-object-storage), [decision log, Devices and discovery](../storage-sync-decisions.md#devices-and-discovery-batch-5)

### divergence-over-lost-range

- **New:** Suggest 2, since devices end up with different data for good
- **Question:** What happens when a restore, a merge or a device's own repair brings a different history of a device id over a range that the remote has lost, but that other devices applied before it was lost? For example, the remote lost a device's operations from seq 96 on while its head says 100, and a power-loss rollback left a copy with other operations at 96 to 100. The restore or merge compares only seqs that both sides hold, finds no difference and uploads its own 96 onward. Devices that applied the old 96 to 100 skip the new ones as duplicates and apply 101 onward on top of the old history, while a device that joins later gets the new ones.
- **The text assumes:** nothing detects or prevents it. The refusal at two histories of one device id covers only seqs that both sides hold. The same holds between two restores that run at once from logs that differ over the lost range: each compares only with the remote, both may upload their own operation at 96, and a reader takes whichever segment it lists first, even if no device had applied the old 96. A snapshot built before the loss also keeps the old state: a new device that loads it and backfills the restored 96 holds a log that replays to a different state from its tables. Even a [matching snapshot](../storage-sync-verification.md#a-missing-operation-behind-a-surviving-snapshot) can hide a change to an earlier, replaced version. The own-remote check meets the same case when its status's head is above the operations that valid segments confirm: the device can't tell its own announcement whose segment was lost, which it should upload again, from a copy's, which other devices may have applied. Even without a lost range, [competing local-copy merges](../storage-sync-verification.md#same-id-conflicts-with-a-working-marker) can pass preflight while the prefix is still empty and leave differing segments under one id.
- **Details:** [Rebuilding and recovery: Restoring a remote](rebuilding-and-recovery.md#restoring-a-remote) (step 2) and [Merging graphs](rebuilding-and-recovery.md#merging-graphs) (step 1), [Copies of a local graph](copies-and-device-identity.md#copies-of-a-local-graph), [Receiving](writing-and-applying-changes.md#receiving), [decision log, Groups question 8](../storage-sync-decisions.md#the-operation-log-as-the-definitive-copy), [analysis of 2026-12, C](../storage-sync-drafts/groups-questions-2026-12.md#c-what-detecting-two-histories-downloads)

### rollout

- **Question:** What must the first version that syncs real data be able to do with a compacted remote, and in what order are snapshot building and merging added? It is a question of order, not of design.
- **The text assumes:** The first version can read a compacted remote. Building snapshots comes next, and then merging and deleting segments.
- **Details:** [compaction question 11](../storage-sync-drafts/compaction-v2.md#11-rollout-old-question-13)

### nfc-unassigned-code-points

- **New:** Suggest 2
- **Question:** Is it acceptable that two implementations may normalize a text differently, if one doesn't know some of its code points yet? They would store different labels for one typed text. It is part of review question 10, taken out of group 4 because it affects stored data and devices could differ.
- **The text assumes:** It is accepted.
- **Details:** [review question 10](../storage-sync-drafts/review-findings-questions.md#10-what-bytes-count-as-a-labels-text-when-it-is-edited-by-hand)

### renumber-after-lost-changes

- **New:** Suggest 1. On 2026-12-23, the owner chose waiting for a loss that a rebuild finds, as the safer rule to start with, to be relaxed if it turns out to be frustrating. This asks the same outside a rebuild.
- **Question:** The bucket lost changes that this device sent earlier and no longer has. Do the changes that it hasn't sent yet wait until someone restores the lost ones, or go out at once under a new id?
- **The text assumes:** For a copy or a rejoined device, whose changes wait under an earlier id, that they [wait](copies-and-device-identity.md#changes-that-wait-under-an-earlier-id). For the device's own loss, nothing. It takes a new id either way, so that new edits go out.
- **Example:** The bucket lost the iPhone's change 8, and the iPhone keeps only recent changes. It holds changes 9 and 10, which it hasn't sent. Under its old id, no device could read them until someone brings change 8 back.
- **Recommendation:** Wait. The iPhone goes on under a new id, so new edits reach the other devices. 9 and 10 stay on the iPhone, with a notice, until a device or an export brings 8 back. If nobody has it, a command sends them under the new id after all. That is the rule that copies already follow, so there is one rule for changes behind a gap.
- **What it gives up:** Until the restore, no other device shows 9 and 10, and they are lost if the iPhone is lost. Other devices can meanwhile show an older version of a node's data beside the newest one. New edits that build on 9 and 10 can arrive before them. The other devices can't tell that something is missing. And the iPhone can't rebuild its database from a snapshot or the bucket while they wait.
- **Alternatives:** Send them under the new id at once. Your edits arrive without waiting, but an edit can exist under both ids if a copy or a later restore also brings back the old one. If you delete it in between, it comes back. The device then also has to [retire its old id first](#lost-operations-retire-first), and has to split at the highest of `uploaded_seq`, the retired head and the head in its own `device` row, or a lost reply duplicates edits. Or send them at once, and let each change also remove itself under the old id. That prevents more than half of the cases, but can hide a different edit after a disk is restored. Either can be added later without a format change.
- **The command:** It gives the waiting changes the next seqs of the current id. Each also has to remove itself under the old id, and under the new one if it is already deleted here. Otherwise a deleted edit comes back on the other devices, at once or after a later restore ([the runs](../storage-sync-verification.md#when-only-a-conflict-renumbers)).
- **Decisive premise:** In 24,000 [runs with every fault at once](../storage-sync-verification.md#when-only-a-conflict-renumbers), a deleted edit came back in 51 if the changes are renumbered, in 20 if they also remove themselves, and in none if they wait. In [merges and moves](../storage-sync-verification.md#when-only-a-conflict-renumbers) with losses it came back in 33 and 80, and in none if they wait. With [today's rebuild rules](../storage-sync-verification.md#rebuilds-that-catch-up) too, 53 fail with renumbering and none with waiting. In the runs with waiting, restores also [count what the bucket holds](#restored-head-from-bucket). If whole disks are restored too, 120 fail with waiting and 166 with renumbering. A second agent repeated the counts for renumbering and waiting.
- **Before a restore:** In [runs that nobody restores at first](../storage-sync-verification.md#before-anyone-restores), waiting hides more. Some device showed something wrong in 1,997 of 24,000 runs with waiting, and in 1,605 with renumbering. Devices that were wrong and couldn't tell numbered 1,420 and 54.
- **Also depends on it:** If changes behind a gap wait, a [log export](rebuilding-and-recovery.md#log-exports) can hold changes that aren't announced yet, so its cap can go, and [lost-operations-retire-first](#lost-operations-retire-first) falls away.
- **Details:** [the runs](../storage-sync-verification.md#when-only-a-conflict-renumbers), [when the remote lacks own operations](copies-and-device-identity.md#when-the-remote-lacks-own-operations).

### captured-tags-after-new-identity

- **New:** Rare now that pending changes keep their id.
- **Question:** `vi` and the app list the versions they read before the user acted. If the bucket turns out to hold [a different change](copies-and-device-identity.md#when-the-bucket-holds-a-different-change) meanwhile, those tags may name renumbered operations, and the write kills nothing it meant to, or kills another copy's unrelated fact. Should a write that captured tags before its transaction check that none of them was renumbered, and refuse (keeping the edited text) or translate them?
- **The text assumes:** nothing about it.
- **Checked:** In [runs of whole engines](../storage-sync-verification.md#tags-that-a-user-read-earlier) where removals name tags read earlier, 119 of 24,000 with retired and rejoined devices bring a removed edit back if pending changes are renumbered, and none if they keep their id.
- **Details:** Astra review, round 1, finding 14. Its premise was confirmed by a second review (Astra, round 3) against the specification, the decision log and the drafts, not against code or a model.

### blob-collection-fence

- **New:** Suggest 2, since the writer rule is meant to let collection be added later
- **Question:** Is the version-1 writer rule (refer to a hash only when holding the blob or when it is current) enough for `ge blob gc` later? A device can copy a current hash by reference, then see the original version removed and publish a status that covers the removal before it announces its copy; a collector could then delete the only bytes. Does version 1 need a stronger rule now, or can collection add its own fence later?
- **The text assumes:** the writer rule as stated, with collection designed later.
- **Recommendation:** Keep the rule, and don't promise that collection will need nothing more. A way to collect exists in the simple case. A stricter writer rule could still be required of every device before collection is turned on, as an upgrade.
- **What it gives up:** Collection may have to wait until every device runs a newer program. A stricter rule now, that a device keeps the bytes of every blob it refers to until it has announced the reference, would remove most of these cases. It would stop you from copying a node's data while you are offline and haven't downloaded its blob.
- **Checked:** [A model of one blob and two devices](../storage-sync-verification.md#collecting-blobs-later). The conditions in the text can lose the only bytes. A collector is safe if it also waits until it has applied all that each status counts as that device's own, keeps the bytes, writes one more change, and drops them only when every status covers that change too. If a use turned up meanwhile, it uploads the blob again, so the blob can be missing for a while. This uses only what version-1 statuses already hold. It doesn't protect a retired device's edits if it rejoins later, or a device that joins later with a slow clock and still shows the old version.
- **With whole engines:** [Random runs](../storage-sync-verification.md#collecting-blobs-later) agree. The conditions in the text lost the only bytes in 58 of 24,000. The safe collector failed in 2, because it didn't know of a device that had no status yet. It failed in none if it refuses while the directory lists an id without a status. A device that joined and never wrote one then blocks collection until something can remove it. The runs confirm both cases that the collector doesn't protect.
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

### import-file-times

- **New:** From the owner's answer of 2026-12-23: "importing a folder should probably use mtimes of the files".
- **Question:** Does the node-file import write the modification time of a node's files as the node's modification time?
- **The text assumes:** No. A node gets its earliest instant from the date tree, and imported data has no time.
- **Recommendation:** None yet. First look at whether the modification times in the owner's graph are real, or were changed by copying, syncing or `fix`.
- **What it would need:** No format change for node times: a second add-node with the later time raises the modification time and leaves the creation time ([Node times](merge-semantics.md#node-times)). The time of a version in a conflict stays that of the import, since a set-data has no time field.
- **Related:** The import of an ordinary folder is [a question of its own](#folder-import-times).
- **Details:** [Importing node files](imports-types-and-migration.md), [import-creation-times](#import-creation-times).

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

### folder-import-times

- **New:** The owner answered on 2026-12-23 that a folder import uses both dates of its files, and added: "The node should be listed as modified at the time of the import though". That can mean the node that the folder goes into, or the imported nodes themselves.
- **Question:** Which nodes count as modified at the time of the import: only the node that you import the folder into, or the imported nodes too?
- **The text assumes:** Nothing. The import doesn't use the files' dates yet.
- **Example:** Today you import a folder with a photo that was created and last changed in 2019 into the node "Holidays". "Holidays" shows today as modified either way. The photo's node shows 2019 or today.
- **Recommendation:** Only the node that the folder goes into. The photo's node then shows 2019 for both, as in the answer that the owner chose.
- **What it gives up:** You can't find what you imported today by its date. The history still has the time of the import. If the creation date of "Holidays" isn't known, as for the start node, it becomes the day of the import.
- **What it needs:** No format change. The import is one change with the import flag, and gives each time in an add-node: the files' dates for files and folders, and the present time for "Holidays" and for new labels. Without the flag, [an edge raises both of its ends](merge-semantics.md#node-times), so a photo imported directly into "Holidays" would show today. Today only the import of node files [sets the flag](operations.md#the-import-flag), as the owner decided. If a file's modification time is older than its creation time, it becomes both, since the creation time is the earliest one given.
- **Alternative:** The imported nodes show 2019 as created and today as modified. That needs only the creation date of the files, no flag. The files' modification dates are then not kept, which departs from the answer that the owner chose.
- **Decisive premise:** A node has one creation time and one modification time, and an operation without the flag [raises the modification time](merge-semantics.md#node-times) of every node that it touches to its own time. So a node can't show both the file's modification date and that of the import.
- **Details:** [import-file-times](#import-file-times).

### union-history-boundary

- **New:** Suggest 4 for scheduling alone. This assumes all own operations are valid, have passed a durable cut and keep their blob checks and notices under either schedule. It also assumes later edits can actually upload. An [invalid later edit](#invalid-own-operation-repair) or an unreadable file can otherwise block the first status and delay shared history indefinitely. The [order of the first status and the first segment](../storage-sync-decisions.md#devices-and-discovery-batch-5) is policy.
- **Question:** Should a resumed union still send as history exactly the own operations through the last seq at its local step?
- **The text assumes:** Yes. A Mac merges with one own operation, then writes another. After a crash, the log and latest cut can look just as if both were there at the local step. `history_upload = 'union'` doesn't distinguish these histories.
- **Recommendation:** Save the last own seq in the local transaction, tied to the source device id. A later cut can then advance independently. After a change of identity, those operations [wait under the old id](copies-and-device-identity.md#changes-that-wait-under-an-earlier-id).
- **Alternative:** Allow a restart to take a fresh durable cut, including later edits. That avoids saving this number but can delay the first announcement and would change step 3. The checked example changes only the split. Keep the [rules for missing or unreadable blobs](blobs.md) on later writes even if the upload batches them with earlier ones.
- **Details:** [Merging graphs](rebuilding-and-recovery.md#merging-graphs), [the two cuts and the evidence needed to distinguish them](../storage-sync-verification.md#resuming-a-history-upload).

### evict-checks-bucket

- **New:** The verification work found it. Version 1 evicts nothing, so this can wait until eviction is designed.
- **Question:** Before a device evicts a blob, does it ask the bucket whether it still has it?
- **The text assumes:** No. It calls eviction safe at any time, except for the blobs of own operations that have yet to be uploaded.
- **Example:** The bucket lost a photo that only your iPhone still holds. The iPhone needs space and evicts it. Nobody has it any more.
- **Recommendation:** Yes, with one `HEAD` request per blob. If the bucket lacks the blob and a version still names it, the device keeps it and [uploads it](#missing-blob-uploads).
- **What it gives up:** A device can't evict while it is offline. The check doesn't help if the bucket loses the blob later, or holds a damaged object under its name.
- **Decisive premise:** The bucket can [lose objects](rebuilding-and-recovery.md#restoring-a-remote), and [the text](blobs.md#collection-and-eviction) has no check. In 24,000 [runs with losses](../storage-sync-verification.md#blobs-with-whole-engines), 2,098 ended with a blob that nobody holds, and none with the check. The bucket lost only blobs that some device still held.
- **Details:** [Collection and eviction](blobs.md#collection-and-eviction).

### own-check-while-running

- **New:** The verification work found it.
- **Question:** Does an engine that runs for weeks look again whether the bucket still has its own changes?
- **The text assumes:** No. It looks when it starts, and after its status was changed or a write of it was refused.
- **Example:** The bucket loses some of the Mac's changes. The iPhone reports a gap, and the Mac still holds what is missing. But the Mac's sync service has been running since last month, so it repairs them only after its next start.
- **Recommendation:** Yes, with the [occasional format check](discovery-and-upload.md#the-occasional-format-check). A device with the full log lists its own prefix, as at a start.
- **What it gives up:** One request per 1,000 segment names each time.
- **Alternative:** Leave it to a restart, and have the notice about a gap name the device whose changes are missing.
- **Decisive premise:** [The own-remote check](copies-and-device-identity.md#the-own-remote-check) lists when it runs. In 24,000 [runs with losses](../storage-sync-verification.md#before-anyone-restores), some device showed something wrong in 2,729 if engines kept running, and in 1,605 if they restarted, which runs the same check.
- **Details:** [When the remote lacks own operations](copies-and-device-identity.md#when-the-remote-lacks-own-operations).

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
- **The text assumes:** The device tests only the incoming wall time. A receiver's clock is within the limit. A change exactly 60 seconds ahead with counter 2^32 − 1 passes, then that clock is 60.001 seconds ahead. With counter 2^32 − 2, the next local edit can cause the same carry. The stated clock bound in decision 4.1 therefore needs clarification. Keeping the steps as written preserves causal order and can delay that edit on a peer. A strict bound would also require guarding local writes, with a potentially longer wait if the physical clock moved back. Clamping the clock can break causal order.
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
- **Question:** A snapshot can open correctly but hold bad rows, for example from a faulty builder. Every load skips it, but building and pruning read only its first chunks, so they count it as usable. No builder replaces it, and pruning may keep it and delete an older one that loads. Should an engine that finds bad rows delete the snapshot too, or remember that it is unusable?
- **The text assumes:** It is skipped and stays. An object that fails to open is deleted.
- **Details:** [Checking a snapshot](compaction-and-snapshots.md#checking-a-snapshot). Astra review, round 1, finding 24.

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
