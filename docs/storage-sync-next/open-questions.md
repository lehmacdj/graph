# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

## Before the format is frozen

A wrong answer here needs a new format version. Some of these need only a yes.

No question is left in this group.

## Before real data syncs

No format change, but devices could disagree, or data could be lost. Some of these need only a yes before such operations enter real history.

**Conversations.** These are the sittings to ask this group in, in order. An agent proposed the grouping. Later ones may change as answers settle their questions. Agents settle the entries that concern only internal correctness (see [Choices made by agents](choices-made-by-agents.md)), and the rest goes to the owner.

1. **Copies and the full history.** [claim-before-upload](#claim-before-upload), [add-existing-graph](#add-existing-graph), [full-log-off-deletes](#full-log-off-deletes).
2. **Two histories under one id, and compaction.** [divergence-over-lost-range](#divergence-over-lost-range), [compaction-design-base](#compaction-design-base), [rollout](#rollout).
3. **Merging graphs and exports.** [merge-with-waiting-changes](#merge-with-waiting-changes), [merge-leaves-old-remote](#merge-leaves-old-remote), [export-into-new-directory](#export-into-new-directory).
4. **Upgrades and safety margins.** [blob-collection-fence](#blob-collection-fence), [nfc-unassigned-code-points](#nfc-unassigned-code-points).






### add-existing-graph

- **Question:** Someone copies a local graph to a second Mac, edits both, and turns on sync on each. What can the second one do, since the bucket holds the graph already?
- **The text assumes:** `ge sync add` stops with `graph-already-exists`, and its edits stay on that Mac. If the original was first, the copy could have used `ge sync join --merge` instead. If the copy was first, it has published the original's device id, and a merge [refuses a source whose id the target knows](rebuilding-and-recovery.md#merging-graphs). Once the second `add` has run, a merge fails in either order, since the graph counts as synced already and [`first_sync_pending`](encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged) stays set.
- **Recommendation:** `add` looks into the bucket before it changes anything, and if the graph is there, it refuses and prints the `join --merge` command. The gate stays for races. `join --merge` accepts a graph that is stopped at the gate, and clears the flag. If the target knows the source's own id, the merge first takes a new id and keeps the old edits as shared history.
- **What it gives up:** It relaxes the owner's decision that such a merge is refused, which said that support can be added later. The Mac shows as a new device.
- **Alternatives:** `add` merges by itself, which does something irreversible unasked. Or `add` gives the graph a new id, which leaves two graphs. Or no change: the way out is then an export, a restore into a new directory, copying the blobs by hand and a merge.
- **Decisive premise:** The refusal in [Merging graphs](rebuilding-and-recovery.md#merging-graphs). An agent ran 3,000 merges of a graph and its copy, one after the other. None failed or left a database behind, and with the refusal about half did. The runs leave out blobs, keys, the gate, and merges at the same time.
- **Details:** [operation log question 10](../storage-sync-drafts/oplog-v2.md#10-switching-to-synced-when-the-remote-already-holds-a-graph-of-that-id).

### full-log-off-deletes

- **Question:** Can a device that keeps the full history stop keeping it in version 1?
- **The text assumes:** Yes. After a confirmation, it deletes the history that it holds.
- **Example:** An old iPhone is gone, and the bucket has lost its changes 600 to 700 without anyone noticing. The Mac holds the only copy. The user turns the setting off to save space, and the Mac deletes them.
- **Recommendation:** No. The setting can be turned on, but not off. No switch then destroys the last copy. Turning it off can be added later without a format change.
- **What it gives up:** The space, about 24 MB for the owner's graph now and 175 to 225 MB after ten years, by the draft's estimate. An iPhone that turns it on keeps it, unless the graph is set up again there. It narrows the owner's decision that each device chooses.
- **Alternatives:** Compare the history with the bucket first, as a restore does, and delete nothing if something is missing. It downloads the log once. Or delete after the confirmation, as the text says, although the user doesn't know about the loss.
- **Decisive premise:** The log stays small ([the draft's numbers](../storage-sync-drafts/oplog-v2.md)). A device checks only its own changes in the bucket, so nobody notices the loss of a gone device's changes. An agent checked both against the text. The growth is simulated.
- **Details:** [operation log question 1](../storage-sync-drafts/oplog-v2.md#1-the-full-log-setting-its-name-its-controls-and-turning-it-off).

### export-into-new-directory

- **New:** It is in group 4 as half of operation log question 7; suggest 2
- **Question:** Does `ge sync restore <new dir> --from <export>` make a local graph? If so, how does it handle gaps, operations ahead of the clock or waiting for an upgrade, and devices that are alive and had announced more than the export holds? A local graph has no engine to retry deferred changes. Syncing it can leave out operations and publish heads that are too low, so this failed the conditions for an agent choice.
- **The text assumes:** It makes a local graph with a new device id, replays the export, and can be synced with `ge sync add` (reusing a single existing valid Keychain item for that graph id if one is present, or refusing with `ambiguous-graph-key` if several exist). The rules for the cases above are missing. Ordinary exports hold such cases too, since they include changes that wait in `deferred`. An older program could also make such a graph from an export that holds edits it can't read, and [the refusal of newer databases](local-database.md) doesn't cover that. So is how blobs that only the old directory holds reach the new one, which matters when this [finishes a merge](rebuilding-and-recovery.md#resuming-uploads-of-history).
- **Details:** [operation log question 7](../storage-sync-drafts/oplog-v2.md#7-graphs-without-a-remote-rebuilding-and-restoring-a-local-graph)

### merge-with-waiting-changes

- **New:** Suggest 2. A merge can lose edits without a word. Changing the answer later costs nothing stored.
- **Question:** What does a merge do if the source has downloaded changes that it can't apply yet?
- **The text assumes:** It empties `deferred`, and says nothing. The merged graph never gets these changes.
- **Example:** Your iPhone runs a newer version and sends 3 changes that the Mac can't read yet. The Mac keeps them for its next upgrade. Then you merge the Mac's graph into another one. The 3 changes are gone from the merged graph, and nothing told you.
- **Recommendation:** The merge refuses while changes wait, and names them and why they wait: for an upgrade, for the clock, or behind a missing change. Usually you upgrade or wait, and merge again. You can also go on without them at your own risk. The local step checks this again.
- **What it gives up:** One more question in a rare case. Changes that the source never downloaded aren't covered.
- **Alternatives:** A plain refusal is simpler, and can be relaxed later. But if nobody holds the missing change any more, that graph can never be merged. Or a warning while the merge goes on, which can't be undone when you read it. Uploading the waiting changes too can leave a gap in the target that nobody can fill.
- **Decisive premise:** Waiting changes are in `deferred`, not in `op` ([the log](local-database.md#the-log)), and a merge uploads `op` and [empties `deferred`](rebuilding-and-recovery.md#merging-graphs). Two agents read the text this way. The [runs that merge graphs](../storage-sync-verification.md#merging-graphs-with-whole-engines) don't count these changes as expected, so they don't show the loss.
- **Details:** [the runs](../storage-sync-verification.md#rules-for-restores-merges-and-renumbering).

### merge-leaves-old-remote

- **New:** Operation log question 9, listed in group 4; suggest 2
- **Question:** Before a synced source merges, does it upload its pending changes to its old remote, retire there, or do neither? The recommendation retires its id there and keeps using the id in the target. That breaks the decided rule that a device that has read its own status as retired never writes a live status under that id again. Doing nothing leaves its unannounced changes out of the old graph, so this failed the conditions for an agent choice. When merging into a new graph after total key loss, the source lacks the old graph's key and cannot upload to or retire in its old remote at all.
- **The text assumes:** nothing
- **Details:** [operation log question 9](../storage-sync-drafts/oplog-v2.md#9-what-a-merge-does-to-the-remote-the-graph-leaves)



### claim-before-upload

- **New:** From the owner's question of 2026-12-23: "how exactly do two different edits with the same id end up in the bucket? why can't ETAGs prevent it?"
- **Question:** Does a device claim the numbers of its edits in its status before it uploads them?
- **The text assumes:** No. It uploads a segment first and then writes its status. [Two databases with one id](copies-and-device-identity.md#two-histories-in-the-bucket) can so leave two different edits under one seq.
- **How it would work:** The status gets a list of (seq, hash of the operation) above the head, written under the usual condition before the upload. Nobody uploads an operation above the head unless the list holds exactly that one, and nobody replaces a claim. A device that finds a different claim is a copy, before it has uploaded anything.
- **Recommendation:** No, not in version 1. The case is rare, and readers must still be able to stop, since a bucket that loses a status loses the claims too. So claims would come on top of the present rules, and replace none.
- **What it gives up:** If two clones are used at once, you may have to clean up by hand.
- **Alternative:** Build it now. Every upload then needs a second status write and another round trip, 57% more status writes in the runs. Restores, merges and waiting changes have to follow the rule too.
- **Changing it later:** No new format version, since readers ignore a trailing element that they don't know. But every program that writes under the id has to follow the rule, so the version of the local database has to rise.
- **Decisive premise:** In 12,000 runs with clones in use, 1,325 ended in an announced conflict, and none with claims. In 3,000 runs in which a power failure followed a file copy, it was 66 and none. One agent ran this. The runs aren't in the repository.
- **Details:** this specification and the runs.



### compaction-design-base

- **New:** Suggest 2, before any engine merges or deletes segments; it needs only a yes
- **Question:** Are the main choices of the compaction design right? They are: build blocks only from segments opened in the same pass; delete a segment only when segments of a larger span hold all its operations; build snapshots from a log in a scratch database. The decision log says they are carried into the draft "but not decided", and they are not a numbered question. A wrong deletion rule could lose history.
- **The text assumes:** all of them. (The fan-in, and how and by whom snapshots are built, are separate choices. The 4 MiB cap has its own question.)
- **Checked:** the [compaction model](../storage-sync-drafts/compaction-model/model.py) ([output](../storage-sync-drafts/compaction-model/output.txt)) found two ways the draft's deletion rule lost history, both raised first by an Astra review. Three segments of one range, trimmed at different operations, each outranked the others when "strictly more reduced at some operation" was enough, so one pass deleted all three; and a segment above the head, from an interrupted upload of history, justified deleting the only segment readers fetch. The text requires every witness to have a larger span and equal bytes, which rules out the first, and to end at or below the head. The model ran an earlier rule that also allowed trimmed forms and same-range witnesses. The text allows only some of the deletions that rule allowed. [Random runs of whole passes under the text's rules](../storage-sync-verification.md#compaction-with-delayed-writes) lost nothing either. Each rule that was dropped in a control made something go wrong, though not always a loss. A compactor that lists by name can still miss a differing upload between two pages, so it would need the grouped scan too. With both fixes, the model found no loss in exhaustive checks of one range and in random runs with trimmers, stale passes, crashes and mixed fan-ins. It doesn't model keys, diverged copies or the trimming conditions. A candidate [grouped-end scan](../storage-sync-verification.md#scanning-complete-end-groups) also requires each deletion witness to have the same or a later segment end so rank alone cannot move a surviving copy behind the scan cursor, with real provider pagination during writes unverified. A head below the end of a surviving merged segment, which a restore that writes a lost status or a copied-back old status can leave, makes readers wait until the head is raised.
- **Details:** [compaction, Part 1](../storage-sync-drafts/compaction-v2.md#part-1-specification-text) and [Part 4](../storage-sync-drafts/compaction-v2.md#part-4-failure-and-concurrency-for-what-is-new)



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
- **Related:** For an ordinary folder, the modification time is that of the import, as the owner decided, and the file's own is [recorded in the log](operations.md#add-node) without being shown.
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


### evict-checks-bucket

- **New:** The verification work found it. Version 1 evicts nothing, so this can wait until eviction is designed.
- **Question:** Before a device evicts a blob, does it ask the bucket whether it still has it?
- **The text assumes:** No. It calls eviction safe at any time, except for the blobs of own operations that have yet to be uploaded.
- **Example:** The bucket lost a photo that only your iPhone still holds. The iPhone needs space and evicts it. Nobody has it any more.
- **Recommendation:** Yes, with one `HEAD` request per blob. If the bucket lacks the blob and a version still names it, the device keeps it and [uploads it](blobs.md#blobs-the-remote-lacks).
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

### giving-up-on-lost-changes

- **Question:** A device's unsent changes [wait behind a change that the bucket lost](copies-and-device-identity.md#changes-that-wait-under-an-earlier-id), and no device or export holds that one any more. How does the user have them sent after all?
- **The text assumes:** There is a command for it, which sends them under the current id. Nothing else about it is specified. Until it exists, the changes stay on that device. If the device needs [a rebuild](rebuilding-and-recovery.md#rebuilding), its graph stays read-only, since the rebuild waits for the lost change too.
- **What it has to solve:** A later restore must not bring an edit back twice, so each change also removes what it created under the old id. An edit that was deleted here must stay deleted on the other devices. The command must work during a rebuild that waits, also when the lost change is one of the current id. It has to say what happens to a waiting change that is invalid.
- **Checked:** A second agent added such a command to the [protocol engines](../storage-sync-verification.md#when-only-a-conflict-renumbers), where 9 of 16,807 runs brought a deleted edit back, and none of 6,198 without it. It traced three causes: a removal that names a tag read before the command ran, two copies that both run it, and a device that deleted the edit under its old tag meanwhile. In [separate runs](../storage-sync-verification.md#when-only-a-conflict-renumbers) with only losses, none of the 255 in which the command sent something failed. With retirement, rebuilds, exports, power failures and waiting changes too, 2 of 77 did, and with every fault 5 of 50. The old id must also stop waiting once its changes are sent, or the device's next rebuild waits for good.
- **Details:** this specification and the runs.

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
