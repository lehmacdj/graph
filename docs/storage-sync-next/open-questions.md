# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

## Before the format is frozen

A wrong answer here needs a new format version. Some of these need only a yes.

No question is left in this group.

## Before real data syncs

No format change, but devices could disagree, or data could be lost. Some of these need only a yes before such operations enter real history.

**Conversations.** These are the sittings to ask this group in, in order. An agent proposed the grouping. Later ones may change as answers settle their questions.

1. **Twins, copies and typed text.** [listed-label-id](#listed-label-id), [split-structural-edges](#split-structural-edges), [split-plain-label](#split-plain-label), [vi-final-newline](#vi-final-newline), [mg-on-a-stub](#mg-on-a-stub), [mg-stub-edge-again](#mg-stub-edge-again).
2. **Times and deletions.** [deletion-leaves-a-mark](#deletion-leaves-a-mark), [moves-under-each-other](#moves-under-each-other), [survived-node-query](#survived-node-query), [deleted-node-times](#deleted-node-times), [label-touched-by-add](#label-touched-by-add), [creation-time-without-add-node](#creation-time-without-add-node), [imported-version-times](#imported-version-times).
3. **Rebuilding from the log.** [replay-past-gap](#replay-past-gap), [replay-unknown](#replay-unknown), [replay-waiting-row](#replay-waiting-row), [remote-rebuild-below-applied](#remote-rebuild-below-applied), [backfill-past-vector](#backfill-past-vector).
4. **Rebuilding from a snapshot.** [snapshot-deferred-history](#snapshot-deferred-history), [rebuild-retained-operations](#rebuild-retained-operations), [own-check-during-rebuild](#own-check-during-rebuild), [own-rows-during-rebuild](#own-rows-during-rebuild), [rebuild-missing-own-operations](#rebuild-missing-own-operations).
5. **When a device's own part of the bucket is lost.** [missing-own-status](#missing-own-status), [lost-operations-trigger](#lost-operations-trigger), [recreated-head](#recreated-head), [retired-head-mismatch](#retired-head-mismatch), [lost-operations-retire-first](#lost-operations-retire-first), [invalid-own-operation-repair](#invalid-own-operation-repair).
6. **Taking a new device id.** [flush-every-edit](#flush-every-edit), [pending-changes-keep-their-id](#pending-changes-keep-their-id), [renumber-after-lost-changes](#renumber-after-lost-changes), [copy-before-first-announcement](#copy-before-first-announcement), [marker-renumbers-announced](#marker-renumbers-announced), [renumbering-announced-operations](#renumbering-announced-operations), [fixed-removal-before-renumbering](#fixed-removal-before-renumbering), [captured-tags-after-new-identity](#captured-tags-after-new-identity).
7. **Two histories under one id, and compaction.** [two-segments-one-seq](#two-segments-one-seq), [divergence-over-lost-range](#divergence-over-lost-range), [restored-head-inside-segment](#restored-head-inside-segment), [compaction-design-base](#compaction-design-base), [rollout](#rollout).
8. **Restoring the bucket.** [restore-needs-complete-log](#restore-needs-complete-log), [restored-head-from-bucket](#restored-head-from-bucket), [restore-waiting-changes](#restore-waiting-changes), [writes-during-restore](#writes-during-restore), [recovery-pause-flag](#recovery-pause-flag), [restored-status-fields](#restored-status-fields), [missing-blob-uploads](#missing-blob-uploads).
9. **Exports.** [partial-exports](#partial-exports), [export-device-records](#export-device-records), [export-unknown-ids](#export-unknown-ids), [export-into-new-directory](#export-into-new-directory), [durable-before-handing-on](#durable-before-handing-on).
10. **Adding, merging and moving graphs.** [add-existing-graph](#add-existing-graph), [merge-leaves-old-remote](#merge-leaves-old-remote), [merge-retired-source](#merge-retired-source), [move-from-synced-device](#move-from-synced-device), [switch-after-restore](#switch-after-restore), [remote-change-bookkeeping](#remote-change-bookkeeping).
11. **Unfinished uploads of history.** [history-upload-downloads](#history-upload-downloads), [resuming-history-upload](#resuming-history-upload), [unreadable-blob-in-history](#unreadable-blob-in-history).
12. **Upgrades and safety margins.** [check-change-when-written](#check-change-when-written), [own-operations-after-downgrade](#own-operations-after-downgrade), [full-log-off-deletes](#full-log-off-deletes), [blob-collection-fence](#blob-collection-fence), [nfc-unassigned-code-points](#nfc-unassigned-code-points).

### listed-label-id

- **New:** The owner decided on 2026-12-23 that `text@P` names a single label. This asks what listings print.
- **Question:** When a listing writes a plain label with its id, is it the id of the label that the edge really uses?
- **The text assumes:** No. It prints the first twin for every edge.
- **Example:** The label `author` exists twice, as `P1` and `P2`, and a semantic label is indexed under `author` too. A listing with an edge of each kind writes the ids, and shows an edge labelled by `P2` as `author@P1`. If you type that back, for example in `rm`, it doesn't find the edge.
- **Recommendation:** Yes. If both twins link the same two nodes, the listing then shows two lines, one with each id. Every printed id is then true, and `rm` on a line removes the edge it shows.
- **What it gives up:** Twins show as two labels in such a listing, until you merge them with `mg`. Without an id, they still show as one. Completion may offer `author@P2` too, and a new edge typed that way uses `P2`.
- **Alternative:** Keep printing the first twin. The listing shows one label, but a line can name an edge that isn't there.
- **Decisive premise:** `text@P` [selects only the node `P`](labels-and-system-nodes.md#typing-labels), and a listing [adds an id to a plain label](labels-and-system-nodes.md#typing-labels) when another label in it is indexed under the same text.
- **Details:** [Output can be typed back](labels-and-system-nodes.md#typing-labels).

### split-structural-edges

- **Question:** Does `split` leave merge redirects (`merged-into` edges, in either direction) and label index entries on the original node only?
- **The text assumes:** nothing. Its general rule copies every edge.
- **Example:** You merged node 5 into node 2. Node 5 still exists, with one edge that says "merged into 2", so typing `@5` takes you to 2. Now you split 2, and a new node 9 gets copies of its edges. If that edge is copied too, node 5 says "merged into 2" and "merged into 9", and `ge` refuses to follow it.
- **Recommendation:** Yes. The original keeps its id, so redirects to it stay right. In the same way, a semantic label that is found by typing `author` stays the only one found by it.
- **What it gives up:** `split` no longer copies literally every edge. To make the new node findable by typing, you add the index entry by hand.
- **Alternative:** Copy everything. It is one rule without exceptions, and leaves you to repair the redirect or the name.
- **Decisive premise:** Two `merged-into` edges out of one node are [a fork, which readers refuse](commands-that-rearrange-facts.md#stubs), and a text indexed for two labels is [refused as ambiguous](labels-and-system-nodes.md#the-label-index).
- **Details:** [`split`](commands-that-rearrange-facts.md#split).

### split-plain-label

- **New:** Split from [split-structural-edges](#split-structural-edges).
- **Question:** Does `split` refuse a plain label?
- **The text assumes:** nothing
- **Example:** The Mac changes the text of the label `todo` to `to do` while the iPhone changes it to `tasks`. If you split it, one node keeps the first text and a new node gets the other. The new node isn't a plain label, and no edge uses it.
- **Recommendation:** Yes, with or without a conflict. You first choose one text with `sd`, and every edge with the label shows it. Then you move the edges that should have the other text with `rn`. The refusal says so. Until the conflict is resolved, both texts find the same label, so `rn` alone changes nothing.
- **What it gives up:** `split` can't undo a merge of twins. That changes nothing you see, since twins count as one label.
- **Alternative:** Let `split` make the new node a plain label too. No edge would use it either, because nothing says which edges meant which text.
- **Decisive premise:** `split` [doesn't copy the edges that the node labels](commands-that-rearrange-facts.md#split), and a node is a plain label only by [an edge labelled by itself](labels-and-system-nodes.md#plain-labels).
- **Details:** [`split`](commands-that-rearrange-facts.md#split).

### mg-on-a-stub

- **New:** The verification work found it.
- **Question:** What does `mg` do when a path in it reaches a node that was already merged into another, and that other node isn't part of this merge?
- **The text assumes:** It goes on, and removes the earlier redirect.
- **Example:** Node 5 was merged into 1. Another device then added an edge to 5, so you can walk to it again, and you merge it with node 3. Node 5 then no longer leads to 1, where its earlier data and edges are, and nothing says so.
- **Recommendation:** Refuse, and list every node that 5 leads to: `@5 was merged into @1; add @1 to this merge, or finish that merge first`. If you name 1 too, all three become one node. If 5 was merged into both 1 and 4, naming either is enough. That is how you [settle a fork](commands-that-rearrange-facts.md#stubs), and the other one stays a node of its own. `mg` then says so: `@5 no longer leads to @4`. So `mg` never changes a node that you didn't name. If 1 is a system node, a plain label or a node with data, the usual rules apply once you name it.
- **What it gives up:** You type one more argument in a rare case. A typed id isn't affected, since `@5` already means 1.
- **Alternative:** Let node 1 join by itself, unless 5 also leads to a node that you named. It saves the extra argument, but changes a node that you didn't name. It also needs rules for a fork whose nodes you didn't name, and for `--keep` when node 1 has data. The refusal can be relaxed to this later.
- **Decisive premise:** `mg` removes the [`merged-into` edges out of every merged node](commands-that-rearrange-facts.md#mg), apart from the one to the survivor. In 20,000 [random runs of three devices](../storage-sync-verification.md#several-merges-one-after-another), the rule in the text left nodes apart that a user had merged in 5,226. With the refusal, a merge gives up a redirect only when you settle a fork.
- **Details:** [Stubs](commands-that-rearrange-facts.md#stubs).


### mg-stub-edge-again

- **New:** The verification work found it. It extends your answer that destination edges are always added afresh.
- **Question:** When `mg` finds that a redirect it needs is already there, does it write it again?
- **The text assumes:** No. The edge stays as it is.
- **Example:** Node 5 was merged into 1 on the Mac and into 4 on the iPhone. To settle it, the Mac merges 5 and 1, and the iPhone merges 5 and 4. The Mac removes the redirect to 4 and the iPhone the one to 1. Afterwards 5 leads nowhere.
- **Recommendation:** Yes, as an exception to the rule that a command doesn't add a fact that is already there. Then 5 still leads to both nodes. The next command that names 5 refuses and lists the two, and you can settle it once more.
- **What it gives up:** Each merge that finishes an earlier one writes one more action.
- **Alternative:** Accept it. It takes two opposite settlements at the same time.
- **Decisive premise:** A removal takes away only the adds that its writer saw. [test_commands.py](../../verification/test_commands.py) has the case (`test_opposite_settlements`). In 20,000 random runs, nodes that a user had merged came apart in 11, and in 1 with this rule. In that one, two devices settled two forks at the same time. The counts assume the recommendation for [merged nodes](#mg-on-a-stub).
- **Details:** [the runs](../storage-sync-verification.md#several-merges-one-after-another), [`mg`, step 5](commands-that-rearrange-facts.md#mg).

### vi-final-newline

- **Question:** Should `vi` leave out a final newline that wasn't there before the edit?
- **The text assumes:** Yes.
- **Example:** You fix a typo in a label's text with vim. Vim always ends a file with a newline, so the text becomes `author` plus a newline, and typing `author` no longer finds the label.
- **Recommendation:** Yes, for all data and not only for labels, since `ge` can't tell whether you or the editor added it.
- **What it gives up:** New text written with `vi` ends without a newline. To end with one, leave an empty last line, since `vi` removes only one newline. Data that already ended in a newline keeps it, so `vi` with vim doesn't repair a label that has one. The rule covers SQLite graphs only, since in node-file graphs the editor writes the data file itself.
- **Alternatives:** Do it only for plain labels and name nodes, which leaves other data exactly as the editor saved it, but gives `vi` a rule about labels. Or keep the editor's bytes, so that the first edit of a label with vim breaks it.
- **Decisive premise:** On SQLite graphs, `vi` writes the file as the editor left it today (`editingCopyOfData` in `cli/src/Graph/Command.hs`), and vim adds a newline to `foo` when it saves (run by an earlier review).
- **Details:** [review question 10](../storage-sync-drafts/review-findings-questions.md#10-what-bytes-count-as-a-labels-text-when-it-is-edited-by-hand).

### remote-rebuild-below-applied

- **New:** Suggest 2. It hides edits until the head is raised, and loses none that a device or the bucket still holds.
- **Question:** What should a rebuild from a snapshot or from the remote do when the device has applied another device's operations above the head that the bucket now shows?
- **The text assumes:** It stops at the head. The operations above it disappear from the tables until a restore, or the device that wrote them, raises the head. A device without the full log can't run a restore, and has no other source for a rebuild.
- **Details:** [Starting from a snapshot](compaction-and-snapshots.md#starting-from-a-snapshot), [a rebuild from the log refuses](rebuilding-and-recovery.md#rebuilding).

### deleted-node-times

- **Question:** Are creation and modification times kept for every node that any applied operation touched, or dropped when a node no longer exists? If they are dropped, devices can show different times for a node that reappears.
- **The text assumes:** they are kept for every touched node.
- **Details:** [compaction question 2](../storage-sync-drafts/compaction-v2.md#2-node-times-for-nodes-that-no-longer-exist-new-from-t2-and-the-snapshot)

### deletion-leaves-a-mark

- **Question:** Does deleting a node always write a new deletion version of its data, even when the node has no data or its data was already deleted?
- **The text assumes:** Yes, always.
- **Example:** A node has no data. The Mac deletes it while the iPhone writes text into it. Without a deletion version, the node stays alive with the iPhone's text, nothing leads to it, and nothing shows that the two devices disagreed.
- **Recommendation:** Yes. The node then shows a conflict between the text and the deletion, and you choose.
- **What it gives up:** Every deletion of an empty node writes one more action, and that deletion version stays for good.
- **Alternative:** Write it only when there is data to delete. A concurrent edit then wins without a conflict.
- **Decisive premise:** A write kills only the versions its writer saw, so an older deletion doesn't survive the edit but a new one does. [test_commands.py](../../verification/test_commands.py) checks both cases (`test_deletion_mark`). A second agent confirmed the premise.
- **Details:** [the checks](../storage-sync-verification.md#commands-on-two-devices-at-once), [Deleting a node](merge-semantics.md#deleting-a-node).

### survived-node-query

- **New:** Split from [deletion-leaves-a-mark](#deletion-leaves-a-mark). It would change your decision of 2026-11-03 to store a notice.
- **Question:** Should nodes that survived a deletion be found by a filter on the list of all nodes, instead of by a stored notice?
- **The text assumes:** The stored notice, as you decided.
- **Example:** The Mac deletes a node while the iPhone adds an edge out of it. The node stays alive and nothing leads to it. The notice misses it, because the notice needs an edit of the node's data.
- **Recommendation:** Yes, with the same filter that [moves under each other](#moves-under-each-other) need: nodes that can't be reached from the origin. It leaves out a stub only if it has one redirect and no other live edge or data. The deletion that `mg` leaves on it doesn't count. A stub that has gained an edit stays in the list, and so do two stubs that lead to each other. One filter then covers both, and nothing is stored or dismissed.
- **What it gives up:** Nothing tells you when it happens. The notice also names the two devices involved. The list also shows nodes that you disconnected on purpose.
- **Alternatives:** Keep the notice. Or have both. A narrower filter, for nodes that have a deletion among their current versions and no edge leading to them, needs no walk of the graph. It also lists the stub of every merged node that had data, and it misses the moves.
- **Decisive premise:** `mg` leaves a merged node that had data with a deletion version and no edge leading to it ([`mg`](commands-that-rearrange-facts.md#mg)), so the narrower filter must know about stubs. Two other agents confirmed this by reading the text.
- **Details:** [review question 8](../storage-sync-drafts/review-findings-questions.md#8-finding-nodes-that-survived-a-deletion), whose filter is the narrower one, and [Deleted nodes that are kept](data-conflicts-in-use.md#deleted-nodes-that-are-kept).

### moves-under-each-other

- **New:** Suggest 2, since nodes disappear from view. No data is lost.
- **Question:** What happens when two devices each move a node under the other one?
- **The text assumes:** The [table of concurrent commands](commands-that-rearrange-facts.md) describes the result. It gives no repair or notice, and no way to find such nodes.
- **Example:** Your folders `trips` and `photos` sit side by side. The Mac moves `trips` into `photos` while the iPhone moves `photos` into `trips`. Each folder then sits only inside the other, and nothing else leads to either. Everything in them still exists, but you can't walk to it.
- **Recommendation:** Let the edges stand, and find such nodes by filtering the list of all nodes to those that can't be reached from the origin. The list leaves out the stubs that merges leave behind, if they have one redirect and no other live edge or data, since those are unreachable on purpose. It would also find the nodes that [survived a deletion](#survived-node-query).
- **What it gives up:** Nothing tells you at the moment it happens. The filter has to walk the whole graph, so it runs when you ask and not after each change.
- **Alternatives:** Accept it without a filter. Or have `mv` keep the old edge, which makes it a copy. Listing nodes that nothing points to isn't enough, because each of the two folders has an edge from the other.
- **Decisive premise:** `mv` removes the edge it moves, and each device's removal hits an edge that the other left alone. [test_commands.py](../../verification/test_commands.py) finds the case with always-added destination edges too. A second agent confirmed this against the specification and the test.
- **Details:** [the checks](../storage-sync-verification.md#commands-on-two-devices-at-once), [`mv`](commands-that-rearrange-facts.md#rn-cl-mv-cp-and-dd).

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
- **Recommendation:** Let any device restore, if a restore [counts whatever the bucket holds](#restored-head-from-bucket). Its heads then cover what the bucket and the device hold together without a gap. Otherwise keep the text's rule.
- **What it gives up:** A device with little history may restore first and report success, while another one could have filled a gap. The report has to name the gaps that remain.
- **Checked:** In 480,000 [runs with every fault at once](../storage-sync-verification.md#when-only-a-conflict-renumbers), any device could restore, and none failed if changes behind a lost one wait. A second agent repeated 48,000 of them. It found that two such restores at once can leave a head too low, unless each [lists the bucket again](../storage-sync-verification.md#when-only-a-conflict-renumbers) before it writes a status.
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

- **New:** Suggest 2. Edits that are still in the bucket can stay hidden for good. Ask it after [pending-changes-keep-their-id](#pending-changes-keep-their-id), which decides the recommendation.
- **Question:** When a restore writes or raises a head, does it also count changes that only the bucket holds?
- **The text assumes:** No. The head stands at the last seq that the restoring device's own log holds without a gap.
- **Example:** The iPhone announced 8 changes and was then lost. The bucket loses its status, but keeps the 8 changes. The Mac had downloaded only 1 of them, and restores the status with head 1. The other 7 are in the bucket, but no device may read them.
- **Recommendation:** Yes, all of them, if pending changes keep their id. The restore reads every segment in the bucket, checks it, and counts as far as there is no gap and no conflict. It does so for every id that has segments there, also one that it doesn't know. It publishes such an id as live, like every status that it writes for another device, and lists it with the command to retire it. A live device that found itself retired would stop syncing. In return, a retired id whose status the restorer never read looks live until you retire it again. The restore lists the bucket again just before it writes a status, since another restore may have uploaded meanwhile. If pending changes are renumbered instead, count the bucket only up to the last head that the restoring device had read.
- **What it gives up:** The restore can announce an edit from an upload that stopped halfway, before its writer does. That is an edit somebody made, so it only arrives earlier. The restore also has to download what it counts.
- **Alternative:** Keep the rule, and have the restore report where the bucket holds more than it announced. Nothing is then announced early, but only a device or export that holds the changes can bring them back.
- **Decisive premise:** The text forbids counting them because a rejoined device [may have renumbered them](rebuilding-and-recovery.md#restoring-a-remote). Almost nothing is renumbered if pending changes keep their id. In [runs with every fault at once](../storage-sync-verification.md#when-only-a-conflict-renumbers), counting everything never failed. Counting only the restorer's own log failed 287 of 24,000, and 707 if some devices never came back. Changes behind a lost one waited in these runs. If they are [renumbered instead](#renumber-after-lost-changes), a deleted edit came back in 51. A second agent checked the premise and repeated the counts. It found that retiring unknown ids stops live devices, and that two restores at once need the second listing.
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
- **The text assumes:** A restore, `remote repaired` or `ge sync repair-blobs` starts a repair on the device where it runs. The trigger on other devices is missing. Uploads of history also upload their blobs first, so restores keep this rule although the question says their separate blob step could go.
- **Recommendation:** Yes, every engine, as part of the [occasional format check](discovery-and-upload.md#the-occasional-format-check) and not only after a restore. It lists the bucket's blobs and uploads those that it holds, that the bucket lacks, and that its log or a current version names. Then no device has to learn that another one restored. The restore, the notice and the command go on starting a repair at once on their own device.
- **What it gives up:** A blob that only the iPhone holds comes back at the iPhone's next check, not right after the restore. Each check costs one request per 1,000 blobs.
- **Alternative:** A restore writes a request into its status, and every engine answers it once. That is faster, but needs a new status element, which [may be lost after a downgrade](devices-and-the-directory.md#the-status-object). A device that answers before it has received the version that names a blob also misses that blob.
- **Decisive premise:** Often only another device than the restorer holds the blob. In 24,000 [runs that lose blobs](../storage-sync-verification.md#blobs-with-whole-engines), the bucket still lacked one in 2,437 if only the restorer repairs, in 26 if every device repairs once after a restore, and in none if every device does it now and then.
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
- **The text assumes:** A retired status, at the last seq that the database and the export hold for that id without a gap, the rule for every other head a restore writes. (The draft's "last seq uploaded" would announce across a gap in a partial export: an export holding seqs 1 to 4 and 9 to 10 would give head 10, and every reader would wait at 5 for good.) A live device retired this way can rejoin, but not always without losing anything (see [retired-head-mismatch](#retired-head-mismatch)).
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

### durable-before-handing-on

- **Question:** Must an export make a local graph's operations durable? A power loss could otherwise roll them back and lead to other operations under the same seqs. The recommended durable commit before reading doesn't cover changes that another process writes between that commit and the start of the read transaction. A commit that changes no row may flush nothing (not tested).
- **The text assumes:** Every operation the export reads is durable before the first file is written. The exact method is missing. Copies of a directory still have no barrier. A [checked local-copy model](../storage-sync-verification.md#same-id-conflicts-with-a-working-marker) shows that an assumed durable fence before exposure avoids power-loss rollback, while OS file copies still lack a barrier and an older-backup restore retaining the original's marker bypasses it.
- **Details:** [review question 13](../storage-sync-drafts/review-findings-questions.md#13-operations-handed-on-before-they-are-durable)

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

### snapshot-deferred-history

- **New:** Suggest 2
- **Question:** Should a device keeping the full log preserve covered deferred operations as history when finishing a snapshot load?
- **The text assumes:** It discards them. The snapshot retains their effect but backfill cannot recover their bytes if the remote lost them. Moving them into `op` without applying them would preserve the bytes. This would need to include chunk rows in the same transaction and handle any existing row at the same seq. If copies diverged, coverage alone cannot establish which bytes the snapshot represents.
- **Details:** [Model, counterexample and bounds](../storage-sync-verification.md#snapshot-recovery), [starting from a snapshot](compaction-and-snapshots.md#starting-from-a-snapshot), [divergence over a lost range](#divergence-over-lost-range).

### rebuild-retained-operations

- **New:** Suggest 2
- **Question:** When a snapshot or remote rebuild finds a missing operation of another device at or below its head, does it apply the retained `op` row for that seq?
- **The text assumes:** The reader keeps the row. Only the fallback for its own operations is explicit. Without fallback for other devices, a subsequent local replay can restore facts the remote rebuild omitted. Using retained rows [preserves the prefix](../storage-sync-verification.md#rebuilding-twice) if gaps are the only thing that can stop a row and the head stays the same, but cannot detect a different history over a lost range.
- **Details:** [Rebuilding twice](../storage-sync-verification.md#rebuilding-twice), [divergence over a lost range](#divergence-over-lost-range).

### replay-past-gap

- **New:** Suggest 2
- **Question:** When a full log holds rows of another writer beyond the applied vector, where does an offline rebuild stop for that writer?
- **The text assumes:** Replaying every row in order is possible only where the next-seq rule and head limit allow it. With head 4 and only rows 2–4 left after a remote rebuild through a gap, no first step can apply 2. Stopping at the first gap through the head would keep those rows for recovery. Replaying through the pre-rebuild vector instead would distinguish reconstruction from new catch-up. It needs a trustworthy vector and a durable copy of the limit, since a restart finds the vector empty or only partly rebuilt. A rebuild [refuses when a head is below the applied vector](rebuilding-and-recovery.md#rebuilding). The answer must also say what a missing status means there.
- **Details:** [Rebuilding twice](../storage-sync-verification.md#rebuilding-twice), [replay limits and restart](../storage-sync-verification.md#which-prefix-can-an-offline-reader-rebuild), [applying a change](writing-and-applying-changes.md#applying-a-change).

### replay-unknown

- **New:** Suggest 2
- **Question:** Should an offline rebuild refuse before clearing the tables if a row it must replay requires an upgrade?
- **The text assumes:** A complete log suffices. A full-log Mac can load a snapshot through 4 and backfill all four operations even when only the builder knows a field on operation 1. The snapshot can hold its entire effect. Replaying the bytes on the Mac then waits at 1. Finishing without that writer's changes hides visible facts until an upgrade and catch-up or replay. Waiting in maintenance blocks writes. A preflight costs another pass but keeps the tables usable until an upgrade. A downgrade after an interruption can still require a compatible engine to finish.
- **Details:** [ReplayBoundary, including interrupted replay](../storage-sync-verification.md#which-prefix-can-an-offline-reader-rebuild), [snapshot example](compaction-and-snapshots.md#starting-from-a-snapshot), [classification](unknown-and-invalid-operations.md#how-a-reader-classifies-an-operation).

### backfill-past-vector

- **New:** Suggest 2
- **Question:** When backfill opens a segment to fill a hole in history, may it create a new `op` row for a seq beyond the current vector?
- **The text assumes:** No. Check coverage for each seq inside the store transaction. A Mac has loaded a snapshot through 1 and fetches 1–2. Even at head 2, operation 2 may still be waiting for the clock. Inserting 2 duplicates the waiting row. A replay that reaches it and skips the drift check can admit it early. If 2 is announced but absent from both tables, saving it now can spare a download or even preserve the last copy if the remote loses it. That choice needs a [replay limit](#replay-past-gap). If readers also open segments across head 1, inserting all their rows could even put an unannounced 2 into an export.
- **Checked:** [Backfill](compaction-and-snapshots.md#backfill) defines completeness through the vector. [The log](local-database.md#the-log) requires keeping written and applied operations. Neither expressly forbids saving more. [BackfillRows](../storage-sync-verification.md#backfill-across-a-waiting-row) tests insertion under each reading. The later consequences depend on [replay step 2](rebuilding-and-recovery.md#rebuilding) and [exporting other devices' rows](rebuilding-and-recovery.md#log-exports). The model assumes the [crossing segment](#restored-head-inside-segment) in that case. Discovery currently skips it.
- **Details:** [Waiting rows](#replay-waiting-row), [storing a large row](../storage-sync-verification.md#moving-chunked-rows).

### replay-waiting-row

- **New:** Suggest 2
- **Question:** Where should a full-log reader keep a row already in `op` that must now wait in `deferred`?
- **The text assumes:** The remote's operation replaces the old row on a difference during `--from-remote`. If it is 61 seconds ahead, it must wait one second. Both tables could hold the bytes, provided local replay skips the waiting row and retry reconciles both copies and their chunks. Moving it to `deferred` alone simplifies replay but leaves a log export without those bytes. Keeping it only in `op` misses the ordinary retry. A row can also wait for an upgrade or behind a gap.
- **Details:** [The two rebuilds and retry](../storage-sync-verification.md#a-replacement-waiting-for-the-clock), [backfill during a retry](../storage-sync-verification.md#backfill-across-a-waiting-row), [applying a change](writing-and-applying-changes.md#the-steps), [keeping deferred history](#snapshot-deferred-history).

### rebuild-missing-own-operations

- **New:** Suggest 2
- **Question:** A rebuild from a snapshot or from the remote must apply the device's own announced operations before its unannounced ones. What does it do when one of them is in neither the remote nor `op`, for a device that doesn't keep the full log? Taking a new identity in the middle of the rebuild would renumber own operations that the tables don't hold yet, and set the old id's version vector entry above what was applied.
- **The text assumes:** nothing. A gap in its own operations stops every later own operation from being applied, the announced ones in the remote and those in `op` alike, so the unannounced ones can't be applied first. Options include taking a new identity that renumbers the rows still pending, sets the old id's version vector entry at the last seq actually applied, and replays them under the new id; or leaving the rebuild unfinished, with `maintenance` set and a notice, until a restore brings the operations back.
- **Details:** this specification only; raised by a Neon review of the rebuild's catch-up step.

### fixed-removal-before-renumbering

- **New:** Suggest 2. The copy and a reader replaying its operations can permanently disagree on whether a node exists. Consider with [renumbering announced operations](#renumbering-announced-operations).
- **Question:** May a device renumber a pending add killed only by a removal it cannot rewrite?
- **The text assumes:** Move the tombstone with the add. A [valid removal](operations.md#tags-and-lists-of-tags) can name `(D, 1, 0)` before D ever writes it. D writes the add, then takes identity E, keeping the node dead. A reader replaying the unchanged removal and the new add sees the node live. This is a synthetic input. [Ordinary writers](commands-that-rearrange-facts.md#rmnf) remove tags they saw, which would require another source of that tag, such as a copy using the same id.
- **Recommendation:** Stop the identity change in this case. The immediate mismatch can be detected from pending operations and their tombstones if the destination tags are fresh. Blocking would prevent every write on that copy indefinitely. The tombstone and pending add persist. Opening for writes would require a recovery procedure or a later relaxation. Recovering under the old tags would require evidence of agreement even [over missing ranges](#divergence-over-lost-range). Accepting the mismatch needs no new check and gives up agreement on these inputs.
- **Details:** [Proof and Swift reproduction](../storage-sync-verification.md#renumbering-a-pending-add), [what is rewritten](copies-and-device-identity.md#taking-a-new-identity). [Later announcements](#marker-renumbers-announced) can require information beyond the pending log.

### marker-renumbers-announced

- **New:** Suggest 2, since deleted facts come back and the duplicated operations stay in the history for good
- **Question:** A copy that the marker catches renumbers every own operation above its `uploaded_seq` when it opens, before it looks at the remote. Some of them may already be announced: by the original after the copy was made, or because the response to the original's status write was lost before `uploaded_seq` was recorded. Every reader then gets the same change under two ids, and a removal that another device made of the old tag doesn't reach the new one, so the fact comes back. Example: A commits seq 41, a backup is taken, A announces 41, the backup is restored on a new phone, which renumbers 41 as its own seq 1; an iPad that had removed the edge 41 added sees it again.
- **The text assumes:** renumbering at the marker check, with the safety condition "no other device has seen the old operations", which this case breaks. `copy-before-first-announcement` is the special case `uploaded_seq` = 0. No recommendation. Even proof of an earlier announcement [cannot reconcile both tags by choosing a head](../storage-sync-verification.md#can-an-export-restore-a-deleted-edge) after a lost reply and renumbering. A [checked execution](../storage-sync-verification.md#copy-marker-and-late-announcements) shows why waiting for a remote check or renumbering only absent operations is insufficient. The original can first upload after the copy has already published. [No timeout based only on absence](../storage-sync-verification.md#progress-when-the-original-stays-offline) can guarantee both a single tag and eventual fresh publication. Preserving the inherited IDs during an explicit recovery can make progress if both copies still agree on every shared seq. A file copy alone does not prove that.
- **Details:** found independently by an Astra review and the [upload and identity model](../storage-sync-drafts/upload-identity-model/model.py) (its output: [output.txt](../storage-sync-drafts/upload-identity-model/output.txt)).

### two-segments-one-seq

- **New:** Suggest 2
- **Question:** What does a reader do when two valid segments of one device hold different operations at one seq at or below the head? Two copies that the marker missed can each upload their seq, and the loser of the status write leaves its segment in the bucket. Readers apply whichever they list first. If the loser's sorts first, other devices apply the loser's operation, which the loser then renumbers and announces again, so it is applied twice, while only the winner itself holds the winner's, and the devices differ for good. The two count as different operations unless their bytes are equal, but nothing says which one a reader applies.
- **The text assumes:** nothing beyond the marker, which is the stated defence. A compactor that sees both refuses the block and adds `copy diverged`. A [paged scan](../storage-sync-verification.md#a-conflict-split-across-pages) can see just the losing operation while compaction works from an earlier listing, even if a segment with the winner's operation survives at every instant. A candidate [grouped-end scan](../storage-sync-verification.md#scanning-complete-end-groups) handles repeated backward replacements without retaining rightmost block inputs if witnesses keep the same or a later end, and stalls safely on a truncated single-end page. The reader also has to [read the status again after the last page](../storage-sync-verification.md#scanning-complete-end-groups) and check up to the new head, until the head stops rising, or it can miss the right segment. The scan neither establishes prefix history nor verifies provider pagination under writes. A [checked race](../storage-sync-verification.md#progress-when-the-original-stays-offline) shows that even a second writer that never announces can put conflicting bytes below an existing head. Under decided local-copy and union rules, [a rollback after a detected file copy](../storage-sync-verification.md#same-id-conflicts-with-a-working-marker) also lets a merge pass preflight on an empty prefix and both sides upload conflicting segments under one id, splitting readers in ascending name order even when the copy marker fires. No recommendation. A version-1 reader doesn't have to notice when it can see [only the losing upload](copies-and-device-identity.md).
- **Details:** the [upload and identity model](../storage-sync-drafts/upload-identity-model/model.py), violations `announced-conflict` and `reader-conflict` in its [output](../storage-sync-drafts/upload-identity-model/output.txt); also an Astra review. It also covers an own operation that differs from the remote at or below `uploaded_seq`, which no rule handles.

### copy-before-first-announcement

- **New:** Operation log question 13, listed in group 4; suggest 2
- **Question:** If a copy is detected after a graph switches to synced but before its first announcement, is its whole log renumbered, or is that log shared history? Suppose the original deletes an edge after the copy. The deletion kills the old id's tag, but the copy's renumbered tag stays live, so the edge comes back on every device. The duplicated operations can't be removed later. Under the alternative, the copy may publish a retired status for a live original. This failed the conditions for an agent choice.
- **The text assumes:** The ordinary rule, which renumbers the device's own operations above `uploaded_seq`. Even a move can [undo a deletion on restore](../storage-sync-verification.md#can-an-export-restore-a-deleted-edge). A durable local export holds A:1. After the switch but before the announcement, the marker moves the add to R:1. Removing R:1 leaves A:1 untouched. Updating the same export directory adds R's operations and keeps A's file. A restore then announces both.
- **Checked:** Shared history in a synced export can precede its announcement. That contradicts the reason given for [D10](../storage-sync-decisions.md#devices-and-discovery-batch-5). The checks found duplication when the same edit was also renumbered. Capping restores at the current head would strand a [genuine independent add](../storage-sync-verification.md#can-an-export-restore-a-deleted-edge) after rollback. D10's permission to raise heads still applies.
- **Details:** [operation log question 13](../storage-sync-drafts/oplog-v2.md#13-a-copy-detected-before-a-switched-graphs-log-is-announced-new-refined-2026-11-14-from-groups-v2-part-8-item-14)

### renumbering-announced-operations

- **New:** Suggest 2
- **Question:** What happens if a merging device takes a new identity before its first announcement in the target? The merge resets `uploaded_seq` to 0, so the device also renumbers operations that its old remote announced. Example: an iPad deleted edge E, which the Mac added as `(mac, 10)`. The Mac applied that deletion and then merges. If it becomes a new id, E's add becomes `(new, 10)`. The Mac's tables have E's tag dead. Other devices apply `(new, 10)`, which the iPad's deletion doesn't name, so they show E. The same is true of replaces lists.
- **The text assumes:** The sources' rules, with this problem stated. How to avoid it is missing.
- **Details:** [The same problem without an announcement](#fixed-removal-before-renumbering), [operation log, merging graphs, step 2](../storage-sync-drafts/oplog-v2.md#111-merging-graphs-new-subsection-after-restoring-a-remote-replaces---merge-in-sync-configuration) and [groups, taking a new identity](../storage-sync-drafts/groups-v2.md#copies-of-a-database-taking-a-new-identity-amends-the-second-and-third-bullets)

### retired-head-mismatch

- **New:** Suggest 2. It falls away if [pending changes keep their id](#pending-changes-keep-their-id), since rejoining then splits nothing.
- **Question:** What does a retired device do before it rejoins if its retired head differs from `uploaded_seq`? Example 1: a status write raised the head to 600, its response was lost, and another device then retired it. Its `uploaded_seq` is still 500, so rejoining renumbers 501 to 600, which others may already have applied. In the other direction, suppose a status is lost and a restore from an old export [retires an unknown id](#export-unknown-ids) at 500, but the device had announced and recorded 600. Rejoining renumbers only operations above 600. Readers that applied 501 to 600 keep them. New readers miss them until the head is raised. The device now [raises it itself](retiring-pausing-and-rejoining.md#a-retired-device) before it rejoins, if the bucket or the device still holds the operations, so the second case is left only where it can't.
- **The text assumes:** The old id uses `uploaded_seq` as the boundary. In the second case, reducing the boundary to 500 duplicates those 100 edits if a later restore supplies them. [The proof and both prototype checks](../storage-sync-verification.md#which-operations-should-keep-their-old-tags) show why the final old prefix matters even when every overlapping operation agrees. The answer is missing.
- **Recommendation:** Split at the highest of `uploaded_seq`, the retired head, and the head in the device's own `device` row. A change that any of the three shows as announced then keeps its id. The device moves its version vector past a seq only if it holds the operation, and otherwise downloads it.
- **What it gives up:** It can't help when all three numbers have forgotten an announcement, which takes a lost reply, a lost status and a restore from an old log. A change that was announced but that the bucket lost stays missing until a restore, although this device might have sent it again under its new id.
- **Checked:** Splitting at `uploaded_seq` duplicates edits in [runs of whole engines](../storage-sync-verification.md#whole-engines-against-one-bucket) with nothing worse than a lost reply. The recommended split passed every run in which the bucket loses nothing. The same question arises for a device that [goes on under a new id after a loss](#lost-operations-retire-first).
- **Details:** [devices, rejoining](../storage-sync-drafts/devices.md#a-retired-device) and [operation log question 5](../storage-sync-drafts/oplog-v2.md#5-exports-of-an-incomplete-log-and-what-an-export-holds-besides-segments)

### lost-operations-retire-first

- **New:** Suggest 2. The wrong order can duplicate edits.
- **Question:** When a device goes on under a new id because it no longer holds its own lost operations, does it retire its old id before it takes the new one?
- **The text assumes:** No. It takes the new id first and then retires the old one.
- **Example:** The iPhone sends a status with head 4 and gets no reply. It then finds that the bucket lost its change 1, which it no longer has. It moves changes 2 to 4 to a new id. The delayed status write arrives after that, and announces 2 to 4 under the old id too. If a device removes one of those edits having seen only one copy, the edit comes back.
- **Recommendation:** Yes. Record the intention, retire the old id, read the head it ended at, and then go on exactly as in a rejoin. A retired status makes the delayed write fail, so the head can't rise under the split. A separate step for retiring the old id afterwards is then not needed.
- **What it gives up:** The device keeps its pending changes waiting if it goes offline between finding the loss and retiring the old id. If the old status is missing, it first creates a retired one with head 0. Otherwise a delayed write could still create a live status that announces the old copies. The recorded intention must also be told apart from a retirement by the user, which never leads to an automatic rejoin.
- **Alternative:** Keep the order, and accept a rare duplicate.
- **Decisive premise:** A status write is conditional on the version that its writer read ([who writes a status](devices-and-the-directory.md#who-writes-a-status)), so a retirement makes every earlier unanswered write fail. A second agent confirmed this. A restore or merge may still raise the retired head later.
- **Details:** [whole engines against one bucket](../storage-sync-verification.md#whole-engines-against-one-bucket), [when the remote lacks own operations](copies-and-device-identity.md#when-the-remote-lacks-own-operations), [where to split](#retired-head-mismatch).

### invalid-own-operation-repair

- **New:** Suggest 2, since uploads stop until it is repaired
- **Question:** How is an own operation repaired that the engine finds invalid before uploading it? The repair can't write other bytes under the same seq, because an operation has [one encoding](operations.md#comparing-operations): an export or a file copy made earlier may hold the old bytes, and a later restore or merge would refuse. Later own operations may also list the invalid one's tags, and the tables hold its effect.
- **The text assumes:** uploads stop and the error is recorded. There is no repair.
- **Example:** A bug in `ge` writes an invalid change 7 on the Mac. The Mac shows its effect, but uploads nothing from 7 on, so the iPhone sees no more edits from the Mac.
- **Recommendation:** Upload it as it is, and rebuild the Mac's tables from its log, where an invalid change has no effect. Every reader already applies such a change as nothing, so all devices agree and the later edits go out at once. The user gets a notice that names the lost edit. The engine looks for such changes before anything else, since a copy may have uploaded one already. It checks every change that it uploads, also those that a [copied local graph](copies-and-device-identity.md#copies-of-a-local-graph) took over from the original.
- **What it gives up:** An iPhone without the full log has to rebuild from a snapshot, which needs the network. The invalid bytes stay in the history for good. It relies on every program judging validity alike, which is [permanent](unknown-and-invalid-operations.md#invalid-operations) in any case. A change that names another device or seq, or is too large for a segment, can't be sent this way and still stops uploads.
- **Alternative:** Drop it and give the later changes a new id, as for a copy. Then a copy or an export can bring a deleted edit back.
- **Decisive premise:** A reader [applies an invalid operation as nothing](unknown-and-invalid-operations.md#invalid-operations), and the version vector advances past it. In 24,000 [runs with invalid changes](../storage-sync-verification.md#operations-that-a-program-cant-use), sending them never failed. Renumbering brought a deleted edit back in 33.
- **Details:** this specification and the runs. An Astra review raised it.

### own-check-during-rebuild

- **New:** Suggest 2. A device can take a new identity for nothing.
- **Question:** When an engine starts in the middle of a rebuild, does the own-remote check run before the rebuild goes on, or after it finishes?
- **The text assumes:** The check comes before the first discovery and upload, and a copy takes its new identity before it downloads anything. Nothing says whether that includes the downloads of a rebuild.
- **Recommendation:** Run the check first, so that a copy is found before it downloads. This fits the text best.
- **Alternatives:** Check only after the rebuild. This is safe only if the rebuild also [keeps the device's own unconfirmed rows](#own-rows-during-rebuild). Without that, a device that lost the reply to its last status write takes itself for a copy when a snapshot covers that operation, with no other fault. The needless new identity also sets the old id's version vector entry back to `uploaded_seq`, although the tables already hold the operation.
- **Decisive premise:** Step 4 deletes covered `op` rows on a device that doesn't keep the full log, including rows above `uploaded_seq` ([starting from a snapshot](compaction-and-snapshots.md#starting-from-a-snapshot)). An Astra review checked this against the text.
- **Details:** [Both orders](../storage-sync-verification.md#checking-the-own-remote-during-a-rebuild), [the own-remote check](copies-and-device-identity.md#the-own-remote-check).

### own-rows-during-rebuild

- **New:** Suggest 2. Ask after [own-check-during-rebuild](#own-check-during-rebuild). A rebuild can stop at a gap that it made itself.
- **Question:** During a rebuild, does a device without the full log keep its own rows in `op` until a check after the rebuild finds them in the remote?
- **The text assumes:** No. Confirming an announcement deletes the row, and step 4 deletes the rows that the snapshot covers.
- **Recommendation:** Yes. During maintenance the check confirms announcements without deleting rows, and step 4 keeps own rows. A check after the rebuild deletes those it finds in the remote. This costs one more check and some rows for the length of the rebuild. A restart after step 4 should then resume at step 5, or a later snapshot can still replace the one that covered them. It passed the checks in either order.
- **Alternative:** Delete at once, as now. If the remote then loses the segment before catch-up, and the rebuild loads a snapshot that doesn't cover the operation, the device has deleted its only copy and stops at the gap. Keeping the rows can't help if the row was deleted before the rebuild began.
- **Decisive premise:** On a device without the full log, the transaction that records an announcement also deletes the announced operations from `op` ([upload, step 4](discovery-and-upload.md#upload)). The own-remote check records announcements too. No second agent has checked this wording.
- **Details:** [The checked rules](../storage-sync-verification.md#checking-the-own-remote-during-a-rebuild), [an own operation in neither place](#rebuild-missing-own-operations).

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

- **New:** Suggest 2
- **Question:** After a downgrade, what does an engine do with its own operations in `op` that have a format version, kind or key it doesn't know? Does it upload them or wait? A check that they are valid can't pass, but they aren't invalid either. The same question arises when it takes a new identity, because it can't find and rewrite all the references in them. The decided rule for a newer own segment takes a new identity, which a downgrade can also cause, so it leads straight to this case. The sources cover only that segment and received operations.
- **The text assumes:** nothing
- **Example:** You run a newer version of the app on the iPhone, add a photo in a way that only that version knows, and then go back to the older version before the iPhone has synced.
- **Recommendation:** Wait for the upgrade, with a notice. The engine uploads nothing from the first such change on. Changes that wait keep their old id if the device takes a new one, also behind [changes that the bucket lost](#renumber-after-lost-changes).
- **What it gives up:** Later edits of that device don't reach any other device until it is upgraded again. That is rare, and you can end it yourself.
- **Alternative:** Upload them as they are. Devices with the newer version then get them sooner, and the others wait either way. But the older program can't tell which blobs a change needs, so it would announce the photo's change without the photo. It would need a second check after the upgrade. This can be added later.
- **Decisive premise:** A writer [uploads each blob before the change that names it](blobs.md#uploading), which a program can do only if it can read the change. When a second agent hid the blobs of such changes from the older program, 615 of 3,000 runs ended with a blob missing from the bucket. The rule for new ids relies on [pending changes keeping their id](#pending-changes-keep-their-id). In 24,000 [runs with downgrades](../storage-sync-verification.md#operations-that-a-program-cant-use), the text's rules would have to renumber changes that the program can't read 2,104 times. With that rule it never came up.
- **Details:** [decision log, newer-format segments](../storage-sync-decisions.md#devices-and-discovery-batch-5) and [unknown operations](../storage-sync-decisions.md#blobs-and-evolution-batch-6) and [groups, invalid operations and unknown data](../storage-sync-drafts/groups-v2.md#invalid-operations-and-unknown-data-amendments)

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

### imported-version-times

- **New:** Suggest 2
- **Question:** How does a reader know that a version's time is unknown because it was imported? The import flag is on the operation, but the rows of versions, in the tables and in snapshots, don't have it. Review question 18 wants to show "imported" instead of a time.
- **The text assumes:** The time is unknown, and nothing records that.
- **Details:** [review question 18](../storage-sync-drafts/review-findings-questions.md#18-split-on-a-node-without-a-conflict-and-the-order-of-imported-versions)

### flush-every-edit

- **New:** Suggest 2, and ask it together with [pending-changes-keep-their-id](#pending-changes-keep-their-id). A yes would also answer [durable-before-handing-on](#durable-before-handing-on).
- **Question:** Does every edit reach stable storage before its command returns?
- **The text assumes:** No. A power failure can undo the last edits. Before the engine uploads own changes, it flushes everything once.
- **Example:** You make an edit on the Mac, and a backup copies the database. Then the power fails and the Mac forgets the edit. The next edit gets the same number. If the backup is ever used, the two databases have different changes under one number, and devices can disagree for good without a notice.
- **Recommendation:** Yes. Each transaction that writes own changes commits with `synchronous = FULL` and `fullfsync = 1`. A power failure then doesn't undo an edit that you saw succeed, as long as the disk keeps what it reported as written. Exports need no rule of their own. The engine's other commits stay as they are.
- **What it gives up:** Each edit takes a few milliseconds longer. On a MacBook with an M5 Max, a small commit took 3.6 ms instead of 0.1 ms (median of 300, slowest 6 ms). An iPhone and other disks weren't measured. A command that writes many changes one by one pays for each.
- **Alternative:** Keep the single flush before an upload. That is enough as long as nobody copies the database file or exports the log. Either answer can change later without a format change, but conflicts that arise meanwhile stay.
- **Decisive premise:** With `synchronous = NORMAL`, [a power failure can undo a commit](local-database.md#durability). In 24,000 [runs with power failures](../storage-sync-verification.md#power-failures) and copied databases, keeping the ids of pending changes leaves 32 failures with the single flush and none with a flush for every edit. If pending changes are renumbered, about 3,400 fail either way. So this helps with copies only together with the other rule. A file copy taken in the milliseconds between the commit and the end of its flush isn't covered. A second agent confirmed the case, and in [SQLite's documentation](https://sqlite.org/pragma.html#pragma_synchronous) what the settings promise.
- **Details:** [the runs](../storage-sync-verification.md#power-failures), [two-segments-one-seq](#two-segments-one-seq).

### pending-changes-keep-their-id

- **New:** Suggest 2. A yes would answer [copy-before-first-announcement](#copy-before-first-announcement), [marker-renumbers-announced](#marker-renumbers-announced), [renumbering-announced-operations](#renumbering-announced-operations) and most of [fixed-removal-before-renumbering](#fixed-removal-before-renumbering).
- **Question:** When a device takes a new id, do the changes it hasn't sent yet keep their old id?
- **The text assumes:** No. They are renumbered under the new id. Only a copy of a local graph keeps them.
- **Example:** You restore an iPhone backup onto a new phone. The backup holds one edit that the old phone hadn't sent. Today both phones send it, each under its own id. If a Mac that has seen only one copy removes the edit, it comes back. If the edit keeps its id, both phones send the same change, and the removal works.
- **Recommendation:** Yes, together with [flushing every edit](#flush-every-edit). The device sends such changes as history under the old id, raises that id's head as a restore does, and writes new changes under the new id. Before it counts a change that is already in the bucket as sent, it checks that the change's [blobs](blobs.md#uploading) are there too. It still renumbers when the bucket holds a different change under the same number. It compares everything when it takes the new id, before it downloads or uploads anything else. What it does when it lacks own changes that the bucket lost is [a question of its own](#renumber-after-lost-changes).
- **What it gives up:** If the bucket lost changes that nobody has any more, a copy that inherited later ones holds them back for good. The program needs a notice for that, and a command to send them under the new id after all. The rule also relies on edits not being undone. Without the flush, suppose the old phone is copied, then a power failure rolls back its last edit, and it writes another one under the same number. Both phones can send theirs, and devices then disagree for good without a notice. With renumbering, the same accident only duplicates an edit. It is an exception to the rule that a device sends another id's changes only when the user asks. A device that takes the new id offline can't compare yet. After a restored disk, a removal that it makes before it syncs can then miss. In return, a log export may hold pending changes, so the cap on them can go.
- **Alternatives:** Keep renumbering, and accept that a removed edit can come back after any restored backup. Or keep the ids without flushing every edit, and accept the rare disagreement.
- **Decisive premise:** In 24,000 [random runs with copied databases](../storage-sync-verification.md#pending-changes-that-keep-their-id), renumbering fails 3,325 and keeping the ids none. After [a whole disk is restored](../storage-sync-verification.md#copies-that-the-marker-misses) from a backup, which the copy marker misses, the text's rules fail 1,196 and these none. With [power failures](../storage-sync-verification.md#power-failures), keeping them fails 32, and none if every edit is flushed. Renumbering fails about 3,400 either way. The power failure is possible because [a commit isn't flushed until its upload](local-database.md#durability). A second agent repeated these counts and confirmed the current text.
- **Blobs:** Without that check, the bucket ended without a blob in 362 of 24,000 [runs with blobs](../storage-sync-verification.md#blobs-with-whole-engines) if copies came without their blobs, and in 160 with exports. With it, none did. The later rule for [evicting blobs](blobs.md#collection-and-eviction) must also spare the blobs of pending changes under earlier ids.
- **Details:** [Copies of a local graph](copies-and-device-identity.md#copies-of-a-local-graph), [two-segments-one-seq](#two-segments-one-seq).

### renumber-after-lost-changes

- **New:** Suggest 2. It matters most if [pending changes keep their id](#pending-changes-keep-their-id). It needs only a yes.
- **Question:** The bucket lost changes that this device sent earlier and no longer has. Do its pending changes then go out under a new id at once, although pending changes keep their id otherwise?
- **The text assumes:** Yes.
- **Example:** The iPhone's change 1 was lost from the bucket, and the iPhone keeps only recent changes. It holds change 2, not yet announced. Under its old id, no device could read change 2 until someone brings change 1 back. So the iPhone sends it as change 1 of a new id.
- **Recommendation:** Yes. Your edits arrive without waiting for anyone, and this case needs no extra notice or command. The device [retires its old id first](#lost-operations-retire-first).
- **What it gives up:** The edit can exist under both ids, if a copy of the database or a later restore also brings back the old one. If you delete the edit in between, it comes back, and you have to delete it again. That takes a loss in the bucket and another accident, such as a copy or an upload whose success wasn't recorded.
- **Alternatives:** Let such changes wait until a restore brings the lost ones back. Then no deleted edit comes back. But an edit that waits is lost if its device is lost, and other devices can show old data beside new data meanwhile. Or renumber, and let each change also remove itself under the old id. That prevents more than half of the cases. It has to cover the tags of edges and nodes and the versions of data, and it can hide a different edit after a disk is restored. Either can be added later without a format change.
- **Decisive premise:** In 24,000 [runs with every fault at once](../storage-sync-verification.md#when-only-a-conflict-renumbers), a deleted edit came back in 51 if the changes are renumbered, in 20 if they also remove themselves, and in none if they wait. In 480,000 further runs with renumbering, no edit was lost and all devices agreed in the end. In [merges and moves](../storage-sync-verification.md#when-only-a-conflict-renumbers) with losses it came back in 33 and 80, and in none if they wait. A second agent repeated the counts for renumbering and waiting. It found the costs of the alternatives by running the engines. It hasn't checked this wording.
- **Before a restore:** In [runs that nobody restores at first](../storage-sync-verification.md#before-anyone-restores), waiting hides more. Some device showed something wrong in 1,997 of 24,000 runs if the changes wait, and in 1,605 if they are renumbered. Most of the devices that miss a waiting edit can't tell. In return, when the restore came that late, a deleted edit came back in 145 runs with renumbering, in 22 with the text's rules, and in none with waiting. The increase comes from renumbering together with [restores that count everything in the bucket](#restored-head-from-bucket).
- **Details:** [When the remote lacks own operations](copies-and-device-identity.md#when-the-remote-lacks-own-operations).

### captured-tags-after-new-identity

- **New:** Suggest 2
- **Question:** `vi` and the app list the versions they read before the user acted. If the database takes a new identity meanwhile, those tags may name renumbered operations, and the write kills nothing it meant to, or kills another copy's unrelated fact. Should a write that captured tags before its transaction check that the device id hasn't changed, and refuse (keeping the edited text) or translate them?
- **The text assumes:** nothing about it.
- **Checked:** In [runs of whole engines](../storage-sync-verification.md#tags-that-a-user-read-earlier) where removals name tags read earlier, 119 of 24,000 with retired and rejoined devices bring a removed edit back. None do if [pending changes keep their id](#pending-changes-keep-their-id), since tags then almost never change. The check would still be needed for the two exceptions to that rule.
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

### union-history-boundary

- **New:** Suggest 4 for scheduling alone. This assumes all own operations are valid, have passed a durable cut and keep their blob checks and notices under either schedule. It also assumes later edits can actually upload. An [invalid later edit](#invalid-own-operation-repair) or an unreadable file can otherwise block the first status and delay shared history indefinitely. The [order of the first status and the first segment](../storage-sync-decisions.md#devices-and-discovery-batch-5) is policy.
- **Question:** Should a resumed union still send as history exactly the own operations through the last seq at its local step?
- **The text assumes:** Yes. A Mac merges with one own operation, then writes another. After a crash, the log and latest cut can look just as if both were there at the local step. `history_upload = 'union'` doesn't distinguish these histories.
- **Recommendation:** Save the last own seq in the local transaction, tied to the source device id. A later cut can then advance independently. A change of identity [can renumber those operations](#renumbering-announced-operations), so the old number alone doesn't define the work under a new id.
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
