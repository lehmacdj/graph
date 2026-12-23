# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

## Before the format is frozen

A wrong answer here needs a new format version. Some of these need only a yes.

No question is left in this group.

## Before real data syncs

No format change, but devices could disagree, or data could be lost. Some of these need only a yes before such operations enter real history.

**Conversations.** These are the sittings to ask this group in, in order. An agent proposed the grouping. Later ones may change as answers settle their questions. Agents settle the entries that concern only internal correctness (see [Choices made by agents](choices-made-by-agents.md)), and the rest goes to the owner.

1. **Copies and the full history.** [claim-before-upload](#claim-before-upload), [add-existing-graph](#add-existing-graph), [full-log-off-deletes](#full-log-off-deletes).
2. **Deleting merged segments, and lost changes.** [compaction-design-base](#compaction-design-base), and from a later group [giving-up-on-lost-changes](#giving-up-on-lost-changes).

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

- **Problem:** Your iPhone sends its changes 1 to 16 in three small objects. The Mac merges them into one and deletes the three. The merged object is then the only copy in the bucket. If the bucket ever loses it, 1 to 16 survive only on a device or in an export with the full log. In a simulated year, three devices left about 73,000 small objects without merging and deleting, and 145 with it. A device that was away for 30 days needed about 5,800 requests to catch up, and 62.
- **Question:** May a device delete the small objects from the bucket once a merged one holds the same changes?
- **The text assumes:** Yes, under the rules in [Deleting segments](compaction-and-snapshots.md#deleting-segments). The deleting device has written the merged object, or opened and checked it, in the same pass. Its changes are the same byte for byte, all of them are announced, and it is still listed just before each deletion.
- **Recommendation:** Yes, under these rules.
- **What it gives up:** The second copy in the bucket. If a merged object is lost, before or after the small ones are deleted, only a restore from a full log or an export brings its changes back.
- **Alternatives:**
  - *Delete nothing in version 1.* This is the simplest and safest, and deleting can be added later without a format change. But merging alone saves nothing, since readers fetch the small objects too. Catching up stays slow, and a new device without a recent snapshot fetches every small object.
  - *Only a device with the complete history deletes.* That device then holds a second copy of all it deletes. It is one more condition, and a graph with only iPhones and iPads never shrinks, unless one of them keeps the full history.
  - *Each device deletes only its own objects.* Fewer devices act at once, but the objects of devices that are gone never shrink.
  - *Keep deleted objects for a while.* It needs a second place in the bucket and a second cleanup. A Mac with the full log already is such a copy.
- **Decisive premise:** If nothing else deletes objects and no head falls, no change loses its last copy. That is [proved, and held in 1,500 random runs of each variant](../storage-sync-verification.md#compaction-with-delayed-writes). With outside losses, [listing again](../storage-sync-verification.md#leaving-a-bucket-exports-and-lost-changes) closes most of the gap: a forced loss cost history in 7 of 868 runs without it and in 0 of 810 with it. In other runs, history was missing in 4 of 24,000 with it and 33 without, until another restore. Real providers weren't tested. The object and request counts are from a [simulated year](../storage-sync-drafts/compaction-v2.md#part-5-numbers) with 124,000 changes, not from your graph.
- **When it matters:** The first version that syncs [merges and deletes nothing](choices-made-by-agents.md#rollout), so the answer is needed only before merging is turned on.
- **Details:** [compaction, Part 4](../storage-sync-drafts/compaction-v2.md#part-4-failure-and-concurrency-for-what-is-new). How segments are built and passes run is the agent choice [compaction-passes](choices-made-by-agents.md#compaction-passes).

## Before the owner's graph is migrated

The migration writes the answer into history.

**Conversations.** One sitting for the whole group, in this order. No answer here depends on another.

1. **What the migration writes.** [import-creation-times](#import-creation-times), [import-file-times](#import-file-times), [migration-typing](#migration-typing), [reuse-by-hash](#reuse-by-hash), [hierarchy-label-edits](#hierarchy-label-edits).

### import-creation-times

- **Problem:** You imported a photo in March 2022 and tagged it in June 2025. Your graph holds both dates, and lists show the latest, June 2025. If the migration writes only the first, the list shows March 2022 afterwards, and nothing in the new graph says that you touched the photo in 2025.
- **Question:** Which of a node's dates does the migration write?
- **The text assumes:** All of them. The earliest is the creation time, which you decided, and the latest is the modification time.
- **Recommendation:** All of them. Lists then show the same dates as before. You said this once already ("one time for every instant in the tree"), but about a design that was then replaced, so please confirm it.
- **What it gives up:** About 0.4 MB of history. 11,054 nodes get the dot that marks a modified node, 7,576 of them for dates less than a minute apart. Hiding such dots can be decided at any time. Times are rounded down to the millisecond.
- **Alternatives:** Only the earliest and the latest: the same lists and 3,584 fewer entries, but the dates between them are then only in the old graph. Or only the earliest: no dots, but for 2,568 nodes the date in lists moves back by a day or more, and for 930 of them by a year or more.
- **Decisive premise:** `ge` and the app show the latest date today (`docTimestamp` in `cli/src/Models/Augmentation/Preview.hs`, `computeNodeWithTimestamp` in the app), and the new lists show the modification time, [as you decided](../storage-sync-decisions.md#clocks-and-times-batch-4-and-the-date-tree-redesign). An agent counted 23,991 nodes with a date and 38,629 dates on 2026-12-23. The size is an estimate, since the import isn't built.
- **Changing it later:** Dates that were written can't be taken back. Missing ones could be added while the old graph exists, with a command that version 1 doesn't have.
- **Details:** [Importing node files](imports-types-and-migration.md#importing-node-files), [Node times](merge-semantics.md#node-times)

### import-file-times

- **Problem:** 3,309 of your files have no date in the graph, so lists show none. The files themselves have dates, but those often say when a program copied or rewrote the file, not when you added it. You suggested that an import should probably use such dates. For folders that is decided.
- **Question:** Does the migration use the dates of the files in your old graph?
- **The text assumes:** No. A node without a date in the graph stays without one.
- **Recommendation:** No. No date is better than one that may be wrong and can't be taken back.
- **What it gives up:** A rough date for those 3,309 files. An edit that left no date in the graph stays undated, as today.
- **Alternatives:** Give the 3,309 files the day on which their file was created. That matches folder imports, but 1,124 of them share one day, which suggests a copy. Or use modification dates too, which are much worse.
- **Decisive premise:** File dates are unreliable in this graph. Of the 22,549 files that also have a date in the graph, 75% were created within a day of it, and 21% at least 30 days later. Of the 23,991 nodes with a date, 79% have a node file that was modified at least 30 days after the last one. You [measured](../storage-sync-decisions.md#migration-and-node-file-graphs) this on 2026-12-23. How good the dates of the 3,309 are can't be measured.
- **Changing it later:** The dates exist only in the old graph and are easily lost in a copy, so keep it where it is. Adding them later needs a new command.
- **Details:** [Importing node files](imports-types-and-migration.md#importing-node-files), [Directory imports](imports-types-and-migration.md#directory-imports)

### migration-typing

- **Problem:** After the migration, your iPhone knows about all your files but holds almost none of the large ones. A photo and a video then look the same until you tap one and it downloads. A stored type would tell them apart, and would let you list all your videos.
- **Question:** Do the migration and later imports write down what type each file has?
- **The text assumes:** No. A program looks at the content when it has it. You can still give a file a type by hand, with `tag`.
- **Recommendation:** No, not in version 1. Nearly all your large files are images, so a program can assume an image and show the size. That leaves out a rule for every import, and types that go out of date when a file changes. It is a judgement about usefulness, and it goes against what an agent recommended before the counts.
- **What it gives up:** Lists by type, and knowing before the download that a file isn't an image. You have said that types will be in the graph, and this puts it off.
- **Alternative:** Yes. Each file above 1 KiB is put under one type, such as `@mime-types/image/png`, as if it were tagged. The type comes from the content alone (`file(1)`), never from the name or the server. Smaller files get none, since every device has their content. No extension is stored, since the file's name or URL is still there. This writes 23,941 links, about 1.1 MB. A yes covers all of this.
- **Decisive premise:** Of the 23,941 files above 1 KiB, 23,842 are images. The other 99 are 60 JSON files, 12 web pages, 11 videos and 16 others. All 1,917 smaller files are plain text. You [measured](../storage-sync-decisions.md#migration-and-node-file-graphs) this on 2026-12-23. If you expect to add many videos or documents, the alternative is better.
- **Changing it later:** From no to yes: a new command on a device that has every file, and your permission to use the import flag again, since otherwise every file shows as modified that day. No new format. From yes to no: about 24,000 removals, which stay in the history like the links themselves.
- **Details:** [Media types and file extensions](imports-types-and-migration.md#media-types-and-file-extensions), [types and extensions questions 3 to 6](../storage-sync-drafts/types-extensions.md#4-open-questions-for-the-owner)

### reuse-by-hash

- **Problem:** You saved a picture in 2024 and tagged it. Today you import the same picture from another address. You want to land on your tagged picture, not on a second copy without tags. But a small text file that contains only `TODO` must not become the same node as your label `TODO`: editing the file would rename the label.
- **Question:** When does an import use a node that you already have, instead of making a new one?
- **The text assumes:** When the content is identical and larger than 1 KiB. Smaller content is only recognized in the place it was imported to before.
- **Recommendation:** That rule. You leaned towards requiring a matching media type as well. That needs stored types, and a file whose type you corrected by hand would no longer be found. The size does the same job without them.
- **What it gives up:** The same small file in two folders becomes two nodes, where today it is one. The same larger file in two folders is still one node, so editing it in one place changes the other, as today.
- **Alternatives:** Only recognize a file in the same place, as the new `ge` does now. That is the simplest rule, but every further address gives you an untagged copy. Or require a matching type, as above.
- **Decisive premise:** In your graph, 506 larger files were imported from more than one place, and no small one was. No label is longer than 1 KiB. Only 9 larger files didn't come from an import. You [measured](../storage-sync-decisions.md#migration-and-node-file-graphs) this on 2026-12-23.
- **Changing it later:** Free, for imports from then on. Copies made until then have to be merged by hand.
- **Details:** [Reusing a node with the same content](imports-types-and-migration.md#reusing-a-node-with-the-same-content), [review question 7](../storage-sync-drafts/review-findings-questions.md#7-which-nodes-an-import-may-reuse-by-hash)

### hierarchy-label-edits

- **Problem:** You open the label `description` in `vi` and change it to `note`. The graph finds descriptions through that text. From then on, on every device, typing `description` makes an ordinary link, and new descriptions no longer show as descriptions.
- **Question:** Can you edit the texts of the 16 labels that the system itself uses, such as `tags` and `description`?
- **The text assumes:** No. `ge` and the app refuse it, as they refuse data on the origin.
- **Recommendation:** No. You can still rename any single link that uses such a label, and make another text find it.
- **What it gives up:** It is an exception to your decision that a label's text can be edited by hand.
- **Alternatives:** Allow it, and accept that one edit can break descriptions, favorites or names everywhere. Or allow it and restore the text when a graph is opened, which undoes an edit without a word.
- **Decisive premise:** Typing finds these labels only through that text ([The label index](labels-and-system-nodes.md#the-label-index), [System labels](labels-and-system-nodes.md#system-labels)). Checked against the text by two agents.
- **Changing it later:** Allowing it later costs nothing.
- **Details:** [System nodes](labels-and-system-nodes.md#system-nodes), [review question 11](../storage-sync-drafts/review-findings-questions.md#11-editing-the-hard-coded-plain-labels-of-the-hierarchy)

## Can change at any time, but not chosen

These can change at any time, without a format change or a migration, so agents may decide them under the conditions in Choices made by agents. This one goes to the owner, since its recommendation changes an earlier answer of theirs.

### giving-up-on-lost-changes

- **Problem:** The bucket loses your iPhone's change 96, and no Mac or export has it. The iPhone's unsent edits 97 to 99 [wait behind it](copies-and-device-identity.md#changes-that-wait-under-an-earlier-id), and only the iPhone shows them. If it ever needs [a rebuild](rebuilding-and-recovery.md#rebuilding), its graph stays read-only. If the iPhone is then gone, no other device ever shows them, even though 97 to 99 may be in the bucket.
- **Question:** Can version 1 ship without a command that goes on without the lost change?
- **The text assumes:** Yes. A notice names the missing changes, and the edits stay on the device.
- **Recommendation:** Yes. It takes a loss that nobody can repair, nothing disappears without a notice, and the command can be added later without a format change.
- **What it gives up:** Until then, you make the waiting edits again by hand on the iPhone, whose new edits do sync. If it is stuck in a rebuild, you note them and set the graph up again in an empty directory. When you decided that pending changes keep their id, the log recorded that stuck ones need a notice and a command. This leaves out the command for now. You have already accepted that a rebuild can stay stuck for good.
- **Alternatives:** Build one of two commands now.
  - *Send the waiting edits under new numbers.* It works on a phone alone. It doesn't help with later changes of a device that is gone, and a deleted edit can come back.
  - *Declare change 96 empty.* Everything behind it then goes on under its own number, on every device. Only a device with the full log was tried in the runs. If 96 turns up after all, the bucket holds two histories.
- **With or without a command:** A device that still shows change 96 can differ from the others, and loses it if it rebuilds from the bucket.
- **Decisive premise:** No device, export or copy of the bucket holds the lost change. Otherwise a restore brings everything back. A Mac keeps the full log by default, so this mostly concerns graphs with only iPhones and iPads.
- **Checked:** [Runs of both commands](../storage-sync-verification.md#leaving-a-bucket-exports-and-lost-changes), and [what renumbering has to solve](../storage-sync-verification.md#when-only-a-conflict-renumbers).
- **Details:** [Copies and device identity](copies-and-device-identity.md#changes-that-wait-under-an-earlier-id), [Missing operations](discovery-and-upload.md#missing-operations).

## Reserved for the owner

These could change at any time too, but the owner has said they want to think about them, or the answer would change a decision of theirs.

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

### snapshot-builders

- **The problem:** A snapshot lets a new device start without reading the whole history. By default, a Mac keeps the full history and a phone doesn't. If only devices with the full history build snapshots, none are built while no such device syncs.
- **Example:** Your Mac is off for six months, and you edit on the iPhone. A new iPad then loads the Mac's last snapshot and reads six months of changes after it. If you only ever use a graph on phones, there is no snapshot at all, and a new phone reads the whole history. For a graph like yours that is about 24 MB, or 6 to 12 seconds of work at the speed measured on a Mac, and longer on a phone. A snapshot of it is about as large at first. The history then grows by 15 to 20 MB a year in a simulation, so ten years take one to two minutes on a Mac.
- **Question:** Should only devices that keep the full history build snapshots? Changing this later changes nothing that is stored.
- **The text assumes:** Yes. A phone builds them only if its full history is turned on.
- **Recommendation:** Yes. There is then one way to build, from the device's own log, and no download.
- **What it gives up:** The two cases in the example, and the same delay when a phone rebuilds. If the bucket is whole, only the start is slower. If it has lost an old change, a snapshot can still show its effect, while a device that reads the whole history stops there and misses that device's later changes until a restore. A graph with only phones can avoid all this by turning on the full history on one of them. It also narrows an earlier decision, that iOS builds snapshots in a background task, which was made before devices could keep the full history.
- **Alternatives:** (a) A phone builds when no other device can. It loads the last snapshot, downloads the changes since and works from those, which is a second way to build. It also can't know when it applies, since you decided that devices don't publish whether they keep the full history. It would have to guess from the age of the newest snapshot. (b) Every device builds, phones included. This needs the same second way, and phones then download and upload in the background what a Mac has at hand. Both mean looking again at your decision that a snapshot is one object, since a phone's interrupted upload starts again whole.
- **Decisive premise:** Reading the whole history is fast enough. The [24 MB](../storage-sync-decisions.md#compaction-and-snapshots) are a draft's estimate for your graph after its import, the [growth](../storage-sync-drafts/oplog-v2.md) is simulated, and [2 to 4 MiB a second](../storage-sync-decisions.md#atomic-groups) was measured on a Mac. The speed on an iPhone isn't measured, and nothing of this is built.
- **Details:** [Building a snapshot](compaction-and-snapshots.md#building-a-snapshot), [compaction question 5](../storage-sync-drafts/compaction-v2.md#5-who-builds-snapshots-and-from-what-old-question-7-reshaped)
