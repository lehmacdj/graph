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

- **Problem:** Your iPhone sends its changes 1 to 16 in three small objects. The Mac merges them into one and deletes the three. If the bucket loses the merged object at the wrong moment, 1 to 16 are gone from it. They then survive only on a device or in an export with the full log. Without deleting, three devices leave about 73,000 small objects after a year, and 145 with it.
- **Question:** May a device delete the small objects from the bucket once a merged one holds the same changes?
- **The text assumes:** Yes, under the rules in [Deleting segments](compaction-and-snapshots.md#deleting-segments). The deleting device has opened the merged object in the same pass, its changes are the same byte for byte, all of them are announced, and it is still listed just before each deletion.
- **Recommendation:** Yes, under these rules.
- **What it gives up:** The second copy in the bucket. If a merged object is lost, or is lost between the last listing and the deletion, only a restore from a full log or an export brings its changes back.
- **Alternatives:**
  - *Delete nothing in version 1.* This is the simplest and safest, and deleting can be added later without a format change. Listings grow for good.
  - *Each device deletes only its own objects.* Fewer devices act at once, but the objects of devices that are gone never shrink.
  - *Keep deleted objects for a while.* It needs a second place in the bucket and a second cleanup. A Mac with the full log already is such a copy.
- **Decisive premise:** If nothing else deletes objects and no head falls, no change loses its last copy. That is [proved, and held in 1,500 random runs of each variant](../storage-sync-verification.md#compaction-with-delayed-writes). With outside losses, [listing again](../storage-sync-verification.md#leaving-a-bucket-exports-and-lost-changes) closes most of the gap: a forced loss cost history in 7 of 868 runs without it and in 0 of 810 with it. In other runs, 4 of 24,000 still lost some. Real providers weren't tested. The object counts are from a [simulated year](../storage-sync-drafts/compaction-v2.md#part-5-numbers).
- **Details:** [compaction, Part 4](../storage-sync-drafts/compaction-v2.md#part-4-failure-and-concurrency-for-what-is-new). How segments are built and passes run is the agent choice [compaction-passes](choices-made-by-agents.md#compaction-passes).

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

These can change at any time, without a format change or a migration, so agents may decide them under the conditions in Choices made by agents. This one goes to the owner, since its recommendation changes an earlier answer of theirs.

### giving-up-on-lost-changes

- **Problem:** The bucket loses your iPhone's change 96, and no Mac or export has it. The iPhone's unsent edits 97 to 99 [wait behind it](copies-and-device-identity.md#changes-that-wait-under-an-earlier-id), and only the iPhone shows them. If it ever needs [a rebuild](rebuilding-and-recovery.md#rebuilding), its graph stays read-only. If the iPhone is gone and 97 to 99 are in the bucket, devices that join later never show them.
- **Question:** Can version 1 ship without a command that goes on without the lost change?
- **The text assumes:** Yes. A notice names the missing changes, and the edits stay on the device.
- **Recommendation:** Yes. It takes a loss that nobody can repair, nothing disappears without a notice, and the command can be added later without a format change.
- **What it gives up:** Until then, the only way on for such an iPhone is to note the waiting edits, join again in an empty directory and make them again by hand. You accepted that such changes wait on the condition that there is a notice and a command, so this changes that answer.
- **Alternatives:** Build one of two commands now.
  - *Send the waiting edits under new numbers.* It works on a phone alone. It doesn't help with later changes of a device that is gone, and a deleted edit can come back.
  - *Declare change 96 empty.* Everything behind it then goes on under its own number, on every device. It needs a device with the full log, or an export. If 96 turns up after all, the bucket holds two histories.
- **With either command:** A device that still shows change 96 can differ from the others, and loses it at its next rebuild.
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
- **Example:** Your Mac is off for six months, and you edit on the iPhone. A new iPad then loads the Mac's last snapshot and reads six months of changes after it. If you only ever use a graph on phones, there is no snapshot at all, and a new phone reads the whole history. For a graph like yours that is about 24 MB, or 6 to 12 seconds of work at the speed measured on a Mac, and longer on a phone.
- **Question:** Should only devices that keep the full history build snapshots? Changing this later changes nothing that is stored.
- **The text assumes:** Yes. A phone builds them only if its full history is turned on.
- **Recommendation:** Yes. There is then one way to build, from the device's own log, and no download.
- **What it gives up:** The two cases in the example. No edit is ever missing, only the start is slower. It also narrows an earlier decision, that iOS builds snapshots in a background task, which was made before devices could keep the full history.
- **Alternatives:** (a) A phone builds when no other device can. It loads the last snapshot, downloads the changes since and works from those, which is a second way to build. It also can't know when it applies, since you decided that devices don't publish whether they keep the full history. It would have to guess from the age of the newest snapshot. (b) Every device builds, phones included. This needs the same second way, and phones then download and upload in the background what a Mac has at hand.
- **Decisive premise:** Reading the whole history is fast enough. The [24 MB](../storage-sync-decisions.md#compaction-and-snapshots) are a draft's estimate for your graph after its import, and [2 to 4 MiB a second](../storage-sync-decisions.md#atomic-groups) was measured on a Mac. The speed on an iPhone isn't measured, and nothing of this is built.
- **Details:** [Building a snapshot](compaction-and-snapshots.md#building-a-snapshot), [compaction question 5](../storage-sync-drafts/compaction-v2.md#5-who-builds-snapshots-and-from-what-old-question-7-reshaped)
