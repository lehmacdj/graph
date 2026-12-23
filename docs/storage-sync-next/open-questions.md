# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

## Before the format is frozen

A wrong answer here needs a new format version. Some of these need only a yes.

No question is left in this group.

## Before real data syncs

No format change, but devices could disagree, or data could be lost. Some of these need only a yes before such operations enter real history.

**Conversations.** These are the sittings to ask this group in, in order. An agent proposed the grouping. Later ones may change as answers settle their questions. Agents settle the entries that concern only internal correctness (see [Choices made by agents](choices-made-by-agents.md)), and the rest goes to the owner.

1. **Two edits with one number.** [claim-before-upload](#claim-before-upload).
2. **Merged segments and snapshots.** [compaction-design-base](#compaction-design-base), then [snapshots-in-version-1](#snapshots-in-version-1), whose recommendation assumes a yes to the first.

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

### snapshots-in-version-1

- **New:** From the owner's answer of 2026-12-23 that every device keeps the full history.
- **Problem:** You set up a new iPad. It loads a snapshot, which is the graph's state in one file, and shows the graph. Then it downloads the whole history in the background, since every device keeps it now. Without snapshots, it would download the history first and work the state out from it. You would wait longer once, on each new device.
- **Question:** Does version 1 need snapshots?
- **The text assumes:** Yes. You decided on 2026-11-04 that a new device loads a snapshot first, so that it is usable quickly. Devices then still differed in whether they kept the history.
- **Recommendation:** No, leave them out of version 1, if [merged segments may replace small ones](#compaction-design-base). Merging then has to be on before a new device joins a graph that has synced for long. The main tradeoff is the wait on a new device.
- **How long the wait is:** These are estimates for a graph like yours, at the speed measured on a Mac.

  | Graph | Snapshot | History | Working through the history |
  |---|---|---|---|
  | just imported | 24 MB | 24 MB | 6 to 12 seconds |
  | after a year | about 24 MB or more | 44 MB | 11 to 22 seconds |
  | after ten years | not estimated | 175 to 225 MB | one to two minutes |

  Loading a snapshot takes time too, so the difference is smaller than the last column, and at first there is none. The download comes on top. After a year it is about 145 objects if small segments are merged. If they aren't, it is about 73,000, or an hour and a half when they are fetched one by one.
- **What it gives up:** The shorter wait. And if the bucket has lost an old change, a new device stops there until a restore, where a snapshot would have shown its effect. Every other device holds that change now, so a restore on one of them brings it back.
- **What else snapshots do now:** Little. A device with its whole history rebuilds from that. Without snapshots, a new device keeps the marks of old deletions, about 11,000 small rows a year.
- **What goes away:** Their format, the rules for building, checking, loading and pruning them, one of three ways to rebuild, and the state in which a device has the graph but not yet its history. Only damage to a database then leaves a log incomplete. An iPhone no longer works through its whole history into a second database at night, nor uploads 24 MB or more for each snapshot.
- **Alternatives:**
  - *Keep them,* as the text says. New devices stay quick however long the history gets, and it needs all of the above.
  - *Build them after the first release.* This is the recommendation with a promise. The implementation can measure first.
- **Changing it later:** Snapshots can be added at any time without a format change, since `snapshots/` is reserved. Devices that don't keep the full history would need them, so they fit with that feature.
- **Decisive premise:** An iPhone works through the history fast enough. That isn't measured. The [24 MB](../storage-sync-decisions.md#compaction-and-snapshots) and the [growth](../storage-sync-drafts/oplog-v2.md) of 15 to 20 MB a year are a draft's estimate and a simulation, and [2 to 4 MiB a second](../storage-sync-decisions.md#atomic-groups) was measured on a Mac with the prototype. The import is one large change, so an iPhone has to apply it in one go with the app open. If that takes more than about a minute, keep snapshots.
- **Checked:** One agent, by reading the specification and the drafts. No second agent has checked it.
- **Details:** [Snapshots](compaction-and-snapshots.md#snapshots), [New devices and backfill](rebuilding-and-recovery.md#new-devices-and-backfill), [the simulated year](../storage-sync-drafts/compaction-v2.md#part-5-numbers).

### compaction-design-base

- **Problem:** Your iPhone sends its changes 1 to 16 in three small objects. The Mac merges them into one and deletes the three. The merged object is then the only copy in the bucket. If the bucket ever loses it, your devices still hold 1 to 16, and a restore brings them back. In a simulated year, three devices left about 73,000 small objects without merging and deleting, and 145 with it. A device that was away for 30 days needed about 5,800 requests to catch up, and 62.
- **Question:** May a device delete the small objects from the bucket once a merged one holds the same changes?
- **The text assumes:** Yes, under the rules in [Deleting segments](compaction-and-snapshots.md#deleting-segments). The deleting device has written the merged object, or opened and checked it, in the same pass. Its changes are the same byte for byte, all of them are announced, and it is still listed just before each deletion.
- **Recommendation:** Yes, under these rules. Your decision that every device keeps the full history makes it safer, since the bucket no longer holds the only complete copy.
- **What it gives up:** The second copy in the bucket. If a merged object is lost, the bucket needs a repair from a device or a backup.
- **Alternatives:**
  - *Delete nothing in version 1.* This is the simplest and safest, and deleting can be added later without a format change. But merging alone saves nothing, since readers fetch the small objects too. Catching up stays slow, and every new device fetches every small object, since it downloads the whole history.
  - *A device deletes only changes that it holds itself.* One more condition. Nearly every device meets it now, all but those that are still downloading the history. It only makes sure of a copy that normally exists anyway.
  - *Each device deletes only its own objects.* Fewer devices act at once, but the objects of devices that are gone never shrink.
- **Decisive premise:** If nothing else deletes objects and no head falls, no change loses its last copy. That is [proved, and held in 1,500 random runs of each variant](../storage-sync-verification.md#compaction-with-delayed-writes). With outside losses, [listing again](../storage-sync-verification.md#leaving-a-bucket-exports-and-lost-changes) closes most of the gap: a forced loss cost history in 7 of 868 runs without it and in 0 of 810 with it. In other runs, history was missing in 4 of 24,000 with it and 33 without, until another restore. Real providers weren't tested. The object and request counts are from a [simulated year](../storage-sync-drafts/compaction-v2.md#part-5-numbers) with 124,000 changes, not from your graph.
- **When it matters:** The first version that syncs [merges and deletes nothing](choices-made-by-agents.md#rollout), so the answer is needed only before merging is turned on.
- **Details:** [compaction, Part 4](../storage-sync-drafts/compaction-v2.md#part-4-failure-and-concurrency-for-what-is-new). How segments are built and passes run is the agent choice [compaction-passes](choices-made-by-agents.md#compaction-passes).

## Before the owner's graph is migrated

The migration writes the answer into history.

**Conversations.** One sitting, together with [gc-and-types](#gc-and-types) from the next group.

1. **What types mean in practice.** [corrected-type-detection](#corrected-type-detection), then [gc-and-types](#gc-and-types).

### corrected-type-detection

- **New:** From the owner's answer of 2026-12-23 that all files get a type, and that a script finds it.
- **Problem:** Your script asks `file` for the kind of a file, and for its usual extension. If `file` knows no extension, the script judges by the text instead and drops what `file` said. So a ZIP file becomes "unknown bytes", a CSV or SVG file plain text, and a note that contains only `2019` becomes JSON. The migration would write that down.
- **Question:** Does the migration find types by a corrected version of your script?
- **The text assumes:** Yes. `file` decides, and only where it says plain text, unknown or empty does `ge` look at the text itself.
- **Recommendation:** Yes. It is also shorter than the script: of its rules for text, only the one for URLs is left, since `file` finds JSON, HTML and XML by itself. Images and videos in your graph get the same types either way, apart from rare kinds such as AVIF.
- **What changes for a file:**

  | Content | Your script | Corrected |
  |---|---|---|
  | PNG, JPEG, GIF, WebP, MP4, PDF, JSON | the usual type | the same |
  | only a URL, as in your 964 bookmarks | `text/uri-list` | the same |
  | a note that starts with a URL | `text/uri-list` | `text/plain` |
  | only `2019`, `true` or `"hi"` | `application/json` | `text/plain` |
  | CSV, SVG | `text/plain` | `text/csv`, `image/svg+xml` |
  | ZIP | `application/octet-stream` | `application/zip` |
  | HEIC, AVIF, QuickTime | plain text or unknown | `image/heic`, `image/avif`, `video/quicktime` |
  | XML | `application/xml` | `text/xml` |
- **What it gives up:** The accuracy that you measured was the script's. The corrected rules have only been tried on small samples.
- **Alternatives:**
  - *The script as it is.* It was tested on your files, and gives the wrong types above.
  - *Bookmarks as plain text too.* That needs no rule for text at all, but then no list separates your 964 bookmarks from your notes.
- **Decisive premise:** `file` names no extension for these kinds, so the script falls back to the text. An agent ran the script's functions on 41 small samples with `file` 5.41 on 2026-12-23. The samples were made by hand, some of them only the first bytes of a file. In the table, the script asks for the extension with `--brief`, as `ge`'s copy of it does. Without that, as it is written, a file's path gets into the answer. Given a full path, it then finds no extension at all, and called the PNG sample unknown bytes.
- **Not checked:** Your files. Before the migration, both versions can be run on them, to list every file where they differ. In your graph, by `file`, that is at least 1 ZIP, 2 CSV, 1 AVIF and 1 XML file, and any notes like those above.
- **Changing it later:** Types that were written stay in the history. Correcting one is an edit that shows the file as modified that day.
- **Details:** [How a type is found](imports-types-and-migration.md#how-a-type-is-found), [the counts](../storage-sync-decisions.md#migration-and-node-file-graphs)

## Can change at any time, but not chosen

These can change at any time, without a format change or a migration, so agents may decide them under the conditions in Choices made by agents. This one goes to the owner, since its recommendation changes an earlier answer of theirs.

### gc-and-types

- **New:** From the owner's answer of 2026-12-23 that all files get a type.
- **Problem:** You remove the last link to a photo. `gc` should then list it as lost. But the photo still has its type, so the node `image/png` leads to it. You decided that `gc` has three groups: what nothing leads to, what only a type or an import URL leads to, and what a tag leads to. Now that every file has a type, the first group would never hold a file.
- **Question:** Does `gc` ignore types when it decides what still leads to a node?
- **The text assumes:** Yes. The three groups stay, and a type or an extension alone counts as nothing.
- **Recommendation:** Yes. A type that a program wrote says nothing about whether you still want the file.
- **What it gives up:** A file that you gave a type by hand and linked nowhere else is listed as lost too. `gc` only lists, so nothing is deleted.
- **Alternatives:** *Count types, as you decided.* It needs no exception, but `gc` without an option then shows only nodes without data, and lost files show up only under `--indexed`, among everything that an import URL leads to. Or *list the first two groups by default*, which buries lost files the same way.
- **Decisive premise:** Every file with data has a type after the migration ([Who writes types](imports-types-and-migration.md#who-writes-types)), and `gc` as built follows types like any other link (`unreachedNodes` in `cli/src/DAL/Log/Unreached.hs`). Checked by reading.
- **Changing it later:** Free. Nothing is stored.
- **Details:** [Garbage collection](data-conflicts-in-use.md#garbage-collection)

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

## Settled, but still linked from the verification tracker

#### giving-up-on-lost-changes

The owner answered this on 2026-12-23: an edit that no device holds is gone, and no command declares it lost. See the [decision log](../storage-sync-decisions.md#the-operation-log-as-the-definitive-copy).
