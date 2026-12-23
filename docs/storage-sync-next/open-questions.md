# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

## Before the format is frozen

A wrong answer here needs a new format version. Some of these need only a yes.

No question is left in this group.

## Before real data syncs

No format change, but devices could disagree, or data could be lost. Some of these need only a yes before such operations enter real history.

**Conversations.** These are the sittings to ask this group in, in order. An agent proposed the grouping. Agents settle the entries that concern only internal correctness (see [Choices made by agents](choices-made-by-agents.md)), and the rest goes to the owner.

1. **How a new device gets the graph.** [merging-in-version-1](#merging-in-version-1), then [snapshots-in-version-1](#snapshots-in-version-1), whose recommendation assumes that the wait in the first one is acceptable.

### merging-in-version-1

- **New:** From the design in which a hash names each change (2026-12-23).
- **Problem:** Every few edits, your Mac uploads a small object. After a year of edits on four devices there are about 73,000. You set up a new iPad, and it has to fetch every one of them. A later version could merge them into larger ones. If it also deletes the small ones, the merged one is the only copy in the bucket.
- **Question:** Does version 1 merge small objects in the bucket?
- **The text assumes:** No. It merges nothing and deletes nothing.
- **How long a new device takes,** for the simulated year of 124,000 changes in 72,926 uploads:

  | In the bucket | 6 requests at once | 16 requests at once |
  |---|---|---|
  | nothing merged | 17 minutes | 7 minutes |
  | merged, and the small ones stay | 8 seconds | 7 seconds |
  | merged, and the small ones deleted | 2 seconds | 1 second |

  A device that was offline for a week needs 8 to 20 seconds without merging. The first row grows with the history: three years take three times as long.
- **Recommendation:** No. The wait comes once for each new device, and it shows its progress. The main tradeoff is that wait.
- **What it gives up:** A quick join. Your graph can't be edited on the new device during these minutes.
- **Alternatives:**
  - *Merge, and keep the small objects.* It adds the rules for choosing blocks and for not merging twice, and the merged copies take space in the bucket. No change can be lost by it, since it only adds objects. This is the next step if the wait is too long.
  - *Merge and delete.* It also needs rules that keep two devices from each deleting the other's copy. The bucket then holds one copy of each change, and one repair on each device is no longer always enough: 13 of 60,000 runs needed a second one.
- **Changing it later:** Nothing. A segment can already list the segments that it holds, and version-1 readers understand that. A graph can be merged at any time.
- **Decisive premise:** A request takes about 85 ms, and 16 can run at once. That is an assumption, and the time of the transfer isn't in it. The [number of requests](../storage-sync-verification.md#changes-named-by-their-hashes) is counted by `verification/segment_requests.py` for the simulated year, not for your graph. If a request takes much longer on a phone, merging without deleting becomes the better choice.
- **Checked:** The safety of both kinds of merging, in models by two agents. Nothing ran against R2.
- **Details:** [What the format keeps open](compaction-and-snapshots.md#what-the-format-keeps-open).

### snapshots-in-version-1

- **New:** From the owner's answer of 2026-12-23 that every device keeps the full history.
- **Problem:** You set up a new iPad. With a snapshot, which is the graph's state in one file, it shows the graph after a few seconds, and then downloads the whole history in the background, since every device keeps it. Without snapshots, it reads the history first and works the state out from it.
- **Question:** Does version 1 have snapshots?
- **The text assumes:** No. You decided on 2026-11-04 that a new device loads a snapshot first, so that it is usable quickly. Devices then still differed in whether they kept the history.
- **Recommendation:** No. The main tradeoff is again the wait on a new device.
- **How long the wait is:** The table above, plus the time to work through the history. That was estimated for a graph like yours at the speed of a Mac: 11 to 22 seconds after a year, for 44 MB, and one to two minutes after ten years.
- **What it gives up:** The shorter wait. And if the bucket has lost a change that no device can bring back, a snapshot would still show its effect on a new device.
- **What goes away:** Their format, the rules for building, checking, loading and pruning them, and the state in which a device has the graph but not yet its history. That state is the only case in which one repair on every device didn't bring back every edit: 43 of 20,000 runs failed with snapshots, and none without.
- **Alternatives:** *Keep them,* with all of the above. New devices are then quick however long the history gets. *Merge segments instead,* as in the question above, which also makes a join short.
- **Changing it later:** Nothing. `snapshots/` is reserved, and version-1 programs ignore it. Devices that don't keep the full history would need snapshots, so they fit with that feature.
- **Decisive premise:** An iPhone works through the history fast enough. That isn't measured. [2 to 4 MiB a second](../storage-sync-decisions.md#atomic-groups) was measured on a Mac with the prototype. The import is one large change, so an iPhone has to apply it in one go with the app open. If that takes more than about a minute, snapshots are worth their rules.
- **Checked:** The runs, by [a model](../storage-sync-verification.md#changes-named-by-their-hashes). The times on a phone, by nobody.
- **Details:** [Compaction and snapshots](compaction-and-snapshots.md), [New devices](rebuilding-and-recovery.md#new-devices).

## Before the owner's graph is migrated

The migration writes the answer into history.

No question is left in this group.

## Can change at any time, but not chosen

These can change at any time, without a format change or a migration, so agents may decide them under the conditions in Choices made by agents. The one below would change a decision of the owner's, so it goes to the owner.

### add-for-existing-graph

- **New:** From the design in which a hash names each change (2026-12-23).
- **Problem:** You copied a local graph from your Mac mini to your MacBook, and edited both for a month. You run `ge sync add` on the mini, and then on the MacBook, with the same bucket. You decided that the second one refuses and names the merge. The numbers of changes could then clash, which can't happen any more.
- **Question:** Should `ge sync add` go on by itself when the bucket already holds the same graph?
- **The text assumes:** No, as you decided on 2026-12-23.
- **If it refuses:** The MacBook prints `graph-already-exists` and the `ge sync join --merge` command. You run that, and both Macs have the edits of both.
- **If it goes on:** The MacBook has the same result after the first command. You may not have known that the other copy was synced. The two months of edits are then already joined on both, which can't be undone. A note that you changed on both shows as a conflict, and a label that you made on both is there twice.
- **Recommendation:** Keep refusing. One of your reasons still holds: `add` would do something that can't be undone, unasked. The main tradeoff is one more command, once for each copy.
- **Alternative:** `add` asks on a terminal whether to merge, and refuses elsewhere. It saves copying the command, and adds a second way to start a merge.
- **Changing it later:** Nothing. Only the command and the engine's first-sync check change.
- **Decisive premise:** Going on is as safe as merging. In the models of two agents, copies that share a bucket lost no edit. Keys, files and the first-sync check weren't in them.
- **Details:** [`add`](commands-and-configuration.md#ge-sync), [First sync](encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged), [decision log](../storage-sync-decisions.md#the-operation-log-as-the-definitive-copy)

## Reserved for the owner

These could change at any time too, but the owner has said they want to think about them, or the answer would change a decision of theirs.

### star-for-member

- **Question:** Should `*` become the spelling that creates or names a child as a member? Both `*` and `.` stay for now.
- **The text assumes:** Both spellings stay, and only `.` constructs a member.
- **Details:** [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes)

### hierarchy-shape

- **Question:** What should the hierarchy of system nodes look like once the parts that carry meaning are designed?
- **The text assumes:** Today's shape: `system-nodes` links directly to each system node, apart from two nested cases. The migration writes this shape into history, so a later redesign changes it with new changes to the graph, and the old shape stays in the history.
- **Details:** [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes)

### hierarchy-root-token

- **Question:** Which token does `ge` use for the root of the hierarchy of system nodes? It must not read as the start of an id, a label or the current node.
- **The text assumes:** nothing; system nodes are written by their ids until it is chosen
- **Details:** [review question 20](../storage-sync-drafts/review-findings-questions.md#20-how-ge-names-a-system-node)

## Settled, but still linked from the verification tracker

#### compaction-design-base

[merging-in-version-1](#merging-in-version-1) replaces this question.

#### giving-up-on-lost-changes

The owner answered this on 2026-12-23: an edit that no device holds is gone, and no command declares it lost. See the [decision log](../storage-sync-decisions.md#the-operation-log-as-the-definitive-copy).