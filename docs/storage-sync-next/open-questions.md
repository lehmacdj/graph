# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

**The next conversation.** An agent proposed these questions and their order:

1. [snapshots-in-version-1](#snapshots-in-version-1): whether a new device can show the graph before it has read the history.
2. [merging-in-version-1](#merging-in-version-1): how long reading the history takes.
3. [editing-while-joining](#editing-while-joining): what you can do meanwhile. It matters less if one of the first two makes the wait short.
4. [add-for-existing-graph](#add-for-existing-graph): independent of the others.

Agents settle entries that concern only internal correctness (see [Choices made by agents](choices-made-by-agents.md)), and the rest goes to the owner.

## Before the format is frozen

A wrong answer here needs a new format version. Some of these need only a yes.

No question is left in this group.

## Before real data syncs

No format change, but devices could disagree, or data could be lost. Some of these need only a yes before such operations enter real history.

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
- **How long the wait is:** The table above, plus the time to work through the history. That was estimated for a graph like yours at the speed of a Mac: 13 to 26 seconds after a year, and about one to two and a half minutes after ten. That is 2 to 4 MiB a second for about 53 MB after a year: [24 MB for the import](../storage-sync-decisions.md#compaction-and-snapshots), an old estimate, and 28.5 MB for the year of the table, as `verification/segment_requests.py` counts it.
- **What it gives up:** The shorter wait. And if the bucket has lost a change that no device can bring back, a snapshot would still show its effect on a new device.
- **What goes away:** Their format, the rules for building, checking, loading and pruning them, and the state in which a device has the graph but not yet its history. In that state, one repair on every device doesn't always bring back every edit: [123 of 20,000 runs](../storage-sync-verification.md#changes-named-by-their-hashes) failed with snapshots, and none without.
- **Alternatives:** *Keep them,* with all of the above. New devices are then quick however long the history gets. *Merge segments instead,* as in the question above, which also makes a join short.
- **Changing it later:** Nothing. `snapshots/` is reserved, and version-1 programs ignore it. Devices that don't keep the full history would need snapshots, so they fit with that feature.
- **Decisive premise:** An iPhone works through the history fast enough. That isn't measured. [2 to 4 MiB a second](../storage-sync-decisions.md#atomic-groups) was measured on a Mac with the prototype. The import is one large change, so an iPhone has to apply it in one go with the app open. If that takes more than about a minute, snapshots are worth their rules.
- **Checked:** The runs, by [a model](../storage-sync-verification.md#changes-named-by-their-hashes). The times on a phone, by nobody.
- **Details:** [Compaction and snapshots](compaction-and-snapshots.md), [New devices](rebuilding-and-recovery.md#new-devices).

## Before the owner's graph is migrated

The migration writes the answer into history.

No question is left in this group.

## Can change at any time, but not chosen

These can change at any time, without a format change or a migration, so agents may decide them under the conditions in Choices made by agents. The ones below go to the owner, since they change what the owner sees or a decision of theirs.

### editing-while-joining

- **New:** From the design in which a new device reads the whole history first (2026-12-23).
- **Problem:** You set up a new iPad and want to add a note at once. The history is still loading, which takes 7 to 17 minutes for the simulated year of edits, not counting the transfer. The graph fills up on the screen meanwhile, and is incomplete.
- **Question:** Can you edit on a new device before it has read the history?
- **The text assumes:** No. The graph can be read, and shows "Reading the history: 12,400 of 72,926 segments. The graph is incomplete until this is done." An edit is refused with a message that says why.
- **If edits are allowed:** Your data is safe. But you edit without seeing what is there:
  - a label that you type before its text has arrived gets a twin;
  - new text for a node whose text hasn't arrived makes a conflict;
  - an edge that you remove comes back if it had been added twice and the second add arrives later.

  You would tidy these up by hand.
- **Recommendation:** Read-only at first. The main tradeoff is that you wait before the first edit, once for each device.
- **What you decided before:** That a new device loads a snapshot first, so that it is usable quickly (2026-11-04). The decision log has no answer about editing meanwhile. With snapshots, or with merged segments, the wait is seconds and this question hardly matters.
- **Alternative:** Allow edits, with a warning. The device then writes its directory entry and its status before its first upload, instead of at the end. A merge works like this already: you can go on editing the merged graph while it reads the other one's history.
- **Changing it later:** Nothing. Allowing edits needs no format change or migration.
- **Decisive premise:** The edits are safe. In runs of an agent's model, 0 of 20,000 ended with different graphs, with and without losses. That model isn't in the repository. The wait on a phone isn't measured.
- **Details:** [New devices](rebuilding-and-recovery.md#new-devices)

### add-for-existing-graph

- **New:** From the design in which a hash names each change (2026-12-23).
- **Problem:** You copied a local graph from your Mac mini to your MacBook, and edited both for a month. You run `ge sync add` on the mini, and then on the MacBook, with the same bucket. You decided that the second one refuses and names the merge. The numbers of changes could then clash, which can't happen any more.
- **Question:** Should `ge sync add` go on by itself when the bucket already holds the same graph?
- **The text assumes:** No, as you decided on 2026-12-23.
- **Second part:** Should a device whose first sync was interrupted go on if the directory lists it among others? The mini creates the directory, but the answer is lost, and an iPad joins before the mini looks again. The text follows your answer of 2026-12-22, "Yes, only if it is alone": the mini stops, and you run the merge there. That answer came from a design in which a copy could write the mini's id into the directory. Now `add` draws a new id each time, so only the mini, or a copy of its database made after `add`, can have written it.
- **If it refuses:** The MacBook prints `graph-already-exists` and the `ge sync join --merge` command. You run that, and both Macs have the edits of both.
- **If it goes on:** The MacBook has the same result after the first command. You may not have known that the other copy was synced. The two months of edits are then already joined on both, which can't be undone. A note that you changed on both shows as a conflict, and a label that you made on both is there twice.
- **Recommendation:** Keep refusing. One of your reasons still holds: `add` would do something that can't be undone, unasked. The main tradeoff is one more command, once for each copy. For the second part: yes, go on. It saves a merge that has nothing to merge, and has no tradeoff that an agent found.
- **Alternative:** `add` asks on a terminal whether to merge, and refuses elsewhere. It saves copying the command, and adds a second way to start a merge.
- **Changing it later:** Nothing. Only the command and the engine's first-sync check change.
- **Decisive premise:** Going on is as safe as merging. In the models of two agents, copies that share a bucket lost no edit. Keys, files and the first-sync check weren't in them. For the second part, `verification/test_first_sync.py` visits every state of two copies and a third device, with lost and late answers. Nothing fails if the id is accepted among others.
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