# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

**The next conversation.** One question, from the last review before the freeze: [segment-lists](#segment-lists).

Agents settle entries that concern only internal correctness (see [Choices made by agents](choices-made-by-agents.md)), and the rest goes to the owner.

## Before the format is frozen

A wrong answer here needs a new format version. Some of these need only a yes.

### segment-lists

- **New:** From Astra's review of the design (2026-12-25).
- **Problem:** Each upload is a small object, a *segment*. A later program could merge many of them into a large one, which lists the small ones that it replaces. Version 1 already obeys such a list: a device that has read the large one never opens the small ones. If that later program has a bug and leaves out an edit, a new device doesn't get the edit, although it is still in the bucket. The loss is reported only once the device that wrote the hidden edit writes another one. In the case that Astra worked out, it never does, and nothing says so.
- **Question:** Should version 1 obey such a list?
- **The text assumes:** Yes. The owner confirmed on 2026-12-13 that merged segments are ordinary segments. The list came in with the naming by hashes (2026-12-23).
- **Recommendation:** No. Take the list out of the format, so that every device reads every segment itself. The tradeoff: a device still on version 1 reads merged edits twice, and joining gets no faster for it while the small segments are kept.
- **What goes away:** One field, its checks, the memory of what was skipped and for which reason, and the limit on the list's length.
- **Later:** A program that merges can keep its large objects in a directory of their own, `merged/`, which version 1 would have to be told now to ignore, as it ignores `snapshots/`. Updated devices then join fast, and that program can be corrected without any effect on old devices. It can also still write an ordinary large segment without a list and delete the small ones, since devices know edits by their ids.
- **Alternatives:** *Keep it.* Nothing has to change now, and a later program has to compare the ids before it uploads a merged segment, as the text demands. Its first bug could hide an edit on every device that joins, for as long as version 1 is read.
- **Decisive premise:** Version 1 never writes such a list, so only later programs could use it, and they can use a directory of their own instead ([What the format keeps open](compaction-and-snapshots.md#what-the-format-keeps-open)).
- **Checked:** Astra replayed the case on a model of the format: a new device got two of three edits, and no change was missing by name. The spec session and the verification session read the rules and agree. How fast devices would join with a separate directory wasn't measured.
- **Changing it later:** Taking the list out, or adding it, needs a new format version once the format is frozen.
- **Details:** [Segments](object-storage.md#segments), [Compaction and snapshots](compaction-and-snapshots.md#what-the-format-keeps-open)

## Before real data syncs

No format change, but devices could disagree, or data could be lost. Some of these need only a yes before such operations enter real history.

No question is left in this group.

## Before the owner's graph is migrated

The migration writes the answer into history.

No question is left in this group.

## Can change at any time, but not chosen

These can change at any time, without a format change or a migration, so agents may decide them under the conditions in Choices made by agents. Those that change what the owner sees, or a decision of theirs, go to the owner.

No question is left in this group.

## Reserved for the owner

These could change at any time too, but the owner has said they want to think about them, or the answer would change a decision of theirs.

No question is left in this group.
