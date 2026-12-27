# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

**The next conversation.** One question, which can wait: [remove-tag-in-the-app](#remove-tag-in-the-app).

Agents settle entries that concern only internal correctness (see [Choices made by agents](choices-made-by-agents.md)), and the rest goes to the owner.

## Before the format is frozen

The format is frozen as version 1 (owner, 2026-12-26), so this group is closed. A question that would belong here now asks for a new format version.

## Before real data syncs

No format change, but devices could disagree, or data could be lost. Some of these need only a yes before such operations enter real history.

No question is left in this group.

## Before the owner's graph is migrated

The migration writes the answer into history.

No question is left in this group.

## Can change at any time, but not chosen

These can change at any time, without a format change or a migration, so agents may decide them under the conditions in Choices made by agents. Those that change what the owner sees, or a decision of theirs, go to the owner.

### remove-tag-in-the-app

- **New:** From building the menu of a row (2026-12-27).
- **Problem:** The owner answered on 2026-10-25: "No dedicated flow for removing a tag; deleting the edge from the tag node is enough". The app now has one all the same: "Remove tag" in the menu of a row.
- **Question:** Should the menu of a row in the app offer "Remove tag" beside "Remove link"?
- **The text assumes:** Yes. It is built and merged locally.
- **Recommendation:** As the text assumes. Without it, the user has to open the tag and find the node among everything that has the tag. The main tradeoff is one more item in the menu.
- **Changing it later:** Costs only work. No stored data and no format changes.
- **Details:** [Labels and system nodes](labels-and-system-nodes.md)

## Reserved for the owner

These could change at any time too, but the owner has said they want to think about them, or the answer would change a decision of theirs.

No question is left in this group.
