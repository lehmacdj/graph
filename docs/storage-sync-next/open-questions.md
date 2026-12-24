# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

**The next conversation.** An agent proposed these questions and their order:

1. [hierarchy-shape](#hierarchy-shape): the migration writes the shape into history.
2. [hierarchy-root-token](#hierarchy-root-token): how a path starts there.
3. [star-for-member](#star-for-member): independent of the others.

Agents settle entries that concern only internal correctness (see [Choices made by agents](choices-made-by-agents.md)), and the rest goes to the owner.

## Before the format is frozen

A wrong answer here needs a new format version. Some of these need only a yes.

No question is left in this group.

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

### star-for-member

- **Question:** Should `*` become the spelling that creates or names a child as a member? Both `*` and `.` stay for now.
- **The text assumes:** Both spellings stay, and only `.` constructs a member.
- **Recommendation:** Keep both. `*` means "any edge" in every query, and `mk` refuses it today where it would have to create one. If it created a membership, `mk x/*` would write something where the user may have meant an edge that exists. The main tradeoff is that you read members with `*` and write them with `.`.
- **Changing it later:** Nothing in the format. Since `mk` refuses the form now, giving it a meaning later changes no command that works.
- **Details:** [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes)

### hierarchy-shape

- **Question:** What should the hierarchy of system nodes look like once the parts that carry meaning are designed?
- **The text assumes:** Today's shape: `system-nodes` links directly to each system node, apart from two nested cases. The migration writes this shape into history, so a later redesign changes it with new changes to the graph, and the old shape stays in the history.
- **Recommendation:** Keep today's shape for version 1. Programs find system nodes by their ids, so a new shape breaks nothing in them. The main tradeoff is that paths typed or saved with the old names need the new ones after a redesign.
- **Details:** [decision log, System labels and system nodes](../storage-sync-decisions.md#system-labels-and-system-nodes)

### hierarchy-root-token

- **Question:** Which token does `ge` use for the root of the hierarchy of system nodes? It must not read as the start of an id, a label or the current node.
- **The text assumes:** nothing; system nodes are written by their ids until it is chosen
- **Recommendation:** `$`, as in `$/labels/author`. The path parser gives it no meaning today, and a label with it must be quoted, so nothing that works changes. The main tradeoff is one more sign to know.
- **Changing it later:** Nothing in the format, only what you type.
- **Details:** [review question 20](../storage-sync-drafts/review-findings-questions.md#20-how-ge-names-a-system-node)
