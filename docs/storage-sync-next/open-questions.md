# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

**The next conversation.** Two questions, which can wait: [add-another-graph-at-a-path](#add-another-graph-at-a-path) and [backup-to-a-network-drive](#backup-to-a-network-drive).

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

### backup-to-a-network-drive

- **New:** From building the refusal of network drives (2026-12-27).
- **Problem:** You keep backups on a network drive at home. `ge backup <dir> /Volumes/backups/main` refuses, since a graph's database must not be written there. You first need room for a second copy of the graph, with all its files, on the Mac.
- **Question:** Should `ge backup` write to a network drive?
- **The text assumes:** No. It refuses, and says to make the backup on a local disk and copy it.
- **Recommendation:** As the text assumes, unless the owner keeps backups on such a drive. The main tradeoff is the room for a second copy on a local disk.
- **Alternatives:**
  - *Let `ge` do both steps:* it makes the database on the local disk, copies it and the files to the drive, and compares the copies. Only the database needs local room. One more way to make a backup that has to be built and tested, with lost connections.
  - *Write there directly, with a warning.* Nothing to build, but SQLite's locks can't be relied on over a network, so the backup can be damaged without a word.
- **Changing it later:** Costs only work. No stored data and no format changes.
- **Decisive premise:** Whether the owner has such a drive. It isn't known.
- **Checked:** That the program refuses, in the code, by the session that built it. Not checked: writing to a real network drive.
- **Details:** [Backups](rebuilding-and-recovery.md#backups), [Local database](local-database.md)

### add-another-graph-at-a-path

- **New:** From the rule that the configuration entry names the graph (2026-12-27).
- **Problem:** You merged graph S into T on your Mac. A week later you put a backup of S from before the merge back at the same path, and run `ge sync add`, as `ge backup` says. If it simply syncs S, your next edits go to S in the bucket. Your iPhone has merged and reads only T, so it never gets them, and nothing says so.
- **Question:** What should `ge sync add` do if the directory holds another graph than its configuration names?
- **The text assumes:** It names both graphs and the merge, and asks whether to sync this one as a graph of its own. No is the default and changes nothing. `--yes` answers yes, for scripts.
- **Recommendation:** As the text assumes. The main tradeoff is one more question in a command that otherwise asks only for credentials. A script that uses `--yes` without need loses the protection.
- **Example:** You answer no and run the merge that it names. The backup's edits come to T, and the iPhone gets them. If you put an unrelated graph at this path on purpose, you answer yes once, and it syncs.
- **Alternatives:**
  - *Always refuse,* and advise to move the directory to another path and add it there. No question and no option, so it is the simplest. But whoever wants another graph at this path has to delete the entry by hand, and at the other path `add` syncs S without a warning. It can be relaxed later.
  - *Sync it, with a warning.* No question either. But the warning is easy to miss, and the edits are then where no other device reads them until this one merges.
- **Changing it later:** Costs nothing. Only the command changes, no stored data and no format.
- **Decisive premise:** The program can't tell the two wishes apart. The entry and the database show only that the graphs differ, and a merge leaves nothing in the bucket that says so ([Merging graphs](rebuilding-and-recovery.md#merging-graphs): the source's old status stays live).
- **Checked:** The problem, by running the commands on 2026-12-27: `add` synced S, and `ge sync status` said that everything was sent. Asking and always refusing, in a model of every state of one directory (`verification/test_places.py`): with both, no edit is lost or goes unnoticed to a graph that was left, unless the user answers yes. Not tried: the wording of the question.
- **Details:** [`ge sync`](commands-and-configuration.md#ge-sync), [The place of a graph](rebuilding-and-recovery.md#the-place-of-a-graph)

## Reserved for the owner

These could change at any time too, but the owner has said they want to think about them, or the answer would change a decision of theirs.

No question is left in this group.
