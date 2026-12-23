# Rebuilding and recovery

Changes can go missing in three ways, and each has one answer. The device's tables can be wrong: a rebuild computes them again from its log. The bucket can lose objects: the repair sends them again. A device can be lost: a new one joins and reads the bucket.

Nothing re-adds facts from the tables. A change that no device, backup or copy of the bucket holds is lost.

## The repair

**`ge sync repair <dir>`**, or "Repair the bucket" on the app's sync page, puts back into the bucket every change and every file that this device holds and the bucket lacks. It is the only repair, whatever was lost, and it runs only when the user asks. It can run again at any time without harm.

A client sets `sync_state.repair` and posts the change notification. The engine does the rest beside its other work:

1. **Read everything.** It makes a complete listing and reads every segment that it hasn't read (see Discovery and upload: The complete listing). It lists again until two listings in a row are the same.
2. **Mark.** It marks as not sent every change that it holds and that no listed segment holds: whoever wrote it, and also if it is invalid or waits for an update.
3. **Files.** It lists `blobs/v1/` once, and uploads every blob that a change names, that this device holds and that the bucket lacks. It can't tell which files a change needs that waits for an update. If it holds such changes, it sets `repair_unread` and says "3 changes wait for an update; run the repair again after it".
4. **Changes.** It uploads the marked changes as it uploads any others: into its own log, with the same bytes, so they keep their ids and their authors (see Discovery and upload: Upload).
5. **Status.** It writes its status, even if nothing was missing, so that other devices can notice a later loss.
6. **Report.** It clears `sync_state.repair` and reports.

Example of a report:

```
The bucket lacked 214 changes and 3 files that this device holds. They are uploaded.
4 changes are still missing: MacBook wrote 3, and iPhone's status names 1.
Run "ge sync repair" on every other device too, and on backups. Each can only
put back what it holds.
```

The last sentence always comes, also when nothing was missing. One repair on each device and each backup puts back everything that any of them holds, whatever was lost, since version 1 deletes nothing in the bucket. Several can run at once: they may upload the same changes twice, which is harmless.

- After a crash, the engine finds `sync_state.repair` and starts again from step 1. What it had marked stays marked.
- If a blob file can't be read, only the changes that need it wait (see Blobs). The report names the file.
- The repair refuses on a paused graph, and names `ge sync resume`. On a retired device it refuses, and names `ge sync rejoin`.
- If no engine runs, the program says that the repair starts when the sync service runs (`sync-service-not-running`).

**From a copy of the bucket,** the owner copies the objects back into the prefix with a tool that copies them unchanged and doesn't mirror deletions (`rclone copy`, not `rclone sync`). This needs the graph's key that the copy was sealed with. Then a repair on each device fills in the rest.

## New devices

`ge sync join <dir> <graph id>`, or the app, creates a new device in a directory that is missing or empty. If the directory already holds a graph, the command needs `--merge`, since a merge can't be undone (`merge-needed`). Before it changes anything, the command checks the bucket and the key (see Encryption). Those checks include `graph-not-found`, `invalid-directory` and the case where the key hasn't arrived yet.

The new database is an empty synced graph with the graph's id, a new device id and `maintenance = 'joining'`. Its first complete listing reads the whole log, several segments at once. [AGENT CHOICE: parallel-fetches] Then it clears `maintenance` and writes its directory entry and its status. An interrupted join goes on with the segments that it hasn't read.

**Until then the graph is incomplete, and every program says so.** `ge` and the app show "Reading the history: 12,400 of 72,926 segments. The graph is incomplete until this is done." Reading works, and shows what has arrived. Writing is refused, since the user would edit without seeing what is there. [AGENT CHOICE: joining-is-read-only] How long this takes depends on how often the graph was edited (see the numbers in [Open questions](open-questions.md#merging-in-version-1)).

If something is missing afterwards, the device says so, as far as something names it (see Discovery and upload: What the bucket lacks).

## Merging graphs

**`ge sync join --merge <dir> <graph id>`**, or the Recovery section of the app, merges the graph at `<dir>` (the source) into the target graph. The source may be local, or synced with another bucket. The source database becomes a device of the target. Then it runs the repair there: the target's bucket lacks the source's changes, so they are sent, as they are. Nothing is re-added, and no facts are compared. Different data for one node is an ordinary conflict.

1. **Check.** Any refusal comes before anything changes. The target and its key pass the same checks as for a new device. No maintenance may be in progress. A source that already syncs the target is refused, unless the first-sync check has stopped it (see Encryption). Then, while the source still syncs, its engine looks at the old bucket once more (see [Before a graph leaves a bucket](#moving-a-graph)).
2. **Local step.** One short transaction records the target's graph id, the key id [AGENT CHOICE: local-key-lookup], `mode = 'synced'` and `repair = 1`, and clears `first_sync_pending`. It also gives the database a new device id. [AGENT CHOICE: new-id-when-added] The same transaction records the target's remote options in `sync_state.merge_remote`. [AGENT CHOICE: merge-configuration-crash] Only then does the step change the configuration entry (on iOS, the app's settings) to the target's remote, while the entry is still paused, and then delete `merge_remote`. [AGENT CHOICE: merge-configuration-crash] If the program stops between the two, `merge_remote` stays set, and no engine starts for the database. `ge sync resume`, and the iOS app before it starts its engine, finish the change of the configuration first. [AGENT CHOICE: merge-configuration-crash]
3. **Repair.** The engine reads the target's log and sends what it lacks, as above. The user can go on editing meanwhile.

- The merged graph has the facts and the history of both graphs. Changes keep their ids, clocks and import flags, so node times are kept too.
- Plain labels with the same text become twins, which can be folded with `mg`. Deduplicating them during a merge is left for after version 1, and so is a smarter merge of copies that diverged long ago.
- A graph and a copy of it merge in the same way. What both hold is one set of changes. The original and a copy of a local graph come together like this: whichever is added second is refused by `ge sync add`, and the user runs the merge. [OPEN: add-for-existing-graph] It shows as a new device.
- The source's other devices aren't devices of the target. Where only their changes name them, the target's devices label them by their short ids. [AGENT CHOICE: merge-writes-no-statuses] Each of them can merge into the target itself.
- The source's old status stays live in its old bucket.

**Switching a local graph to synced** is the same step without a target graph: the bucket is empty, and the repair sends everything (see Local database: Modes).

## Moving a graph

Moving a graph to another bucket or provider is a change of its configuration and a repair:

1. The owner pauses every other device (`ge sync pause`), or leaves it unused.
2. On one device, the engine looks at the old bucket once more, as below. The owner changes the object storage settings of the graph's configuration entry and runs `ge sync repair <dir>`. The graph id and the key stay the same.
3. The owner changes each other device's entry in the same way, resumes it and runs the repair there too.

The order doesn't matter for safety. A device that isn't paused goes on syncing the old bucket until its entry changes, and its repair then brings along what it holds.

**Before a graph leaves a bucket,** in a move or a merge, the engine runs the repair there, and downloads every blob that a change names and this device doesn't hold. [AGENT CHOICE: look-before-leaving] If something can't be sent, read or found, or the bucket can't be reached, it names what may be lost, and the user can go on at their own risk. [AGENT CHOICE: look-before-leaving] The message also names the graph's other devices, and says that what they write to the old bucket later doesn't come along. [AGENT CHOICE: look-before-leaving]

## Backups

**A backup of a graph is a copy of its directory,** made by Time Machine or by hand. It is a database with its whole log, and holds every file that the device had. The owner keeps the backups and any copies of the bucket, and knows where each one is. No command makes or checks a backup.

- **Copying by hand.** The user first closes the programs that use the graph and runs `ge sync pause` if it syncs, since a copy of a database in use can be damaged. Then they copy the whole directory. [AGENT CHOICE: directory-copies]
- **Using one.** A backup that is put back, or opened in another place, syncs like the original, and both can go on at once (see Copies and device identity). The user names the directory to the sync service with `ge sync add`, if it isn't configured there. For a graph that is synced already, as a backup of a synced graph is, that only writes the configuration entry, and isn't refused. [AGENT CHOICE: directory-copies]
- **Repairing the bucket with one.** `ge sync repair` on the backup uploads what the bucket lacks and the backup holds, files included. It also works if no device is left, as long as the graph's key is. A backup only reads and adds, so running it can't undo a newer edit.

Version 1 has no log exports. The [implementation plan](implementation-plan.md#left-for-later) lists them among the later features.

## Rebuilding

A rebuild computes the tables again from the device's own log, after a bug has damaged them. It needs no network and no key, and works on local graphs too. The user starts it with `ge sync rebuild <dir>` or from the Recovery section of the app.

1. In one transaction, set `maintenance = 'rebuilding'`, empty `edge`, `node`, `node_time`, `tombstone` and `data`, and set the state of every change that was applied to 1.
2. Apply the changes in state 1 by the ordinary rules, in the order of their local numbers. A large change gets a transaction of its own. Others share transactions of about a second. After an interruption, this goes on where it stopped.
3. Clear `maintenance` when no change is left that can apply now.

While `maintenance` is set, clients refuse to write ("the graph is being rebuilt; try again shortly"), and can't want blobs. Readers go on and say that the graph is incomplete. `ge` doesn't create missing system nodes. While another program migrates the database (`maintenance = 'migrating'`), the engine waits for the change notification.

**If the database file itself is damaged,** a rebuild can't help. The user moves the directory away and joins again. If the old one can still be read, a repair run on it brings what it hadn't sent.

On a local graph, `graph-syncd` runs the rebuild without leaving an engine behind, and an interrupted one is finished by running the command again. This needs the app's service to be installed, as every `ge sync` command does. [AGENT CHOICE: rebuild-local-graph]

## Running a recovery

A rebuild and a merge change the tables or the graph id, so the program that runs one holds the graph's engine lock during its local step. A repair doesn't: it is a request to the engine.

1. **Check.** No other maintenance may be in progress (`graph-in-maintenance`). For a merge, the target must be listable with the stored credentials. A merge refuses on a paused graph and says to resume it first. [AGENT CHOICE: one-pause-flag]
2. **Let go of the graph.** On a Mac, the program sets `paused` on the graph's configuration entry, saves it, and posts the configuration notification. `graph-syncd` then flushes and stops that graph's engine, while other graphs go on syncing. The iOS app stops its embedded engine.
3. **Take the engine lock** exclusively, waiting up to 60 seconds and showing "Waiting for the sync service to stop syncing <dir>…". After a timeout, it resumes the graph as in step 5 and fails with `sync-service-busy`.
4. **Run the local step.** It refuses if other maintenance is in progress, even if the first check passed.
5. **Resume.** On a Mac, clear `paused`, save, post the notification, and only then release the lock. The service is already waiting for it. On iOS, release the lock, reopen the graph's session (its graph id may have changed), and start its engine.
6. **Wait for the outcome,** with progress, by watching the database as a client waits for a blob. If no engine holds the lock after the hand-over time, the program says that the work finishes when the sync service runs (`sync-service-not-running`), and stops waiting, with exit status 0. Interrupting the program stops only its wait.

A recovery and `ge sync pause` use the same `paused` flag. [AGENT CHOICE: one-pause-flag] If a recovery stops before it resumes the graph, the entry stays paused. `ge sync resume <dir>` then clears the flag, and the engine finishes the work if the local step was committed. [AGENT CHOICE: one-pause-flag]

## Settled, but still linked from the verification tracker

### Restoring a remote

The repair does this.

### Resuming uploads of history

There are no such uploads.

### Log exports

Version 1 has none.
