# Rebuilding and recovery

Changes can go missing in three ways, and each has one answer. The device's tables can be wrong: a rebuild computes them again from its log. The bucket can lose objects: the repair sends them again. A device can be lost: a new one joins and reads the bucket.

Nothing re-adds facts from the tables. A change that no device, backup or copy of the bucket holds is lost.

## The repair

**`ge sync repair <dir>`**, or "Repair the bucket" on the app's sync page, puts back into the bucket every change and every file that this device holds and the bucket lacks. It is the only repair, and it runs only when the user asks. It can run again at any time without harm.

A client sets `sync_state.repair` and deletes `sync_state.repair_report` in one transaction, which is flushed. Then it posts the change notification. Such a request never sends the graph to another bucket. If the graph has gone to one meanwhile, the engine repairs that one, which is harmless. [AGENT CHOICE: remote-changed] The engine does the rest beside its other work:

1. **Read everything.** It makes a complete listing and reads every segment that it hasn't read (see Discovery and upload: The complete listing). It lists again until a listing still holds every segment of the one before. So segments that other devices add meanwhile don't hold it up, and it reads those at its next discovery. A segment that can't be fetched does, but junk and newer formats don't. Before its first listing, the engine writes an empty `sync_state.repair_report`. Nothing else in steps 1 and 2 creates that key again.
2. **Mark.** Everything downloaded before is stored first. Otherwise a change whose segment the bucket lost after the download would be stored later without a mark, and would count as sent. Then, in one transaction, it marks as not sent every change that it holds and that no listed segment holds: whoever wrote it, and also if it is invalid or waits for an update. It clears the mark of every change that a listed segment holds. If that segment was never announced, other devices find it in their next complete listing. It also sets `sync_state.repair` to 2. **Until then the engine uploads nothing, writes no status of its own, and adds no notice about missing changes.** After a merge or a move, it doesn't know yet which changes the bucket holds. A status could name some that aren't there, and other devices would report a loss that isn't one. If `sync_state.repair_report` is gone, a client has asked again meanwhile, and the engine starts again from step 1 instead of marking.
3. **Files.** It lists `blobs/v1/` once, and uploads every blob that a change names, that this device holds and that the bucket lacks. It can't tell which files a change needs that waits for an update. If it holds such changes, it sets `repair_unread` and says "3 changes wait for an update; run the repair again after it".
4. **Changes.** It uploads the marked changes as it uploads any others: into its own log, with the same bytes, so they keep their ids and their authors (see Discovery and upload: Upload). A request for a repair ends every wait after an earlier failure. The step ends when each marked change is sent or can't be sent for a reason of its own, such as a file that can't be read. After a lost connection, it is tried again, and the repair goes on. So a large change whose connection drops every time keeps the repair from ending, but everything else is sent.
5. **Status.** It writes its status, even if nothing was missing, so that other devices can notice a later loss.
6. **Report.** In one transaction, it clears `sync_state.repair` and finishes `sync_state.repair_report`, from which every program can show the report (see Local database: Sync state). [AGENT CHOICE: repair-report]

Example of a report:

```
The bucket lacked 214 changes and 3 files that this device holds. They are uploaded.
4 changes are still missing: MacBook wrote 3, and iPhone's status names 1.
Run "ge sync repair" on every other device too, and on backups. Each can only
put back what it holds.
```

The last sentence always comes, also when nothing was missing. One repair on each device and each backup puts back every object that is gone and whose content any of them holds, since version 1 deletes nothing in the bucket. Several can run at once: they may upload the same changes twice, which is harmless.

A repair can't know of a change that is gone everywhere. If that change was a removal, what it removed stays, or comes back, on every device: the repair puts back the change that created it, and nothing removes it any more.

- **Damaged objects.** The repair goes by the names in the listing. So it doesn't replace a segment or a file that is still there but can't be opened. A device that fetches such an object names it in a notice, or in the error of the file. The user deletes that object in the bucket and then runs the repair on every device, since a device that had read it before the damage still holds the content.
- After a crash, the engine goes on by `sync_state.repair`: with 1 it starts again from step 1, and with 2 from step 3. If a client sets it to 1 again during the later steps, the engine starts again from step 1 at once.
- While a segment of a newer format is listed (see Discovery and upload: What the bucket lacks), the report says that the program needs an update to tell what is still missing.
- If a blob file can't be read, only the changes that need it wait (see Blobs). If the bucket already has such a change and lacks only the file, the engine marks the change as not sent, so that the notice and the retries go on after the repair. The change is then sent a second time, which is harmless. The same mark keeps the notice about a change whose stored bytes are damaged.
- The repair refuses on a paused graph, and names `ge sync resume`. While a move or a merge waits, it refuses with `move-pending` (see [The place of a graph](#the-place-of-a-graph)). On a retired device it refuses, and names `ge sync rejoin`.
- If no engine runs, the program says that the repair starts when the sync service runs (`sync-service-not-running`).

**From a copy of the bucket,** the owner copies the objects back into the prefix with a tool that copies them unchanged and doesn't mirror deletions (`rclone copy`, not `rclone sync`). This needs the graph's key that the copy was sealed with. Then a repair on each device fills in the rest.

## New devices

`ge sync join <dir> <graph id>`, or the app, creates a new device in a directory that is missing or empty. If the directory already holds a graph, the command needs `--merge`, since a merge can't be undone (`merge-needed`). The exception is a join of the same graph from the same bucket. The command goes on with an unfinished one, also if another program began it at the same moment. If it has finished meanwhile, the command has nothing left to do and succeeds. A directory with other files is refused (`directory-not-empty`). Before it changes anything, the command checks the bucket and the key (see Encryption). Those checks include `graph-not-found`, `invalid-directory` and the case where the key hasn't arrived yet.

**The entry comes first.** The command writes the configuration entry and flushes it, and only then creates the database. [AGENT CHOICE: place-in-the-entry] An entry that is left from a graph that was there before is replaced, with its pause, marks and origin. If the command is killed in between, the entry's directory holds no graph. `ge sync status` and the app then say to run the join again, and name the entry's graph and bucket. In the other order, an older entry could stay beside the new graph, and the message would name a merge back into the older one.

The new database is an empty synced graph with the graph's id, a new device id and `maintenance = 'joining'`. Its first complete listing reads the whole log, several segments at once. [AGENT CHOICE: parallel-fetches] Then it clears `maintenance` and writes its directory entry and its status. An interrupted join goes on with the segments that it hasn't read. If the entry names another place meanwhile, the join stops with `remote-changed`. A repair and a merge both refuse, since the graph isn't complete, so the message names neither. The user corrects the entry, or moves the directory away and joins the entry's graph. Nothing is lost, since nothing was written here.

**Until then the graph is incomplete, and every program says so.** `ge` and the app show "Reading the history: 12,400 of 72,926 segments. The graph is incomplete until this is done." The total is in `sync_state.joining_total`. [AGENT CHOICE: joining-total] Reading works, and shows what has arrived. Writing is refused, since the user would edit without seeing what is there. How long this takes depends on how often the graph was edited (see the numbers in the [decision log](../storage-sync-decisions.md#compaction-and-snapshots)).

If something is missing afterwards, the device says so, as far as something names it (see Discovery and upload: What the bucket lacks).

## The place of a graph

**A place** is a graph id with an endpoint, a bucket and a prefix. The configuration entry names the place that its directory syncs with (see Commands and configuration: Sync configuration). The database records its own, in `meta.graph_id` and `sync_state.remote`. [AGENT CHOICE: place-in-the-entry]

Two places are the same only if the graph id, the endpoint, the bucket and the prefix are equal byte by byte. If two differ only in spelling, a move from one to the other costs only reading the log again. A database that records no bucket, as that of a local graph, is at another place than every entry.

**While the two differ, the engine makes no request.** It records `remote-changed` in `last_error`, also for a local graph. If no engine runs, `ge` compares the two itself. [AGENT CHOICE: remote-changed] So a mistyped setting doesn't send the graph elsewhere, and a backup that is put back doesn't sync with a graph that was left. Edits wait in the database meanwhile.

The message names both places and the ways out: [AGENT CHOICE: remote-changed]

- `ge sync repair`, which moves the graph to the entry's place. It is named only if the graph is the same and the database is synced, and neither retired nor stopped by `graph-already-exists`. Beside it, the message names `ge sync add` with the bucket that the database records, which lets the graph stay there: the entry can be the one that is out of date.
- Otherwise `ge sync join --merge` with the entry's graph and bucket, for a graph that was merged there. If the database holds another graph than the entry names, the message also names `ge sync add`, for one that is to sync as a graph of its own. The program can't know which is right.
- For an unfinished join neither, since both refuse (see [New devices](#new-devices)).

**A graph goes to another place only by request, and the entry alone carries the request.** A move or a merge writes the new place and its **origin** into the entry, in one write. Before that write, nothing has happened. The origin names [AGENT CHOICE: place-in-the-entry]

- the place that the graph comes from: the graph id, and the bucket if the database records one;
- the place that it leads to, which must be the entry's. If somebody then changes the entry by hand, the origin no longer fits and is removed, so a mistyped bucket never gets the graph;
- the device id of the database;
- whether it is a move or a merge, and for a merge the key id of the target.

**The step to the new place** is part of starting an engine. Whoever starts one takes the engine lock and reads the entry. A pause or a recovery's mark ends the start there, so the step waits for `ge sync resume`. If the entry has an origin, the step comes before the engine: [AGENT CHOICE: place-in-the-entry]

1. Take the file's lock and read the entry again. Go on only if it still names that place and that origin, and is neither paused nor marked. Flush the configuration file. If that fails, the step isn't done and no engine starts: the error is reported, and the next start tries again.
2. If the origin leads to the entry's place, and the database is at the origin and has its device id, take it to the new place in one transaction, which is flushed. The transaction [forgets the old bucket](#moving-a-graph). For a merge, it also does what [Merging graphs](#merging-graphs) says.
3. Remove the origin from the entry, also if it doesn't match the database. Then let go of the file's lock, and start the engine.

- **If the step is interrupted** after the transaction, the database is no longer at the origin with that device id. The next start sees this and only removes the origin.
- **If the origin can't be removed,** for example on a full disk, the engine starts all the same and the graph syncs. The error is reported, and the next start tries again.
- **The engine itself never writes the configuration file.** Its own change would make the service stop it and start another one. On iOS, a background refresh runs an engine once and tries nothing again.
- **The order of the locks** is always the engine lock, the file's lock, the database transaction. Nobody waits for the file's lock inside a transaction, since `add`, `join` and `repair` write to the database while they hold it.
- **What it costs.** The transaction marks every change as not sent, which can take seconds on a large graph, and the file's lock is held meanwhile. Every `ge sync` command that changes the configuration waits for that, also for another graph, and says so after a second. Moves and merges are rare enough for this.

**Why the origin is removed.** Otherwise every backup from before a merge would merge by itself, without a question. One from before a move would skip the advice to look at the old bucket first (see [Backups](#backups)). A backup that is put back while the origin is still there goes to the new place by itself, with everything that it holds. What was sent to the old bucket after that backup stays there, as with any backup from before a move or a merge.

**A directory that is moved aside while its origin waits** leaves the origin at its old path. If the origin of another entry fits the database, that is, if the database is at the place that the origin comes from and has its device id, `ge sync add` refuses with `move-pending` and names that path. The graph would otherwise go on syncing with the place that it was to leave. The user runs the move or the merge at the new path, or moves the directory back if the old path is free. If a backup has taken the old path, the origin goes with the next start there. After that, nothing tells the directory that was moved aside from an ordinary copy, and `add` syncs it with the old place, with all its newest edits. So a move or a merge that waits should finish before its directory is replaced. [AGENT CHOICE: place-in-the-entry]

**While the entry has an origin,** `ge` and `ge sync status` say that the move or the merge waits for the sync service, or for `ge sync resume` if the entry is paused or marked (`move-pending`). They read this from the entry. Another move or merge, and requests to retire a device or to rejoin, are refused with the same code. The step needs no network, so a mistyped bucket doesn't get in the way: after it, the graph can move on or back. [AGENT CHOICE: place-in-the-entry]

## Merging graphs

**`ge sync join --merge <dir> <graph id>`**, or the Recovery section of the app, merges the graph at `<dir>` (the source) into the target graph. The source may be local, or synced with another place, in the same bucket or elsewhere. The source database becomes a device of the target. Then it runs the repair there: the target's bucket lacks the source's changes, so they are sent, as they are. Nothing is re-added, and no facts are compared. Different data for one node is an ordinary conflict.

1. **Check.** Any refusal comes before anything changes. The target and its key pass the same checks as for a new device. No maintenance may be in progress. A source that already syncs the target is refused, unless the first-sync check has stopped it with `graph-already-exists` (see Encryption). While that check hasn't ended, the device may own the directory there without having learned so, and other devices may have joined. The merge is then refused with `first-sync-pending`. In the other cases the code is `already-that-graph`. One that was retired there is refused with `device-retired`, which names `ge sync rejoin`. Then, while the source still syncs, its engine looks at the old bucket once more (see [Before a graph leaves a bucket](#moving-a-graph)).
2. **The request.** The program writes the target's place, the region included, and the origin into the configuration entry (see [Running a recovery](#running-a-recovery)). It creates the entry if a local source has none.
3. **The step to the target** follows when the engine next starts (see [The place of a graph](#the-place-of-a-graph)). Its transaction records the target's graph id, the key id [AGENT CHOICE: local-key-lookup], `mode = 'synced'` and `repair = 1`, and clears `first_sync_pending`. It also gives the database a new device id. [AGENT CHOICE: new-id-when-added] So it works in the same way for a source that is local or retired, or that `graph-already-exists` has stopped at the target's own place.
4. **Repair.** The engine reads the target's log and sends what it lacks, as above. The user can go on editing meanwhile.

- The merged graph has the facts and the history of both graphs. Changes keep their ids, clocks and import flags, so node times are kept too.
- Plain labels with the same text become twins, which can be folded with `mg`. Deduplicating them during a merge is left for after version 1, and so is a smarter merge of copies that diverged long ago.
- A graph and a copy of it merge in the same way. What both hold is one set of changes. The original and a copy of a local graph come together like this: whichever is added second is refused by `ge sync add`, and the user runs the merge. It shows as a new device.
- The source's other devices aren't devices of the target. Where only their changes name them, the target's devices label them by their short ids. [AGENT CHOICE: merge-writes-no-statuses] Each of them can merge into the target itself.
- The source's old status stays live in its old bucket.

**Switching a local graph to synced** needs no request. `ge sync add` changes the database itself. The bucket is empty, and the repair sends everything (see Local database: Modes).

## Moving a graph

Moving a graph to another bucket or provider is a change of its configuration and a repair:

1. The owner pauses every other device (`ge sync pause`), or leaves it unused.
2. On one device, the owner runs `ge sync repair <dir>` with the remote options of the new bucket, or changes the object storage settings in the app. The engine looks at the old bucket once more, as below. The program shows what the look found and both buckets, and asks whether to go on. Then it writes the new bucket and the origin into the configuration entry (see [Running a recovery](#running-a-recovery)). The graph id, the key and the device id stay the same. [AGENT CHOICE: look-before-leaving]
3. The owner resumes each other device and does the same there.

If the entry was changed by hand or with `ge sync add`, the old bucket isn't looked at any more. `ge sync repair <dir>` then names both buckets. If the new place holds other graphs but not this one, it says so before anything else, and that a graph which was merged into one of them needs `ge sync join --merge` with that graph's id, since a repair would put it there as a graph of its own, whose edits reach no other device. It also says that what this device hasn't read or sent in the old one doesn't come along, and asks before it writes the origin. The text also says how to look there after all: configure the old bucket again with `ge sync add`, and then move with `ge sync repair` and the new remote options. [AGENT CHOICE: look-before-leaving]

**The old bucket is worth keeping** until every device has moved and has synced with the new one. Until then, it can hold the only copy of an edit. That includes a device that is to be retired: it can't know that the others have moved, so it sends its last edits to the old bucket. It should move first and retire then. If it was retired and erased in the old bucket, its edits can still be fetched: a new device joins the graph there with `ge sync join`, reads everything, and moves.

The order doesn't matter for safety. A device that isn't paused goes on syncing the old bucket until its entry changes, and its repair then brings along what it holds.

**Forgetting the old bucket** is part of the transaction that takes a graph to a new place, in a move and in a merge, and of a switch to synced. It

- marks every change that the database holds as not sent, since the new bucket may lack it;
- deletes the rows of `segment`, `segment_change` and `device`. Of the row of the device's own id it keeps the retirement, if that id stays;
- deletes `listed_ms`, `repair_unread`, `missing_changes`, `missing_dismissed`, `unusable_objects` and the notices about the old bucket, which are those of the kinds `changes missing`, `invalid segment`, `invalid device status`, `retirement lost` and `repair again`. `missing_files` stays, since the new bucket lacks these files too unless a complete listing shows them;
- drops requests to retire or rejoin, which were made for the old bucket;
- deletes `last_error`, and in a merge also the `retired` notice, since the device id is new;
- records the new bucket in `remote`, sets `repair = 1`, and deletes `repair_report`.

The names of the other devices come back as each of them syncs with the new bucket. Until then their short ids are shown.

**Before a graph leaves a bucket,** in a move or a merge, the engine runs the repair there, and downloads every blob that a change names and this device doesn't hold. [AGENT CHOICE: look-before-leaving] If something can't be sent, read or found, or the bucket can't be reached, it names what may be lost, and the user can go on at their own risk. [AGENT CHOICE: look-before-leaving] The look ends without being complete if no engine runs, or if nothing has got on for 100 seconds, whether or not a problem is recorded. Every change in the database and every piece of a file that arrives counts as getting on. A file counts as lost at once only if the bucket lacks it or holds it damaged, and is tried again after any other error. The program then says that it isn't complete. The report counts everything that can't be read or used, also if the user has dismissed the notice about it. A local graph needs no look, and neither does one that the first-sync check has stopped with `graph-already-exists`, since it has sent nothing. If the check hasn't ended, the look first waits for it, since the bucket may be this device's own and hold edits of others. If the check can't end, for example because the bucket was mistyped, the look isn't complete, and the user can go on as above. [AGENT CHOICE: look-before-leaving] The message also names the graph's other devices, and says that what they write to the old bucket later doesn't come along. [AGENT CHOICE: look-before-leaving]

**If no engine can look there,** the command says so at once instead of waiting. That is so if the device is retired there, or if the directory's entry is missing or names another place, as for a backup that is put back after a merge. The command also says what may stay behind: what other devices have sent to the old graph since. The user can go on. To look first where the entry is the reason, they sync the graph as its own with `ge sync add`, and merge it then. [AGENT CHOICE: look-before-leaving]

## Backups

**A backup of a graph is a copy of its directory,** made by `ge backup` or by Time Machine. It is a database with its whole log, and holds every file that the device had. The owner keeps the backups and any copies of the bucket, and knows where each one is.

- **`ge backup <graph> <new directory>`** copies a graph while other programs use it, syncing included, so nothing has to be paused or closed. [AGENT CHOICE: backup-command] It works on local and synced graphs, and doesn't need the sync service. It copies the database with SQLite's online backup in one step, which gives the state at one moment. After that, it copies every file in `blobs/` that has a hash as its name. A file is there before the change that names it, never changes, and isn't deleted in version 1. So the backup has every file that the device had at that moment. If the graph's directory was moved or replaced while it was copied, or if its `blobs/` directory is gone, the command fails and leaves nothing at the target. Edits go on meanwhile and collect in the WAL, which can grow by hundreds of megabytes for a graph of several gigabytes.
- **Its target** follows the import's rules (see [Importing node files](imports-types-and-migration.md#importing-node-files)): the graph is built in a hidden directory beside the target and moved there once it is complete and flushed. So an interrupted backup leaves nothing at the target, and an existing target is refused (`target-exists`). [AGENT CHOICE: backup-command]
- **What it says at the end:** [AGENT CHOICE: backup-command]
  - how many files the log names that this device doesn't have, so that they aren't in the backup either, and how many of them belong only to replaced versions. It names `ge sync all-files <dir> on`, which keeps all of them on this device. If that is on already, it says instead that they haven't arrived yet, and that `ge sync status` shows whether the bucket lacks them;
  - each file that couldn't be read. It is left out, the rest is copied, and the exit status is 1. That includes each file that isn't here and can't come from anywhere else: in a local graph every one that the log names, those of replaced versions too, and in a synced graph those of the changes that this device hasn't sent;
  - whether the copy of the database is damaged. The command checks the finished copy with `PRAGMA integrity_check`. On damage it keeps the copy, since a damaged one is better than none, names the damage, says that older backups must be kept, that the graph itself is probably damaged too, and exits with 1;
  - if the graph is being joined or rebuilt, that the copy is incomplete until it goes on syncing, or until `ge sync rebuild` has run on it;
  - that the graph's key isn't in the backup, if the graph is synced.
- **On a full or read-only disk,** SQLite can't make the files that it needs beside the database, so the backup is refused unless another program has the graph open. The error says that the graph's directory has to be writable and needs some free space. [AGENT CHOICE: backup-command]
- **Copying by hand** can damage the copy or leave files out if any program uses the graph meanwhile, the sync service included. `ge sync pause` makes no promise about that. [AGENT CHOICE: backup-command]
- **Using one.** A backup that is opened in another place syncs like the original, and both can go on at once (see Copies and device identity). The user names the directory to the sync service with `ge sync add`. For a graph that is synced already, as a backup of a synced graph is, that only writes the configuration entry, and isn't refused. [AGENT CHOICE: directory-copies]
- **A copy of a graph that was merged since** still holds the old graph. At a path without an entry, `ge sync add` syncs it with that graph, without a warning, and its edits reach no device that has merged. Nothing on this device tells it from a copy that is meant to sync so. The user merges such a copy with `ge sync join --merge` instead. [AGENT CHOICE: place-in-the-entry]
- **Putting one back in the old place.** The user closes the programs that use the graph, moves the old directory away as a whole, moves or copies the backup there, and runs `ge sync add` if the graph syncs, also if the directory is configured already. Otherwise the service goes on with the old directory. **Nothing may be copied into the old directory:** its WAL would stay, and SQLite would apply it to the other database and damage it. Nor may the old directory be moved to a path where something is already, such as the old directory of an earlier restore. **The old directory holds the newest edits,** and those that weren't sent are nowhere else. They sync only after `ge sync add` has been run on the old directory too, in its new place, and it can go once `ge sync status` shows that nothing in it waits. The edits of a local graph can't be brought over like this, so there the old directory stays the only place of what was edited since the backup. `ge backup` says all of this at the end, with the commands as the user can run them. For the old directory it names a path that doesn't exist yet and isn't the backup's, and each command that moves a directory refuses if something is at its target by then, since `mv` would put one graph inside the other. Its `ge sync add` commands name no bucket, so that the old directory goes on with its own, also if the graph has moved or was merged since the backup was made. In that case the restored directory's entry names the newer place. The backup doesn't sync until the user has followed the message (see [The place of a graph](#the-place-of-a-graph)). For a backup of a graph that wasn't synced then, it also says that if the graph has been synced since, `ge sync add` refuses the backup and names the merge that brings it in. [AGENT CHOICE: backup-command]
- **A backup from before a merge,** put back in the old place, holds another graph than its entry names. `ge sync join --merge` brings its edits to the graph that it was merged into.
- **A backup from before a move** knows only the old bucket. What the device sent there after the backup was made, and before it moved, may be nowhere else, a deletion included. So the user first lets the backup sync with the old bucket, for which `ge sync add` gets the old bucket's options, and then moves it, as [Moving a graph](#moving-a-graph) says for an entry that was changed first. If they go on without that, or if the old bucket is gone, such edits are missing without a notice, unless something in the new bucket names them. The old directory, moved away as above, knows the new bucket and is added without a bucket too, so that its unsent edits reach the devices there.
- **Repairing the bucket with one.** `ge sync repair` on the backup uploads what the bucket lacks and the backup holds, files included. It also works if no device is left, as long as the graph's key is. A backup only reads and adds, so running it can't undo a newer edit.

Version 1 has no log exports. The [implementation plan](implementation-plan.md#left-for-later) lists them among the later features.

## Rebuilding

A rebuild computes the tables again from the device's own log, after a bug has damaged them. It needs no network and no key, and works on local graphs too. The user starts it with `ge sync rebuild <dir>` or from the Recovery section of the app.

1. **Check before anything is emptied.** Read every change that was applied or is to be applied. Refuse with `upgrade-needed` if this program can't read one, for example after a newer program applied it and the user went back to an older one. Its facts would vanish from the graph. Refuse with `damaged-change` if the bytes of one don't give its id, and with `not-enough-space` if the disk has too little space for the largest one. The graph then stays usable as it is. Changes that wait for an update anyway don't count.
2. In one transaction, check in the same way what was written since, set `maintenance = 'rebuilding'`, empty `edge`, `node`, `node_time`, `tombstone` and `data`, and set the state of every change in state 3 to 1. Judge every invalid change (state 4) anew, since an older program's check may have been wrong. One that is valid gets state 1, and step 3 applies it as if it had just arrived. One that this program doesn't fully know gets state 2. One that is still invalid, or whose bytes don't give its id, keeps state 4. None of them stops the rebuild. Changes that wait for an update keep state 2.
3. Apply the changes in state 1 by the ordinary rules, in the order of their local numbers. A large change gets a transaction of its own. Others share transactions of about a second. After an interruption, this goes on where it stopped. Whichever program goes on makes the check of step 1 first. If it can't read a change, it stops with `upgrade-needed` and leaves `maintenance` set. The graph can then be read, though incomplete, but not written until the newer program finishes the rebuild. [AGENT CHOICE: interrupted-rebuild]
4. Clear `maintenance` when no change is left that can apply now.

While `maintenance` is set, clients refuse to write ("the graph is being rebuilt; try again shortly"), and can't want blobs. Readers go on and say that the graph is incomplete. `ge` doesn't create missing system nodes. While another program migrates the database (`maintenance = 'migrating'`), the engine waits for the change notification.

**If the database file or a change in it is damaged,** a rebuild can't help. The user moves the directory away and joins again. If the old one can still be read, a repair run on it brings what it hadn't sent.

On a local graph, `graph-syncd` runs the rebuild without leaving an engine behind, and an interrupted one is finished by running the command again. This needs the app's service to be installed, as every `ge sync` command does. [AGENT CHOICE: rebuild-local-graph]

## Running a recovery

The program that runs a recovery holds the graph's engine lock during its **local step**. The local step of a rebuild computes the tables. That of a move or a merge is the one write of the configuration entry that requests it (see [The place of a graph](#the-place-of-a-graph)).

For a move and a merge, the lock keeps anything from arriving in the database unseen between the look and that write. The step compares the database with what the report counted, at the moment when it counted. If anything has come up since then that would be left behind and that the report doesn't say, the step refuses, and the program looks again. That can be a change that is only named so far, a change whose file isn't here, or a segment that can't be read or needs an update. An edit made meanwhile comes along. A repair without a move doesn't take the lock: it is a request to the engine.

1. **Check.** No other maintenance may be in progress (`graph-in-maintenance`). For a merge or a move, the entry may have no origin (`move-pending`), and the target must be listable with the credentials stored for it. Both refuse on a paused graph, or one that has a mark (see step 2, `recovery-unfinished`), and say to resume it first, so that the engine can look at the old bucket. [AGENT CHOICE: recovery-marks] A rebuild runs on a paused graph too, since it needs no bucket, and leaves it paused.
2. **Let go of the graph.** The program adds a mark of its own to `recoveries` in the graph's configuration entry, saves it, and posts the configuration notification. It never changes `paused`. [AGENT CHOICE: recovery-marks] A graph without an entry gets no mark, since no engine runs for it. [AGENT CHOICE: recovery-marks] The service, which on iOS runs inside the app, then flushes and stops that graph's engine, while other graphs go on syncing.
3. **Take the engine lock** exclusively, waiting up to 60 seconds and showing "Waiting until no other program syncs or changes <dir>…". After a timeout, it resumes the graph as in step 5 and fails with `sync-service-busy`.
4. **Look again, under the lock.** For a merge or a move, the program now takes the file's lock too, and holds it until the entry is written, so that no other program changes the entry in between. It goes on only if this still holds:
   - No other maintenance is in progress.
   - For a merge or a move, the entry has no origin, and the entry and the database each still name the place that they named at the check. [AGENT CHOICE: recovery-marks]

   Otherwise it changes nothing, removes its mark and says why (`configuration-changed` if a place is another one). If the step has to look at the old bucket again, it removes its mark too, so that the engine can look, and begins again at step 1. If all is well, it runs the local step. A pause that the user has made meanwhile doesn't stop it. The pause stays, and the engine does the rest after `ge sync resume`. [AGENT CHOICE: recovery-marks]
5. **Resume.** Remove the program's own mark, save, post the notification, and only then release the lock. If the graph isn't paused and no other mark is left, the service starts its engine, which is already waiting for the lock. If it stays stopped, the program says which of the two is the reason. A merge changes the graph id when that engine starts, and the iOS app then reopens the graph's session. If the mark can't be removed, the program says whether the step was done, that the graph still doesn't sync, and that `ge sync resume` starts it again (`still-paused`).
6. **Wait for the outcome,** with progress, by watching the database as a client waits for a blob. If no engine holds the lock after the hand-over time, the program says that the work finishes when the sync service runs (`sync-service-not-running`), or, if the graph is paused, after `ge sync resume`. If another recovery has a mark, it says: once that has ended, or after `ge sync resume` if it was interrupted. It then stops waiting, with exit status 0. Interrupting the program stops only its wait. Before the local step, an interruption gives up as a timeout does, and says that nothing was changed.

If a recovery stops before it resumes the graph, its mark stays, and the graph doesn't sync. `ge sync status` then says which recovery began when, and that `ge sync resume <dir>` starts syncing again if that one was interrupted. It can't tell whether one is still going on. That command removes all marks and clears `paused`. The next start of the engine finishes the work if the local step was done. `resume` always posts the notification, also if the file stays the same. [AGENT CHOICE: recovery-marks] If a recovery is still running, it loses only its mark: it goes on once it has the lock, or gives up with nothing changed. [AGENT CHOICE: recovery-marks]
