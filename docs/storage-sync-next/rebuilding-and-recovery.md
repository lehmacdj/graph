# Rebuilding and recovery

## Rebuilding

A rebuild recomputes the materialized tables from a log after a bug has damaged them. After an upgrade, it is enough to retry `deferred`. The user starts a rebuild with `ge sync rebuild <dir>` or from the Recovery section of the app. It uses one of three sources:

| Source | `rebuild_source` | When |
|---|---|---|
| the device's own `op` rows | `log` | its full log is complete |
| a snapshot, then the operations above it | `snapshot` | otherwise |
| the remote's segments alone, with no snapshot | `remote` | any device, with `ge sync rebuild <dir> --from-remote` |

The local step chooses the source and records it in `sync_state.rebuild_source`, in the same transaction that sets `maintenance`. This has to happen at the start. Completeness is judged against the version vector, which a rebuild empties, so an engine that starts in the middle of a rebuild couldn't work it out. An engine that starts and finds `maintenance = 'rebuilding'` goes on where the rebuild stopped, as described below. A new device is created with `snapshot`.

**Replaying the own log** downloads nothing and needs no key.

A complete log can contain [operations that require an upgrade](../storage-sync-verification.md#which-prefix-can-an-offline-reader-rebuild) after backfill or a downgrade. So before it empties anything, it reads every row that it has to apply. If the program can't read one, it refuses with `upgrade-needed`. It also refuses if a row is damaged, or if the disk has too little space for the largest change. The check also covers rows that are written before the tables are emptied. If an older program resumes an interrupted rebuild, a change of another device that it can't read waits as after any discovery, and doesn't hold the rebuild back. A change of its own keeps the rebuild unfinished, with an `upgrade needed` notice.

**It refuses if the bucket went back.** A restored status can put another device's head below what this device has applied. On a synced graph, the test is whether the version vector is above the head last read for any other device. Changes that wait under an earlier id of this device don't count. If a device's status is gone from the bucket, the head last read for it still counts, so a rebuild from the log needs no network. Replaying through that head would hide operations, so the rebuild refuses before it empties anything, with readable text and the code `remote-behind`. If that device still syncs, it raises its own head. Otherwise `ge sync restore` on this device raises it, under the conditions of Restoring a remote. The rebuild works once the engine has read the higher head.

**A rebuild from a snapshot or the remote asks first if the bucket went back.** Before it empties anything, the engine reads the statuses. If a head is below what this device has applied, apart from changes that wait under its earlier ids, or a status is missing for a device whose changes it has applied, it refuses with `remote-behind`, and names the device and the number of changes that would disappear. The user can go ahead by confirming. The message says that the changes come back only if their device, another device or an export still holds them. If the bucket lacks this device's own changes, confirming isn't offered, since the rebuild couldn't finish. An interrupted rebuild that starts again doesn't ask again. A rebuild that the engine starts by itself waits with a notice. A new device has applied nothing, so it is never asked. The check compares heads, so it misses a bucket whose heads are right but whose segments are gone.

**A rebuild from a snapshot or the remote also refuses with `upgrade-needed`** if this device holds a pending change of its own, or one that waits under an earlier id, that the program can't read. It checks this before it empties anything. Otherwise the graph would stay read-only until the upgrade.

**A rebuild is ordinary catching up from an earlier point.** It has these steps, whatever its source:

1. **Go back.** In one transaction, set `maintenance = 'rebuilding'`, and empty the materialized tables (`edge`, `node`, `node_time`, `tombstone` and `data`) and the version vector. Set `sync_state.invalid_ops` to 0. [AGENT CHOICE: invalid-count-after-replay] Keep `op` and `deferred`, since a deferred row may be the only copy. With a snapshot as the source, then load it. With the remote as the source, then compare the rows of other devices with it, as described below. The last transaction of this step sets `sync_state.rebuild_ready`. [AGENT CHOICE: rebuild-ready-mark]
2. **Catch up,** by the rules of Applying a change. The next change of a device comes from `op` or `deferred` if one of them holds it, and otherwise from the bucket. So the engine also applies a row of `op` above the vector once it may apply. Own rows, and rows that wait under an earlier id, apply whatever the head says. The device's own announced changes that it no longer holds come from the bucket through `uploaded_seq`, also where its status shows a lower head. A restore can have written that head too low, and a rebuilding engine can't raise it. A large change gets a transaction of its own. Other changes share transactions of about a second.
3. **Clear** `maintenance`, `rebuild_source` and `rebuild_ready`. With the log as the source, this happens once every own change is applied and no held change can apply any more. With another source, it happens once the first discovery has applied what it can, and every own change is applied.

**After an interruption,** a rebuild with `rebuild_ready` goes on with step 2, since the tables and the vector agree. One without it starts step 1 again, because a snapshot load spans several transactions and sets the vector only in the last. Taking a new identity or migrating the schema in the middle of a rebuild leaves the graph marked as rebuilding (see Copies and device identity). If another device's head falls during a rebuild, its changes above that head stay in `op` and apply once the head rises.

A rebuild from the log doesn't start from a snapshot, because one built by the code being fixed could bring the damage back.

**Invalid operations** are counted again as they are applied again, whatever the source, and add their notices as usual. [AGENT CHOICE: invalid-count-after-replay]

**Starting from a snapshot** follows the steps in Compaction and snapshots. The load empties the tables and the version vector, and keeps `op` and `deferred`. A deferred operation may have no other copy left, if the remote lost it. The load removes covered rows from `deferred` and the engine retries the rest by the ordinary rules. A device that keeps the full log keeps them as history. Then the engine catches up as Compaction and snapshots says (Starting from a snapshot, step 5), its own device's operations included.

**If the device's own changes are missing,** the rebuild waits. An own announced operation can be in neither the remote nor `op`, for a device that doesn't keep the full log. The device's later changes can't apply past that gap, and some of them may exist only on this device. So the graph stays marked as rebuilding and read-only, and the later changes stay in `op`. A notice names the missing changes, and says that a restore from a device or an export that holds them lets the rebuild finish. The device doesn't take a new identity on account of the loss while it rebuilds.

**A restore from an export may run while such a rebuild waits.** Otherwise a graph with one device and an export would have no way out in place. [AGENT CHOICE: restore-during-rebuild]

- The graph stays marked as rebuilding. The engine runs the whole restore, its uploads and the statuses that a restore writes included, and then tries the rebuild again. It still doesn't write its own status. [AGENT CHOICE: restore-during-rebuild]
- An engine that starts and finds both unfinished runs the own-remote check, then the restore, then the rebuild. If the restore refuses or fails, the rebuild goes on waiting, and the user can run the restore again, also from another export. [AGENT CHOICE: restore-during-rebuild]
- A copy that hasn't taken its new identity yet may restore too, since its marker is only checked after the rebuild. A retired device rejoins first, and can do so in the middle of a rebuild. [AGENT CHOICE: restore-during-rebuild]

**`--from-remote`** does the same without a snapshot, with one addition. Before it applies anything, it compares the rows that it holds of other devices with the remote, through their heads. Where the remote holds a different operation from an `op` or `deferred` row of another device at the same seq, the remote's operation replaces the row. So a rebuild from the remote, which a restore names as a way out after a difference, leaves no such row at or below that device's head. So a segment is fetched even if its operations wait in `deferred`. A replacement stays in the table where the old row was, also if it must wait for the clock now. [AGENT CHOICE: replay-waiting-row] Rows the remote doesn't hold stay, since they may be the only copy, and catching up applies them like any other. Own rows are never replaced. A difference above `uploaded_seq` is a copy, which the own-remote check handles. With one at or below it, the device keeps its id, renumbers nothing and goes on (see Copies and device identity: Two histories in the bucket). If the remote itself holds two different operations at one seq, the rebuild stops there like any reader, and rebuilding again doesn't help until one of them is deleted (see Copies and device identity: Two histories in the bucket). A rebuild from either source, snapshot or remote, also lists `devices/v1/` to complete the directory (see Devices and the directory).

Only these two sources need the network.

**While `maintenance` is set:**

- Clients refuse to write ("the graph is being rebuilt; try again shortly").
- Readers go on and say that the graph is incomplete. `ge` doesn't create missing system nodes.
- Clients can't want blobs, since that is a write.
- The engine writes no status and doesn't compact. The one exception is a restore from an export during a rebuild that waits, which writes the statuses that a restore writes. [AGENT CHOICE: restore-during-rebuild]

If an engine can't finish maintenance, because it is offline or a step fails, it retries with the same backoff as for downloads. While another program migrates the database (`maintenance = 'migrating'`), the engine waits for the change notification instead of retrying.

**On a local graph,** `ge sync rebuild <dir>` replays the log, and `graph-syncd` runs the replay without leaving an engine behind. No engine resumes such a replay, so an interrupted one is finished by running the command again, which goes on as above. The graph's own unfinished replay doesn't count as other maintenance. This needs the app's service to be installed, as every `ge sync` command does. [AGENT CHOICE: rebuild-local-graph]

## New devices and backfill

`ge sync join <dir> <graph id>`, or the app, creates a new device in a directory that is missing or empty. If the directory already holds a graph, the command needs `--merge`, since a merge can't be undone (`merge-needed`). Before it changes anything, the command checks the remote and the key (see Encryption). Those checks include `graph-not-found`, `invalid-directory` and the case where the key hasn't arrived yet.

The new database is an empty synced store with the graph's id, `maintenance = 'rebuilding'`, `rebuild_source = 'snapshot'`, and the platform's default for `full_log`. Its first sync is therefore a rebuild from a snapshot. A joining device lists `devices/v1/` to complete the directory.

A new device that keeps the full log also loads a snapshot first, so that it is usable quickly. Then it downloads the history below the snapshot in the background and stores it in `op` without applying it (see Compaction and snapshots: Backfill). If there is no snapshot, the device applies every segment, and its log is complete once it has caught up.

Until a log is complete, its device doesn't use it to rebuild, restore or merge. So none of these ever runs on an incomplete history. Backfill never holds up uploads, wants or discovery.

Snapshots hold state, never operations. Devices that keep the full log and devices that don't use the same ones.

## Restoring a remote

A remote can lose objects. A provider can fail, a bug or a stolen credential can delete them, or an old backup can be copied over newer objects. Each engine repairs its own operations by itself (see Copies and device identity). Any other repair is a **restore**, which runs only when the user asks for it.

Nothing re-adds facts from the tables. If no device, export or copy of the remote holds some of the history, it is lost.

**`ge sync restore <dir>`**, or "Restore the remote" in the Recovery section, uploads to the graph's remote every operation that this device's log holds and the remote lacks. It keeps the graph id and uses the graph's key.

It needs a complete log, or `--from`. Otherwise it refuses.

1. **Find the key.** It finds the graph's key in the Keychain (see Encryption). If this device does not hold the key, the restore refuses; recovering after total key loss uses a new graph and `ge sync join --merge` (see Encryption: Lost keys).
2. **Compare.** At every seq that the log and the remote both hold, it compares their operations by the same-operation rule. This downloads the remote's segments wherever the two overlap. At the first difference, it refuses before it uploads or writes anything. It names the device id and the seq, and the ways out: restore from another device, or, if the difference is in another device's operation at or below that device's head, rebuild this one from the remote first, which replaces that operation. It can't compare a range that the remote has lost, and uploads its own operations there (see [the assumption](copies-and-device-identity.md#copies-and-device-identity)). Keeping the remote's side and reporting `copy diverged` can be added later without a format change.
3. **Upload.** For every device id in the log, in seq order, it uploads each operation that no valid listed segment holds, as uploads of history, sealed with the graph's key. Rows in `deferred` count like rows of `op` in every step of a restore, although they don't affect whether the log is complete. [AGENT CHOICE: waiting-changes-as-log] Of its own id, it uploads only operations through `uploaded_seq`. [AGENT CHOICE: restore-beside-writes] The own-remote check and ordinary uploads deal with its own status and later changes.
4. **Upload missing blobs.** Uploads of history include the blobs they refer to (see Blobs). A restore also starts the repair of other blobs that the remote lacks, as far as this device holds them.
5. **Write the directory and the statuses.** It lists `devices/v1/` and writes the directory entries and statuses that are lost or behind what its `device` table and log know. That includes retirements it knows of and heads that are too low. A head it writes or raises stands at the last seq that the log and the bucket's valid segments hold together, without a gap or a conflict. It counts every operation in the bucket, announced or not, and does so for every id that has segments there. An id that it doesn't know gets a live status, and is reported. Just before it writes a status, it lists the id's segments again, since another restore may have uploaded meanwhile. A restore raises a retired device's head too, and the status stays retired. It never lowers a head. Every status it writes for another device has the program text "restored by <restorer's name> on <date>". Devices and the directory covers what statuses contain.
6. **Report.** For each device, it reports what it uploaded and which ranges are still missing from both the remote and the log. It lists the statuses it wrote for other devices, with the command to retire each one. It says how many of the uploaded changes this program can't read, since it can't tell which files they need. [AGENT CHOICE: waiting-changes-as-log]

A new status is written only after its directory entry. Readers wait behind a range that is still missing until another restore fills it, and they report it meanwhile. If no log holds the range, nothing ever fills it.

Discovering and applying another device's operation requires its announcement. Holding the operation doesn't prove how it got there. A [copy of a local graph](copies-and-device-identity.md#copies-of-a-local-graph) keeps the original's operations as shared history, and [backfill](compaction-and-snapshots.md#backfill) can supply rows covered by a snapshot without applying them again. An operation that only the bucket holds counts toward a restore's head too. It may belong to an interrupted cut. That is an edit that somebody made, and it keeps its id and seq for good, so it only arrives earlier.

Several devices may restore at once. Where their logs hold the same operations, they upload the same ones, so their segments may overlap without harm, and their status writes are conditional. Two restorers whose logs differ at a seq that the remote lacks don't compare their logs with each other, so both may upload their own operation there. Other devices need to do nothing. They handle a restored status at their next start or status write, and repair their own operations that are still missing.

**From a log export,** `ge sync restore <dir> --from <export directory>` uses the export as a source in addition to the database:

- It checks each segment file as a reader checks a segment, except for the envelope. The file's graph id must be the graph's. Operations are sealed when they are uploaded.
- For each `(device, seq)`, the remote, the database and the export must hold the same operation wherever more than one holds it. The restore uploads it if the remote has no operation at that seq.
- If any two of the three hold different operations at one seq, it refuses, as above.
- It writes no operations into the database. Afterwards, the engine downloads what the database lacks by ordinary discovery.
- Heads count what the database, the export and the bucket hold together without a gap.
- If this device's `device` table doesn't know an id, the restore writes a live status for it, as for an id that only the bucket has, and reports it with the command to retire it. The export has neither its name nor whether it was retired, and no reader would apply its operations without a status.

**From a copy of the remote,** the owner copies the objects back into the prefix, with a tool that copies them unchanged and doesn't mirror deletions (`rclone copy`, not `rclone sync`). This needs the graph's key that the copy was sealed with. Devices then repair their own operations that are missing. A restore from a device with a complete full log fills in the rest and repairs statuses that have fallen behind. Snapshots in the copy are used only if they pass their checks. Running the copy twice when making a backup picks up merged segments that replaced others while it ran.

**Before a graph leaves a bucket,** in a move or a merge, the engine looks at that bucket once more. [AGENT CHOICE: look-before-leaving]

- It uploads the device's own changes there, those that wait under earlier ids included. Then it reads every status, also those of retired devices, and downloads every change that it lacks and every blob that a change in `op` or `deferred` names and this device doesn't hold. [AGENT CHOICE: look-before-leaving]
- If something can't be sent, read or found, it names what may be lost, and the user can go on at their own risk. A missing status counts, and so do waiting changes that this program can't read, since it can't tell which files they need. [AGENT CHOICE: look-before-leaving]
- If the bucket can't be reached or its key is gone, the message says that nothing could be checked. [AGENT CHOICE: look-before-leaving]
- The message also names the graph's other devices, and says that what they write to the old bucket later doesn't come along. [AGENT CHOICE: look-before-leaving]

**Moving a graph** to another bucket or provider uses the same steps:

1. The owner pauses every other device (`ge sync pause`), or leaves it unused, until its entry has been changed.
2. On one device, the owner changes the object storage settings of the graph's configuration entry and restores into the empty remote. The graph id stays the same. Before the settings change, the engine looks at the old remote once more, as above. Before that look, it restores the old remote, since a lost status there would hide that device's changes. [AGENT CHOICE: restore-before-move] If it can't, for example without write access, the move also names that, and the user can go on. [AGENT CHOICE: restore-before-move] As for every restore, the log must be complete.
3. The owner changes each other device's entry in the same way and resumes that device. Its own-remote check finds its operations in the new remote, or uploads them again. The owner does this after the first restore has finished. [AGENT CHOICE: move-one-device-first] Nothing enforces that: a device that is changed earlier may take a new id, and show a notice about lost changes until the restore has finished.

Until its entry changes, a device that isn't paused goes on syncing the old remote. If it keeps the full log, it uploads to the new remote whatever it announced to the old one meanwhile. A device that keeps only operations in transit can't. No log can provide these changes to the new remote, so it goes on under a new device id.

A move keeps the `device` rows, since the restore needs their names and retirements. [AGENT CHOICE: old-remote-bookkeeping]

**Accepted loss.** Suppose every device of a graph keeps only operations in transit, and there is no export or copy of the remote. If the remote is lost, the history and the changes of devices that are gone are lost, even if every device still has those facts in its tables.

## Merging graphs

**`ge sync join --merge <dir> <graph id>`**, or the Recovery section of the app, merges the graph at `<dir>` (the source) into the target graph. The source may be local, or synced with another remote. A merge makes a **union** of the two logs. It uploads the source's operations under their original device ids, and the source database becomes a device of the target. Nothing is re-added or reissued, and no facts are compared. Different data for one node is an ordinary conflict.

1. **Check.** Any refusal comes before anything changes or is uploaded to the target.
   - The target and its key pass the same checks as for a new device. No other maintenance may be in progress.
   - A source that already syncs the target's remote is refused. It is already a device of that graph.
   - A source whose own device id the target knows is refused. Support for this can be added later.
   - A source whose own id is retired is refused with `device-retired`, since a merge would write a live status under that id. [AGENT CHOICE: retired-source-refused] The error names `ge sync rejoin`, or the steps under Resuming uploads of history (an export, restored into a new directory) if the old remote or its key is gone. [AGENT CHOICE: retired-source-refused]
   - The source's log must be complete. A local graph's always is. A synced source that doesn't keep the full log first turns the setting on, after the prompt "merging needs this device's full history of <graph>; it keeps it from now on and downloads about <size> first; proceed (y/n): ". End of input counts as no. `--yes` skips the prompt, and the app shows the same text in an alert. The merge then waits for the backfill, which needs the key of the source's remote. The setting stays on afterwards. If the log can't be completed, the merge is refused with a readable error that keeps the code.
   - Once the source's log is complete, the merge compares it with the target by the same-operation rule, at every seq that both hold. At the first difference, it refuses and names the device id and the seq. This also downloads the target's segments where the two overlap. As for a restore, a range that the target has lost is not compared.
   - Then, while the source still syncs, it looks at its old bucket once more (see [Before a graph leaves a bucket](#restoring-a-remote)). A local source has none. In either case the merge names the files that neither the source nor the target's bucket holds, and the user can go on at their own risk. [AGENT CHOICE: look-before-leaving]
2. **Local step.** One short transaction with `maintenance = 'new-identity'` records the target's graph id in `meta`, records the target's `sync_state.key_id` [AGENT CHOICE: local-key-lookup], and sets `mode = 'synced'` and `history_upload = 'union'`. It sets `uploaded_seq` to 0 and clears `uploaded_key` and `uploaded_etag`, because the target has announced nothing for this device. It keeps `waiting_ids`, whose changes then go to the target. For those ids, the rule for waiting changes writes the status, not the union. If they were kept, the engine would report a loss that never happened. It keeps `deferred`. Its rows count like rows of `op` in every step of a merge, the comparison included, and apply once they can. [AGENT CHOICE: waiting-changes-as-log] Changes behind a missing one are uploaded too, but the head stops before the gap, and the merge names both. [AGENT CHOICE: waiting-changes-as-log] The transaction then clears `maintenance`. The same transaction records the target's remote options in `sync_state.merge_remote`. [AGENT CHOICE: merge-configuration-crash] Only then does the step change the configuration entry (on iOS, the app's settings) to the target's remote, while the entry is still paused, and then delete `merge_remote`. [AGENT CHOICE: merge-configuration-crash] The database is the commit point: if the program stops between the two, `merge_remote` stays set. [AGENT CHOICE: merge-configuration-crash] An engine doesn't start for a database whose `merge_remote` is set. [AGENT CHOICE: merge-configuration-crash] `ge sync resume` first writes `merge_remote` into the configuration entry, creating the entry if the source was a local graph, then deletes `merge_remote`, and only then clears `paused`. [AGENT CHOICE: merge-configuration-crash] The iOS app does the same before it starts its engine, in the foreground or in a background task. [AGENT CHOICE: merge-configuration-crash]
3. **Upload the history of other ids.** For every other device id in the source's log, the engine uploads the operations that the target lacks, as uploads of history, sealed with the target's key. Blobs that they refer to and that it holds come first. For an id that the target knows, this includes operations above the target's head for that id. They can include operations the source applied before the merge that the target's devices would otherwise never see. Readers rely only on heads, so these segments are not read until a status covers them.
4. **Write the statuses.** If the target has no status for an id, the engine adds its directory entry and writes a retired status. If the target has a status for an id, live or retired, the engine leaves its state as it is, and only raises its head. The heads and fields are under Devices and the directory (Statuses that restores and unions write). A union that finds its operations already uploaded, for example by an earlier interrupted union, still announces them. A union never retires a live device.
5. **Upload its own operations,** also as uploads of history, through the latest cut. [AGENT CHOICE: history-upload-order] Operations written since the local step may go with them. Then it writes its directory entry and its own status, and clears `history_upload`.

After that, the device syncs the target as any device does, and downloads the operations of the target's other devices. When the union clears `history_upload`, the same transaction deletes the `device` rows of other ids, and the first discovery fills them again. [AGENT CHOICE: old-remote-bookkeeping] Otherwise devices of the old graph that never wrote anything would get into the target's directory. Both the source and the target's devices apply the other side's operations by the ordinary rules, so an import in the other graph's history is one long transaction. Where both sides held the same operation, nothing is dropped, so the source doesn't replay its log.

- The merged graph has the facts and the history of both graphs. Operations keep their own clocks and import flags, so node times are kept too.
- Plain labels with the same text become twins, which can be folded with `mg`. Deduplicating them during a merge is left for after version 1, and so is a smarter merge of copies that diverged long ago.
- The newest snapshot covers none of the added ids, so the size rule makes a new snapshot due (see Compaction and snapshots).
- A synced source doesn't retire in its old bucket, since a device that has read its own status as retired never writes a live one under that id. Its old status stays live, and another device can retire it. [AGENT CHOICE: look-before-leaving]
- What the old graph's other devices write there later can still follow. A new device joins the old graph, and is merged into the target.

### Resuming uploads of history

`history_upload` records that an interrupted restore, union or switch must go on. Once the local step has committed, the target can know the merging id because this very union wrote its entry. [Starting the command from scratch](../storage-sync-verification.md#resuming-a-history-upload) can then refuse its own unfinished work.

**The order of a union or a switch.** The history and statuses of other ids go first, and the engine's own operations last. [AGENT CHOICE: history-upload-order] So nothing has to record where its own history ended at the local step. The engine clears the job once every one of these statuses is confirmed, its own included. After a restart, it checks the segments, directory entries and statuses again.

**Until the job is cleared, the engine neither discovers nor backfills.** [AGENT CHOICE: history-upload-order] The rows of other devices in `op` then stay those that the user asked to upload. Otherwise [a restart can mistake downloaded ones for them](../storage-sync-verification.md#which-rows-a-restart-may-upload). An own change that can't be uploaded also holds back downloads until it can. For the same reason, a rebuild from a snapshot or the remote is refused while the job is `union` or `switch`. One from the device's own log is allowed, and a merging device always has a complete log. [AGENT CHOICE: history-upload-order]

**Retired during its own merge.** Another graph that holds this device's history can merge into the same target first, and [create a retired status for this device's id](../storage-sync-verification.md#concurrent-merges-and-foreign-status-creation). A user can also retire the device before its upload finishes. Either way it stops, as any retired device does, and the merge stays unfinished. While `history_upload` is `union` or `switch`, `ge sync rejoin` refuses with the code `merge-unfinished`, since [rejoining could bring back deleted facts or drop other devices' history](../storage-sync-verification.md#rejoining-with-an-unfinished-merge).

To finish the merge, the user exports the log, restores the export into a new directory, which gets a new device id, and merges that into the target. The union finds what is already uploaded and raises the old id's head. Edits made in the old directory after the export aren't in it, so the user stops using that directory first. The old directory has to stay until that merge has finished and every blob that only it holds has been uploaded. An export holds no blobs, so the user copies them (see [Into a new directory](#log-exports)). [A model of this route](../storage-sync-verification.md#finishing-the-merge-from-an-export) shows what is lost if one of these steps is skipped.

**A switch to synced** can include shared history too, and rows in `deferred` count like rows of `op` in it. [AGENT CHOICE: waiting-changes-as-log] `first_sync_pending` ends with the directory create, before the shared operations are announced. So the transaction that switches the mode records the job as `switch`, and the upload begins after the directory gate. [AGENT CHOICE: switch-as-history-upload] A merge of such a graph replaces it with `union`.

## Log exports

A **log export** is a directory of plaintext segment files. It is a backup of the log, and reading it needs no key. Exports hold no blobs, since the log is definitive for metadata only. The owner keeps the exports and copies of the remote, and knows where each one is.

`ge log export <dir> <export directory>` writes an export or updates one. `ge` does this itself, without an engine, in one read transaction. `ge sync restore <dir> --from <export directory>` reads one.

```
<export directory>/<graph id hex>/ops/v1/<device hex>/<seq end>-<seq start>-<hash prefix>.seg
```

- A file holds a segment's plaintext (see Object storage): `[1, graph id, device, seq start, seq end, [op bytes …]]`, deterministically encoded. `<seq end>` and `<seq start>` are padded as in segment names. `<hash prefix>` is the first 16 bytes of the SHA-256 hash of the file's content, as 32 hex digits.
- Files are cut at the same block boundaries as uploads of history. Each is written to a temporary file, flushed, and renamed into place, as blob files are. After that it never changes. If a file of the same name already exists, it is left as it is, since a name holds only one content.
- A later export adds files for new operations. When a larger block is complete, the export writes its file first, and then deletes the smaller files that it covers. A backup tool that copies new files therefore copies each operation only a few times.
- A range that is already exported isn't written again. If a reader finds different operations at one seq in two files, it refuses.
- An export writes every operation in `op` and in `deferred`, also those that aren't announced yet. [AGENT CHOICE: waiting-changes-as-log] So the export of a complete log can have gaps, and changes that this program can't read, and it says so. An edit keeps its id and seq wherever a copy of it goes, so a restore that uploads it early does no harm. If the bucket already holds a different change there, the restore refuses, as for any difference.
- A device whose log isn't complete refuses to export unless the command has `--partial`. [AGENT CHOICE: partial-export-refusal] It names each missing range.
- An export holds segment files only: no device names, retirements or heads. [AGENT CHOICE: exports-hold-segments] Readers ignore other files, and report those whose names end in `.seg`. [AGENT CHOICE: exports-hold-segments]
- An export needs no flush of its own, since every own operation was flushed when it was written (see Local database: Durability).

`ge sync verify-backup <dir> <backup>` checks an export or a copy of the remote against the heads of the devices' statuses, and reports each missing range of seqs for each device. It checks a copy of the remote only if it has the graph's key, and it changes nothing. `--from` reads exports but not copies of the remote, which are copied back with the tool that made them. [AGENT CHOICE: backup-check]

**Into a new directory.** When there is no database at `<dir>`, `ge sync restore <dir> --from <export directory>` makes a local graph with the export's graph id and a new device id. [AGENT CHOICE: export-into-new-directory] It is for a graph of which no device is left, and the command says so, since it can't know. If a device is left, the user restores from the export there.

- **Changes.** It puts every change of the export into the new log and replays it as a rebuild does. What can't apply yet waits in `deferred`, and the command names it and why it waits: behind a missing change, for an upgrade, or for the clock. After the upgrade, or once the time has come, `ge sync rebuild <dir>` applies it. [AGENT CHOICE: export-into-new-directory]
- **Files.** The command says how many files the export's changes name and the directory lacks. If the old directory still exists, the user copies its `blobs/` folder into the new one before `ge sync add` or a merge. After that, `ge sync repair-blobs <dir>` uploads what was copied late. [AGENT CHOICE: export-into-new-directory]
- **Syncing.** `ge sync add` publishes every other id as retired. Heads stop before a gap, as for a restore. A device that is still alive after all can rejoin. If it had announced more than the export holds, its unsent changes [wait behind that gap](copies-and-device-identity.md#changes-that-wait-under-an-earlier-id). [AGENT CHOICE: export-into-new-directory]

## Running a recovery

Rebuilding, restoring and merging change what an engine works on: its tables, what its remote holds, or its graph id and remote. So a program that runs one of these holds the graph's engine lock during the local step, as an engine would. Then an engine finishes the work, as it finishes any interrupted maintenance.

The commands on a Mac are `ge sync rebuild <dir> [--from-remote]`, `ge sync restore <dir> [--from <export directory>]` and `ge sync join --merge <dir> <graph id>`. On iOS and the Mac, the Recovery section of a graph's sync settings offers the same recoveries. The procedure is:

1. **Check.** No other maintenance may be in progress (`graph-in-maintenance`), except that a restore from an export may join a rebuild that waits for the device's own changes. [AGENT CHOICE: restore-during-rebuild] The remote must be listable with the stored credentials, except for a rebuild from the device's own log, which needs no network. A recovery refuses on a paused graph and says to resume it first. [AGENT CHOICE: one-pause-flag]
2. **Let go of the graph.** On a Mac, the program running the recovery sets `paused` on the graph's configuration entry, saves it, and posts the configuration notification. `graph-syncd` then flushes and stops that graph's engine, while other graphs go on syncing. The iOS app stops its embedded engine.
3. **Take the engine lock** exclusively, waiting up to 60 seconds and showing "Waiting for the sync service to stop syncing <dir>…". After a timeout, it resumes the graph as in step 5 and fails with `sync-service-busy`.
4. **Run the local step.**
5. **Resume.** On a Mac, clear `paused`, save, post the notification, and only then release the lock. The service is already waiting for it. On iOS, release the lock, reopen the graph's session (its graph id may have changed), and start its engine.
6. **Wait for the outcome,** with progress, by watching the database as a client waits for a blob. A rebuild waits until `maintenance` is clear, a restore until its uploads end, and a merge until the source's log has been uploaded. If no engine holds the lock after the hand-over time, the program says that the work finishes when the sync service runs (`sync-service-not-running`). It stops waiting, with exit status 0. Interrupting the program stops only its wait.

The local step refuses if other maintenance is in progress, with the same exception, even if the first check passed. A rebuild holds back writes until it ends. A restore changes no tables, and a merge changes the database only in its short local step. Clients can go on writing during their uploads, and an engine resumes an interrupted upload from `history_upload`. [AGENT CHOICE: restore-beside-writes]

A recovery and `ge sync pause` use the same `paused` flag. [AGENT CHOICE: one-pause-flag] If a recovery stops before it resumes the graph, the entry stays paused. `ge sync resume <dir>` then clears the flag, and the engine finishes the work if the local step was committed. [AGENT CHOICE: one-pause-flag]

On a local graph, a rebuild needs no configuration entry or remote (see Rebuilding). [AGENT CHOICE: rebuild-local-graph]
