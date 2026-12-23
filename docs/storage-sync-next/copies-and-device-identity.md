# Copies and device identity

No two databases may ever write under the same device id. Restoring a backup (iOS backs up Application Support, Time Machine backs up a Mac), moving to a new phone, or copying a graph directory makes a second database with the same id. If both wrote, the same `(device, seq)` would name different operations, every other device would keep whichever it saw first, and the devices would differ for good. So a database checks whether it is a copy, and takes a fresh device id before it writes.

**Agreement between devices depends on no `(device, seq)` ever naming two operations.** Two databases that write under one id break this. So does one database that reuses a seq after a power loss rolled back an operation that a copy already holds. The copy marker and the own-remote check catch most of these cases, not all. Version 1 doesn't notice a conflict when a reader can see only the wrong one of two operations at a seq, and devices can then differ for good without a notice. For example, a file copy of a local graph catches an edit that isn't flushed yet, and a power loss then rolls the edit back on the original, which writes another under the same seq. Both merge into one remote. If the copy builds a snapshot from its own log, a new device that loads it gets the rolled-back edit. Restores, merges and a device's repair rely on this too: where the bucket has lost a range, they upload what they hold. [AGENT CHOICE: divergence-over-lost-range] If devices had applied another history of that range, they skip the new one as duplicates, and changes of the old one can be lost to devices that join later. A reader that can see both operations stops applying that device's changes there (see Writing and applying changes: Receiving).

## Copy marker

`meta.copy_marker` is a 24-byte blob: a 16-byte machine identifier (zeros if it can't be read), then the inode number of `graph.sqlite3` as an 8-byte big-endian unsigned integer.

- **On macOS**, the machine identifier is `gethostuuid()`. The Mac Catalyst build of the app uses it too, so every program on a Mac computes the same marker.
- **On iOS**, it is the value of a Keychain item of 16 random bytes, with `kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly`. The item is created on first use, and backups and migration don't carry it. If the Keychain can't be read (before the first unlock), opening the database fails. Otherwise, the device would take a new identity for nothing.

Creating a database records its marker. When a process opens the database, it compares the marker with the current values before its first write. A mismatch means that the database was copied, restored or moved, so it takes a new identity. Moving it to another volume is a false alarm whose cost is only a new device id. Moving it within a volume keeps its id.

While `maintenance` is set, the check waits until it is clear. The rebuild writes nothing that another device sees, so the check can come after it. A restore during it uploads existing changes under the ids they have, which is safe from a copy too. [AGENT CHOICE: restore-during-rebuild]

The marker misses a copy that keeps both the machine and the inode, such as a whole-disk restore on the same Mac or a VM clone. The check against the remote (see The own-remote check) catches some of these. It can't tell a crash from a copy that shares operations that weren't announced when the copy was made, if the other copy uploaded exactly those operations. Both then take the segment for their own upload. The marker is the defence against that. The first conditional status write also detects such a copy, but only after it has uploaded.

## Taking a new identity

A device takes a new identity:

- when its copy marker shows a copy, or the own-remote check finds one;
- when it no longer holds its own operations that the remote lost (see When the remote lacks own operations);
- when the user rejoins a retired device (see Retiring, pausing and rejoining), which follows the same rules.

It takes one in a single transaction with `maintenance = 'new-identity'`:

1. **Generate** a fresh device id, and record the current copy marker.
2. **Keep the pending changes.** The own operations in `op` above `uploaded_seq` keep their old id and seqs. If there are any, record the old id and its last seq in `sync_state.waiting_ids`. [AGENT CHOICE: waiting-ids-key] The old id's version vector entry stays as it is, so the engine downloads what another copy announced after them.
3. **Start** the new id with no version vector entry and `next_seq` 1.
4. **Keep the announced seq.** If `uploaded_seq` is above 0, add the old id with that seq to `sync_state.former_ids`. The [cleanup of two histories](#two-histories-in-the-bucket) needs it, also years later, so nothing deletes it. [AGENT CHOICE: keep-the-announced-history]
5. **Reset** `sync_state.uploaded_seq` and `cut_seq` to 0 where they are recorded, and delete `uploaded_key` and `uploaded_etag`, since they belong to the old id.
6. **Clear** `maintenance`, or set it back to `rebuilding` if it interrupted a rebuild.

A database that takes a second new identity keeps the ids that it had already recorded.

The new id has no status yet. Its directory entry and status come before its first segment, and its first status write uses `If-None-Match: *`. Except where a rule below says otherwise, the old id's status is left alone, since the other copy may be its rightful writer. The graph key isn't part of the database. A copied or restored database finds it in the Keychain if iCloud Keychain or an encrypted backup brought it there. Otherwise, its engine reports `key needed` (see Encryption).

### Changes that wait under an earlier id

An edit keeps its one name wherever a copy of the database goes. If the original and a copy both send it, they send the same operation, so [a removal reaches it everywhere](../storage-sync-verification.md#pending-changes-that-keep-their-id).

**First the engine compares.** Before the first discovery and upload under the new id, it compares the waiting changes with every segment of their id in the bucket. If the bucket holds a different operation at one of their seqs, the waiting changes from that seq on move to the current id (see When the bucket holds a different change). As long as changes wait under the id, it compares again before it applies anything of that id, since the original may have announced a different change meanwhile. [AGENT CHOICE: compare-waiting-changes] Otherwise the device could hide its own edit.

**Then it sends them, under the old id,** as an upload of history and before new changes of its own:

1. It uploads the blobs that the waiting changes name and the bucket lacks, also for changes that are already in the bucket.
2. It uploads the waiting changes, and any earlier changes of that id that it holds, that no valid segment holds. A segment that ends above both the last waiting seq and the head doesn't count here or in step 3, since readers skip it.
3. It lists the id's segments and compares again, since another copy may have uploaded meanwhile. If they hold every seq through the last waiting one, it raises the head of the old id's status to that seq, if the head is lower. A retired status stays retired. If the status is missing, it writes a live one, or a retired one if this device knows that the id was retired, since the id may belong to a live original. Its other fields are those of a [restored status](devices-and-the-directory.md#statuses-that-restores-and-unions-write).
4. It deletes the id from `waiting_ids`. A device that doesn't keep the full log deletes the operations from `op`.

**Behind a gap, they wait.** If the bucket lacks an earlier change of the id that this device doesn't hold, the head can't pass the gap. A notice names the missing changes, and says that a restore from a device or an export that holds them brings them back. If nobody has them, the waiting changes stay on this device. Version 1 has no command to go on without the lost ones, and one can be added later without a format change. [OPEN: giving-up-on-lost-changes]

**Until they are announced, waiting changes count as the device's own:** in a rebuild, in its test for a bucket that went back, and wherever a rule spares own operations that are not announced yet.

### When the bucket holds a different change

Two databases can still have written different changes under one seq, for example after a whole-disk restore that the marker missed. The waiting changes from the first difference on are then renumbered in one transaction:

- They become the next seqs of the current id, in their order, and the last waiting seq of the old id ends before them.
- In the renumbered changes and in the tables, every reference to a tag or a data version that one of them created is rewritten, and no other reference. Other tags of the old id belong to operations that other devices may have. References occur in removal lists and replaces lists, and in `edge`, `node`, `data` and `tombstone`.
- Changes already written under the current id keep their bytes, since an export or the bucket may hold them. A removal among them then still names the old tag (see below).
- Each rewritten list is sorted again, since a list of tags must be ascending by device bytes. An unsorted list would make the operation invalid.
- They keep their timestamps.
- An operation larger than the item cap is re-encoded one item at a time, through the decoding window (see Operations: Decoding).
- The old id's version vector entry drops to the last seq before the difference, unless it is lower, as it can be during a rebuild. The current id's entry covers the renumbered changes that are applied in the tables. Outside a rebuild, that is all of them.

A removal in another operation can name a renumbered tag without this device being able to rewrite it. [The tombstone then moves although the removal doesn't](../storage-sync-verification.md#renumbering-a-pending-add), so the node is dead here and live on replay. If a renumbered change created a tag that is dead here, the device therefore rebuilds its tables afterwards. [AGENT CHOICE: rebuild-after-renumbering] The renumbering transaction sets `sync_state.rebuild_needed`, and the transaction that starts a later rebuild deletes it. [AGENT CHOICE: rebuild-after-renumbering] A deleted edit can come back in this, on every device, and is then deleted again.

A device that compares late may already have announced changes that name the old tags. This can happen behind a gap, or after a whole-disk restore. A removal in the current id's changes that was written before the comparison can then miss the edit it meant, and remove the one that has its old number instead.

### Copies of a local graph

The copy of a local graph keeps the old id's operations in the same way, as shared history, and writes new operations under the new id from seq 1. It has no bucket to send them to, so it records no waiting id. The copy keeps the graph id, as every copy does.

The two databases are then branches of one graph with a shared history. If they are put together later (see Rebuilding and recovery: Merging graphs), the shared operations are one set, and later edits on each side are concurrent.

A power loss can break this in the milliseconds between an edit's commit and the end of its flush. If a file copy catches the edit in that time, the original can lose it and write a different one under the same seq. A later merge or restore then meets two operations under one `(device, seq)` and refuses, if both sides hold that seq. If the copy's merge preflight passes while the target holds no segment for that seq, both sides can still upload differing segments under that id even with a working copy marker (see [same-id conflicts with a working marker](../storage-sync-verification.md#same-id-conflicts-with-a-working-marker)). Readers that see both then stop there. If the remote has lost the range where the two differ, nothing compares them.

## The own-remote check

Each time the engine starts, it checks its own id in the remote before its first discovery and its first upload, whether or not anything is pending. First it finds the graph's key (see Encryption). Discovery and upload wait until the check has succeeded once. The order of the check and an unfinished rebuild [changes what the check finds](../storage-sync-verification.md#checking-the-own-remote-during-a-rebuild). The check runs first, so that a copy is found before it downloads. During a rebuild it only looks for a copy. What it finds to announce, upload again or repair waits until the rebuild is finished, since a rebuilding engine writes nothing to the bucket, [apart from a restore that the user asks for](rebuilding-and-recovery.md#rebuilding). [AGENT CHOICE: own-check-during-rebuild]

The engine fetches its own status and lists its own segments ending at or above `uploaded_seq`. A device that keeps the full log also lists its whole own prefix, one request per 1,000 names, to find operations lost below `uploaded_seq`. That is policy. It goes by the names there and fetches none of these segments, so it doesn't notice an object that is listed but damaged. [AGENT CHOICE: own-listing-by-name] The check compares opened segments with `op`, by the same-operation rule, at every seq that both hold. A device that doesn't keep the full log no longer holds its announced operations, so missing them says nothing about a copy.

**The segment at `uploaded_seq`.** The segment named by `sync_state.uploaded_key` ends at `uploaded_seq` and is this engine's own upload, since a name holds only one plaintext. It isn't fetched if the listing shows the ETag recorded with it in `sync_state.uploaded_etag`, so a normal start fetches no segment. [AGENT CHOICE: uploaded-segment-etag] If the ETag differs, the object was written again, perhaps damaged, and the engine fetches and checks it like any other, and records the new ETag if it holds the same operations. [AGENT CHOICE: uploaded-segment-etag] Without this, damage under the expected name would hide the loss of the device's last announced operations from the only device that can repair them. Any other segment ending at `uploaded_seq` is fetched and checked, since junk can have such a name. If compaction has merged the uploaded segment away, the engine fetches the listed segments that end at or above `uploaded_seq` and judges by the operations they hold. If the head is `uploaded_seq`, as it usually is, one of them ends exactly there. After a crash between the status write and the recording of `uploaded_seq`, the head is higher and a merged block may have absorbed that segment.

**Above `uploaded_seq`:**

- **Segments with exactly the local operations.** The engine crashed between an upload and recording it, or the response to its status write was lost. These operations are confirmed. Up to the head that its status shows, they are already announced, and the engine records `uploaded_seq` at the last of them that follows `uploaded_seq` without a gap. Confirmed operations that go on without a gap above that head are not announced yet: the engine first writes its status with the head at the last of them, and records `uploaded_seq` only after that write succeeds, since on a device that doesn't keep the full log the recording deletes them from `op`. Then it uploads the rest of the cut, if any. Because the cut is recorded and is split greedily from `uploaded_seq`, the retry normally uses the same names. If it splits differently, for example because the program is newer, the segments overlap, which is harmless.
- **Segments with a different operation, or with operations that this database doesn't have above `uploaded_seq`.** The database is a copy that the marker missed. The engine takes a new identity before it downloads or uploads anything.
- **A segment that opens but has a plaintext of an unknown format version.** A newer program wrote it while holding this id, so the engine takes a new identity. That is right for a copy, such as a whole-disk restore or a VM clone running an older program than the one that had synced. It costs only a new id, while waiting for an upgrade would hold back every edit of the device. A downgrade in place can't lead here, since the older program refuses the database (see Local database).

**Junk.** Any other object that fails the checks on segments can't be one of this device's uploads. The engine skips it and adds an `invalid segment` notice. It looks for a copy, and for lost operations, in the valid segments alone, so junk can't hide a loss. An object that fails as junk is fetched a second time, after the check's backoff, and counts as junk only if that fetch fails too (see Object storage). Without that bound, an object that can never pass would keep the check from ever succeeding. An envelope of an unknown version is junk too, since that byte isn't authenticated.

**The status.** If the own status has another format version than 1, the engine reports that an upgrade is needed, as for any device, and the check doesn't succeed. So the device uploads nothing until it is upgraded. [AGENT CHOICE: own-status-unknown-version] If the own status is retired, the device is retired (see Retiring, pausing and rejoining). If its head is above `uploaded_seq`, the engine handles it as it handles a refused status write. It never writes a head below the one its status shows. If that head is above the last seq this database has written (`next_seq` − 1), another database wrote it, and this one is a copy. If the head is at or below that seq, no segment differs, and valid segments confirm the local operations only part of the way to the head, the device takes the announcement for its own. It uploads the missing operations again, and then records them as announced. [AGENT CHOICE: divergence-over-lost-range]

**When it runs again.** Apart from the start, the engine runs the check in three cases:

- **A refused status write (412).** If the status there isn't retired and its head is above `uploaded_seq`, either this engine wrote it and the response was lost, or a copy wrote it. The check tells which, and takes a new identity only for a copy. If the head is at or below `uploaded_seq`, the engine first checks for lost own operations, as described in the next section. Then it writes its status again. All the cases are in Discovery and upload (see Discovery and upload: When a status write is refused).
- **An own status that changed, found in discovery.** If it isn't retired, the engine handles it as it handles a refused status write. If that runs the check, a copy takes its new identity before that discovery applies anything. If a segment fails as junk on its first fetch, the discovery fails before it applies anything. Discovery never lists or applies segments of the device's own id outside a rebuild.
- **Once a day while it runs,** together with the [occasional format check](discovery-and-upload.md#the-occasional-format-check). It runs between two rounds of discovery and upload, and does what it does at a start. If it can't finish, for example without a network, discovery and upload go on, and it is tried again later. The engine keeps the time in memory, since a restart runs the check anyway. [AGENT CHOICE: own-check-while-running]

## Two histories in the bucket

**How it happens.** Two databases that both think they are device A each write a different edit 41, for example a virtual Mac and its clone that are both offline. Each uploads its segment before it touches the status. A segment's name contains a hash of its content, so the two have different names, and both uploads succeed. Then each writes A's status with head 41, under the condition that the status hasn't changed. That lets only the first through. The second finds that it is a copy, takes a new id and sends its edit under that. But its first segment stays in the bucket, and the head only says "through 41", not which 41. A conditional write protects one object, so it can't make an upload depend on the status. Whether a device claims its seqs in the status before it uploads, which would prevent this, is open. [OPEN: claim-before-upload]

A power loss can lead there too, if a file copy has caught an edit whose flush hadn't ended (see Copies of a local graph).

**What each database does.** Readers that see both edits stop there (see Writing and applying changes: Receiving). A database whose own operation differs at or below `uploaded_seq` has announced it. It keeps its id, renumbers nothing, goes on uploading and adds the `copy diverged` notice. Its new edits reach other devices after the cleanup. A database whose operation differs above `uploaded_seq` is a copy, also if another one differs at or below it. [AGENT CHOICE: copy-if-both-differ]

**The cleanup is done by hand.** Each database's sync status says through which seq it has announced changes under its id, and under each id that it had before. [AGENT CHOICE: keep-the-announced-history] The `copy diverged` notice links to these steps:

1. Let the copy with the new id sync, so that its edits are in the bucket. If it is gone, note its edit, and make it again afterwards.
2. Pause every device, and copy the bucket.
3. Keep the history of the database that announced the head: the one that has announced its changes through that seq, even if it has taken a new id since. The other databases have sent their changes again under new ids. [AGENT CHOICE: keep-the-announced-history] Delete the segments of the other history, from the first difference on, as named in the notice. If no such database is left, keep the history that reaches the head without a gap, and first note the edits that only the other one has, to make them again.
4. Resume each device, one after the other, and run `ge sync rebuild <dir> --from-remote` or its button in the app. Every device needs it, since one that applied only the deleted history shows no notice.
5. Delete everything under `snapshots/`.

A deleted edit can come back in this, and is then deleted again. A removal that was already sent can also hide the other history's edit with the same number on every device, and renumbering doesn't prevent that. A command for step 3 can be added later without a format change.

## When the remote lacks own operations

The remote has lost own operations in either of these cases:

- `uploaded_seq` is above 0 and no valid segment of this device contains that seq. A [later segment alone](../storage-sync-verification.md#recreating-a-missing-status) doesn't count. With 2 recorded, segments holding just 1 and just 3 leave 2 missing.
- The device's listing of its own prefix finds earlier seqs that no valid segment holds.

**The engine lists again before it acts on a loss,** and only what both listings lack counts as lost. A listing of several pages can miss a segment that is merged meanwhile. [AGENT CHOICE: own-check-while-running]

These tests concern whether the operations exist. If a segment crosses the head the engine is about to write, [readers that skip that segment](../storage-sync-verification.md#a-restored-head-inside-a-block) wait as at a gap (see Devices and the directory: Statuses that restores and unions write).

A remote of another graph never gets this far, because its directory and segments fail the checks of the graph id and key.

The engine writes its own status only over a state of it that this check has passed, also if it [finds the status absent](object-storage.md#conditional-writes). [AGENT CHOICE: own-status-after-check] Once it detects a loss, it checks whether it still holds every missing own operation before writing a status.

**If it holds them all**, it repairs the remote:

1. It uploads them again as uploads of history. First it uploads the blobs that they refer to, that it holds and that the remote lacks.
2. It adds its directory entry if it is missing. Then it writes its status once. The head starts at `uploaded_seq`, or at the head its status shows if that is higher, and goes on through every following operation that the check confirmed in the bucket. It doesn't wait for further uploads, and records `uploaded_seq` after the write succeeds. [AGENT CHOICE: own-status-after-check] A second write would leave time for [a retirement](../storage-sync-verification.md#recreating-a-missing-status) that keeps the lower head. If the status is missing, the device [recreates it](devices-and-the-directory.md#who-writes-a-status), even though it may have missed a retirement.
3. It adds a `remote repaired` notice: "the remote had lost 312 of this device's changes (seqs 1,201 to 1,512); they were uploaded again from this device".

A complete full log holds every own operation, so a device with one can always repair its own prefix.

**If it no longer holds them all**, the device goes on under a new id. This is normally a device that doesn't keep the full log. A head over operations that no log holds would leave new devices waiting at the gap for good, and they would never see its later edits.

1. It writes no live status for the old id, so it announces nothing that the remote lacks.
2. It takes a new identity. Its pending operations wait under the old id, behind the gap (see Changes that wait under an earlier id). So its new edits go out at once.
3. It adds a notice: "the remote lost 301 of this device's changes (seqs 600 to 900), which this device no longer holds; run `ge sync restore` on a device that keeps the full history".

The lost operations come back only if a restore uploads them from a log that holds them. The restore also raises the old id's head, and the device then sends what waits. If the old status is missing, the restore follows the rules for [lost statuses](devices-and-the-directory.md#statuses-that-restores-and-unions-write).

A device that doesn't keep the full log checks only the end of its history, so it doesn't notice a loss in the middle. Such a loss is rare, and is accepted. A device that waits at any lost range reports it: "50 changes of iPhone (seqs 851 to 900) are missing from the remote; a restore from a device or backup that holds them brings them back". Discovery and upload says how it knows this. A head is never moved back over a gap. Otherwise, the missing seqs would be reused, and devices that applied the old operations would skip the new ones. Filling a gap with empty operations can be added later without a format change.

The engine never uploads another device's operations on its own, apart from changes that wait under its earlier ids. It does so only as part of something the user asks for: a restore, a merge, or a switch to synced whose log includes shared history.
