# Retiring, pausing and rejoining

Retiring stops a device from announcing new operations under that id. A [restore or union](devices-and-the-directory.md#statuses-that-restores-and-unions-write) may still raise its head, and so may the device itself, for changes it had already announced. The device list can then show it as gone, and a device that still holds the id stops writing under it. Retirement is always by hand. Silent devices are shown as inactive and are never retired automatically. A live device that was retired can rejoin under a new id. There is no command to undo retirement. A status [lost before the device sees its retirement](devices-and-the-directory.md#who-writes-a-status) doesn't stop the device, which may go on as a live one.

A device that is neither syncing nor retired holds back trimming, and later blob collection, because its version vector stays old. That includes paused devices. Pruning tombstones doesn't depend on retirement (see Writing and applying changes).

## Retiring another device

The user picks a device on the sync page of any device, or runs `ge sync retire <dir> <device>` on a Mac. The client records the request in the `device` table (`retire_requested_ms`) and posts the change notification. The engine carries the request out:

1. It fetches the target's status and its ETag. If there is no status, the request fails with `device-has-no-status` and explains that there is no status to retire. The device may never have written one, or the status may have been lost. If the status is already retired, the request is done.
2. It writes the status back with only element 7 changed, to `[now, own device]`, with `If-Match` on that ETag and sealed with the graph's key. A 412 means that the target, or someone else, has written the status meanwhile, and the engine starts again from step 1. So the retired status carries the last head the target announced.
3. It records the result in the `device` row (retired, or a readable error with its code) and posts the notification. The client waits for the result, as it waits for a blob, and reports it.

A retirement doesn't write the directory. The id stays listed there, so that new devices find the history.

Every other device learns of the retirement at its next discovery if the retired status is still there. Nothing else changes for it. It keeps its version vector entry for the retired id. The retired id's segments stay in the bucket as history, and its prefix is listed only while a device has not yet caught up to its head.

## Retiring this device

`ge sync retire <dir>` without a device, or "Retire this device" on the sync page, takes the device out of the graph for good. First the engine uploads and announces everything pending, which needs the network. The command waits and shows progress. If it cannot upload, it says how many changes are not uploaded yet, and the device is not retired. Otherwise the engine writes its own status with element 7 set to `[now, own device]`, and the device is then retired, as below.

`ge sync retire <dir> --force` skips the upload. The changes not yet uploaded stay only in this database, a device that keeps the full log keeps its whole log, and the directory stays a readable graph. A later rejoin uploads the changes. `--force` still requires the status write. [AGENT CHOICE: retire-force-needs-bucket] If the write definitely fails, the command refuses and names `ge sync pause` and retiring this device from another one. [AGENT CHOICE: retire-force-needs-bucket]

A [lost response](../storage-sync-verification.md#retrying-a-conditional-write) can leave the device retired without telling the command. The command [reads the status again](object-storage.md#conditional-writes) before retrying. [AGENT CHOICE: conditional-write-failures] If the command cannot confirm the outcome, it says “Couldn't confirm whether this device was retired. Check its status after reconnecting.” [AGENT CHOICE: retire-force-needs-bucket]

## Why the race is safe

Say device A retires device R while R uploads. R has uploaded seqs 101 to 120 and is about to announce head 120. A has read R's status, with head 100, and is about to write it as retired. Both writes carry `If-Match` with the same ETag, so at most one can commit with that condition. When both attempts reach the store and the only failure is a failed condition, there are two outcomes.

- **R's write succeeds.** A's fails with 412. A reads the status again and retires it with head 120. At its next status write or discovery, R learns that it is retired. Every reader applies R's operations through 120.
- **A's write succeeds.** R's fails with 412, and R learns that it is retired. Seqs 101 to 120 are in the bucket but not announced, so no reader applies them. R still has them in `op`, since nothing leaves `op` before it is announced. If R rejoins, it uploads them under its new id.

If an attempt fails in another way, [reusing the body with a refreshed ETag](../storage-sync-verification.md#retrying-a-conditional-write) can undo the retirement or lower the head.

In the two cases above, what readers apply depends only on announced heads, so no device applies an operation that another never will. Nothing depends on clocks, or on how long an upload takes.

## A retired device

A device learns that its own id is retired from its own status: at start, when a status write is refused, or at a discovery.

- **Its own retirement is final.** Once it has read its own status as retired, it never writes a live status under that id again, even if the bucket later shows the id as live. So once the `device` row of its own id says that it is retired, that is never cleared (see Local database).
- **Before it stops,** it uploads again any of its own operations, through its retired head, that it holds and that no valid segment ending at or below that head holds, as the own-remote check does for a live device. A segment that ends above the head doesn't count, since readers never fetch it.
- **It raises its retired head if that is too low.** A restore by a device that lacked the latest changes can leave the head below the last seq that this device recorded as announced. The device then does the same repair through that seq, and raises the head of its status to it. If operations are missing that it can't upload, it raises the head only to the last seq before them. The status stays retired. Without this, changes that were already announced could stay hidden for good. The device announces nothing new this way. Whether it goes on doing this after it has rejoined, and for a status that is missing, is open. [OPEN: repair-given-up-ids]
- **The repair survives a crash.** The transaction that records its own retirement sets `sync_state.retired_repair`. [AGENT CHOICE: retired-repair-after-crash] A pass clears it once every operation that the device holds through its retired head is in such a segment, and the head is as high as the rule above allows. [AGENT CHOICE: retired-repair-after-crash] While it is set, the engine retries with the upload backoff, also after a restart, so a crash or a lost network in the middle doesn't leave the operations unrepaired. [AGENT CHOICE: retired-repair-after-crash] Own operations through the last seq it recorded as announced, or through the head if that is higher, that neither the device nor such a segment holds are reported with the notice of Copies and device identity (When the remote lacks own operations, step 4). [AGENT CHOICE: retired-repair-after-crash]
- **Then it stops syncing.** The engine neither uploads nor downloads, and runs only to watch for a request to rejoin. It records `device-retired` in `sync_state.last_error`, and the notice `retired: this device was retired from the graph on <date> from <device label>; its <n> changes since then are kept here and are not synced until it rejoins`.
- **Programs go on reading and writing the database.** `ge` warns, as when no engine runs, and names the retirement and `ge sync rejoin <dir>`. While the device's own merge is unfinished, the warning and the notice name the export steps instead (see Rebuilding and recovery: Resuming uploads of history).

**What others do with a retired id.** Its segments through its head stay as history. Rebuilds, new devices and compaction use them like any others. Its version vector entries stay too, also in snapshots, so that nothing it wrote is applied twice. Its operations that other devices hold in `deferred` follow the usual rules, such as waiting for an upgrade or for a gap to be filled. **Segments above its head stay in the bucket, and nothing deletes them.** No reader applies them unless a restore, a union or the retired device raises the head over them. A cleanup would save at most one interrupted upload's objects per retirement race, and would be the only rule that could delete operations that some device had applied.

## Rejoining

A retired device rejoins only when the user asks: `ge sync rejoin <dir>`, or "Rejoin as a new device" on its sync page. It never rejoins automatically, because that would undo a deliberate retirement, for example of a device that is being given away. The client records the request in `sync_state.rejoin_requested`. It refuses while the device's own merge is unfinished (see Rebuilding and recovery: Resuming uploads of history). The engine carries it out only once `retired_repair` is cleared, since the repair uploads under the old id. [AGENT CHOICE: retired-repair-after-crash] The engine then takes a new identity, as a copy does (see Copies and device identity):

- The operations above `uploaded_seq` are renumbered under a new device id. The old id's version vector entry is set to `uploaded_seq`.
- This assumes the retired head equals `uploaded_seq` and no later restore or union announces the renumbered operations under the old id. A lost reply or a crash before recording success can leave the head higher. A restore from an old log can leave it lower. The [two cases](../storage-sync-verification.md#which-operations-should-keep-their-old-tags) can respectively duplicate edits or leave gaps. How to reconcile the two numbers before rejoining is open. [OPEN: retired-head-mismatch]
- The device writes its new id into the directory, creates the new id's status, and uploads. The old id's status stays retired. Both ids show the same name, so their short ids tell them apart.

A rejoin keeps the local graph. When the remote still has the announced history, the device need only send the remaining operations.

## Ids a device used to hold

A database that takes a new identity leaves its old id's status alone, since another copy may be using that id. There is one exception. When a device goes on under a new id because it no longer holds its own lost operations, it retires the old id (see Discovery and upload: When a status write is refused). So an old id that nothing uses stays live until the user retires it by hand. Until then it holds back trimming and later blob collection, and every discovery reads its status. A device keeps no list of the ids it used to hold. The device list shows such an id like any other silent device, with its name, short id and "last synced" date. [AGENT CHOICE: former-device-ids]

## Pausing

`ge sync pause <dir>` stops syncing a graph on this device for a while, and `ge sync resume <dir>` starts it again. The device keeps its id, its place in the graph and its key. Its head stays where it is. Its changes wait in its database, and any segments it has not announced stay invisible. Other devices go on compacting its segments. When it resumes, it catches up like any device that was away.

A paused engine neither uploads, downloads, compacts nor builds snapshots. `ge sync status` and the sync page show "paused since <date>". The status object has no field for pausing, so other devices see a paused device only as one that has not synced for a while. How pausing relates to the pause that a recovery uses is under Rebuilding and recovery. [OPEN: recovery-pause-flag]
