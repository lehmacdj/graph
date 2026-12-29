# Retiring, pausing and rejoining

Retiring shows a device as gone and stops it from syncing under that id. Retirement is always by hand. Silent devices are shown as inactive and are never retired automatically. There is no command to undo a retirement, but a retired device can rejoin under a new id. No rule of version 1 needs devices to be retired.

## Requests end with their command

A request to retire a device or to rejoin is carried out only while the program that asked still waits for it. Otherwise a device could retire days after the user had given up. [AGENT CHOICE: requests-expire] A request is still carried out if its program was killed less than a minute before, or if the computer sleeps between the engine's check and its write. [AGENT CHOICE: requests-expire]

- **The time is the request.** `retire_requested_ms` and `sync_state.rejoin_requested` hold the time at which the program last said that it waits. It renews the time every 10 seconds, without posting a notification. Renewing changes only a request that is still there, and never writes a new one.
- **Taking it back.** When the program stops waiting, because it was interrupted, reached a limit of its own or found the graph paused, it deletes the request. If the engine has carried it out by then, the program reports that instead. If the engine is writing the status at that moment, the program says that it can't tell yet (`retirement-unconfirmed`).
- **Expiry.** The engine reads the request again right before each attempt to write that carries it out, its own retries included. If its time is more than a minute away from the clock, in either direction, the engine deletes it and does nothing. So a request of a program that was killed ends by itself, also if the graph was paused in between, however the pause ended.
- **The write begins.** In the transaction of that check, the engine records in `sync_state.retiring` the device whose status it is about to write, since it can't take the write back. It deletes the key once it knows from the status how the write ended, also after a restart. A rejoin needs no such note, as its check and the new id are one transaction.
- **A request that is gone.** If a waiting program finds its request gone and not carried out, it fails with `request-dropped`, which says to try again. That happens when a second command for the same device was interrupted, since both share one request, or when the computer slept and the engine looked first.
- An engine that is stopping, or whose configuration entry is paused or has a mark, carries out no request. It looks at the entry in the transaction in which the write begins. An engine of the service that can't read the configuration carries out no request either.
- **A move or a merge comes first.** Forgetting the old bucket drops every request that was made for it, and a command that still waits says to look again (`look-again`).

## Retiring another device

The user picks a device on the sync page of any device, or runs `ge sync retire <dir> <device>` on a Mac. The client records the request in the `device` table (`retire_requested_ms`) and posts the change notification. The engine carries the request out:

1. It fetches the target's status and its ETag. If there is no status, the request fails with `device-has-no-status` and explains that there is no status to retire. If the status is already retired, the request is done.
2. It writes the status back with only element 7 changed, to `[now, own device]`, with `If-Match` on that ETag and sealed with the graph's key. A 412 means that someone else has written the status meanwhile, and the engine starts again from step 1.
3. It records the result in the `device` row (retired, or a readable error with its code) and posts the notification. The client waits for the result, as it waits for a blob, and reports it.

Nothing else changes for the other devices. The retired device's log stays in the bucket as history, and the id stays in the directory.

**If the target uploads at the same moment,** at most one of the two status writes succeeds, since both carry the same condition. If the retirement comes first, the target's segments are in the bucket but not announced. Other devices find them in the next complete listing, and the target still has the changes marked as not sent. So nothing is lost either way.

## Retiring this device

`ge sync retire <dir>` without a device, or "Retire this device" on the sync page, takes the device out of the graph for good. First the engine uploads and announces everything that isn't sent, which needs the network. That includes each file in `sync_state.missing_files` that is here again, although no change is marked as not sent for it. It also finishes a repair that is asked for or under way. Otherwise the bucket could still lack a file that the repair was about to upload, and the file would be gone if the user then erased the device. Without `--force`, retiring is refused while the bucket is known to lack a change that this device holds (`sync_state.missing_changes`), also if the user dismissed that notice. If a repair is asked for or under way, the command waits for it first and looks at `missing_changes` after it. The command says how many such changes there are and that this device may hold the only copy, and names `ge sync repair`. A change can be marked as sent and still be missing there, so the check for unsent changes doesn't find it. What the bucket is known to lack is as old as the last complete listing. [AGENT CHOICE: retiring-with-missing-changes] The command waits and shows progress. If it cannot upload, it says how many changes are not uploaded yet, or that the repair hasn't ended, and the device is not retired. Interrupting the command while it waits leaves the device live.

Only when nothing has to come first does the program write the request, into `retire_requested_ms` of the device's own row, in a transaction that checks this again, `missing_changes` included, and also that the database still has the device id that it had when the command started. After a rejoin meanwhile, the request would otherwise retire the new device. So the engine needn't know of `--force`: a forced request is written without waiting for the changes. A request without `--force` first deletes a forced one that is still there. If someone asks for a repair before the engine has carried out the request, the request ends with `repair-requested`, and the user can try again. The engine writes its own status with element 7 set to `[now, own device]`, and the device is then retired, as below.

`ge sync retire <dir> --force` skips the upload. It doesn't refuse because of changes that the bucket is known to lack. The changes not yet uploaded stay only in this database, and the directory stays a readable graph. A later rejoin uploads the changes. While `sync_state.repair` is 1, no status may be written, so `--force` waits until the repair has marked what the bucket lacks. [AGENT CHOICE: nothing-sent-before-the-mark] `--force` still requires the status write. [AGENT CHOICE: retire-force-needs-bucket] A retirement that only this device knew of would leave the id live for the other devices, perhaps for good. [AGENT CHOICE: retire-force-needs-bucket] If the write definitely fails, the command refuses and names `ge sync pause` and retiring this device from another one. [AGENT CHOICE: retire-force-needs-bucket]

A [lost response](../storage-sync-verification.md#retrying-a-conditional-write) can leave the device retired without telling the command. The command [reads the status again](object-storage.md#conditional-writes) before retrying, also after a refused write. [AGENT CHOICE: conditional-write-failures] If the command cannot confirm the outcome, it says “Couldn't confirm whether this device was retired. Check its status after reconnecting” (`retirement-unconfirmed`). [AGENT CHOICE: retire-force-needs-bucket]

**An edit made meanwhile.** Another program can write a change between the last upload and the retirement. It stays in this database as not sent. If there are such changes, with or without `--force`, the command ends by saying how many, and that they are lost if this device is erased before it rejoins. It says the same of files in `missing_files` that are here, and of a repair that hasn't ended, since the bucket can then lack changes or files that only this device has. Such a repair stays asked for, and goes on after a rejoin. The command also counts the changes that the bucket is known to lack and that this device holds. Since they are marked as sent, a rejoin alone doesn't send them: they need `ge sync repair` after it. [AGENT CHOICE: retiring-with-missing-changes] It also names the bucket that everything was sent to, and says that if the graph has moved to another one, this device should rejoin and move there before it is erased. [AGENT CHOICE: retiring-while-joining-or-paused]

## A retired device

A device learns that its own id is retired from its own status: at start, when a status write is refused, or at a discovery.

- **It is final for this id.** Once the `device` row of its own id says that it is retired, that is never cleared, even if the bucket later shows the id as live.
- **It stops syncing.** The engine neither uploads nor downloads, and runs only to watch for a request to rejoin. It records `device-retired` in `sync_state.last_error`, and the notice `retired: this device was retired from the graph on <date> from <device label>; its <n> changes that weren't sent are kept here until it rejoins`.
- **What is here already still applies.** Received changes that wait for an update apply when they can, since that needs no bucket. A client that wants a file gets the error `device-retired`, which names `ge sync rejoin`, and doesn't wait.
- **Programs go on reading and writing the database.** Only a device that was retired while it was still joining goes on refusing edits, since its graph is incomplete. `ge` warns, as when no engine runs, and names the retirement and `ge sync rejoin <dir>`.

## Rejoining

A retired device rejoins only when the user asks: `ge sync rejoin <dir>`, or "Rejoin as a new device" on its sync page. It never rejoins automatically, because that would undo a deliberate retirement, for example of a device that is being given away. The client records the request in `sync_state.rejoin_requested`, in a transaction that checks that the device id is still the one that the user saw. So two requests at once don't give two new ids.

The engine gives the database a new random device id and deletes `sync_state.rejoin_requested` in one transaction, and flushes it. So a crash never makes it take two new ids for one request. It then syncs like any device: it writes the new id into the directory, creates its status, and uploads what isn't sent. The graph, its changes and their ids stay as they are. If the engine knows that the directory has an unknown format version, it refuses with `upgrade-needed`. If it can't tell, for example without a network, it goes ahead. The reason why a rejoin failed is in `last_error`. The old id keeps its status, and both show the same name, so their short ids tell them apart.

A device that isn't retired can do the same, for example to tell a copy from its original (see Copies and device identity). Its old id then stays live until the user retires it. [AGENT CHOICE: former-device-ids] The database doesn't remember its old ids, and no program retires one or offers to: a copy may still use the id, and only the user knows whether one does. [AGENT CHOICE: former-device-ids]

**A first sync comes first.** While `sync_state.first_sync_pending` is set, a request to retire or to rejoin waits until the first-sync check has ended, also with `--force`. If the check stops the device with `graph-already-exists`, the engine drops the request, and the command fails with that error, which names the merge. No status may be written before the check has ended. And if the device took a new id before, it could have created the directory under its old id without having learned so. The check would then find a directory that doesn't list the new id, and stop the device.

**While the device is still joining,** it can retire itself and can rejoin. It first writes its id into the directory, as before any status. Another device can't retire it, since it has no status until the join ends (`device-has-no-status`). A retired one keeps the incomplete graph that it has, and after a rejoin it goes on reading the history. [AGENT CHOICE: retiring-while-joining-or-paused]

**While the entry names another place than the database,** retiring this device, retiring another one and rejoining all refuse with `remote-changed` (see Rebuilding and recovery: The place of a graph). [AGENT CHOICE: remote-changed]

**On a paused graph,** retiring this device, retiring another one, and rejoining all refuse, and name `ge sync resume`, as the repair does. If the graph is paused before the engine has carried out such a request, a command that still waits for it takes it back and fails in the same way. [AGENT CHOICE: retiring-while-joining-or-paused]

## Pausing

`ge sync pause <dir>` stops syncing a graph on this device for a while, and `ge sync resume <dir>` starts it again. The device keeps its id, its place in the graph and its key. Its changes wait in its database. When it resumes, it catches up like any device that was away.

**`pause` waits until syncing has stopped.** The command sets the flag and waits for the engine lock as a recovery does. Then it reads the entry once more, and says that the graph is paused, or that another command has ended the pause (`pause-ended`, exit status 1). An engine that gets the lock later sees the flag and lets go. If the command doesn't get the lock in time, it fails with `sync-service-busy`, says that something may still be syncing, and the flag stays set. Only `ge sync pause` sets the flag, and only `ge sync resume` clears it. [AGENT CHOICE: recovery-marks] A pause stops syncing and nothing else: the user, and a recovery that was waiting, can still change the graph. For a copy of the graph there is `ge backup` (see Rebuilding and recovery: Backups).

**A recovery's mark** stops syncing in the same way. While an entry has one, every command that refuses on a paused graph refuses too, and names `ge sync resume`. [AGENT CHOICE: recovery-marks]

A paused engine neither uploads nor downloads. `ge sync status` and the sync page show "paused since <date>". The status object has no field for pausing, so other devices see a paused device only as one that has not synced for a while. A recovery stops the engine by a mark of its own (see Rebuilding and recovery: Running a recovery).
