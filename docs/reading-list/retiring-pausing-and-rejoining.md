# Retiring, pausing and rejoining

[The document](../../docs/storage-sync-next/retiring-pausing-and-rejoining.md) · [All documents](README.md)

<details><summary>3 of 118 rules have no test</summary>

- There is no command to undo a retirement, but a retired device can rejoin under a new id. [↓](#no-test-1)
- If the engine has carried it out by then, the program reports that instead. [↓](#no-test-2)
- The reason why a rejoin failed is in `last_error`. [↓](#no-test-3)

</details>

<details><summary>Sections</summary>

- [Requests end with their command](#requests-end-with-their-command)
- [Retiring another device](#retiring-another-device)
- [Retiring this device](#retiring-this-device)
- [A retired device](#a-retired-device)
- [Rejoining](#rejoining)
- [Pausing](#pausing)

</details>

<b>Retiring shows a device as gone and stops it from syncing under that id.</b>

- app: [retires another](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L196) – Only element 7 changes, also in a status with elements that nobody knows yet.
- app: [retired device](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1238)

<b>Silent devices are shown as inactive</b> and are never retired automatically.

- ge: **no test**
- app: [silent devices](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1957) – The user is to see that nothing came from it for long, and nothing more happens to it.

… <b>never retired automatically</b>.

- app: [silent device](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L296) – It may only have been switched off, or be paused. If it were retired for that, it would stop syncing, and its edits would stay behind until the user noticed.

<a name="no-test-1"></a><b>There is no command to undo a retirement</b>, but a retired device can rejoin under a new id.

- **Nothing checks this.**
- Not checked: Nothing to run: version 1 has no such thing.

## [Requests end with their command](../../docs/storage-sync-next/retiring-pausing-and-rejoining.md#requests-end-with-their-command)

<b>A request to retire a device or to rejoin is carried out only while the program that asked still waits for it.</b>

- app: [interrupted](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L568) – The program renews its request while it waits, and takes it back when it is interrupted.
- model: [no request outlives its command](../../formalization/test_requests.py#L177)
- Not checked: A clock rollback or sleep between check and write can outlive the command.

<b>`retire_requested_ms` and `sync_state.rejoin_requested` hold the time at which the program last said that it waits</b>.

- app: [renewal](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L536) – Renewing keeps a request, tells nobody, and brings none back.

<b>It renews the time every 10 seconds, without posting a notification.</b>

- app: [renewal](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L536)
- app: [interrupted](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L568)
- Not checked: The default ten-second interval is unchecked.

<b>Renewing changes only a request that is still there, and never writes a new one.</b>

- app: [renewal](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L536)

<b>Taking it back. When the program stops waiting, because it was interrupted, reached a limit of its own or found the graph paused, it deletes the request.</b>

- app: [interrupted](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L568)
- app: [paused meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1645) – A pause before the engine got to the request. The command takes it back, unless the graph is resumed before the command looks.
- Not checked: A command's own deadline is unchecked here.

<a name="no-test-2"></a><b>If the engine has carried it out by then, the program reports that instead.</b>

- app: **no test**
- model: [no request outlives its command](../../formalization/test_requests.py#L177)

<b>If the engine is writing the status at that moment, the program says that it can't tell yet (`retirement-unconfirmed`).</b>

- app: [ends during the write](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L430) – While the engine writes, the command can't take its request back, and says so.
- model: [controls](../../formalization/test_requests.py#L182)

<b>Expiry. The engine reads the request again right before each attempt to write that carries it out, its own retries included.</b>

- app: [expires at work](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L333) – It is new enough when the engine begins, and not when the engine would write.
- app: [sleeps before the next attempt](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L362) – The write fails, or only its answer is lost, and the computer sleeps before the next attempt. Then there is none, and the status says how the first one ended.
- model: [controls](../../formalization/test_requests.py#L182)

<b>If its time is more than a minute away from the clock, in either direction, the engine deletes it and does nothing.</b>

- app: [expiry](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L315) – The clock can be set, so a time in the future counts too.

In the transaction of that check, <b>the engine records in `sync_state.retiring` the device whose status it is about to write</b>, since it can't take the write back.

- app: [stops during the write](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L391) – The program that asked ends, and the engine is stopped before the write, or after it and before it knows. The next one finds out, and doesn't write again.
- model: [controls](../../formalization/test_requests.py#L182)
- Not checked: Atomicity with the age check is unchecked.

<b>It deletes the key once it knows from the status how the write ended, also after a restart.</b>

- app: [stops during the write](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L391)

<b>A rejoin needs no such note, as its check and the new id are one transaction.</b>

- app: [one ID for a request](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1228) – The request goes with the old id, so a stop gives no second new one.

<b>A request that is gone. If a waiting program finds its request gone and not carried out, it fails with `request-dropped`, which says to try again.</b>

- app: [renewal](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L536)
- Not checked: The retry instructions are unchecked.

<b>An engine that is stopping, or whose configuration entry is paused or has a mark, carries out no request.</b>

- app: [stopping](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L453) – An engine that is stopped carries out no request, also in its last cycle.
- app: [stopped before the engine looks](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L94) – The graph is paused, or a recovery waits, and neither the service nor the command has seen that yet.

<b>It looks at the entry in the transaction in which the write begins.</b>

- app: [paused before the service hears](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2735) – The service hasn't heard of the pause yet, so its engine still runs. It carries out no request then.
- Not checked: The entry is checked again but the transaction boundary is unchecked.

<b>An engine of the service that can't read the configuration carries out no request either.</b>

- app: [requests without the configuration](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1976) – Nobody can tell whether the graph is paused then. The engine goes on syncing, and carries out what was asked once it can read the file again.

<b>Forgetting the old bucket drops every request that was made for it, and a command that still waits says to look again</b> (`look-again`).

- app: [waits through a move](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L481) – The command goes on waiting, since it hasn't seen the short pause of a move. What was asked for in the old bucket isn't done in the new one.
- app: [open when the graph is merged](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1450) – The engine hasn't got to the request when the graph is merged. It goes, and nothing is carried out in the target.

## [Retiring another device](../../docs/storage-sync-next/retiring-pausing-and-rejoining.md#retiring-another-device)

<b>The user picks a device on the sync page of any device, or runs `ge sync retire <dir> <device>` on a Mac.</b>

- ge: **no test**
- app: [retire and rejoin](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L815)
- Not checked: Selection on the sync page is unchecked.

<b>The client records the request in the `device` table (`retire_requested_ms`) and posts the change notification.</b>

- app: [renewal](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L536)
- Not checked: Posting the initial notification is unchecked.

<b>It fetches the target's status and its ETag.</b>

- app: [while the target uploads](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L316) – One of the two writes of the status comes first, whichever that is.
- Not checked: The test exercises stale writes without inspecting the GET.

<b>If there is no status, the request fails with `device-has-no-status` and explains that there is no status to retire.</b>

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L283)
- Not checked: The explanatory text is unchecked.

<b>If the status is already retired, the request is done.</b>

- app: [statuses of another](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L239)

<b>It writes the status back with only element 7 changed, to `[now, own device]`, with `If-Match` on that ETag and sealed with the graph's key.</b>

- app: [retires another](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L196)
- app: [while the target uploads](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L316)
- Not checked: The exact retirement time is unchecked.

<b>A 412 means that someone else has written the status meanwhile, and the engine starts again from step 1.</b>

- app: [while the target uploads](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L316)
- model: [controls](../../formalization/test_retiring.py#L448)

<b>It records the result in the `device` row (retired, or a readable error with its code) and posts the notification.</b>

- app: [retires another](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L196)
- app: [failure for a device shown as retired](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L54) – The database shows the device as retired, and the bucket has lost its status. A second request fails, and the command has to say so instead of waiting for ever.
- Not checked: Posting the notification is unchecked.

<b>The client waits for the result, as it waits for a blob, and reports it.</b>

- app: [retires another device](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1893)

<b>The retired device's log stays in the bucket as history, and the id stays in the directory.</b>

- app: [retires another](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L196)
- Not checked: The retained directory entry is checked, not preservation of every segment.

<b>If the target uploads at the same moment, at most one of the two status writes succeeds, since both carry the same condition.</b>

- app: [while the target uploads](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L316)

<b>If the retirement comes first, the target's segments are in the bucket but not announced.</b>

- app: [while the target uploads](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L316)

<b>Other devices find them in the next complete listing, and the target still has the changes marked as not sent.</b>

- app: [while the target uploads](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L316)

## [Retiring this device](../../docs/storage-sync-next/retiring-pausing-and-rejoining.md#retiring-this-device)

<b>`ge sync retire <dir>` without a device, or "Retire this device" on the sync page, takes the device out of the graph for good.</b>

- ge: **no test**
- app: [retires this device](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2005)
- Not checked: The sync page action is unchecked.

<b>First the engine uploads and announces everything that isn't sent, which needs the network.</b>

- app: [retires this](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L436) – What isn't sent goes first.
- app: [retires this device](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2005)

<b>That includes each file in `sync_state.missing_files` that is here again, although no change is marked as not sent for it.</b>

- app: [file that turned up](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L202) – The bucket and this device had lost a file, and the notice says so. The user stores it again, which writes no change, since the node names it already. Without `retires`, the next discovery uploads it. A retirement without --force has to do that too.

<b>It also finishes a repair that is asked for or under way.</b>

- app: [during the repair](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L906) – The bucket has the change and lacks its file, and the repair is about to send it.
- model: [controls](../../formalization/test_retiring.py#L448)

<b>Then it makes a complete listing, so that `missing_changes` tells what the bucket lacks now, and not at the last daily listing: afterwards the user may erase the device, and nobody can notice any more.</b>

- app: [bucket lacks a change that no listing has shown](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L638) – The daily listing is due, and would show it.
- app: [mark damaged since the last listing](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L602) – Neither the table nor its index says any more that the edit isn't sent.
- app: [listing finds an unsent edit](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L681) – The listing finds an edit that the index lacks. That is sent, and listed again.
- app: [waits for the listing](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L695) – An engine that has just looked lists at once, and one that is offline goes on waiting.
- app: [stop before the listing](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L740) – The engine stops before the listing that is due, and the next one makes it.
- app: [stop after the listing](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L723) – The command is killed after the listing. The next one doesn't go by that.
- app: [listing from long ago](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L776) – A command is stopped for days between the listing and its next look.
- other check: [ask, in formalization/engine/swift/main.swift](../../formalization/engine/swift/main.swift#L831) – Asks for something and waits, as a command does.

<b>Without `--force`, retiring is refused while the bucket is known to lack a change that this device holds (`sync_state.missing_changes`), also if the user dismissed that notice.</b>

- ge: **no test**
- app: [bucket lacks a change](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L511) – It is marked as sent, so only what the last complete listing showed says that it is missing.
- app: [bucket turns out to lack a change](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L536) – The engine finds out while the command waits.
- app: [refuses while the bucket lacks changes](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2454) – The last complete listing didn't find a change in the bucket that this device holds.
- app: [does not retire while the bucket lacks changes](../../Nodal/NodalTests/SyncSettingsTests.swift#L331) – Repairing the bucket comes first, and the page says so with its own names.
- other check: [ask, in formalization/engine/swift/main.swift](../../formalization/engine/swift/main.swift#L831)

<b>If a repair is asked for or under way, the command waits for it first and looks at `missing_changes` after it.</b>

- ge: **no test**
- app: [bucket lacks a change](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L511)
- Not checked: Only a repair that is asked for is tried, not one under way.

<b>The command says how many such changes there are and that this device may hold the only copy, and names `ge sync repair`.</b>

- ge: **no test**
- app: [bucket lacks a change](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L511)
- app: [refuses while the bucket lacks changes](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2454)

<b>If a newer program has written to the bucket, no listing can tell what is missing, so retiring is refused without `--force` (`upgrade-needed`).</b>

- app: [newer format in the bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L652) – No listing can tell then what the bucket lacks, so what is known stays until a repair, and nothing confirms that everything is sent.

<b>The command waits and shows progress.</b>

- app: [runs](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1673)
- Not checked: The callback is checked, not the displayed progress.

<b>If it cannot upload, it says how many changes are not uploaded yet, or that the repair hasn't ended, and the device is not retired.</b>

- app: [change that cannot be sent](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1118) – The device isn't retired, and the user learns why.
- Not checked: The repair-specific explanation is unchecked.

<b>Interrupting the command while it waits leaves the device live.</b>

- app: [interrupted](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L568)
- Not checked: The request is removed but the test does not observe a later cycle.

<b>Only when nothing has to come first does the program write the request</b>, into `retire_requested_ms` of the device's own row, in a transaction that …

- app: [retires this](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L436)
- Not checked: The final transaction's recheck is unchecked.

… <b>in a transaction that checks this again, `missing_changes` included</b> …

- ge: **no test**
- app: [bucket lacks a change just before the request](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L578) – The transaction that asks looks again.

… <b>the database still has the device id that it had when the command started</b>.

- app: [retires the ID that it saw](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L39) – The device gets a new id after the command has read the old one. The new one stays.
- app: [rejoins while this waits](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L597) – Another program lets the device rejoin while this one waits for the changes. It must not retire the new id.

<b>So the engine needn't know of `--force`: a forced request is written without waiting for the changes.</b>

- app: [forced](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L453) – With --force, what isn't sent stays, and stays marked. A rejoin sends it.

<b>A request without `--force` first deletes a forced one that is still there.</b>

- app: [interrupted force](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L489) – Nobody waits for the forced request any longer, and now the user wants all sent.

<b>If someone asks for a repair before the engine has carried out the request, the request ends with `repair-requested`, and the user can try again.</b>

- app: [repair after the request](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L954) – A repair that is asked for after the request comes first again.

<b>The engine writes its own status with element 7 set to `[now, own device]`, and the device is then retired, as below.</b>

- app: [retires this](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L436)
- Not checked: The exact wall time is unchecked.

<b>`ge sync retire <dir> --force` skips the upload.</b>

- ge: **no test**
- app: [retires with a change](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2258) – The change is written before the engine can send it.

<b>It doesn't refuse because of changes that the bucket is known to lack.</b>

- ge: **no test**
- app: [forced while the bucket lacks a change](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L548)
- Not checked: The case that only it helps, a change whose stored bytes are damaged, isn't tried.

<b>The changes not yet uploaded stay only in this database, and the directory stays a readable graph.</b>

- app: [forced](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L453)

<b>A later rejoin uploads the changes.</b>

- app: [retires with a change](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2258)
- model: [controls](../../formalization/test_retiring.py#L448)

<b>While `sync_state.repair` is 1, no status may be written, so `--force` waits until the repair has marked what the bucket lacks.</b>

- app: [during the repair](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L906)

<b>`--force` still requires the status write.</b>

- app: [failed status](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L968) – Only what is known is said.

<b>If the write definitely fails, the command refuses and names `ge sync pause` and retiring this device from another one</b>.

- app: [failed status](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L968)
- Not checked: The alternative of retiring remotely is unchecked.

<b>The command reads the status again before retrying, also after a refused write.</b>

- app: [refused write](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1005) – A refused write can be one that took effect, and then nobody can say.
- Not checked: The test requires uncertainty after a refused retry, not a specific read sequence.

<b>If the command cannot confirm the outcome, it says “Couldn't confirm whether this device was retired. Check its status after reconnecting” (`retirement-unconfirmed`).</b>

- app: [failed status](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L968)
- app: [refused write](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1005)

<b>It stays in this database as not sent.</b>

- app: [edit meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L895) – Another program writes between the last upload and the retirement.

<b>If there are such changes, with or without `--force`, the command ends by saying how many, and that they are lost if this device is erased before it rejoins.</b>

- app: [forced](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L453)
- app: [edit meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L895)
- Not checked: Without force only the count is checked.

<b>It says the same of files in `missing_files` that are here, and of a repair that hasn't ended, since the bucket can then lack changes or files that only this device has.</b>

- app: [forced with a file](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L631) – A forced retirement names the files, too.
- app: [repair during the write](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L662) – The user asks for a repair while the status is written. It goes on after a rejoin.

<b>Such a repair stays asked for, and goes on after a rejoin.</b>

- app: [during the repair](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L906)

<b>The command also counts the changes that the bucket is known to lack and that this device holds.</b>

- ge: **no test**
- app: [forced while the bucket lacks a change](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L548)
- other check: [ask, in formalization/engine/swift/main.swift](../../formalization/engine/swift/main.swift#L831)

<b>Since they are marked as sent, a rejoin alone doesn't send them: they need `ge sync repair` after it.</b>

- ge: **no test**
- app: [rejoining sends nothing that was lost](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L619) – The change is marked as sent, also under the new id. The device goes on saying what the bucket lacks, until a repair sends it.

<b>It also names the bucket that everything was sent to, and says that if the graph has moved to another one, this device should rejoin and move there before it is erased.</b>

- app: [retires in the old bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L613) – Another device has moved the graph, which this one can't know. The user learns where its last edits are, and how they get to the others.

## [A retired device](../../docs/storage-sync-next/retiring-pausing-and-rejoining.md#a-retired-device)

<b>A device learns that its own id is retired from its own status: at start, when a status write is refused, or at a discovery.</b>

- app: [retires another](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L196)
- app: [retired meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L289) – Another device's retirement of this one isn't undone.
- app: [own retirement](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1066) – Nothing is read any more, and the retirement stays.

<b>It is final for this id. Once the `device` row of its own id says that it is retired, that is never cleared, even if the bucket later shows the id as live.</b>

- app: [is final](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L393) – The database remembers it, also if the bucket has lost the status.
- app: [own retirement](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1066)
- model: [controls](../../formalization/test_retiring.py#L448)

<b>It stops syncing. The engine neither uploads nor downloads, and runs only to watch for a request to rejoin.</b>

- app: [retired device](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1238)
- app: [uploads end after retirement](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L315) – An upload that began although the device was retired already ends with the next cycle.
- app: [runs](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1673)

<b>It records `device-retired` in `sync_state.last_error`, and the notice `retired: this device was retired from the graph on <date> from <device label>; its <n> changes that weren't sent are kept here until it rejoins`.</b>

- app: [own retirement](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1066)
- app: [retired device](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1238)
- Not checked: The persisted error, date and retiring device label are unchecked.

<b>What is here already still applies. Received changes that wait for an update apply when they can, since that needs no bucket.</b>

- app: [applies after an update](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1138) – A change came while the program was too old for it. It is here already, so the graph would lack it for no reason if a retired device didn't apply it after the update.

<b>A client that wants a file gets the error `device-retired`, which names `ge sync rejoin`, and doesn't wait.</b>

- ge: **no test**
- app: [wants](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L698) – A program that wants a file learns why it doesn't come. After a rejoin, it does.
- Not checked: The client wait time is unchecked.

<b>Programs go on reading and writing the database.</b>

- ge: **no test**
- app: [retire and rejoin](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L815)

<b>Only a device that was retired while it was still joining goes on refusing edits</b>, since its graph is incomplete.

- ge: **no test**
- app: [while joining](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1376) – It writes no live status, goes on refusing edits, and after a rejoin reads on from what it has.

<b>`ge` warns, as when no engine runs, and names the retirement and `ge sync rejoin <dir>`.</b>

- ge: [warns of what the sync service recorded, on a synced graph](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2860)

## [Rejoining](../../docs/storage-sync-next/retiring-pausing-and-rejoining.md#rejoining)

<b>A retired device rejoins only when the user asks: `ge sync rejoin <dir>`, or "Rejoin as a new device" on its sync page.</b>

- ge: **no test**
- app: [retire and rejoin](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L815)
- Not checked: The sync page action is unchecked.

<b>It never rejoins automatically, because that would undo a deliberate retirement, for example of a device that is being given away.</b>

- app: [is final](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L393)

<b>The client records the request in `sync_state.rejoin_requested`, in a transaction that checks that the device id is still the one that the user saw.</b>

- app: [rejoin asked for twice](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L148) – The first command was interrupted, and the engine carries its request out while the second one begins. What the second one reports has to be the device's id.
- Not checked: The test checks the resulting id, not the transaction boundary.

<b>So two requests at once don't give two new ids.</b>

- app: [rejoin asked for twice](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L148)

<b>The engine gives the database a new random device id and deletes `sync_state.rejoin_requested` in one transaction, and flushes it.</b>

- app: [one ID for a request](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1228)
- model: [controls](../../formalization/test_retiring.py#L448)
- Not checked: Randomness is unchecked.

<b>So a crash never makes it take two new ids for one request.</b>

- app: [one ID for a request](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1228)

<b>It then syncs like any device: it writes the new id into the directory, creates its status, and uploads what isn't sent.</b>

- app: [begins anew](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1199) – Nothing that the engine knew of the old id is used for the new one, also while it can't look into the bucket at first.

<b>The graph, its changes and their ids stay as they are.</b>

- app: [copies](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1260) – Of two copies with one id, both stop, and each can rejoin with an id of its own.
- Not checked: The final set is checked, not byte-for-byte preservation at rejoin.

<b>If the engine knows that the directory has an unknown format version, it refuses with `upgrade-needed`.</b>

- app: [newer directory](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1327) – The new id couldn't be added to such a list.
- app: [known newer directory](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L186) – The engine has seen that a newer program changed the list, and is offline now.

<b>If it can't tell, for example without a network, it goes ahead.</b>

- app: [begins anew](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1199)

<a name="no-test-3"></a><b>The reason why a rejoin failed is in `last_error`.</b>

- **Nothing checks this.**
- Not checked: The tests read the reason from the request, not from last\_error.

<b>The old id keeps its status, and both show the same name, so their short ids tell them apart.</b>

- app: [retires another](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L196)
- app: [rejoins alive](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1166) – A device that isn't retired, such as a copy that is to be told from its original.
- Not checked: The two labels are not compared after a retired rejoin.

<b>A device that isn't retired can do the same, for example to tell a copy from its original</b> (see Copies and device identity).

- app: [retires this device](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2005)

<b>Its old id then stays live until the user retires it.</b>

- app: [rejoins alive](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1166)

<b>While `sync_state.first_sync_pending` is set, a request to retire or to rejoin waits until the first-sync check has ended, also with `--force`</b>.

- app: [rejoins during the first sync](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1276) – The device has created the directory without having learned so. It finds that out before it takes another id.
- model: [controls](../../formalization/test_retiring.py#L448)
- Not checked: The lost-reply case checks rejoin only.

<b>If the check stops the device with `graph-already-exists`, the engine drops the request, and the command fails with that error, which names the merge.</b>

- app: [refused first sync](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1306) – The first-sync check stops the device, and the requests go.
- Not checked: The merge suggestion is unchecked.

<b>No status may be written before the check has ended.</b>

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- Not checked: No test looks for a status that is written during the check.

<b>While the device is still joining, it can retire itself and can rejoin.</b>

- app: [while joining](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1376)

<b>It first writes its id into the directory, as before any status.</b>

- app: [while joining](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1376)
- Not checked: Directory membership is checked after retirement, not the order.

<b>It needs no complete listing, since it takes no edits before the join ends.</b>

- app: [while joining](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1376)

<b>Another device can't retire it, since it has no status until the join ends (`device-has-no-status`).</b>

- app: [while joining](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1376)

<b>A retired one keeps the incomplete graph that it has, and after a rejoin it goes on reading the history.</b>

- app: [while joining](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1376)

<b>While the entry names another place than the database, retiring this device, retiring another one and rejoining all refuse with `remote-changed`</b> (see Rebuilding and recovery: The place of a graph).

- app: [rejoins only in its place](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1184) – The entry names another bucket. As a new device, the graph would sync no more than before, so it is refused at once, and no engine carries out a request that is there.
- Not checked: Only rejoining is tried.

<b>On a paused graph, retiring this device, retiring another one, and rejoining all refuse, and name `ge sync resume`</b>, as the repair does.

- app: [pauses](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1619)
- Not checked: The resume hint is unchecked.

<b>If the graph is paused before the engine has carried out such a request, a command that still waits for it takes it back and fails in the same way.</b>

- app: [paused meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1645)

## [Pausing](../../docs/storage-sync-next/retiring-pausing-and-rejoining.md#pausing)

<b>`ge sync pause <dir>` stops syncing a graph on this device for a while, and `ge sync resume <dir>` starts it again.</b>

- ge: **no test**
- app: [pauses and resumes](../../Nodal/NodalTests/SyncSettingsTests.swift#L296)
- app: [several names](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L709) – A symbolic link, and other capitals on a volume that ignores them.

<b>The device keeps its id, its place in the graph and its key.</b>

- app: [pauses](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1619)
- Not checked: Key retention is unchecked.

<b>Its changes wait in its database.</b>

- app: [several names](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L709)

<b>When it resumes, it catches up like any device that was away.</b>

- app: [pauses](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1619)
- app: [several names](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L709)

<b>The command sets the flag and waits for the engine lock as a recovery does</b>.

- app: [several names](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L709)
- app: [resumed while a pause waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1310) – `pause` doesn't say that the graph is paused when it isn't any more.

<b>Then it reads the entry once more, and says that the graph is paused, or that another command has ended the pause (`pause-ended`, exit status 1).</b>

- app: [resumed while a pause waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1310)
- model: [each rule is needed](../../formalization/test_recovery_marks.py#L436)

<b>An engine that gets the lock later sees the flag and lets go.</b>

- app: [paused while the service waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2621) – The service hears of nothing here, and reads the entry itself once it has the lock.
- model: [each rule is needed](../../formalization/test_recovery_marks.py#L436)

<b>If the command doesn't get the lock in time, it fails with `sync-service-busy`, says that something may still be syncing, and the flag stays set.</b>

- app: [rebuild gives up](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1254) – The service doesn't let go of the graph, so the entry is as it was.
- Not checked: The timeout message is unchecked.

<b>Only `ge sync pause` sets the flag, and only `ge sync resume` clears it.</b>

- app: [paused during a rebuild](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L122)
- model: [only the accepted cases occur](../../formalization/test_recovery_marks.py#L423)
- Not checked: The model doesn't check that nothing else sets the flag.

<b>A pause stops syncing and nothing else</b>: the user, and a recovery that was waiting, can still change the graph.

- app: [several names](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L709)
- app: [paused meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L103) – The pause comes after the question, or while the recovery waits. The request is written, and is done once the user resumes the graph.

<b>A recovery's mark stops syncing in the same way.</b>

- app: [service follows marks](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1359) – No engine runs for an entry with a mark, also of a kind that only a newer version knows, and one does once the mark is gone.

<b>While an entry has one, every command that refuses on a paused graph refuses too, and names `ge sync resume`.</b>

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L192) – Whatever refuses on a paused graph refuses here too, and names the way out.
- app: [interrupted recovery](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1323) – A recovery was interrupted. Everything that needs an engine refuses and names the way out, and a rebuild, which needs none, says why the graph still doesn't sync.
- Not checked: The test covers a rebuild mark with move, merge and device requests.

<b>A paused engine neither uploads nor downloads</b>.

- app: [several names](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L709)
- Not checked: Already running transfers are unchecked after pause returns.

<b>`ge sync status` and the sync page show "paused since \<date\>".</b>

- ge: **no test**
- app: [pause and rebuild, in Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1216)
- Not checked: The sync page's date is unchecked.

<b>The status object has no field for pausing, so other devices see a paused device only as one that has not synced for a while.</b>

- shared case: [live](../../docs/storage-sync-vectors/encryption.json#L1140) – The status of a live device.
- Not checked: The vector checks the fields, not how another device displays inactivity.
