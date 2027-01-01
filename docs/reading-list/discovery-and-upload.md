# Discovery and upload

[The document](../../docs/storage-sync-next/discovery-and-upload.md) · [All documents](README.md)

<details><summary>3 of 138 rules have no test</summary>

- ETags aren't stored, so after a start the engine reads each status whole once. [↓](#no-test-1)
- The complete listing finds it again after an update. [↓](#no-test-2)
- … `ge sync status` there says how many changes wait for a file. [↓](#no-test-3)

</details>

<details><summary>Sections</summary>

- [Discovery](#discovery)
  - [The complete listing](#the-complete-listing)
  - [What the bucket lacks](#what-the-bucket-lacks)
  - [When discovery runs](#when-discovery-runs)
  - [The occasional format check](#the-occasional-format-check)
- [Upload](#upload)
- [Writing the status](#writing-the-status)

</details>

Discovery reads the directory and the statuses, and <b>lists a log only when its status shows something new</b>.

- app: [reads all of a log with news](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L159) – A log is listed only when its status shows something new. Then everything in it is read, also what isn't announced yet.

## [Discovery](../../docs/storage-sync-next/discovery-and-upload.md#discovery)

<b>Reads the directory with a conditional `GET`.</b>

- app: [records statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L76)
- Not checked: The test counts the read, and not whether it was conditional.

<b>Reads the status of every device it lists with a conditional `GET`, its own included.</b>

- app: [records statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L76)
- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L330)
- Not checked: The conditional read is tested separately from the discovery loop.

<b>For each status that changed, it records the fields and `LastModified` in the `device` table.</b>

- app: [records statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L76)
- Not checked: LastModified is unchecked.

<a name="no-test-1"></a><b>ETags aren't stored, so after a start the engine reads each status whole once.</b>

- **Nothing checks this.**
- Not checked: Not tested: another way would only change how much is downloaded.

<b>A status of a retired device whose log has been read to its count is read only in a complete listing.</b>

- app: [records statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L76)
- Not checked: The complete listing's return to a retired status is unchecked.

<b>For every log whose count is above `read_to`, lists `ops/v1/<device>/`, starting after `ops/v1/<device>/<read_to>.`, with the number padded to 20 digits.</b>

- app: [listing](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteSegmentsTests.swift#L63)
- Not checked: The results are checked without asserting the literal start key.

<b>The device's own log is read like any other, since a copy of its database may write there.</b>

- app: [restored database](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1749) – A disk that goes back to an earlier state gets back what it had sent, and what it does then is sent too.

<b>Fetches and applies every listed segment that it hasn't read, also one that ends above the count</b> (see Writing and applying changes).

- app: [reads all of a log with news](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L159)
- app: [replacement above the count](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L190) – A later program has put an announced change into a segment that ends above the count that this device knows. The log isn't read to the count before that one is.
- app: [segments merged during a join](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L251) – A new device has listed everything. Before it lists one log, a later program replaces two segments by one that ends above the count. The join doesn't end without it.
- proof: [read to covers](../../formalization/lean/Join.lean#L117) – What a discovery relies on when it moves `read_to` of a log to the count of its status: every announced change up to that count is held. Names are those of one log, `last` is where a segment ends, and `at` where a change was announced. The listing begins after the status was read, and leaves out what ends at or below `read_to`. All that it lists is read, also what ends above the count.
- model: [a merged segment that ends above the count](../../formalization/test_change_sets.py#L945) – A discovery that skips it passes the changes in it, although the merging waits, and only a daily listing would find them.

<b>It tells segments apart by their whole names, never by their positions.</b>

- app: [segments that nobody announced](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L649) – What a refused upload left, and a log without a status.

<b>When all of them are read, it sets `read_to` to the count.</b>

- app: [reads all of a log with news](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L159)
- app: [segments that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L318) – One bad object doesn't stop the others, nor hold up what was read.
- proof: [read to covers](../../formalization/lean/Join.lean#L117)

<b>A segment that it can't use, because it is invalid or of an unknown version, doesn't hold this up.</b>

- app: [segments that cannot be used](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L318)

<a name="no-test-2"></a><b>The complete listing finds it again after an update.</b>

- **Nothing checks this.**
- Not checked: No test updates a program that has read past a newer version.

<b>One that it couldn't fetch does hold it up: `read_to` stays, and each discovery lists that log again until the segment is there.</b>

- app: [replacement above the count](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L190)
- app: [unread segment below read to](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L207) – A complete listing has found a segment where the log was read already, and it can't be fetched. The log isn't read further before that one is.
- model: [a merged segment that ends above the count](../../formalization/test_change_sets.py#L945)

<b>The engine sets `read_to` to 0 and reads that log again from the start, skipping the segments that it has read.</b>

- app: [count that falls](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L280) – A log whose count is lower than what was read is read again, and what was read already isn't fetched.
- app: [own count that falls](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L358) – The bucket went back to before what this device sent last.

<b>A failed download is tried again at the next discovery.</b>

- app: [damage from transit](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L455)

<b>After about 20 failures in a row to download</b>, or 20 in a row to store what was downloaded, the engine ends this discovery, …

- app: [failures do not block](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L468) – The segments that fail come last the next time, so that they never keep the others from being fetched.
- Not checked: The test checks a lower bound, not the precise cutoff.

… <b>20 in a row to store what was downloaded, the engine ends this discovery</b> …

- app: [nothing more can be stored](../../Nodal/GraphKit/Tests/GraphSyncTests/SegmentGroupsTests.swift#L125) – Each attempt can take 5 seconds, if another program holds the database. So there are no more in a row than when each was stored alone.

<b>What has arrived begins to be stored within about a second, also while other downloads stall</b>, and before the engine stops for a pause or at the end of its time in the background.

- app: [stalled downloads](../../Nodal/GraphKit/Tests/GraphSyncTests/SegmentGroupsTests.swift#L72) – Those that are there don't wait for downloads that stall, and a stop loses none.
- Not checked: The second isn't measured.

… <b>before the engine stops for a pause or at the end of its time in the background</b>.

- app: [stalled downloads](../../Nodal/GraphKit/Tests/GraphSyncTests/SegmentGroupsTests.swift#L72)

<b>If the system kills the program instead, the next discovery fetches again what wasn't stored yet.</b>

- app: [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1702) – The engine is stopped after every single request and transaction, also between a request and its answer, and another one goes on.

A listed segment that answers 404 is gone, for example because the user deleted a damaged one: <b>the engine lists that log again, at once the first time and then with a second between tries</b>, and gives up on the log for this discovery after 30 seconds.

- app: [segments merged during a slow listing](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L816) – A new device has listed everything. While it lists one log, a later program replaces two segments by one that ends above what is announced. They stay queued, so the device finds the new one, and doesn't end its join without those changes.
- Not checked: Retry spacing is unchecked.

… <b>gives up on the log for this discovery after 30 seconds</b>.

- app: [segments that stay gone](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L574) – The listing goes on showing what is gone, so the log is given up for now.

<b>Listings are paginated with the provider's continuation tokens.</b>

- app: [lists like the other stores](../../Nodal/GraphKit/Tests/GraphSyncTests/AzureObjectStoreTests.swift#L80) – The start is exclusive, wherever it is, as in the other stores.
- Not checked: This comparison covers Azure and the in-memory store.

<b>A request in which nothing moves for 60 seconds fails</b>, so that a dead connection doesn't hold up the engine.

- app: [a silent request ends](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L401)
- Not checked: The test reads the session's setting, and waits for no request.

<b>A listing also fails if a continuation token comes twice or 1,000 pages in a row are empty</b>, since it could go on for ever, and the engine sends no edits while it lists.

- app: [endless listing](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L294) – A listing that would never end fails. Until then the engine sends no edits.
- app: [edits go though no listing works](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1070) – A listing that would never end is reported, and isn't taken for complete. The edits go in the same cycle, and the next one lists again.
- app: [report after a failed listing](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L1216) – Without the bucket, uploads of files wait, so that they are counted.

A listing may take any time, for example if the device sleeps meanwhile: version 1 deletes nothing, so <b>the listing only lacks what came since it began, and a later one finds that</b>.

- app: [listing that takes days](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L700) – The device can sleep during a listing. Then it lacks only what came meanwhile, which the next discovery reads.
- app: [rejoin during a slow listing](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L727) – While the listing is past the log of a device, that uploads its last change and rejoins under a new id. The listing still shows the new log, which names that change. It is looked for once more, and doesn't count as missing.
- proof: [joined holds](../../formalization/lean/Join.lean#L107) – A device that has joined holds every change that the bucket had when the listing began, whatever was uploaded meanwhile and however often the device stopped before.
- proof: [listed holds](../../formalization/lean/Join.lean#L95) – A listing finds every change that was in a segment which it doesn't leave out when it began.

### [The complete listing](../../docs/storage-sync-next/discovery-and-upload.md#the-complete-listing)

<b>Once a day while it runs, and at its start if the last one is more than a day old, the engine lists every name under `ops/v1/`, including logs that have no status and segments beyond the announced positions.</b>

- app: [segments that nobody announced](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L649)
- model: [go, in formalization/test\_change\_sets.py](../../formalization/test_change_sets.py#L718) – With a bucket that keeps everything
- Not checked: Restart timing is unchecked.

<b>It fetches and applies every segment that it hasn't read, in any order.</b>

- app: [segments that nobody announced](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L649)
- proof: [joined holds](../../formalization/lean/Join.lean#L107)

<b>The listing is complete once it has read them all, and the engine then records `sync_state.listed_ms`.</b>

- app: [unfinished listing](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L847) – A listing that can't read everything goes on at the next discovery, without listing everything each time.
- proof: [joined holds](../../formalization/lean/Join.lean#L107)

<b>A segment that it can't use, because it is invalid or of an unknown version, doesn't hold this up.</b>

- app: [lost segment](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L286) – Neither a damaged segment nor a missing one holds up the join. It says what is missing, and after a repair all is there.
- Not checked: Only for a damaged segment, not for an unknown version.

<b>One that can't be fetched at all does, since the changes that seem to be missing could be in it.</b>

- app: [segment that cannot be fetched](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1275) – A segment that can't be fetched at all: nothing is reported as missing, and the error stays until it can.

<b>The engine then reports no losses, and `last_error` names the object and the error.</b>

- app: [segment that cannot be fetched](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1275)

<b>It also compares the marks of the changes that aren't sent with the index by which they are found (`change_not_sent`), and sends what a damaged index hid.</b>

- app: [mended once a day](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L163) – The engine finds out with its next complete listing, and only then reads the whole table.
- app: [leaves a right index alone](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L246) – Nothing is written then, so that nobody waits for it.

<b>Until then, a client may call the graph synced although an edit isn't sent: comparing the two reads the whole table, and no edit is lost by the delay.</b>

- app: [only the status counts exactly](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L236) – The app reads its state after each change of the database, so that doesn't read the table.
- app: [mended once a day](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L163)

### [What the bucket lacks](../../docs/storage-sync-next/discovery-and-upload.md#what-the-bucket-lacks)

<b>a change that this device holds, isn't marked as not sent, and is in no listed segment</b>;

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L972) – A change that this device read and the bucket lost, and one that only a status names.

a change that something names and that this device lacks: <b>as the previous one of a change it holds</b>, or among the last ids of a status.

- app: [lost segment](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L286)

… <b>among the last ids of a status</b>.

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L972)

<b>It lists once more before it reports, so that an upload in progress doesn't count.</b>

- app: [upload in progress](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1073) – The change is uploaded between the listing and the comparison.
- app: [newer segment in the second listing](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L902) – A newer program's segment comes between the two listings. Then it can't be told what is missing.
- proof: [no false report](../../formalization/lean/Sync.lean#L196) – No false report. If no bucket has lost anything, a listing that begins now has every change that the database now takes for sent. So what is reported is what one listing lacked, and one that began after it lacks, too.
- proof: [one listing fails](../../formalization/lean/Sync.lean#L207) – One listing isn't enough: a change can be written, sent and accepted after the listing passed its log.

Then it adds <b>a `changes missing` notice that says how many changes of which devices are missing</b> (for a change that this device lacks, the device that wrote the change naming …

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L972)
- Not checked: Attribution to an unknown writer is unchecked.

… <b>how many of them this device holds, and what to do</b> …

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L972)
- Not checked: The remedy is unchecked.

<b>For changes that this device lacks, it says that they are "missing or not sent yet"</b>, and that a device which holds one back shows why.

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L972)
- Not checked: The pointer to the device holding back an upload is unchecked.

<b>A complete listing that lacks nothing drops the notice.</b>

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L972)

<b>A missing change that arrives in a segment from the bucket isn't missing any more: the transaction that stores it takes it out of `missing_changes`, and drops the notice when none is left.</b>

- app: [late changes](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1044) – Changes that were reported as missing were only late.
- Not checked: The transaction boundary is unchecked.

<b>Every transaction that changes `missing_changes` also writes the notice anew from it, so that the two never contradict each other.</b>

- app: [late changes](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1044)
- Not checked: Only arrivals with and without dismissal are checked.

<b>A device never deletes anything of its own because the bucket lacks it</b>, and never repairs the bucket unasked.

- app: [single objects](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L418) – Any single object. Every device says that a change is missing until it is back.
- Not checked: Only changes are looked at, not files.

… <b>never repairs the bucket unasked</b>.

- app: [single objects](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L418)

<b>The engine records the missing changes in `sync_state.missing_changes`.</b>

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L972)

<b>The user can dismiss the notice.</b>

- ge: **no test**
- app: [late changes](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1044)

<b>It then comes back only when a change is missing that isn't in `missing_dismissed`</b>, and `ge sync status` goes on showing the number (see Local database: Sync state).

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L972)

… <b>`ge sync status` goes on showing the number</b> …

- ge: **no test**
- app: [late changes](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1044)
- Not checked: The test reads the number itself, not the line of the command.

<b>The notice then stays on the other devices, also after repairs, until that change is sent.</b>

- app: [change that is held back](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L154) – Without the notice, nobody would look for the device that can't send the change. A repair can't bring it, so it must not end the notice either.

<b>The device that holds it shows an `upload blocked` notice with the reason.</b>

- app: [unreadable files](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L424) – Only the change that needs an unreadable file waits.

<b>Its device then shows no notice</b>, but `ge sync status` there says how many changes wait for a file.

- app: [other changes go on](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L79) – Changes that need no file go on in their order, and the others follow once the file is there.

<a name="no-test-3"></a>… <b>`ge sync status` there says how many changes wait for a file</b>.

- **Nothing checks this.**
- Not checked: The test of this line has changes that wait for an update, not for a file.

<b>The engine then reports no change as missing, and the `upgrade needed` notice says that the program must be updated before it can tell whether something is missing.</b>

- app: [newer segment in the second listing](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L902)
- app: [newer formats](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L952)
- Not checked: The explanation in the upgrade notice is unchecked.

<b>During a repair, nothing is reported until the repair has marked what the bucket lacks</b> (see Rebuilding and recovery: The repair).

- app: [nothing is reported during a repair](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1087)

### [When discovery runs](../../docs/storage-sync-next/discovery-and-upload.md#when-discovery-runs)

<b>when the app comes to the foreground, or the service starts;</b>

- app: [looks on return](../../Nodal/NodalTests/SyncSettingsTests.swift#L136) – Only the lock is held here, since an engine could look by itself meanwhile.
- app: [stops and starts again](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L174) – The app goes to the background and comes back. What it sent at last is announced.

<b>when somebody asks for it: `ge sync now`, "Look now", or a person who comes back to the app, but then at most every 30 seconds</b>.

- app: [looks when it is asked](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L487) – Another program asks.
- app: [asks again only after a while](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L645) – Somebody who opens the app again and again asks for one look.

<b>That makes no change due, so an upload that failed keeps its own waiting time.</b>

- app: [a look doesnt end the wait of an upload](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L558) – Also if the changes got there and the status, which announces them, didn't.
- app: [looks when it is asked](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L487)

<b>So the changes whose upload failed are tried once, and one waiting blob</b> (see Blobs: Blobs the remote lacks).

- app: [a person asks](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L148) – A person may have corrected the bucket just before. So what the bucket refused is tried when they ask, and a failure makes no wait longer. The look of a program makes nothing due.
- app: [a person asks](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L372) – A person may have corrected the bucket just before. So one file is tried when they ask, also if it is the only one and only waits for itself, and a failure makes no wait longer. The look of a program makes nothing due.

<b>If no change waits and only the device's status failed, that is tried</b>.

- app: [a person asks for the status](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L200) – The same for the status of a device that has sent all its changes.

<b>If that fails, no wait gets longer</b>;

- app: [a person asks](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L148)
- app: [a person asks for the status](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L200)
- app: [a person asks](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L372)

<b>after the device uploads, except for the last upload before an engine stops or pauses, which has only 15 seconds</b>;

- app: [upload times](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L415) – Changes are uploaded when no more have come for 3 seconds, when the oldest is 45 seconds old, when they are large, or when asked to.

<b>regularly while the app is in the foreground or the service runs.</b>

- app: [discovery intervals](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L399) – 30 seconds after a change, and otherwise longer and longer.

<b>On macOS the interval after a discovery is 30 seconds if the graph changed here or remotely since the previous discovery.</b>

- app: [discovery intervals](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L399)
- Not checked: A change from the bucket isn't tried.

<b>Otherwise it doubles, up to 5 minutes.</b>

- app: [discovery intervals](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L399)

<b>An engine that lacks the graph's key does not discover.</b>

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129) – With a wrong key, everything good in the bucket looks like junk.

<b>While it lacks the key, it reads its Keychain again when a discovery falls due before testing whether it holds the key</b> (see Encryption: Finding the key).

- app: [key that arrives later](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L344) – The Keychain is read again when a discovery falls due.

<b>Neither does one whose device is paused or retired, or whose first-sync check is pending</b>.

- app: [retired device](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1353)
- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- Not checked: The tests do not check discovery requests while paused.

### [The occasional format check](../../docs/storage-sync-next/discovery-and-upload.md#the-occasional-format-check)

<b>With each complete listing, the engine also lists the graph root `<prefix>/<graph id hex>/`, `ops/`, `blobs/` and `devices/`, each with delimiter `/`, and `devices/v1/`</b> (see Devices and the directory: The directory).

- app: [newer formats](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L952)
- app: [completes the directory](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L927)
- Not checked: The full set of prefixes and delimiters is unchecked.

<b>If it finds an unknown top-level directory (such as a future `keys/`) or a format directory newer than the engine knows, other devices run a newer version, and the engine reports that an upgrade is needed.</b>

- app: [newer formats](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L952)
- Not checked: A newer `blobs/` isn't tried.

<b>Only a newer format directory under `ops/` stops the reports of losses, since only that can hold changes.</b>

- app: [newer formats](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L952)

<b>It ignores `snapshots/` and `merged/`, since what a later program puts there holds nothing that isn't in the log.</b>

- app: [newer formats](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L952)

<b>An upgrade notice is dropped when a later format check finds no newer format, the engine has skipped no segment of an unknown format version, no status and no directory has an unknown version, and no change waits for an upgrade</b> (see Local database: Sync state).

- app: [newer formats](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L952)
- Not checked: Simultaneous upgrade causes are unchecked.

## [Upload](../../docs/storage-sync-next/discovery-and-upload.md#upload)

<b>Changes are committed locally at once, and only uploads are batched.</b>

- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L453)
- Not checked: Local commits are checked separately from upload timing.

<b>The engine uploads the changes marked `not_sent` when one of these holds: - no new change has come for 3 seconds;</b>

- app: [upload times](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L415)

<b>the oldest change not yet sent is 45 seconds old;</b>

- app: [upload times](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L415)

<b>the changes not yet sent exceed 4 MiB, without those that are held back or wait for a file (a change whose file is done may wait for one of the times above);</b>

- app: [upload times](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L415)
- app: [quiet time beside a large change](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L251) – While more than 4 MiB wait for a file, or are held back, small edits still wait for each other.
- Not checked: The exact boundary and file exclusions are unchecked.

<b>the app goes to the background, or the service is asked to stop.</b>

- app: [stopped twice](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1485) – A second stop doesn't cut the last upload short.
- app: [stops and starts again](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L174)
- Not checked: The actual iOS lifecycle callback is unchecked.

<b>Uploads wait while a repair is asked for and hasn't yet marked what the bucket lacks (`sync_state.repair` is 1, see Rebuilding and recovery: The repair).</b>

- app: [waits for others](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1331) – Nothing is sent or read while something else has to come first.
- app: [sends nothing before it knows](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L951) – Nothing is sent before the marks are set.

<b>They also wait while the engine lacks the graph's key, while the first-sync check is pending</b>, and while the database is migrated.

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129)
- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)

<b>Take the changes that aren't sent, in the order of their local numbers.</b>

- app: [preparing segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1684)

<b>Leave out each change whose stored bytes no longer give its id</b>, each change of this device that fails validation (see Unknown and invalid …

- app: [changes that cannot be sent](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L471) – A damaged row and a change that this program refuses.

… <b>each change of this device that fails validation</b> …

- app: [holds back invalid changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2280) – An own change that isn't valid stays here, and the others go. Those of other devices go as they are.

… <b>each that waits for a blob file which can't be read</b> …

- app: [unreadable files](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L424)

… <b>each whose blobs are still being uploaded</b> …

- app: [other changes go on](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L79)

<b>These last ones cause no notice here</b>.

- app: [other changes go on](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L79)

<b>For the others that are left out, an `upload blocked` notice names each one, up to 20 and then their number, and the remaining changes are sent.</b>

- app: [unreadable files](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L424)
- app: [changes that cannot be sent](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L471)
- app: [sends others beside a change that is always refused](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L217) – The other one waits for its file, and is sent only in the round after. The large one shares no segment with it.
- Not checked: The twenty-change limit and count are unchecked.

<b>Split them greedily into segments of at most 4 MiB of plaintext, framing included.</b>

- app: [framing counts](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L154) – Two changes whose byte strings take exactly 4 MiB don't fit into one segment with its frame.
- app: [uploads changes and their blobs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L99) – The large change goes alone, through a file. The first two follow when their file is uploaded.

<b>A change that doesn't fit goes alone in its segment</b> (see Object storage: Segments).

- app: [uploads changes and their blobs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L99)

<b>The first segment starts right after the count in the status that the write of step 4 is conditional on, or, if there is none, as Writing the status says for a missing one.</b>

- app: [copies](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L262) – A database and its copy have one device id, and write to one log.
- app: [unclear status write](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L247) – The answer to the status write is lost, or it is refused with an error that says nothing.

<b>Each following one starts right after the one before it, and each takes one position for each of its changes.</b>

- app: [uploads changes and their blobs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L99)

<b>If the positions would reach 2^63, which only a broken status can cause, the engine uploads nothing and reports it (`positions-used-up`).</b>

- app: [positions used up](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L130) – Only a broken status can bring a log to the last position, 2^63 - 1.

<b>The changes stay marked as not sent</b>, and rejoining under a new device id starts a new log.

- app: [positions used up](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L130)

… <b>rejoining under a new device id starts a new log</b>.

- app: [begins anew](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1199) – Nothing that the engine knew of the old id is used for the new one, also while it can't look into the bucket at first.

<b>For each segment: first upload every blob that its changes name, that this device holds and that the bucket lacks, checking the blob's name with `HEAD`.</b>

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L173) – The one before a change comes first, and a blob before the segment that names it, and the status after everything that it announces.
- Not checked: The write order alone does not establish the HEAD check.

<b>During a repair, its one listing of `blobs/v1/` replaces these requests, except for a file that is neither listed nor here.</b>

- app: [nothing is missing](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L461) – Then it writes only its status, and looks for no file by itself.
- Not checked: The file missing on both sides is unchecked here.

<b>This covers every blob named, not just those that are still current.</b>

- app: [which files](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L521) – Also those that only the log names, of whoever's change, but none that nothing names.

<b>A set-data with inline content needs none.</b>

- app: [preparing segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1684)

<b>Write the status with the new count and the last ids</b> (see Devices and the directory: The status object), on the condition that it …

- app: [copies](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L262)
- app: [retired meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L289) – Another device's retirement of this one isn't undone.
- app: [uploads changes and their blobs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L99)

<b>When that write is accepted, clear the `not_sent` marks and record the segments as read, in one transaction.</b>

- app: [stops after each request](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L185) – Each request of an upload fails in turn, before it takes effect and after, and the engine is stopped by it. Another one then goes on.
- app: [crash before the changes are marked](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L225) – The status is written, and the database doesn't learn it.
- proof: [always clean](../../formalization/lean/Sync.lean#L180) – As long as no bucket has lost anything, every database is clean, whatever was copied, went back or moved.
- Not checked: Atomic recording of read segments with the cleared marks is unchecked.

<b>If `read_to` of the own log was at the old count, it moves to the new one.</b>

- app: [uploads changes and their blobs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L99)
- app: [own count that falls](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L358)

<b>On iOS, a background upload must include the status write too.</b>

- app: [refreshes](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L424) – In the background, the app sends what waits and looks for what others have sent, and ends.
- Not checked: Another device finds the change at its next look, which could also list the log.

<b>After a crash, a refusal or an unknown outcome, the changes are still marked as not sent.</b>

- app: [crash before the changes are marked](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L225)
- app: [retired meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L289)
- app: [stops after each request](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L185)

<b>The engine reads the status and starts again from step 1, at the next free positions.</b>

- app: [unclear status write](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L247)
- app: [copies](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L262)

<b>The segments that it had uploaded stay as duplicates, which is harmless: readers skip the changes that they have.</b>

- app: [crash before the changes are marked](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L225)
- app: [segment with the changes of others](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L498) – A later program writes a segment with the changes of two others, and may delete those. All that are there are read, and each change counts once.

<b>The changes keep their bytes and ids.</b>

- app: [unknown changes are passed on](../../Nodal/GraphKit/Tests/GraphSyncTests/UnreadableChangesTests.swift#L56) – Only a device with an older program is left when the bucket loses them.
- app: [stops after each request](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L185)

<b>If the status is retired, the device stops syncing</b> (see Retiring, pausing and rejoining: A retired device).

- app: [retired meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L289)

<b>If it is missing or junk, the engine first lists its own whole log and reads what it hasn't read, since a copy of this database may have written there.</b>

- app: [own log after a lost status](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1166) – After the status was lost, what a copy of this database wrote meanwhile is read, and the count goes on after it, so that others miss nothing.
- app: [own log is read from the start](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L234) – A copy of this device's database has written where this one had read its log already. After the status is lost, the whole log is read, before a new status covers it.

<b>It then writes a new status, whose count goes on from the last position of the listed segments that it has read, or from the count that it last knew for its own log, whichever is higher.</b>

- app: [lost status](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1125) – This device's status is gone or damaged, and is there again after the next discovery, without a new change.
- app: [own log after a lost status](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1166)
- Not checked: The old position-based missing-status model uses a different recovery rule.

<b>With neither, it starts from 0.</b> A name alone doesn't count, nor does a segment that is invalid or of an …

- app: [uploads changes and their blobs](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L99)

<b>A name alone doesn't count, nor does a segment that is invalid or of an unknown format version, since anyone with a credential can put junk under any name.</b>

- app: [planted position](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L290) – Somebody without the key deletes the status, and plants a name with the last position that there is. It doesn't count.
- Not checked: Unknown segment versions are unchecked here.

<b>While a listed segment can't be fetched, the device writes no status and tries again.</b>

- app: [own log after a lost status](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1166)

<b>The new status takes over the last ids that the `device` table holds for this device, so that a known loss isn't forgotten.</b>

- app: [known loss](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L308) – The bucket has lost a change, and then the status that names it.

<b>`read_to` of the own log moves to the new count with it.</b>

- app: [lost status](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1125)
- app: [own log after a lost status](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1166)

<b>A failed upload is tried again after 30 seconds, then after twice as long each time, up to an hour, as for blobs.</b>

- app: [backoff](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1301) – Failures are retried less and less often, until the bucket answers again.
- Not checked: The one-hour ceiling is unchecked.

<b>Each segment that fails has a backoff of its own, which its changes keep.</b>

- app: [segments that always fail](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L441) – The connection is lost for each of these segments, always. What is written later is sent soon all the same, and each of them is tried again at times of its own.
- Not checked: The test bounds retries without checking individual deadlines.

<b>Neither new edits nor other uploads that succeed shorten it, so a large change isn't sent again with every edit.</b>

- app: [refused large change](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L102) – A large change that the bucket refuses is tried again after 30 seconds and then after twice as long each time, whatever else happens.

<b>When the app comes to the foreground, or the user asks for a sync, the engine tries again at once.</b>

- app: [backoff](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1301)
- Not checked: Foregrounding is unchecked.

<b>A failure that doesn't concern the segment's changes, such as a lost connection or a refused credential, shows as the sync's error, without an `upload blocked` notice.</b>

- app: [segments that always fail](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L441)

<b>After three of them in a row, the engine stops trying the other segments, and begins again after 30 seconds.</b>

- app: [stops after three failures in a row](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1404) – A segment that is accepted in between begins the count anew.

<b>If the store refuses a segment for its size, or this device can't read what it needs, the notice names the changes.</b>

- app: [refused objects](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L482) – The bucket refuses one blob and one large change, for good.
- app: [unreadable files](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L424)
- Not checked: The size refusal checks the error but not the change id.

A sync that has to end, such as the app's refresh in the background, <b>goes on as long as something gets further</b>, but only for a limited number of rounds.

- app: [sends all after a failure that passes](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L161) – The next occasion can be a day away.
- app: [sends a change whose file is found later](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L194) – The round after only finds the file, and the one after that sends the change.
- app: [ends if segments fail](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L47) – After each upload that failed, the engine looks for the files of its changes again. With two changes in turns, that gets on in every round. Only `.now` ends the waits after failures, so for the others time goes on so much that each change is due again.

… <b>but only for a limited number of rounds</b>.

- app: [ends after the bound](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L97) – So does a program that writes a file in each cycle. Each 1,000 changes give one round more.
- app: [ends if a program writes in every round](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L144) – A new file gets on in every round, while no segment does.
- app: [ends if segments fail](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L47)

<b>It first sends the small blobs that a flush sends too, and the changes that then wait for no other</b>, so that a note reaches the other devices even if the time ends during a large blob.

- app: [sends what is small before a large file](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L477) – The time of an app in the background can end during a large file.

<b>If a change isn't sent or a repair isn't done, and nothing else says why, it records the error `not-all-sent`</b>: "Not everything could be sent to the bucket this time.

- app: [says that a change is left](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L315) – Whatever the reason, as here another program that marks a change right after the last cycle. That files don't come, which another engine has recorded, is none.
- app: [says that it was cut off](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L280) – A flush leaves a repair to a cycle of another kind. The call says so if a program that writes files makes it reach its bound, unless something else waits for the next call or the user. A call that ends by itself says nothing, also in the last round that it may have.
- app: [ends and says what it leaves](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L380) – Requests fail at random, with new engines, repairs, pauses and rejoins in between, and with a program that asks for a rejoin again and again while the call runs.

<b>A pause, a rejoin or repair that is only requested, and edits made during the sync are no such error.</b>

- app: [says that it was cut off](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L280)
- app: [ends after the bound](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L97)

The limit is policy, and <b>high enough that a large repair never reaches it</b>.

- app: [repairs more files than the bound](../../Nodal/GraphKit/Tests/GraphSyncTests/CompleteCycleTests.swift#L117) – The bucket lost all files of one change, for which the bound alone has too few rounds. This device may have none of them, or fail to upload them.

## [Writing the status](../../docs/storage-sync-next/discovery-and-upload.md#writing-the-status)

<b>Besides announcing changes, a device writes its status: - when it joins, or takes a new device id, after its directory entry, with `If-None-Match: *`;</b>

- app: [updates the status](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L573)
- app: [statuses](../../Nodal/GraphKit/Tests/GraphSyncTests/RemoteGraphTests.swift#L330)
- Not checked: Conditional creation is checked separately from joining.

<b>at the end of every repair, even if nothing was missing;</b>

- app: [nothing is missing](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L461)

<b>when its engine starts, if the plaintext of the status it reads differs from what it would write;</b>

- app: [updates the status](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L573)

<b>when its name changes;</b>

- app: [updates the status](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L573)

<b>otherwise at most once an hour while its engine runs, if its last ids changed, so that "last synced" stays fresh and other devices can notice a loss of what this one holds;</b>

- app: [updates the status](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L573)

<b>when it retires itself.</b>

- app: [retires this](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L436) – What isn't sent goes first.

<b>The engine therefore compares plaintexts, and writes nothing when nothing would change, except at the end of a repair.</b>

- app: [updates the status](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L573)
- app: [nothing is missing](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L461)

<b>The engine never writes its status while it lacks the graph's key, after it has been retired, or while `sync_state.repair` is 1</b>, since it doesn't know then which of its changes the bucket holds.

- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129)
- app: [retired meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L289)
- app: [repair asked for meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L381) – A client asks for a repair while a segment is uploaded: the changes stay marked, no other segment follows, and nothing is announced.

<b>It keeps the ETag of its status, as last read or written, in memory.</b>

- app: [updates the status](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L573)
- Not checked: The test shows that nothing is written again, not where the ETag is kept.
