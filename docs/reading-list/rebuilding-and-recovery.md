# Rebuilding and recovery

[The document](../../docs/storage-sync-next/rebuilding-and-recovery.md) · [All documents](README.md)

<details><summary>16 of 382 rules have no test</summary>

- Several can run at once: they may upload the same changes twice, which is harmless. [↓](#no-test-1)
- If no engine runs, the program says that the repair starts when the sync service runs (`sync-service-not-running`). [↓](#no-test-2)
- The entry comes first. The command writes the configuration entry and flushes it, and only then creates the database. [↓](#no-test-3)
- The configuration entry names the place that its directory syncs with (see Commands and configuration: Sync configuration). [↓](#no-test-4)
- It is named only if the graph is the same and the database is synced, and neither retired nor stopped by `graph-already-exists`. [↓](#no-test-5)
- Otherwise `ge sync join --merge` with the entry's graph and bucket, for a graph that was merged there. [↓](#no-test-6)
- If the database holds another graph than the entry names, the message also names `ge sync add`, for one that is to sync as a graph of its own. [↓](#no-test-7)
- For an unfinished join neither, since both refuse (see New devices). [↓](#no-test-8)
- The engine itself never writes the configuration file. [↓](#no-test-9)
- The order of the locks is always the engine lock, the file's lock, the database transaction. [↓](#no-test-10)
- Nobody waits for the file's lock inside a transaction, since `add`, `join` and `repair` write to the database while they hold it. [↓](#no-test-11)
- The step needs no network, so a mistyped bucket doesn't get in the way: after it, the graph can move on or back. [↓](#no-test-12)
- The command also says what may stay behind: what other devices have sent to the old graph since. [↓](#no-test-13)
- The backup doesn't sync until the user has followed the message (see The place of a graph). [↓](#no-test-14)
- A large change gets a transaction of its own. [↓](#no-test-15)
- Look again, under the lock. For a merge or a move, the program now takes the file's lock too, and holds it until the entry is written, so that no other program changes the entry in between. [↓](#no-test-16)

</details>

<details><summary>Sections</summary>

- [The repair](#the-repair)
- [New devices](#new-devices)
- [The place of a graph](#the-place-of-a-graph)
- [Merging graphs](#merging-graphs)
- [Moving a graph](#moving-a-graph)
- [Backups](#backups)
- [Rebuilding](#rebuilding)
- [Running a recovery](#running-a-recovery)

</details>

<b>Nothing re-adds facts from the tables.</b>

- app: [of a graph and its copy](../../Nodal/GraphKit/Tests/GraphSyncTests/MergedFactsTests.swift#L20) – A graph was copied while it was local. The original was synced, both went on, and now the copy is merged into the original.

## [The repair](../../docs/storage-sync-next/rebuilding-and-recovery.md#the-repair)

<b>`ge sync repair <dir>`, or "Repair the bucket" on the app's sync page, puts back into the bucket every change and every file that this device holds and the bucket lacks.</b>

- app: [whole bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L394) – It holds nothing, or what it held some time ago.
- app: [which files](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L521) – Also those that only the log names, of whoever's change, but none that nothing names.
- model: [a repair leaves nothing out](../../formalization/test_repair.py#L166)

<b>It is the only repair, and it runs only when the user asks.</b>

- app: [single objects](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L418) – Any single object. Every device says that a change is missing until it is back.
- Not checked: Losses persist through ordinary cycles but unsolicited repairs outside these cycles are unchecked.

<b>It can run again at any time without harm.</b>

- app: [request during the repair](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L982) – A new request at any time makes the engine begin again, and is never lost: what the bucket loses before it is brought back.
- model: [a repair leaves nothing out](../../formalization/test_repair.py#L166)

<b>A client sets `sync_state.repair` and deletes `sync_state.repair_report` in one transaction, which is flushed.</b>

- app: [request](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L178) – It names no bucket, so it can only be about the one where the graph is.
- app: [writes after a request](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L205) – Without the report there is a new request, so none of the writes of the repair before it counts, and none brings the report back.
- Not checked: The tests check the flush and report removal separately.

<b>Then it posts the change notification.</b>

- app: [runs](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L1039) – The loop itself, on the real clock, ends a repair without help.

<b>Such a request never sends the graph to another bucket.</b>

- app: [entry changed by hand](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L310) – Somebody edits the entry while the request waits, which nobody can have agreed to. The graph goes nowhere, and nothing is sent anywhere unless the entry names the place it is at.
- model: [nothing goes wrong](../../formalization/test_places.py#L517)
- Not checked: The changed entry is tried with a move and a merge that wait, not with a repair.

<b>If the graph has gone to one meanwhile, the engine repairs that one, which is harmless.</b>

- app: [repair from before](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L518) – A repair was asked for, and isn't done when the graph goes. The engine repairs the new bucket, and asks nothing of the old one.

<b>Read everything. It makes a complete listing and reads every segment that it hasn't read</b> (see Discovery and upload: The complete listing).

- app: [lists again after a loss](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L468) – Segments that are gone after a listing. Then it doesn't go by that one.
- Not checked: The test measures listings, not every segment read.

<b>It lists again until a listing still holds every segment of the one before.</b>

- app: [lists again after a loss](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L468)

<b>So segments that other devices add meanwhile don't hold it up, and it reads those at its next discovery.</b>

- app: [ends while another device sends](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L447) – Another device uploads during each listing, as one does whose own repair sends a long log. The first stage doesn't wait until that has ended.
- Not checked: The next discovery is unchecked.

<b>A segment that can't be fetched does</b>, but junk and newer formats don't.

- app: [segment that cannot be fetched](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L61) – It may hold any of the changes. Marks that were set without it would send again what is there, and hide a loss: what only it names wouldn't count as missing.

… <b>junk and newer formats don't</b>.

- app: [objects that cant be used](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L764) – Junk, objects of a newer version and names of nothing are neither replaced nor deleted, and the repair ends.
- app: [newer format](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L833) – Then nobody can tell whether something is missing, but what this device has goes out.

<b>Before its first listing, the engine writes an empty `sync_state.repair_report`.</b>

- app: [report before the listing](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L226) – The report is there before the first request of the first stage, and is empty.

<b>Nothing else in steps 1 and 2 creates that key again.</b>

- app: [writes after a request](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L205)

<b>Everything downloaded before is stored first.</b>

- app: [is marked by the repair](../../Nodal/GraphKit/Tests/GraphSyncTests/LateDownloadTests.swift#L16) – The bucket loses a segment, and the user asks for a repair, after this device has fetched the segment and before it has stored it. It is the only one that has the change then.
- proof: [repair cleans](../../formalization/lean/Sync.lean#L219) – A repair makes any database clean, whatever was lost before, if nothing is left of an upload or a download from before the loss. By clean\_step, it stays clean while nothing else is lost and no older copy replaces it.
- proof: [old download undoes repair](../../formalization/lean/Sync.lean#L230) – A download from before the loss that is stored after the repair takes the lost change for sent again.

Then, in one transaction, <b>it marks as not sent every change that it holds and that no listed segment holds: whoever wrote it, and also if it is invalid or waits for an update.</b>

- app: [changes that wait for an update](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L847) – A change of a newer version may need files that this one can't tell.
- app: [single objects](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L418)
- model: [a repair leaves nothing out](../../formalization/test_repair.py#L166)
- proof: [repair cleans](../../formalization/lean/Sync.lean#L219)
- Not checked: Invalid changes and atomic marking are unchecked.

<b>It clears the mark of every change that a listed segment holds.</b>

- app: [segment that no status announces](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L442) – A segment arrived and its status didn't. It isn't sent once more.
- proof: [repair cleans](../../formalization/lean/Sync.lean#L219)

<b>It also sets `sync_state.repair` to 2.</b> Until then the engine uploads nothing, writes no status of its own, and adds …

- app: [request is noticed at once](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L968) – It doesn't wait for the next discovery, also not for a second one.

<b>Until then the engine uploads nothing, writes no status of its own</b>, and adds no notice about missing changes.

- app: [sends nothing before it knows](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L951) – Nothing is sent before the marks are set.
- app: [waits for others](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1331) – Nothing is sent or read while something else has to come first.
- app: [repair asked for meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L381) – A client asks for a repair while a segment is uploaded: the changes stay marked, no other segment follows, and nothing is announced.

… <b>adds no notice about missing changes</b>.

- app: [nothing is reported during a repair](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1094)

<b>If `sync_state.repair_report` is gone, a client has asked again meanwhile, and the engine starts again from step 1</b> instead of marking.

- app: [request during the first stage](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L38) – The bucket loses a segment after the last listing of the first stage, and the user asks again before the marks are set.
- model: [controls](../../formalization/test_repair.py#L173)

<b>Files. It lists `blobs/v1/` once, and uploads every blob that a change names, that this device holds and that the bucket lacks.</b>

- app: [nothing is missing](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L461) – Then it writes only its status, and looks for no file by itself.
- app: [which files](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L521)
- app: [check repair, in formalization/engine/swift/main.swift](../../formalization/engine/swift/main.swift#L1620) – When a repair has just ended, the bucket must have the files.
- Not checked: The pagination test checks an upper bound on listing requests.

<b>If it holds such changes, it sets `repair_unread` and says "3 changes wait for an update; run the repair again after it".</b>

- app: [changes that wait for an update](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L847)
- Not checked: The advice to rerun repair is unchecked.

<b>Changes. It uploads the marked changes as it uploads any others: into its own log, with the same bytes, so they keep their ids and their authors</b> (see Discovery and upload: Upload).

- app: [unknown changes are passed on](../../Nodal/GraphKit/Tests/GraphSyncTests/UnreadableChangesTests.swift#L56) – Only a device with an older program is left when the bucket loses them.
- Not checked: Whose log the segments are in is unchecked.

<b>A request for a repair ends every wait after an earlier failure.</b>

- app: [ends soon after failures of a file](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L372) – The bucket refused a file for a while, and works again.
- Not checked: The test bounds completion time for file failures only.

<b>The step ends when each marked change is sent or can't be sent for a reason of its own, such as a file that can't be read.</b>

- app: [unreadable file](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L587) – It holds up neither the repair nor other files, and goes later by itself.
- app: [damaged change](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L747) – Its bytes can't be sent, and the repair ends.

<b>After a lost connection, it is tried again, and the repair goes on.</b>

- app: [large change and a lost connection](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L394) – The connection is lost once, while a change goes that has a segment of its own. Everything else that is lost this way holds up the end.

<b>So a large change whose connection drops every time keeps the repair from ending, but everything else is sent.</b>

- app: [large change without a connection](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L416) – As long as the connection is lost, the repair goes on, and so does the rest.

<b>Status. It writes its status, even if nothing was missing, so that other devices can notice a later loss.</b>

- app: [nothing is missing](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L461)

<b>Report. In one transaction, it clears `sync_state.repair` and finishes `sync_state.repair_report`, from which every program can show the report</b> (see Local database: Sync state).

- app: [report after stops](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L1162) – Stops after every request and transaction. A flush comes first then. The numbers are those of a repair that nothing stopped.

<b>The last sentence always comes, also when nothing was missing</b>.

- app: [nothing is missing](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L461)

<b>One repair on each device and each backup puts back every object that is gone and whose content any of them holds, since version 1 deletes nothing in the bucket.</b>

- app: [whole bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L394)
- app: [backup repairs the bucket](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1034) – No device is left, and the bucket has lost some objects, or all of them. A repair of the backup brings back what it holds.
- model: [one round of repairs](../../formalization/test_change_sets.py#L940)
- Not checked: The checks cover changes and named files, not all bookkeeping objects.

<a name="no-test-1"></a><b>Several can run at once: they may upload the same changes twice, which is harmless.</b>

- app: **no test**
- model: [a repair leaves nothing out](../../formalization/test_repair.py#L166)

<b>If that change was a removal, what it removed stays, or comes back, on every device: the repair puts back the change that created it, and nothing removes it any more.</b>

- app: [what it removed is back](../../Nodal/GraphKit/Tests/GraphSyncTests/LostRemovalTests.swift#L14) – The device that removed something is restored from an older backup, and the bucket loses the removal, or everything.

<b>The repair goes by the names in the listing</b>.

- app: [objects that cant be used](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L764)

<b>So it doesn't replace a segment or a file that is still there but can't be opened.</b>

- app: [objects that cant be used](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L764)

<b>A device that fetches such an object names it in a notice, or in the error of the file.</b>

- app: [objects that cant be used](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L764)
- app: [damaged objects](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L334)

<b>After a crash, the engine goes on by `sync_state.repair`: with 1 it starts again from step 1, and with 2 from step 3.</b> If a client sets it to 1 again during the later steps, the engine starts again from step 1 at once.

- app: [report after stops](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L1162)
- app: [unreadable file](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L587)
- Not checked: The tests check resumed state and results, not the exact first request.

<b>If a client sets it to 1 again during the later steps, the engine starts again from step 1 at once.</b>

- app: [request during the repair](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L982)
- Not checked: The repaired result is checked, not restart latency.

<b>While a segment of a newer format is listed</b> (see Discovery and upload: What the bucket lacks), the report says that the …

- app: [newer format](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L833)
- app: [newer format after a restart](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L276) – The engine starts again in the second stage.
- Not checked: The tests use an ops/v2 directory, not a version inside a segment.

<b>If a blob file can't be read, only the changes that need it wait</b> (see Blobs).

- app: [unreadable file](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L587)

<b>If the bucket already has such a change and lacks only the file, the engine marks the change as not sent, so that the notice and the retries go on after the repair.</b>

- app: [unreadable file](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L587)

<b>The change is then sent a second time, which is harmless.</b>

- app: [unreadable file](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L587)

<b>The same mark keeps the notice about a change whose stored bytes are damaged.</b>

- app: [damaged change](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L747)

<b>The repair refuses on a paused graph, and names `ge sync resume`.</b>

- app: [pause and rebuild, in Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1260)
- Not checked: The resume instruction is unchecked.

<b>While a move or a merge waits, it refuses with `move-pending`</b> (see The place of a graph).

- app: [service does the step](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3200) – Whatever could end the request, or would sync the graph where it was, refuses until the service has done the step. That starts one engine, which the step doesn't stop.
- app: [nothing else begins](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L141) – While a request waits, no other begins, and the graph makes no request to any bucket.

<b>On a retired device it refuses, and names `ge sync rejoin`.</b>

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L196)
- Not checked: The rejoin instruction is unchecked.

<a name="no-test-2"></a><b>If no engine runs, the program says that the repair starts when the sync service runs (`sync-service-not-running`).</b>

- **Nothing checks this.**
- Not checked: The words are tested for moves and requests, not for a repair.

## [New devices](../../docs/storage-sync-next/rebuilding-and-recovery.md#new-devices)

<b>`ge sync join <dir> <graph id>`, or the app, creates a new device in a directory that is missing or empty.</b>

- app: [directories](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L535) – Only a missing or an empty directory is taken, or a join that goes on or has ended.
- app: [two macs sync](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1182)

<b>If the directory already holds a graph, the command needs `--merge`, since a merge can't be undone (`merge-needed`).</b>

- app: [directories](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L535)
- Not checked: JoiningTests also accepts an already completed join of the same graph.

<b>The exception is a join of the same graph from the same bucket. The command goes on with an unfinished one, also if another program began it at the same moment.</b>

- app: [joined twice at once](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L514) – Two programs begin the same join, and the slower one goes on with it. If the other one's is of another bucket, it doesn't.
- app: [interrupted join beside the service](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3167) – The service makes nothing where there is no graph, so the join can be repeated.

<b>If it has finished meanwhile, the command has nothing left to do and succeeds.</b>

- app: [directories](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L535)

<b>A directory with other files is refused (`directory-not-empty`).</b>

- app: [directories](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L535)
- app: [join where files appear](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L517) – Something else is put into the directory while the bucket is asked.

<b>Before it changes anything, the command checks the bucket and the key</b> (see Encryption).

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L374) – Nothing is created, and nothing is written to the bucket.

<b>Those checks include `graph-not-found`, `invalid-directory` and the case where the key hasn't arrived yet.</b>

- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L374)

<a name="no-test-3"></a><b>The entry comes first. The command writes the configuration entry and flushes it, and only then creates the database.</b>

- app: **no test**
- model: [each rule is needed](../../formalization/test_places.py#L535)
- Not checked: The model covers both ordering and durability, without a program-level crash assertion.

<b>It holds the file's lock until the database is there, so that two joins into one directory can't mix.</b>

- app: [two graphs into one directory](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L244) – Two graphs are joined into one directory at the same moment. The second join begins once the first one has written its entry, and would go as far as it can before the first one goes on.

<b>An entry that is left from a graph that was there before is replaced, with its pause and marks.</b>

- app: [replaces an old entry](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L187) – An entry is left from a graph that was moved away. With its pause or mark, the new device would never sync, and with its bucket, it would look for the graph elsewhere.

If it has an origin, <b>the join is refused, since the move or the merge would be forgotten.</b>

- app: [add ends a request](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3495) – Only a yes, or the options of another bucket, end what waits.
- Not checked: Tried with a graph in the directory, not with an entry that is left alone.

<b>If the directory holds this graph already and its entry names another one, the join is refused too.</b>

- app: [asks about another graph](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3450) – The directory holds another graph than its entry names. Nothing tells a backup from before a merge from a graph that the user means to sync here, so `add` asks.

<b>`ge sync status` and the app then say to run the join again, and name the entry's graph and bucket.</b>

- app: [entry comes first](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L212) – Stopped after the entry was written. An older entry can't stay beside the new graph.
- Not checked: The app's words are not checked.

<b>The new database is an empty synced graph with the graph's id, a new device id and `maintenance = 'joining'`.</b>

- app: [reads the history](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L62)
- Not checked: The initial table contents and freshness of the device id are unchecked.

<b>Its first complete listing reads the whole log, several segments at once.</b>

- app: [reads the history](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L62)
- app: [fetches concurrently](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L611) – Many are fetched at once, but never more than the limits allow.
- proof: [joined holds](../../formalization/lean/Join.lean#L107) – A device that has joined holds every change that the bucket had when the listing began, whatever was uploaded meanwhile and however often the device stopped before.
- Not checked: Concurrency is checked on discovery separately from joining.

<b>Then it clears `maintenance` and writes its directory entry and its status</b>.

- app: [reads the history](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L62)

<b>An interrupted join goes on with the segments that it hasn't read.</b>

- app: [reads the history](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L62)
- proof: [joined holds](../../formalization/lean/Join.lean#L107)

<b>If the entry names another place meanwhile, the join stops with `remote-changed`.</b>

- app: [entry changed meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L244) – The graph has a history of its own in the bucket that the entry names now. Read into this device, the two would mix, and could never be told apart again.

<b>A repair and a merge both refuse, since the graph isn't complete, so the message names neither.</b>

- app: [expect no writes, in Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L36)
- Not checked: The repair refusal is checked without checking merge or the instructions.

<b>Every program says how far the reading is: "Getting the graph, 30% read" in the line of the small status and of `ge sync status`, and "Reading the history: 12,400 of 72,926 segments" where there is more room.</b>

- ge: [says how much of the history a new device has read, also when it refuses a change](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1402)
- app: [reads the history](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L62)
- app: [says what goes on in one line](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L222)
- Not checked: The progress formatter is checked separately from the app's user interface.

<b>The total is in `sync_state.joining_total`</b>.

- app: [reads the history](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L62)
- Not checked: The test checks persisted progress and final cleanup, not the stored total directly.

<b>Reading works, and shows what has arrived</b>.

- ge: **no test**
- app: [reads the history](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L62)

<b>Writing is refused, since the user would edit without seeing what is there.</b>

- ge: **no test**
- app: [expect no writes, in Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L36)
- Not checked: The change-set model deliberately permits edits while joining.

<b>If something is missing afterwards, the device says so, as far as something names it</b> (see Discovery and upload: What the bucket lacks).

- app: [lost segment](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L286) – Neither a damaged segment nor a missing one holds up the join. It says what is missing, and after a repair all is there.

## [The place of a graph](../../docs/storage-sync-next/rebuilding-and-recovery.md#the-place-of-a-graph)

<a name="no-test-4"></a><b>The configuration entry names the place that its directory syncs with</b> (see Commands and configuration: Sync configuration).

- app: **no test**
- model: [each rule is needed](../../formalization/test_places.py#L535)

<b>The database records its own, in `meta.graph_id` and `sync_state.remote`.</b>

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- Not checked: The recorded remote is checked, not the graph id column.

<b>Two places are the same only if the graph id, the endpoint, the bucket and the prefix are equal byte by byte</b>.

- ge: **no test**
- app: [parts of a remote](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L290) – Each part of a place counts.
- app: [remotes differ by their bytes](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L222) – Strings that look the same are different names in object storage.
- model: [each rule is needed](../../formalization/test_places.py#L535)
- Not checked: Only prefix spelling is compared with distinct Unicode encodings.

<b>A database that records no bucket, as that of a local graph, is at another place than every entry.</b>

- app: [mistyped bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L259)

<b>While the two differ, the engine makes no request</b>.

- app: [parts of a remote](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L290)
- model: [nothing goes wrong](../../formalization/test_places.py#L517)

<b>It records `remote-changed` in `last_error`, also for a local graph</b>.

- app: [mistyped bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L259)
- Not checked: The local case is unchecked.

<b>If no engine runs, `ge` compares the two itself.</b>

- ge: [warns as in the shared case: …](../../cli/src/DAL/Log/SyncWarningsSpec.hs#L63)

<b>Edits wait in the database meanwhile.</b>

- app: [mistyped bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L259)

<b>The message names both places and the ways out</b>:

- ge: **no test**
- app: [repair asks about another bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1479)
- model: [each rule is needed](../../formalization/test_places.py#L535)
- Not checked: The model checks choices, not the printed place details.

<a name="no-test-5"></a><b>It is named only if the graph is the same and the database is synced, and neither retired nor stopped by `graph-already-exists`.</b>

- ge: **no test**
- app: **no test**
- model: [each rule is needed](../../formalization/test_places.py#L535)
- Not checked: The model abstracts away the displayed wording.

<b>Beside it, the message names `ge sync add` with the bucket that the database records, which lets the graph stay there: the entry can be the one that is out of date.</b>

- ge: **no test**
- app: [repair asks about another bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1479)
- model: [each rule is needed](../../formalization/test_places.py#L535)

<b>For a retired device whose graph is the same, `ge sync join --merge` with the entry's bucket, if the graph was moved there</b>: a retired device can only go there as a new one.

- ge: [warns as in the shared case: …](../../cli/src/DAL/Log/SyncWarningsSpec.hs#L63)
- app: [shared cases](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L54)
- app: [ways out of a retired device elsewhere](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2170) – The configuration names the bucket that the graph has moved to, or one by mistake. Each of the ways that the warning names makes this a new device, which sends what was changed here.

Beside it, <b>`ge sync add` with the bucket that the database records and then `ge sync rejoin`, if the graph is to stay</b>, since a rejoin is refused until the two places are the same.

- ge: [warns as in the shared case: …](../../cli/src/DAL/Log/SyncWarningsSpec.hs#L63)
- app: [shared cases](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L54)
- app: [ways out of a retired device elsewhere](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2170)

<a name="no-test-6"></a><b>Otherwise `ge sync join --merge` with the entry's graph and bucket, for a graph that was merged there.</b>

- ge: **no test**
- app: **no test**
- model: [each rule is needed](../../formalization/test_places.py#L535)
- Not checked: The precise command arguments are unchecked.

<a name="no-test-7"></a><b>If the database holds another graph than the entry names, the message also names `ge sync add`, for one that is to sync as a graph of its own.</b>

- ge: **no test**
- app: **no test**
- model: [each rule is needed](../../formalization/test_places.py#L535)

<a name="no-test-8"></a><b>For an unfinished join neither, since both refuse</b> (see New devices).

- ge: **no test**
- app: **no test**
- model: [nothing goes wrong](../../formalization/test_places.py#L517)

<b>A move or a merge writes the new place and its origin into the entry, in one write</b>.

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98) – The request is one write, and nothing else has happened then. The step begins with what the file says on stable storage, and ends before the request goes.

<b>Before that write, nothing has happened.</b>

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)

<b>the place that the graph comes from: the graph id, and the bucket if the database records one</b>;

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)

<b>the place that it leads to, which must be the entry's.</b>

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)
- app: [entry changed by hand](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L310)
- model: [each rule is needed](../../formalization/test_places.py#L535)

<b>If somebody then changes the entry by hand, the origin no longer fits and is removed, so a mistyped bucket never gets the graph;</b>

- app: [entry changed by hand](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L310)
- model: [each rule is needed](../../formalization/test_places.py#L535)

<b>the device id of the database;</b>

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)
- app: [another database while it waits](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L389) – Another device's copy of the graph, or another graph, was put in the place. Nobody agreed to take that anywhere: it stays where it is, and sends nothing.

<b>whether it is a move or a merge, and for a merge the key id of the target.</b>

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)

<b>Whoever starts one takes the engine lock and reads the entry.</b>

- app: [paused while the service waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3007) – The service hears of nothing here, and reads the entry itself once it has the lock.

<b>A pause or a recovery's mark ends the start there, so the step waits for `ge sync resume`.</b>

- app: [service follows marks](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1403) – No engine runs for an entry with a mark, also of a kind that only a newer version knows, and one does once the mark is gone.
- app: [paused while the service waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3007)
- app: [waits for resume](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L571) – The request waits as long as the graph is paused or has a mark, and nothing is sent.
- app: [paused merge waits for resume](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3244) – The service starts nothing before the user goes on, and the status says what it takes.
- model: [each rule is needed](../../formalization/test_recovery_marks.py#L436)

<b>If the entry has an origin, the step comes before the engine</b>:

- app: [nothing else begins](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L141)
- app: [service does the step](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3200)
- model: [nothing goes wrong](../../formalization/test_places.py#L517)

<b>Take the file's lock and read the entry again.</b>

- app: [entry changed before the step](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L341) – The service reads the entry, and it changes before the service has the lock of the file.
- model: [each rule is needed](../../formalization/test_places.py#L535)

<b>Go on only if it still names that place and that origin, and is neither paused nor marked.</b>

- app: [entry changed before the step](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L341)
- model: [each rule is needed](../../formalization/test_recovery_marks.py#L436)

<b>Flush the configuration file.</b>

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)
- model: [each rule is needed](../../formalization/test_places.py#L535)

<b>If that fails, the step isn't done and no engine starts: the error is reported, and the next start tries again.</b>

- app: [file that can not be flushed](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L202) – Without a request on stable storage, a power failure could take the database to a place that no entry names. So no engine starts, and nothing has happened.

<b>If the origin leads to the entry's place, and the database is at the origin and has its device id</b>, take it to the new place in one transaction, which is flushed.

- app: [another database while it waits](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L389)
- app: [copy that went elsewhere](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L418) – A copy of the database, with its device id, has gone to another bucket and is put back while the request waits. It isn't where the request found it, so it stays there.
- model: [each rule is needed](../../formalization/test_places.py#L535)

… <b>take it to the new place in one transaction, which is flushed</b>.

- app: [forgetting](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L305) – What is about the old bucket goes, and the rest stays.
- app: [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L770) – A stop after every request, transaction and write of the entry. The user resumes the graph, and moves it again if it is where it was.
- app: [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L342) – After a stop at every request, transaction and write of the entry, the user resumes the graph, and merges it again if it is where it was.
- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)
- app: [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L169) – The program is killed at every write and transaction of the step, and before and after the request is written. A new one goes on, and the graph is there with all it holds, once.

<b>Remove the origin from the entry, also if it doesn't match the database.</b>

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)
- app: [another database while it waits](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L389)

<b>Then let go of the file's lock, and start the engine.</b>

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)
- Not checked: The locks are checked, not the start after them.

<b>A database that is still joining never matches an origin, since a move or a merge would take it for complete at the new place.</b>

- app: [unfinished join](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L437) – A backup of a device that was still joining is put back while the request waits. At the new place it would count as complete, without what it hadn't read. So it stays where it is, and reads the rest once the entry is corrected.
- other check: [check joined, in formalization/engine/swift/main.swift](../../formalization/engine/swift/main.swift#L647) – Whoever says that it is complete must have what was there when it began to join.

<b>The origin is removed, and the engine stops with `remote-changed`, with the message for an unfinished join</b> (see New devices).

- app: [unfinished join](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L437)
- app: [unfinished join while it waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3357) – A backup of a device that was still joining is put back while a move or a merge waits, and the request goes. Both ways that the message names lead on: back to the old place, where the join ends and the same can be asked for again, and to the new one as a new device.

<b>It names first the way back, `ge sync add <dir>` with the old place, where the join goes on and the user then asks for the move or the merge again</b>: what only the old bucket has isn't left behind that way.

- app: [unfinished join while it waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3357)

<b>The other way is to move the directory away and to join the entry's graph.</b>

- app: [unfinished join while it waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3357)

<b>The next start sees this and only removes the origin.</b>

- app: [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L169)
- app: [request that can not be removed](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L234) – The disk is full. The graph syncs all the same, and the next start removes the request without a second step.

<b>If the origin can't be removed, for example on a full disk, the engine starts all the same and the graph syncs.</b>

- app: [request that can not be removed](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L234)

<b>The error is reported, and the engine tries again after each cycle until it succeeds, also if the bucket can't be reached, first checking that the database is still at the place that the entry names.</b>

- ge: **no test**
- app: [request is removed later](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L258) – The engine still runs once the entry can be written again, and the request goes without another start. Whatever it kept from beginning begins then.
- app: [request stays for another database](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L291) – The database isn't at the place that the entry names, such as after a backup was put back. The next start decides about the request.
- app: [service removes the request later](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3675) – The file can't be written when the step is done. The service removes the request while its engine runs, and goes on with that one.
- app: [service removes the request without the bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3727) – The same, but nothing can be read from the new bucket, as if its name were mistyped. Then the user has to take the graph elsewhere, which the request must not refuse.

The message for `move-pending` holds in this case too: <b>it says that the move or the merge isn't finished, that the sync service finishes it, and, in `ge` and `ge sync`, that the service's log has the reason if that takes long.</b>

- ge: **no test**
- app: [service does the step](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3200)
- Not checked: That the service's log has the reason isn't checked.

<b>If the origin means another database and can't be removed, no engine starts, and the service tries again.</b>

- app: [service removes the request of another database](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3627) – The request is about another device of the graph, and can't be removed at first. No engine runs until then, since it would do nothing, and the service tries the start again after its pause.

<a name="no-test-9"></a><b>The engine itself never writes the configuration file</b>.

- **Nothing checks this.**
- Not checked: No test compares the file before and after a run of the engine alone.

<b>On iOS, a background refresh runs an engine once and tries nothing again.</b>

- app: [refreshes](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L461) – In the background, the app sends what waits and looks for what others have sent, and ends.
- Not checked: That it tries nothing again is not tested.

<a name="no-test-10"></a><b>The order of the locks is always the engine lock, the file's lock, the database transaction.</b>

- **Nothing checks this.**
- Not checked: Another order would show only as two programs that wait for each other.

<a name="no-test-11"></a><b>Nobody waits for the file's lock inside a transaction, since `add`, `join` and `repair` write to the database while they hold it.</b>

- **Nothing checks this.**
- Not checked: Another order would show only as two programs that wait for each other.

<b>The transaction marks every change as not sent</b>, which can take seconds on a large graph, and the file's lock is held meanwhile.

- app: [forgetting](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L305)
- model: [a repair marks or a new place does](../../formalization/test_places.py#L531)
- Not checked: The model needs both safeguards removed before it detects a false sent state.

<b>Every `ge sync` command that changes the configuration waits for that, also for another graph, and says so after a second.</b>

- app: [says that it waits for another command](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1629) – Another command holds the lock of the configuration, for another graph perhaps.
- Not checked: Only pause is tested and the one-second delay is unchecked.

<b>A backup that is put back while the origin is still there goes to the new place by itself, with everything that it holds.</b>

- app: [older backup while it waits](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L376) – While the request waits, a backup of the graph takes its place. That goes with all it holds, and what was edited since is in the old directory.
- app: [interrupted rebuild](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L472) – A backup that was made during a rebuild lacks facts, but no changes. It goes to the new place, and finishes the rebuild before anything else.
- model: [nothing goes wrong](../../formalization/test_places.py#L517)

<b>If the origin of another entry fits the database, that is, if the database is at the place that the origin comes from and has its device id, `ge sync add` refuses with `move-pending` and names that path.</b>

- app: [taken away while it waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3273) – The directory is taken to another path while its move or merge waits. There it isn't synced with the place that it was to leave, and the same can be asked for there.

<b>If a backup has taken the old path, the origin goes with the next start there.</b>

- app: [another database while it waits](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L389)
- app: [unfinished join while it waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3357)

<b>After that, nothing tells the directory that was moved aside from an ordinary copy, and `add` syncs it with the old place, with all its newest edits.</b>

- app: [adds with the recorded bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L204) – A graph that is synced already goes on with the bucket that its database names. An entry with another one stays, since the database can be an old backup in its place.
- Not checked: Not after a move that waited.

While the entry has an origin, <b>`ge` and `ge sync status` say that the move or the merge isn't finished (`move-pending`), and that the sync service finishes it, or that it needs `ge sync resume` if the entry is paused or marked.</b>

- ge: [says why the sync service doesn't sync a graph, by its configuration](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3464)
- app: [service does the step](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3200)
- app: [paused merge waits for resume](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3244)

<b>They read this from the entry: `ge sync status` and the app always, and `ge` at its start only when no engine runs.</b>

- ge: [warns as in the shared case: …](../../cli/src/DAL/Log/SyncWarningsSpec.hs#L63)
- app: [shared cases](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L54)

<b>Another move or merge, and requests to retire a device or to rejoin, are refused with the same code.</b>

- app: [move that no engine has begun](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L704) – The sync service hasn't run since the move. Nothing else begins, and nothing calls the move off.
- app: [while a move is pending](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1532) – The engine would forget a request to retire a device with the old bucket, and would report a rejoin as something else.
- app: [service does the step](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3200)
- app: [nothing else begins](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L141)

<a name="no-test-12"></a><b>The step needs no network, so a mistyped bucket doesn't get in the way: after it, the graph can move on or back.</b>

- **Nothing checks this.**
- Not checked: No test has a mistyped bucket whose graph moves back.

## [Merging graphs](../../docs/storage-sync-next/rebuilding-and-recovery.md#merging-graphs)

<b>The source may be local, or synced with another place, in the same bucket or elsewhere.</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)

<b>The source database becomes a device of the target.</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)

<b>Then it runs the repair there: the target's bucket lacks the source's changes, so they are sent, as they are.</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- Not checked: Change ids and files are checked, not the exact repair sequence.

<b>Nothing is re-added, and no facts are compared.</b>

- app: [of a graph and its copy](../../Nodal/GraphKit/Tests/GraphSyncTests/MergedFactsTests.swift#L20)

<b>Different data for one node is an ordinary conflict.</b>

- app: [of a graph and its copy](../../Nodal/GraphKit/Tests/GraphSyncTests/MergedFactsTests.swift#L20)

<b>Check. Any refusal comes before anything changes.</b>

- app: [targets](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L222)
- app: [sources](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L258)

<b>The target and its key pass the same checks as for a new device.</b>

- app: [targets](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L222)

<b>No maintenance may be in progress.</b>

- app: [sources](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L258)

<b>A source that already syncs the target is refused, unless the first-sync check has stopped it with `graph-already-exists`</b> (see Encryption).

- app: [sources](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L258)
- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)

<b>The merge is then refused with `first-sync-pending`.</b>

- app: [unfinished first sync](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L285) – While the first-sync check hasn't ended, the graph can be the target itself.

<b>In the other cases the code is `already-that-graph`.</b>

- app: [sources](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L258)

<b>One that was retired there is refused with `device-retired`, which names `ge sync rejoin`.</b>

- app: [retired from the target](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L302) – A device that was retired from the target has to rejoin it instead.
- Not checked: The rejoin advice is unchecked.

<b>Then, while the source still syncs, its engine looks at the old bucket once more</b> (see Before a graph leaves a bucket).

- app: [sources](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L258)
- app: [brings everything](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L75) – It sends what this device has, reads what others have sent, and gets every file, also those of replaced versions.

<b>The request. The program writes the target's place, the region included, and the origin into the configuration entry</b> (see Running a recovery).

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)

<b>It creates the entry if a local source has none.</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)

<b>The step to the target follows when the engine next starts</b> (see The place of a graph).

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)

<b>Its transaction records the target's graph id, the key id</b>, `mode = 'synced'` and `repair = 1`, and clears `first_sync_pending`.

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- app: [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L342)
- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)
- app: [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L169)

<b>It also gives the database a new device id.</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)

<b>So it works in the same way for a source that is local or retired</b>, or that `graph-already-exists` has stopped at the target's own place.

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)
- app: [older backup while it waits](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L376)
- app: [older backup afterwards](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L535) – Once the graph has gone, a backup from before that doesn't follow by itself. Its edits wait, and come along if the user asks for the same again.

<b>Repair. The engine reads the target's log and sends what it lacks, as above.</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)

<b>The user can go on editing meanwhile.</b>

- app: [edits during the repair](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L892) – Edits at every request are sent too, and none makes the repair begin again.
- Not checked: The concurrent writes are tested during ordinary repair only.

<b>The merged graph has the facts and the history of both graphs.</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- Not checked: The test checks inclusion of both histories, not exact equality.

<b>Changes keep their ids, clocks and import flags, so node times are kept too.</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- Not checked: Clocks, import flags and resulting times are unchecked.

<b>Plain labels with the same text become twins, which can be folded with `mg`.</b>

- app: [of a graph and its copy](../../Nodal/GraphKit/Tests/GraphSyncTests/MergedFactsTests.swift#L20)
- Not checked: That mg folds them is checked elsewhere.

<b>A graph and a copy of it merge in the same way.</b>

- app: [two copies](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L752) – Two copies are added at once, and one goes on at any request of the other. One syncs, and the other stops, with one key and with two. The step of a merge then brings everything together.

<b>What both hold is one set of changes.</b>

- app: [of a graph and its copy](../../Nodal/GraphKit/Tests/GraphSyncTests/MergedFactsTests.swift#L20)

<b>The original and a copy of a local graph come together like this: whichever is added second is refused by `ge sync add`, and the user runs the merge.</b>

- app: [two copies](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L752)
- app: [copies added at once](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1107) – Copies of a local graph are added to one place, on devices with the same key or with one each, and neither `add` finds anything there, since no service has sent anything yet. The services then begin at once. One goes on, and the other stops and is merged.
- app: [adds no second copy](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L377) – Another copy of the graph was added first.
- Not checked: The simultaneous adds both return success before the engine reports the conflict. Two adds at the same moment both succeed, and the engine then refuses one.

<b>It shows as a new device.</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)

<b>The source's other devices aren't devices of the target.</b>

- app: [other devices of the source](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L169) – In the target's directory, a device that never syncs there would show for ever, and someone could wait for its edits.

<b>Where only their changes name them, the target's devices label them by their short ids.</b>

- ge: **no test**
- app: [other devices of the source](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L169)

<b>The source's old status stays live in its old bucket.</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)

<b>`ge sync add` changes the database itself.</b>

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)

<b>The repair then sends whatever the bucket lacks</b> (see Local database: Modes).

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)

## [Moving a graph](../../docs/storage-sync-next/rebuilding-and-recovery.md#moving-a-graph)

<b>On one device, the owner runs `ge sync repair <dir>` with the remote options of the new bucket, or changes the object storage settings in the app.</b>

- app: [moves and goes back](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L480)
- Not checked: The app settings action is unchecked.

<b>The engine looks at the old bucket once more, as below.</b>

- app: [refused moves](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L624) – Nothing changes, neither here nor in a bucket.
- app: [brings everything](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L75)

<b>The program shows what the look found and both buckets, and asks whether to go on.</b>

- app: [moves and goes back](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L480)
- Not checked: The question is checked without verifying the full report and both names.

<b>Then it writes the new bucket and the origin into the configuration entry</b> (see Running a recovery).

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)

<b>The graph id, the key and the device id stay the same.</b>

- app: [forgetting](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L305)
- app: [moves](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L599) – One device after the other. Edits go on all the time.
- Not checked: The graph id itself is unchecked.

<b>If the entry was changed by hand or with `ge sync add`, the old bucket isn't looked at any more.</b>

- app: [out of reach](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L176) – The user can go on without the bucket, and learns what is missing here.

<b>`ge sync repair <dir>` then names both buckets.</b>

- app: [repair asks about another bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1479)

<b>If the new place holds other graphs but not this one, it says so before anything else, and that a graph which was merged into one of them needs `ge sync join --merge` with that graph's id</b>, since a repair would put it there as a graph of its own, whose edits reach no other device.

- app: [repair names other graphs in the new bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1515) – After a merge on another device, a repair would put this copy beside the merged graph.
- Not checked: The ordering and merge command are checked, not the entire warning.

<b>It also says that what this device hasn't read or sent in the old one doesn't come along, and asks before it writes the origin.</b>

- app: [repair asks about another bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1479)
- Not checked: The refusal is checked, not the warning about unread and unsent changes.

<b>The text also says how to look there after all: configure the old bucket again with `ge sync add`, and then move with `ge sync repair` and the new remote options.</b>

- app: [repair asks about another bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1479)

<b>A device that isn't paused goes on syncing the old bucket until its entry changes, and its repair then brings along what it holds.</b>

- app: [moves](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L374) – Two devices move one after the other, the second with an edit that it hasn't sent, and nothing is written to the old bucket any more.
- Not checked: The test checks the edits carried over, not continued syncing before the move.

<b>Forgetting the old bucket is part of the transaction that takes a graph to a new place, in a move and in a merge, and of a switch to synced.</b>

- app: [forgetting](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L305)
- Not checked: The single commit is checked for the old move transaction only.

<b>It - marks every change that the database holds as not sent, since the new bucket may lack it;</b>

- app: [forgetting](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L305)
- proof: [always clean](../../formalization/lean/Sync.lean#L180) – As long as no bucket has lost anything, every database is clean, whatever was copied, went back or moved.

<b>deletes the rows of `segment`, `segment_change` and `device`.</b>

- app: [forgetting](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L305)

<b>Of the row of the device's own id it keeps the retirement, if that id stays;</b>

- app: [forgetting keeps the retirement](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L360) – The device's own retirement is final wherever it syncs.

<b>deletes `listed_ms`, `looked_ms`, `activity`, `repair_unread`, `missing_changes`, `missing_dismissed`, `unusable_objects` and the notices about the old bucket, which are those of the kinds `changes missing`, `invalid segment`, `invalid device status`, `retirement lost` and `repair again`.</b>

- app: [forgetting](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L305)
- app: [forgets the last look into another bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L703) – Of a graph in another bucket, nobody has looked yet. Who asked for a look gets one there.
- Not checked: The unusable\_objects key is unchecked.

<b>`look_requested`, `look_of_person` and `look_answer` stay, and the engine answers a request in the new bucket.</b>

- app: [forgets the last look into another bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L703)

<b>`missing_files` stays, since the new bucket lacks these files too unless a complete listing shows them;</b>

- app: [forgetting](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L305)

<b>drops requests to retire or rejoin, which were made for the old bucket;</b>

- app: [waits through a move](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L481) – The command goes on waiting, since it hasn't seen the short pause of a move. What was asked for in the old bucket isn't done in the new one.
- app: [open when the graph is merged](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1449) – The engine hasn't got to the request when the graph is merged. It goes, and nothing is carried out in the target.

<b>deletes `last_error`, and in a merge also the `retired` notice, since the device id is new;</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- Not checked: Removal of the retired notice is unchecked.

<b>records the new bucket in `remote`, sets `repair = 1`, and deletes `repair_report`.</b>

- app: [forgetting](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L305)

<b>Until then their short ids are shown.</b>

- ge: **no test**
- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- app: [names of devices](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L365) – Two that look the same get the first digits of their ids, and one without a name is shown by them alone.

<b>Before a graph leaves a bucket, in a move or a merge, the engine runs the repair there, and downloads every blob that a change names and this device doesn't hold.</b>

- app: [brings everything](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L75)
- app: [check look, in formalization/engine/swift/main.swift](../../formalization/engine/swift/main.swift#L1223) – After a complete look, the device has all that the old bucket had when the look began, and every file of what it shows.
- proof: [no file left behind](../../formalization/lean/Files.lean#L137) – If no device loses the file, every bucket that has the change has the file, and each device that has the change has the file or finds it in its bucket, also after moves and merges.
- proof: [look is needed](../../formalization/lean/Files.lean#L148) – Without the look, a move leaves the file behind, although nothing is lost: a device has the change of another one, but not yet the file, and the new bucket gets the change alone.

<b>If something can't be sent, read or found, or the bucket can't be reached, it names what may be lost</b>, and the user can go on at their own risk.

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L108)
- app: [out of reach](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L176)

… <b>the user can go on at their own risk</b>.

- app: [merges without a look](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1677) – Without a service, a synced graph can't be looked at, and the user can go on.

<b>The look ends without being complete if no engine runs</b>, or if nothing has got on for 100 seconds, whether or not a problem is recorded.

- app: [runs](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L565) – With an engine that runs by itself, and without one.

… <b>if nothing has got on for 100 seconds, whether or not a problem is recorded</b>.

- app: [large download](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L427) – A large file arrives in pieces, which the database doesn't show, while something else is wrong.
- Not checked: A shortened timeout is tested only with a recorded error.

<b>A file counts as lost at once only if the bucket lacks it or holds it damaged, and is tried again after any other error.</b>

- app: [failed download](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L406) – The engine tries again after a lost connection, and so the look goes on.
- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L108)
- Not checked: Immediate classification of damage versus loss is unchecked.

<b>The program then says that it isn't complete.</b>

- app: [out of reach](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L176)

<b>The report counts everything that can't be read or used, also if the user has dismissed the notice about it.</b>

- app: [dismissed notice](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L310) – The user has dismissed the notice, but what it said is still so.

<b>A local graph needs no look, and neither does one that the first-sync check has stopped with `graph-already-exists`, since it has sent nothing.</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)

<b>If the check hasn't ended, the look first waits for it, since the bucket may be this device's own and hold edits of others.</b>

- app: [unfinished first sync](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L475) – Another device has joined meanwhile and written something. The look waits for the check, and brings it.

<b>If the check can't end, for example because the bucket was mistyped, the look isn't complete, and the user can go on as above.</b>

- app: [first sync that cannot end](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L496) – The bucket was mistyped, so the check can't end, and the user goes on.
- Not checked: Continuing after the failed check is unchecked.

<b>The message also names the graph's other devices, and says that what they write to the old bucket later doesn't come along</b>.

- app: [brings everything](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L75)
- Not checked: Only the other device's label is asserted.

If no engine can look there, <b>the command says so at once instead of waiting</b>.

- app: [merges without a look](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1677)
- Not checked: How soon isn't measured.

<b>That is so if the device is retired there, or if the directory's entry is missing or names another place, as for a backup that is put back after a merge.</b>

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- app: [out of reach](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L176)
- Not checked: The missing-entry case is unchecked.

<a name="no-test-13"></a><b>The command also says what may stay behind: what other devices have sent to the old graph since.</b>

- **Nothing checks this.**
- Not checked: No test reads this line.

The command also says what may stay behind: <b>what other devices have sent to the old graph since. The user can go on.</b>

- app: [merges without a look](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1677)

## [Backups](../../docs/storage-sync-next/rebuilding-and-recovery.md#backups)

<b>It is a database with its whole log, and holds every file that the device had.</b>

- ge: [copies a graph while another program goes on writing it](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L108)
- ge: [takes no lock, changes nothing, and leaves other files out](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L189)
- Not checked: The tests check the copied data and files, not exact log equality.

<b>`ge backup <graph> <new directory>` copies a graph while other programs use it, syncing included, so nothing has to be paused or closed.</b>

- ge: [copies a graph while another program goes on writing it](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L108)
- ge: [takes no lock, changes nothing, and leaves other files out](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L189)

<b>It works on local and synced graphs, and doesn't need the sync service</b>.

- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)

<b>It copies the database with SQLite's online backup in one step, which gives the state at one moment.</b>

- ge: [copies a graph while another program goes on writing it](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L108)
- Not checked: The observable consistent copy is checked, not the number of SQLite steps.

<b>After that, it copies every file in `blobs/` that has a hash as its name.</b>

- ge: [takes no lock, changes nothing, and leaves other files out](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L189)
- ge: [copies a graph while another program goes on writing it](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L108)
- Not checked: The tests check files and exclusions without observing the copy order.

<b>If the graph's directory was moved or replaced while it was copied, or if its `blobs/` directory is gone, the command fails and leaves nothing at the target.</b>

- ge: [makes no backup of a graph that was moved or replaced meanwhile](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L527)

<b>A backup that lacks a file counts as failed, with exit status 1, whatever the reason: the file never came to this device, has disappeared or can't be read, or nobody knows yet whether the bucket has it.</b>

- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)
- ge: [leaves out damaged and unreadable files, and copies the rest](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L230)

<b>The status is 0 only if the backup has every file that its log names.</b>

- ge: [fails until it has every file that the log names, and names 20 that it lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L394)

<b>An incomplete backup is kept all the same, and the command says that it was made.</b>

- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)
- ge: [leaves out damaged and unreadable files, and copies the rest](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L230)

<b>Files that only replaced versions have count like the others.</b>

- ge: [fails until it has every file that the log names, and names 20 that it lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L394)

<b>A change that waits for an update of `ge` makes the backup count as failed too, since `ge` can't tell which files it names.</b>

- ge: [fails if there may be files that it can't know of, also if all that it knows are here](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L416)

<b>So does one that a newer program has applied, or kept as invalid, before the user went back to this `ge`.</b>

- ge: [fails if there may be files that it can't know of, also if all that it knows are here](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L416)

<b>It says how many such changes there are (`upgrade-needed`).</b>

- ge: [fails if there may be files that it can't know of, also if all that it knows are here](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L416)

<b>One that this `ge` can read doesn't count, even if the sync service still has to apply it.</b>

- ge: [fails if there may be files that it can't know of, also if all that it knows are here](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L416)

<b>Which files a change names depends only on its bytes, and not on its state in the database</b>, which another program may have got wrong.

- ge: [takes the files of a change from its bytes, whatever its state](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L446)

<b>The files of a valid change count even if it was kept as invalid by mistake, since the next rebuild applies it.</b>

- ge: [takes the files of a change from its bytes, whatever its state](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L446)

<b>An invalid change names no files, whatever it says before its fault.</b>

- ge: [takes the files of a change from its bytes, whatever its state](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L446)

<b>A change whose bytes don't give its id counts as one that can't be read, also if it was kept as invalid, since its state may be what is damaged.</b>

- ge: [reports changes of the log that can't be read, and keeps the copy](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L571)

<b>So does a join that isn't finished, even if every file that the log names is here</b>: changes are still to come, and nobody here knows their files.

- ge: [fails if there may be files that it can't know of, also if all that it knows are here](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L416)

<b>A rebuild doesn't, since the log is whole while it runs.</b>

- ge: [fails if there may be files that it can't know of, also if all that it knows are here](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L416)

Its target follows the import's rules (see Importing node files): <b>the graph is built in a hidden directory beside the target and moved there once it is complete and flushed</b>.

- ge: [leaves nothing when it is interrupted, and names what a killed one left](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L658)
- other check: [import and backup](../../formalization/flushes/check.py#L175)

So <b>an interrupted backup leaves nothing at the target</b>, and an existing target is refused (`target-exists`).

- ge: [leaves nothing when it is interrupted, and names what a killed one left](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L658)

… <b>an existing target is refused</b> …

- ge: [refuses what is no SQLite graph, and places that can't be used](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L623)

<b>how many files the log names that this device doesn't have, so that they aren't in the backup either, and how many of them belong only to replaced versions</b>.

- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)

<b>It names 20 of them, those of current data first and with a node, and counts the others, so that the log of a script stays readable.</b>

- ge: [fails until it has every file that the log names, and names 20 that it lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L394)

<b>It names `ge sync all-files <dir> on`, which keeps all of them on this device.</b>

- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)

<b>If that is on already, it says instead how many were here and have disappeared (see Blobs: Wants and pins), which the same command has downloaded again, and of the others that they haven't arrived yet, and that `ge sync status` shows whether the bucket lacks them;</b>

- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)

<b>each file that couldn't be read.</b>

- ge: [leaves out damaged and unreadable files, and copies the rest](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L230)

<b>It is left out, the rest is copied, and the exit status is 1.</b> That includes each file that isn't here and can't come from anywhere else: in …

- ge: [leaves out damaged and unreadable files, and copies the rest](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L230)

<b>That includes each file that isn't here and can't come from anywhere else: in a local graph every one that the log names, those of replaced versions too, and in a synced graph those of the changes that this device hasn't sent;</b> but not while a repair still compares the changes with the bucket, since a …

- ge: [leaves out damaged and unreadable files, and copies the rest](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L230)
- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)
- Not checked: A missing superseded local file is unchecked.

<b>in the same way, with exit status 1, each file that isn't here and that `sync_state.missing_files` names, since the bucket lacked it too when this device last looked.</b>

- ge: [takes a file that the bucket is known to lack for lost](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L468)

<b>The command checks the finished copy with `PRAGMA integrity_check`.</b>

- ge: [keeps a copy of a damaged database, and says so](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L556)
- Not checked: The check detects corruption but does not assert the pragma used.

<b>On damage it keeps the copy, since a damaged one is better than none, names the damage, says that older backups must be kept, that the graph itself is probably damaged too, and exits with 1;</b>

- ge: [keeps a copy of a damaged database, and says so](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L556)
- Not checked: The advice about older backups and likely source damage is unchecked.

<b>if the graph is being joined or rebuilt, that the copy is incomplete until it goes on syncing, or until `ge sync rebuild` has run on it;</b>

- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)

<b>that the graph's key isn't in the backup, if the graph is synced;</b>

- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)

<b>for a synced graph, that putting the backup back undoes nothing that was synced since, and how to open the backup where it is to take something out of it.</b>

- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)

<b>On a full or read-only disk, SQLite can't make the files that it needs beside the database, so the backup is refused unless another program has the graph open.</b>

- ge: [says what it needs if SQLite can't make its files](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L613)
- Not checked: Only a read-only graph without a second connection is checked.

<b>The error says that the graph's directory has to be writable and needs some free space.</b>

- ge: [says what it needs if SQLite can't make its files](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L613)

The iPhone's own backup, in iCloud or on a computer, <b>has the database of a graph, and no file that the bucket has</b>: that would fill it with a second copy of them all.

- app: [upload](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L114) – It is in the backup until the bucket has it, and left out before the change that names it counts as sent.
- app: [download](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L178) – Also while it arrives.
- app: [file that is there already](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L140) – Two changes name one file, which another device has sent already.
- Not checked: The tests read the mark of each file. What the system leaves out of a real backup is unchecked.

<b>A file that may be only on the iPhone stays in the backup.</b>

- app: [upload](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L114)
- app: [upload is stopped](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L131)
- app: [added again](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L449) – The user adds the same content again. Until the bucket is asked, nobody knows whether it still has the file.

<b>It is left out once its upload was answered, a request or a listing has found it in the bucket, or it came from there, and never because a change says that it should be there.</b>

- app: [upload](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L114)
- app: [file that is there already](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L140)
- app: [download](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L178)
- app: [kept download](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L213) – Also what has arrived of a large one and stays for the next download. One that an older version left has no mark, and gets it when it goes on.
- app: [graph from before](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L537) – Files from before this version stay in the backup until the next repair, which lists the bucket's files anyway. Each start would cost too much.

Before the graph relies on a place that may lack a file, the file is in the backup again: <b>all files before the commit that takes the graph to another bucket, and a single one when the bucket turns out to lack it, or when the user adds its content again</b>.

- app: [leaves the bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L393) – Whatever stops the step to another bucket, no file is left out there before that has it.
- app: [leaving fails](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L404) – The files are back in the backup when the step is done, and also if its transaction fails.
- app: [repair finds a lost file](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L420) – The repair finds out which files the bucket has lost.
- app: [download finds a lost file](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L480) – The file here is of no use for a program, but may be all that is left.
- app: [added again](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L449)

<b>So a crash can leave a file in the backup that could be left out, but never the other way round.</b>

- app: [upload is stopped](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L131)
- app: [download is stopped](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L202)
- app: [leaves the bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L393)
- app: [leaving fails](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L404)
- Not checked: A loss of power that takes back only the change of a mark is unchecked.

<b>The files of a local graph all stay in it.</b>

- app: [local graph](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L517)

<b>A retired device takes all files into the backup again before its database says that it is retired</b>, since it no longer looks at the bucket, which the user may then delete.

- app: [retires](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L261) – A retired device doesn't look at the bucket any more, which the user may delete. After each commit, as a stop there would leave the directory, no file is left out if the database says that the device is retired.

<b>What is under way at that moment follows right after.</b>

- app: [retired meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L295) – Another device retires this one while it sends a file or fetches one. The request ends after the database says so, and before the engine stops what is under way.
- app: [retired during a look](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L341) – A person's look begins with a file although it isn't due, and with the next one if the bucket has that. Once the device is retired, none follows, whichever finds that first.

<b>After a rejoin, a repair that the user starts leaves them out again.</b>

- app: [rejoins](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L378) – After it has rejoined, the next repair leaves out what the bucket has.

Before they delete a bucket with which the iPhone still syncs a graph, <b>the user moves the graph to another bucket, or retires the iPhone and lets it sync once more, until the iPhone itself shows that it is retired.</b>

- app: [leaves the bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L393)
- app: [retires](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L261)
- app: [retired meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L295)
- app: [retired during a look](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L341)

<b>A file that the bucket has can stay in the backup until a repair finds it in its listing.</b>

- app: [graph from before](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L537)

<b>So for a graph that was added before the app knew of this, every file that it had then stays in the backup until the user starts a repair.</b>

- app: [graph from before](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L537)

<b>A Mac leaves nothing out, in the Mac app neither</b>, since the same mark would take the files out of Time Machine, whose copies are to have every file.

- app: [mac](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L525)
- Not checked: The Mac app is unchecked: the tests run as a plain program.

<b>Each comes from the bucket when it is opened, or all of them if the device keeps every file.</b>

- app: [restored copy](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L592) – Nothing calls the files lost or takes them for deleted, each comes when it is opened, and the one that the bucket lacked was in the backup and is sent.
- app: [restored copy that keeps all files](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L620) – A device that keeps all files fetches them again by itself.
- Not checked: The restored copies are made by the tests, not by the system.

<b>If they are of different moments, the graph is whole, as of the moment of the WAL, unless a checkpoint ran between the two copies.</b>

- app: [database and WAL of different moments](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L636) – Without a checkpoint between the two copies, the graph is as it was at the moment of the WAL. A file that was sent between them is left out, and the older one doesn't know that the bucket has it. It comes from there all the same.

<b>A file that was sent between them comes from the bucket too, although the restored database doesn't know that it is there.</b>

- app: [database and WAL of different moments](../../Nodal/GraphKit/Tests/GraphSyncTests/IPhoneBackupTests.swift#L636)

<b>A backup that is opened in another place syncs like the original, and both can go on at once</b> (see Copies and device identity).

- app: [backup is put back](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L996) – A backup by `ge` is put in the place of the graph, and added again as `ge` says. The graph in its old place has an edit that wasn't sent.

<b>For a graph that is synced already, as a backup of a synced graph is, that only writes the configuration entry, and isn't refused.</b>

- app: [backup is put back](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L996)
- Not checked: The test checks the retained id, not all database fields.

<b>At a path without an entry, `ge sync add` syncs it with that graph, without a warning, and its edits reach no device that has merged.</b>

- app: [adds with the recorded bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L204)
- Not checked: No merge happened before.

<b>The user closes the programs that use the graph, moves the old directory away as a whole, moves or copies the backup there, and runs `ge sync add`</b> if the graph syncs, also if the directory is configured already.

- ge: [prints commands that put a backup back twice](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L499)
- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)
- Not checked: The tests check printed commands, not the instruction to close every program.

<b>Nothing may be copied into the old directory: its WAL would stay, and SQLite would apply it to the other database and damage it.</b>

- ge: [prints commands that put a backup back twice](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L499)

<b>Nor may the old directory be moved to a path where something is already, such as the old directory of an earlier restore.</b>

- ge: [prints commands that put a backup back twice](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L499)

<b>They sync only after `ge sync add` has been run on the old directory too, in its new place, and it can go once `ge sync status` shows that nothing in it waits.</b>

- app: [backup is put back](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L996)
- Not checked: The status before removing the old directory is unchecked. That they don't sync before the `add` is unchecked.

<b>`ge backup` says all of this at the end, with the commands as the user can run them.</b>

- ge: [prints commands that put a backup back twice](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L499)
- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)
- Not checked: The tests check executable moves and add commands but not all the advice.

<b>For the old directory it names a path that doesn't exist yet and isn't the backup's, and each command that moves a directory refuses if something is at its target by then</b>, since `mv` would put one graph inside the other.

- ge: [prints commands that put a backup back twice](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L499)

<b>Its `ge sync add` commands name no bucket, so that the old directory goes on with its own, also if the graph has moved or was merged since the backup was made.</b>

- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)

<a name="no-test-14"></a><b>The backup doesn't sync until the user has followed the message</b> (see The place of a graph).

- app: **no test**
- model: [nothing goes wrong](../../formalization/test_places.py#L517)
- Not checked: The model checks unwanted syncing after replacement, not the restore instructions.

<b>For a backup of a graph that wasn't synced then, it also says that if the graph has been synced since, `ge sync add` refuses the backup and names the merge that brings it in.</b>

- ge: [says what a backup lacks](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L281)

<b>`ge sync join --merge` brings its edits to the graph that it was merged into.</b>

- app: [backup from before](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L146) – The source is restored from a backup, in its old place, whose entry names the target. An edit that is only in the backup would never reach the graph that its device has joined.

<b>The old directory, moved away as above, knows the new bucket and is added without a bucket too, so that its unsent edits reach the devices there.</b>

- app: [backup is put back](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L996)
- Not checked: For a graph that stayed in its bucket, not after a move.

<b>Repairing the bucket with one. `ge sync repair` on the backup uploads what the bucket lacks and the backup holds, files included.</b>

- app: [backup repairs the bucket](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1034)

<b>It also works if no device is left, as long as the graph's key is.</b>

- app: [backup repairs the bucket](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1034)

<b>A backup only reads and adds, so running it can't undo a newer edit.</b>

- app: [any loss](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L1297) – Edits, cycles, failures, stops, copies, restored disks and repairs, while the bucket is emptied, goes back or loses any of its objects. One repair on each device then brings back all that some device has.

## [Rebuilding](../../docs/storage-sync-next/rebuilding-and-recovery.md#rebuilding)

<b>A rebuild computes the tables again from the device's own log, after a bug has damaged them.</b>

- app: [interrupted rebuild](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2505) – An interrupted rebuild goes on, and nothing else is written before.
- app: [receive run, in formalization/stores/compare.py](../../formalization/stores/compare.py#L415)

<b>It needs no network and no key, and works on local graphs too.</b>

- app: [rebuilds a local graph](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1287)

<b>The user starts it with `ge sync rebuild <dir>` or from the Recovery section of the app.</b>

- app: [rebuilds a local graph](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1287)
- Not checked: The app action is unchecked.

Run SQLite's check of the whole database file, and <b>read every change that has arrived, whatever its state.</b>

- app: [rebuilding refuses a damaged log](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2424)
- app: [interrupted rebuild needs an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2407) – An older program doesn't finish the rebuild of a newer one.

<b>Refuse with `upgrade-needed` if this program can't read one that was applied or is to be applied, for example after a newer program applied it and the user went back to an older one.</b>

- app: [rebuilding refuses a damaged log](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2424)

<b>Refuse with `damaged-change` if the bytes of any change can't be read or don't give its id.</b>

- app: [rebuilding refuses a damaged log](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2424)
- app: [damaged one stays invalid](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L147) – Nothing says whether it was invalid when it came, since its state may be damaged too. So the rebuild refuses.
- app: [corrupt page](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L186) – SQLite can't read the bytes of the change, in its row or in its parts.
- app: [damaged change that waits](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L419) – One whose bytes don't give its id may have been applied.
- model: [as if it had never been wrong](../../formalization/test_rebuild.py#L175)
- model: [each rule is needed](../../formalization/test_rebuild.py#L180)

<b>That holds for changes that wait for an update (state 2) or are invalid (state 4) too</b>, since their state may be what is damaged.

- app: [damaged change that waits](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L419)
- app: [damaged one stays invalid](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L147)
- model: [as if it had never been wrong](../../formalization/test_rebuild.py#L175)
- model: [each rule is needed](../../formalization/test_rebuild.py#L180)

<b>One that is whole and waits, or is invalid as it came, doesn't stop the rebuild.</b>

- app: [invalid ones need no space](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L270) – One that isn't valid is never applied, however large it is.
- app: [invalid as it came](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L159) – Whatever came as invalid is no damage: a change that is stored as it came, or one that nothing can name, of which only a notice is kept.
- app: [begins again](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L198) – A change is never applied twice, so what is there of it already is damage, which emptying the tables again cures.
- model: [as if it had never been wrong](../../formalization/test_rebuild.py#L175)
- model: [each rule is needed](../../formalization/test_rebuild.py#L180)

<b>Refuse with `schema-damaged` if a table or an index of the graph is missing or isn't as every graph has it, or if another program has made an index or a trigger in one of its tables.</b>

- app: [refuses before it empties](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L120)
- app: [refuses to go on](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L147)
- app: [other errors stop it](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L175) – Any other error can concern every change, so nothing is emptied.

<b>Refuse with `log-incomplete` if the log has lost changes that can't come back from the bucket (see below).</b>

- app: [refusal](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L130) – Only the tables still name the change, so a rebuild refuses. An edit made then gets a number of its own, so nothing takes it for sent, and what the refusal says keeps it.
- app: [unreachable](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift#L213) – Without the bucket, a rebuild would only take away what the graph still shows.
- app: [not in the bucket](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift#L197) – The bucket can be reached, but no segment that was read names the change: it wasn't sent yet. The next change names each, and the settings name the last. The tables show nothing of any.

<b>Refuse with `not-enough-space` if the disk has too little space for the largest change that is to be applied.</b>

- app: [space for an invalid change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L244) – The rebuild refuses before it empties anything, and not when the change's turn comes.
- model: [as if it had never been wrong](../../formalization/test_rebuild.py#L175)
- model: [each rule is needed](../../formalization/test_rebuild.py#L180)

<b>One in state 2 or 4 counts for that only if it is found valid here, since step 2 will then apply it.</b>

- app: [space for an invalid change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L244)
- model: [as if it had never been wrong](../../formalization/test_rebuild.py#L175)
- model: [each rule is needed](../../formalization/test_rebuild.py#L180)

<b>After a refusal the graph stays usable as it is.</b>

- app: [rebuilding refuses a damaged log](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2424)
- app: [space for an invalid change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L244)
- app: [other errors stop it](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L175)
- app: [refuses before it empties](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L120)
- app: [can be edited after a refusal](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L139) – The trigger refuses only what the rebuild writes, and the index nothing, so the graph can still be written before they are gone.

<b>The refusal says how the edits that only this device has can be kept.</b>

- app: [says how the edits are kept](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L352) – The edits that only this device has are never given up without a word, and a way that can't work now isn't named.
- app: [lost row](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L430) – The newest change is gone from the table, and only the index of the ids has it.

In one transaction, <b>announce a long write</b>, check in the same way what was written since, and empty `edge`, `node`, …

- app: [announces it first](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L517) – Before the first thing that can take long under the lock, so that edits don't give up.

… <b>check in the same way what was written since</b> …

- app: [rebuilding checks what came meanwhile](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2460) – The check of a long log doesn't hold up writers, so a newer program can add a change right after it. Emptied without another look, the tables would lose the change's facts.

… <b>empty `edge`, `node`, `node_time`, `tombstone` and `data`</b>.

- app: [receive run, in formalization/stores/compare.py](../../formalization/stores/compare.py#L415)

<b>If it still finds something, refuse with `database-damaged`, and nothing of this is saved.</b>

- app: [damaged pages](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L534) – Damaged pages that applying would meet only after the tables are empty: those that are free, and an index that no longer finds a change.
- app: [random damage](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L262) – Random damage in the pages of the tables that a rebuild empties, and of their indexes: at each run other bytes, or a way to any other page of the database, the log's included. The rebuild makes the right tables, or it refuses and leaves the file as it is.

<b>So the only damage that a rebuild cures is in these five tables and their indexes.</b>

- app: [wrong index](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L214) – An index of the tables that has as many rows as its table, but another one, is cured by emptying them, also when a rebuild goes on whose next change removes that row. SQLite refuses the removal then.
- app: [impossible value](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L241) – SQLite takes these rows for damage, which emptying the tables cures.
- app: [random damage](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L262)

<b>An index of the log that disagrees with its table isn't made again, since nothing says which of the two is right.</b>

- app: [wrong index of the log](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L382) – An index of the log and its table disagree, and nothing says which of the two is right.
- app: [applied change that seems to wait](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L398) – Damage gives an applied change the state of one that waits for an update.

Then <b>set `maintenance = 'rebuilding'`</b>, and set the state of every change in state 3 to

- app: [lack of space](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1254)

Then set `maintenance = 'rebuilding'`, and <b>set the state of every change in state 3 to 1</b>. Judge every invalid change (state 4) anew, since an older program's check may …

- app: [lack of space](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1254)

<b>Judge every invalid change (state 4) anew, since an older program's check may have been wrong, and every one that waits for an update (state 2)</b>, since this program may know it by now and nothing else looks at it again in a local graph.

- app: [removed stays removed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L39) – The removal left no tombstone, so it has to be applied after the change is judged, whichever of the two has the smaller number.
- app: [rebuild applies an edit held back by mistake](../../Nodal/GraphKit/Tests/GraphSyncTests/UnreadableChangesTests.swift#L150) – The device has lost the facts of its own edit too, until a rebuild brings them back. The others still have to get it.
- app: [file of a change that waited](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L249) – A rebuild applies a change that waited for an update as an update of the program does. So its file is fetched as well.
- model: [as if it had never been wrong](../../formalization/test_rebuild.py#L175)
- model: [each rule is needed](../../formalization/test_rebuild.py#L180)

<b>One that is valid gets state 1, and step 3 applies it as if it had just arrived.</b>

- app: [removed stays removed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L39)
- app: [clock follows](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L325) – An invalid change doesn't move the clock. Once it is applied, the next edit has to come after it.
- app: [rebuild applies an edit held back by mistake](../../Nodal/GraphKit/Tests/GraphSyncTests/UnreadableChangesTests.swift#L150)
- model: [as if it had never been wrong](../../formalization/test_rebuild.py#L175)
- model: [each rule is needed](../../formalization/test_rebuild.py#L180)

<b>One that this program doesn't fully know gets or keeps state 2.</b> One that is still invalid keeps state

- app: [notices](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L224) – The notice of a change goes once it isn't invalid any more, and one that waits gets the notice that it would have got when it came.
- model: [as if it had never been wrong](../../formalization/test_rebuild.py#L175)
- model: [each rule is needed](../../formalization/test_rebuild.py#L180)

<b>One that is still invalid keeps state 4.</b> The `invalid change` notice about one goes when it gets state 1 or

- app: [invalid as it came](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L159)
- app: [notices](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L224)
- model: [as if it had never been wrong](../../formalization/test_rebuild.py#L175)

<b>The `invalid change` notice about one goes when it gets state 1 or 2.</b> All are judged before step 3 applies the first change, and not again when an …

- app: [notices](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L224)

<b>All are judged before step 3 applies the first change, and not again when an interrupted rebuild goes on.</b>

- app: [removed stays removed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L39)
- app: [interrupted after judging](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L58) – Whoever goes on doesn't judge, so all of it is saved with the emptied tables.
- app: [going on judges nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L80) – A program that knows better goes on with the rebuild of one that didn't. The removal is applied already, so what it removed would come back if the change were judged now.
- model: [each rule is needed](../../formalization/test_rebuild.py#L180)

<b>Apply the changes in state 1 by the ordinary rules, in the order of their local numbers.</b>

- app: [interrupted rebuild](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2505)
- app: [receive run, in formalization/stores/compare.py](../../formalization/stores/compare.py#L415)
- Not checked: The order of application is unchecked.

<a name="no-test-15"></a><b>A large change gets a transaction of its own.</b>

- **Nothing checks this.**
- Not checked: The tests of rebuilding count no transactions.

<b>Others share transactions of about a second.</b>

- app: [many small segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1793)
- Not checked: The test has the limits by size and number. None goes by time.

<b>After an interruption, this goes on where it stopped.</b>

- app: [interrupted rebuild](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2505)
- Not checked: The test checks the final state but does not count replayed changes.

<b>Whichever program goes on makes the check of step 1 first, reading only the changes in state 1.</b> If SQLite's check finds something, or if the tables have something of a change …

- app: [interrupted rebuild needs an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2407)
- app: [going on needs space only for the rest](../../Nodal/GraphKit/Tests/GraphLogStoreTests/JudgingAnewTests.swift#L288) – Whoever goes on applies neither what is applied nor what isn't judged any more.
- app: [refuses to go on](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L147)

<b>If SQLite's check finds something, or if the tables have something of a change that is still to be applied, it begins again instead, with every change.</b>

- app: [begins again](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L198)
- app: [wrong index](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L214)
- app: [impossible value](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildRefusalTests.swift#L241)

<b>So it does if the log has lost a change since the tables were emptied.</b>

- app: [after any transaction](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift#L125) – Whichever row is lost after whichever transaction, the graph becomes what the others give.
- app: [lose and rebuild, in formalization/engine/swift/LostChanges.swift](../../formalization/engine/swift/LostChanges.swift#L11)

<b>If the check refuses, for example with `upgrade-needed`, `maintenance` stays set.</b>

- app: [interrupted rebuild needs an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2407)

<b>The graph can then be read, though incomplete, but not written until a rebuild succeeds, such as that of the newer program.</b>

- ge: [reads a graph that the sync service maintains, saying it may be incomplete](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1375)
- app: [interrupted rebuild](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2505)
- Not checked: The tests exercise general rebuilding, not a downgrade while reading.

<b>Clear `maintenance` when no change is left that can apply now.</b>

- app: [interrupted rebuild](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2505)

While `maintenance` is set, <b>clients refuse to write</b> ("the graph is being rebuilt; try again shortly"), and can't want blobs.

- ge: [reads a graph that the sync service maintains, saying it may be incomplete](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1375)
- app: [refuses newer schema and maintenance](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L401)

… <b>can't want blobs</b>.

- ge: **no test**
- app: [expect no writes, in Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L36)
- Not checked: Only while a device joins.

<b>Readers go on and say that the graph is incomplete.</b>

- ge: [reads a graph that the sync service maintains, saying it may be incomplete](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1375)
- app: **no test**

<b>`ge` doesn't create missing system nodes.</b>

- ge: [reads a graph that the sync service maintains, saying it may be incomplete](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1375)

<b>While another program migrates the database (`maintenance = 'migrating'`), the engine waits for the change notification, and no request is taken: neither a move or a merge, nor retiring, rejoining or dismissing notices.</b>

- app: [waits for others](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1331)
- app: [database that migrates](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L500) – A program migrates the database, or was interrupted at that. Nobody else may change it, so the request stays, and the graph goes once that is done.
- Not checked: The wait and a move or a merge are checked, not waking on the notification nor the other requests.

<b>So it goes on only if a segment that this device has read names each of them that something else still names, and if an engine can read the bucket for this graph.</b>

- app: [comes back](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L48)
- app: [refusal](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L130)
- app: [unreachable](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift#L213)

<b>That is so in a local graph, on a retired device, and while the graph is paused or waits for a move or a merge.</b>

- app: [unreachable](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift#L213)
- app: [paused](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L251) – A paused graph stays as it is, and what the refusal names is enough.
- Not checked: No test has a graph that waits for a move or a merge.

<b>A rebuild that was interrupted has emptied them already, so it doesn't refuse for this.</b>

- app: [while it is interrupted](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L290) – The engine goes on with a rebuild that nobody asked it for, so a notice tells the user, also if the program was killed after any of its transactions.
- app: [after any transaction](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift#L125)

If it goes on, <b>the transaction of step 2 makes sure that nothing names the number of a lost change any more</b>.

- app: [check number, in formalization/engine/swift/LostChanges.swift](../../formalization/engine/swift/LostChanges.swift#L51) – Whether something says of a new edit that a segment has it, which is so for a lost change.
- app: [of the previous](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift#L78) – The change after it names it again.
- app: [of its own](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift#L88)

<b>The changes then arrive under new numbers.</b>

- app: [comes back](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L48)
- app: [wrong after rebuild, in formalization/engine/swift/LostChanges.swift](../../formalization/engine/swift/LostChanges.swift#L254) – What is wrong at the end with a device whose last rebuild has ended

<b>Until that listing is done, the graph doesn't count as synced, and this device isn't retired unless forced.</b>

- app: [comes back](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L48)

<b>The transaction also adds a `changes lost` notice, which stays until the user dismisses it.</b>

- app: [while it is interrupted](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L290)
- app: [of its own](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift#L88)
- app: [end rebuild, in formalization/engine/swift/LostChanges.swift](../../formalization/engine/swift/LostChanges.swift#L94)

<b>Then the graph lacks what the change did until another device repairs the bucket.</b>

- app: [is not in the bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L112) – The bucket has lost it, and nobody has sent it again yet.

<b>`ge fsck` finds it, and a rebuild cures it, unless the tables also show something else that the lost change did.</b>

- ge: [finds what the log has lost:, in cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L507) – fsck and a rebuild go by the same
- app: [arrives again](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L75) – The bucket has lost it too, and the other device sends it again. Until a rebuild, what the change did is back although its removal was applied: to see that when a change arrives would cost each of them something.
- Not checked: The test of fsck has a lost change, but none that arrived again.

Instead, <b>`ge sync rebuild <dir> --into <new dir>` makes a new graph of every change and file that can still be read</b>.

- app: [reads what is there](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L356)
- app: [takes all that is there](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L67)
- app: [no space for a large change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L254) – The disk fills up meanwhile. A change that can't be applied then isn't left out silently.
- app: [into a new directory](../../Nodal/GraphKit/Tests/SyncServiceTests/DamagedGraphWaysTests.swift#L210)

<b>It never writes to the old database and its files, since they may be the last trace of what is lost.</b>

- app: [takes all that is there](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L67)
- app: [reads what is there](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L356)

The program never drops a change silently: it goes by the highest number that a change ever had, and <b>each number up to it that no rebuild gave up either brings out a change or is reported as lost</b>.

- app: [reads what is there](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L356)
- app: [rows that are gone](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L725)
- app: [damaged number in the index](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L592)
- app: [numbers that were given up](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L782) – What a rebuild gave up isn't lost once more.

<b>The exit code says so too.</b>

- app: [damaged local graph](../../Nodal/GraphKit/Tests/SyncServiceTests/RebuildIntoCommandTests.swift#L68)
- app: [into a new directory](../../Nodal/GraphKit/Tests/SyncServiceTests/DamagedGraphWaysTests.swift#L210)

<b>If that number can't be read, the program says that more may be lost.</b>

- app: [no highest number](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L750)

<b>So it does if that number is lower than one that is there.</b>

- app: [no highest number](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L750)

<b>Of each lost change it says how many nodes, edges and versions of data the old tables still have of it, or that nothing says how much it did</b>: one change can be a whole import, so their number alone would say too little.

- app: [what lost changes added](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L908) – Of a lost change, only the tables can still say how much it did, as far as they can be read.
- app: [damaged local graph](../../Nodal/GraphKit/Tests/SyncServiceTests/RebuildIntoCommandTests.swift#L68)

<b>What another table names says nothing of the log, since it can itself be the damage.</b>

- app: [numbers of other tables](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L657)

<b>If it names a change that isn't there, the program again says only that more may be lost, so a loss that makes a rebuild in place refuse never goes without a word.</b>

- app: [numbers of other tables](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L657)
- app: [says a loss where a rebuild refuses](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L675) – What makes a rebuild refuse for a loss never goes without a word here.

<b>The new graph is a new device and marks every change as not sent</b>, since the old database may be wrong about what the bucket has.

- app: [reads what is there](../../Nodal/GraphKit/Tests/GraphLogStoreTests/DamagedLogTests.swift#L356)
- app: [takes all that is there](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L67)

<b>If the graph was synced, a merge then brings both together.</b>

- app: [damaged synced graph](../../Nodal/GraphKit/Tests/SyncServiceTests/RebuildIntoCommandTests.swift#L110) – The bucket gives back what it has, it gets what only this device had, and the other devices end with the same graph.
- app: [into a new directory](../../Nodal/GraphKit/Tests/SyncServiceTests/DamagedGraphWaysTests.swift#L210)

<b>In a synced graph whose database the engine can still use, a repair run on the directory is shorter: it sends what only this device has, as far as it can be read.</b>

- app: [damaged graph brings its edits](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairFaultsTests.swift#L97) – The user has moved the directory away and has joined again. What only the damaged graph has would be lost if one change that can't be read held up the others.
- app: [repairing](../../Nodal/GraphKit/Tests/SyncServiceTests/DamagedGraphWaysTests.swift#L238) – Where fsck and the refusal name it. fsck also names what has to come first (cli/src/DAL/Log/Check.hs).

<b>Before it reads the log, `--into` refuses a target where something is, even an empty directory, or that lies inside the graph.</b>

- app: [refuses a target](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L201) – What stands at the target or in its way, and the code that is said.

It builds the new graph in a hidden directory beside the target, and moves it to its place at the end, so <b>a run that fails or is interrupted leaves no graph that looks complete, and can be run again</b>.

- app: [leaves nothing behind](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L268) – An error or the user stops it between two transactions.
- app: [cancelled after the log](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L287) – Files can take longer than the log. Without any, it is still in time before the graph gets its place.
- app: [something comes to the target meanwhile](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L384)
- Not checked: The tests cancel the task. That a signal does so is tried with other commands.

<b>The next one with the same target names it (`unfinished-rebuild`) and doesn't delete it</b>, since another run may be building there.

- app: [killed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/RebuildIntoTests.swift#L313) – A kill in the middle leaves no graph at the target, and doesn't keep another try from making it.

<b>On a local graph, `graph-syncd` runs the rebuild without leaving an engine behind, and an interrupted one is finished by running the command again.</b>

- app: [rebuilds a local graph](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1287)
- app: [interrupted rebuild](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2505)
- Not checked: A second local command after interruption is unchecked.

<b>This needs the app's service to be installed, as every `ge sync` command does.</b>

- ge: [says where it looked](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L286)
- Not checked: Only the general sync launcher is checked.

## [Running a recovery](../../docs/storage-sync-next/rebuilding-and-recovery.md#running-a-recovery)

<b>The program that runs a recovery holds the graph's engine lock during its local step.</b>

- app: [rebuild gives up](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1298) – The service doesn't let go of the graph, so the entry is as it was.
- Not checked: No test looks at the lock during the whole step.

<b>That of a move or a merge is the one write of the configuration entry that requests it</b> (see The place of a graph).

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)
- Not checked: Older Swift tests expect the request in SQLite.

<b>The step compares the database with what the report counted, at the moment when it counted.</b>

- app: [change named during the look](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L250) – While the look downloads files, a change arrives that names one which its device holds back. Nobody else has that one.
- app: [changes after the look](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L509) – What comes after the look counts only if it lacks something.

<b>If anything has come up since then that would be left behind and that the report doesn't say, the step refuses, and the program looks again.</b>

- app: [unusable after the look](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L328) – Something that can't be used turns up while the user decides.
- app: [looks again](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L521) – An edit with a file that isn't here arrives between the question and the step.

<b>An edit made meanwhile comes along.</b>

- app: [others look](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L383) – A device of the target lists everything before and after every request of the source. The user edits both graphs. Nobody reports a loss, except a change that waits for its file, and every edit arrives.

<b>A repair without a move doesn't take the lock: it is a request to the engine.</b>

- app: [request](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L178)
- Not checked: The request succeeds from another connection but lock acquisition is unchecked.

<b>Check. No other maintenance may be in progress (`graph-in-maintenance`).</b>

- app: [sources](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L258)
- app: [refused moves](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L624)

For a merge or a move, <b>the entry may have no origin</b> (`move-pending`), and the target must be listable with the credentials stored for it.

- app: [move that no engine has begun](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L704)
- Not checked: With the older request in the database.

… <b>the target must be listable with the credentials stored for it</b>.

- app: [target that cannot be listed](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L669) – The engine couldn't list there. The user learns that before anything begins.
- app: [targets](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L222)

<b>Both refuse on a paused graph, or one that has a mark</b> (see step 2, `recovery-unfinished`), and say to resume it first, so that the …

- app: [sources](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L258)
- app: [refused moves](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L624)
- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L192) – Whatever refuses on a paused graph refuses here too, and names the way out.

<b>A rebuild runs on a paused graph too, since it needs no bucket, and leaves it paused</b>.

- app: [pause and rebuild, in Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1260)
- app: [paused during a rebuild](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L122)

<b>Let go of the graph. The program adds a mark of its own to `recoveries` in the graph's configuration entry, saves it, and posts the configuration notification.</b>

- app: [interrupted](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L285) – Interrupted while it waits, it gives up like after a timeout.
- app: [recoveries that stop](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L566) – Interrupted or killed at the look, at the question, and at the wait for the service.
- Not checked: The saved mark is checked, not notification ordering.

<b>It never changes `paused`.</b>

- app: [paused during a rebuild](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L122)
- model: [each rule is needed](../../formalization/test_recovery_marks.py#L436)

<b>A graph without an entry gets no mark</b>, since no engine runs for it.

- app: [without an entry](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L216) – No engine runs without an entry, so there is nothing to mark.

<b>The service, which on iOS runs inside the app, then flushes and stops that graph's engine, while other graphs go on syncing</b>.

- app: [service follows marks](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1403)
- Not checked: The test checks lock release and another graph starting, not flushing.

<b>Take the engine lock exclusively, waiting up to 60 seconds and showing "Waiting until no other program syncs or changes \<dir\>…".</b>

- app: [rebuild gives up](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1298)
- Not checked: The test substitutes a shorter deadline.

<b>After a timeout, it resumes the graph as in step 5 and fails with `sync-service-busy`.</b>

- app: [rebuild gives up](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1298)
- model: [each rule is needed](../../formalization/test_recovery_marks.py#L436)

<a name="no-test-16"></a><b>Look again, under the lock. For a merge or a move, the program now takes the file's lock too, and holds it until the entry is written,</b> so that no other program changes the entry in between.

- app: **no test**
- model: [each rule is needed](../../formalization/test_recovery_marks.py#L436)

<b>No other maintenance is in progress</b>.

- app: [unfinished meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L229) – Another move was asked for, or a rebuild was interrupted, while this one waited.
- model: [each rule is needed](../../formalization/test_recovery_marks.py#L436)

<b>For a merge or a move, the entry has no origin, and the entry and the database each still name the place that they named at the check.</b>

- app: [moved meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L257)
- model: [each rule is needed](../../formalization/test_recovery_marks.py#L436)
- Not checked: The Swift test changes the destination, not an origin.

<b>Otherwise it changes nothing, removes its mark and says why</b> (`configuration-changed` if a place is another one).

- app: [moved meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L257)

<b>If the step has to look at the old bucket again, it removes its mark too, so that the engine can look, and begins again at step 1.</b> If all is well, it runs the local step.

- app: [looks again](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L521)
- model: [each rule is needed](../../formalization/test_recovery_marks.py#L436)

<b>A pause that the user has made meanwhile doesn't stop it.</b>

- app: [paused meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L103) – The pause comes after the question, or while the recovery waits. The request is written, and is done once the user resumes the graph.

<b>The pause stays, and the engine does the rest after `ge sync resume`.</b>

- app: [paused meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L103)

<b>Resume. Remove the program's own mark, save, post the notification, and only then release the lock.</b>

- app: [marks of others](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L179) – Each recovery removes only its own mark.
- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98)
- Not checked: Notification ordering is unchecked.

<b>If the graph isn't paused and no other mark is left, the service starts its engine, which is already waiting for the lock.</b>

- app: [service follows marks](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1403)
- model: [only the accepted cases occur](../../formalization/test_recovery_marks.py#L423)

<b>If it stays stopped, the program says which of the two is the reason.</b>

- app: [interrupted recovery](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1367) – A recovery was interrupted. Everything that needs an engine refuses and names the way out, and a rebuild, which needs none, says why the graph still doesn't sync.
- app: [pause and rebuild, in Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1260)

<b>A merge changes the graph id when that engine starts, and the iOS app then reopens the graph's session.</b>

- app: [opens again once the graph is another](../../Nodal/NodalTests/SyncSettingsTests.swift#L588) – The merge is done after the action has ended, or while another program asked for it. The screen of the settings needn't be shown.

<b>If the mark can't be removed, the program says whether the step was done, that the graph still doesn't sync, and that `ge sync resume` starts it again (`still-paused`).</b>

- app: [interrupted rebuild](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1449) – Interrupted while it waits, a rebuild has changed nothing. If the mark can't be removed then, the user learns that rather than the interruption.
- app: [resume fails](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L746) – The mark can't be removed. The user has to learn that the graph doesn't sync, and whether it has moved.

<b>Wait for the outcome, with progress, by watching the database as a client waits for a blob.</b>

- app: [stopped during a repair](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1425) – What was asked of the engine goes on once the graph syncs again, and the command says what that takes.
- Not checked: The progress text is checked, not notification registration.

<b>If no engine holds the lock after the hand-over time, the program says that the work finishes when the sync service runs (`sync-service-not-running`), or, if the graph is paused, after `ge sync resume`.</b>

- app: [stopped during a repair](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1425)
- app: [merges a local graph](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L407)
- Not checked: The hand-over interval is unchecked.

<b>If another recovery has a mark, it says: once that has ended, or after `ge sync resume` if it was interrupted.</b>

- app: [stopped during a repair](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1425)
- Not checked: The test checks the reason, not the exact resume directions.

<b>It then stops waiting, with exit status 0.</b> Interrupting the program stops only its wait.

- app: [stopped during a repair](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1425)

<b>Interrupting the program stops only its wait.</b>

- app: [interruptions](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L386) – An interruption ends a wait, and leaves nothing stopped.

<b>Before the local step, an interruption gives up as a timeout does, and says that nothing was changed.</b>

- app: [interrupted rebuild](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1449)
- app: [recoveries that stop](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L566)

<b>If a recovery stops before it resumes the graph, its mark stays, and the graph doesn't sync.</b>

- app: [recoveries that stop](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L566)
- app: [service follows marks](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1403)

<b>`ge sync status` then says which recovery began when, and that `ge sync resume <dir>` starts syncing again if that one was interrupted.</b>

- app: [interrupted recovery](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1367)

<b>That command removes all marks and clears `paused`.</b>

- app: [interrupted recovery](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1367)

<b>The next start of the engine finishes the work if the local step was done.</b>

- app: [service ends during a move](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L541) – The service ends in the middle of the look, and later in the repair.
- Not checked: For a move, with the older request in the database.

<b>`resume` always posts the notification, also if the file stays the same.</b>

- app: [resume always tells](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L321) – An engine that the service hasn't started hears of it.

<b>If a recovery is still running, it loses only its mark</b>: it goes on once it has the lock, or gives up with nothing changed.

- app: [resume after the request](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L380) – The program was killed once the request was written, so its mark is still there. The graph needs no engine lock to go on, and then goes to its new place.
- app: [resumed meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L334) – `resume` can't tell an interrupted recovery from one that waits for the lock. That one loses only its mark: it goes on once it has the lock, or gives up with nothing changed.
- model: [only the accepted cases occur](../../formalization/test_recovery_marks.py#L423)
