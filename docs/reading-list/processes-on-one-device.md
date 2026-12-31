# Processes on one device

[The document](../../docs/storage-sync-next/processes-on-one-device.md) · [All documents](README.md)

<details><summary>17 of 93 rules have no test</summary>

- The database is the only channel between processes. There are no other message formats, sockets or XPC interfaces. [↓](#no-test-1)
- Notifications. The Darwin notification `io.github.lehmacdj.graph.changed` means only "the database changed, look again" and has no data. [↓](#no-test-2)
- It posts the same one when the disk becomes full or has room again, which the database can't always tell. [↓](#no-test-3)
- A client that waits registers for the notification and then checks the state once, so it can't miss a notification in between. [↓](#no-test-4)
- `sync.lock`, `long-write.lock` and `waiting-edit.lock` aren't channels either. [↓](#no-test-5)
- client only, never an engine. [↓](#no-test-6)
- client only; never reads credentials or graph keys. [↓](#no-test-7)
- The engine doesn't answer requests. [↓](#no-test-8)
- The service comes only with the app, and there is no standalone installation. [↓](#no-test-9)
- It has its own App ID, `io.github.lehmacdj.graph-syncd`, and its own provisioning profile. [↓](#no-test-10)
- It uses Hardened Runtime and no App Sandbox. [↓](#no-test-11)
- The iOS build doesn't include the agent. [↓](#no-test-12)
- The user picks a graph's directory in the Mac app once, and the app keeps a bookmark. [↓](#no-test-13)
- The service is a separate program and doesn't share that bookmark. [↓](#no-test-14)
- The service combines bursts of notifications. [↓](#no-test-15)
- Such an engine no longer counts as the entry's engine from before it lets go of the lock, so the notification that `ge sync resume` posts always starts a new one. [↓](#no-test-16)
- A segment of a large change is sent in one request, and sent again whole if the session ends first (see Object storage: Segments). [↓](#no-test-17)

</details>

<details><summary>Sections</summary>

- [The database is the channel](#the-database-is-the-channel)
- [One engine per database](#one-engine-per-database)
- [What the engine reconciles](#what-the-engine-reconciles)
- [The macOS service](#the-macos-service)
- [The iOS app](#the-ios-app)

</details>

<b>Every program on a device opens the same copy of a graph.</b>

- ge: **no test**
- app: [used with ge](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L911) – Two devices that are used with `ge` only. Nothing in the bucket is in the clear.
- Not checked: The Mac Catalyst app is absent from this run.

## [The database is the channel](../../docs/storage-sync-next/processes-on-one-device.md#the-database-is-the-channel)

<a name="no-test-1"></a><b>The database is the only channel between processes. There are no other message formats, sockets or XPC interfaces.</b>

- **Nothing checks this.**
- Not checked: It is about what the programs leave out.

<b>Edits are rows of `change` in both modes.</b>

- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L436)
- Not checked: The tests sample individual modes.

<b>Wants, and requests to retire, to rejoin or to repair, are database state too.</b>

- ge: [waits until the engine has stored the blob](../../cli/src/DAL/Log/Wants.hs#L210) – (needs change notifications)
- app: [renewal](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L536) – Renewing keeps a request, tells nobody, and brings none back.
- app: [request](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L178) – It names no bucket, so it can only be about the one where the graph is.

<b>Clients can read the engine's progress as state: `not_sent` marks, blob files, and errors on wants.</b>

- ge: [warns of what the sync service recorded, on a synced graph](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3072)
- ge: [fails with what the engine recorded, and asks again](../../cli/src/DAL/Log/Wants.hs#L223) – (needs change notifications)
- app: [retires with a change](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2438) – The change is written before the engine can send it.

<b>A client changes the state, commits it and posts the notification.</b>

- ge: [posts the notification also when it is interrupted as it commits](../../cli/src/DAL/Log/StoreSpec.hs#L714) – (any other program that changes a graph posts it too, so this tells nothing while one does) (needs change notifications)
- app: **no test**
- Not checked: The notification is observed after an interrupted commit without isolating its order.

<b>If it needs the result, it watches the database until the state it wants holds.</b>

- ge: [waits until the engine has stored the blob](../../cli/src/DAL/Log/Wants.hs#L210)
- app: [retires this device](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2167)

<a name="no-test-2"></a><b>Notifications. The Darwin notification `io.github.lehmacdj.graph.changed` means only "the database changed, look again" and has no data.</b>

- **Nothing checks this.**
- Not checked: The API has no place for data. No test compares the name in both programs.

<b>A process posts it after it commits something that another process may care about.</b>

- ge: [posts the notification also when it is interrupted as it commits](../../cli/src/DAL/Log/StoreSpec.hs#L714)
- app: **no test**
- Not checked: Only change writes interrupted at commit are checked here.

<b>An engine posts `io.github.lehmacdj.graph.engine-started` when it begins, so that a program which shows that syncing isn't running looks again.</b>

- app: [notices that the engine starts](../../Nodal/NodalTests/GraphSyncStatusTests.swift#L102) – An engine that starts writes nothing if it gets no further than the one before.
- Not checked: The test checks detection, not the Darwin notification name.

<a name="no-test-3"></a><b>It posts the same one when the disk becomes full or has room again, which the database can't always tell.</b>

- **Nothing checks this.**
- Not checked: The posting isn't tested: every engine of a test run posts the same notification.

<b>On receiving it, a process compares `PRAGMA data_version`, which changes only when another connection commits, and reads again whatever it watches.</b>

- ge: **no test**
- app: [follows changes of this store and others](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L103)
- Not checked: The effect in the app, not the number itself.

<b>Every process reads the database when it starts, so missing one loses nothing.</b>

- ge: **no test**
- app: [service is killed](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L326) – The service is killed while it sends, and another one goes on. A second service waits.
- Not checked: Only a restarted service is checked.

<b>The engine changes the database whenever it changes something that a client may be waiting for, such as an applied change, a stored blob or a recorded error.</b>

- app: [downloads what is wanted](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L45)
- app: [retries later](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L283)
- app: [reads all of a log with news](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L159) – A log is listed only when its status shows something new. Then everything in it is read, also what isn't announced yet.
- app: [announces a change that turns out invalid](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1123) – Its state and the notice about it are news too.

<a name="no-test-4"></a><b>A client that waits registers for the notification and then checks the state once, so it can't miss a notification in between.</b>

- **Nothing checks this.**
- Not checked: Not tested: a mistake shows only if the engine answers between the two steps.

<b>So while an engine runs, `ge` and the app show `disk-full` if the graph's disk has less than 50 MB free.</b>

- ge: [takes the disk for full at the shared number](../../cli/src/DAL/Log/SyncWarningsSpec.hs#L60)
- ge: [warns as in the shared case: …](../../cli/src/DAL/Log/SyncWarningsSpec.hs#L63)
- app: [says that the disk is full](../../Nodal/GraphKit/Tests/GraphSyncTests/FullDiskTests.swift#L80)
- app: [shared cases](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L54)

<b>APFS refuses to write while it still shows about 34 MB as free, so 0 would never be seen.</b>

- app: [says that the disk is full](../../Nodal/GraphKit/Tests/GraphSyncTests/FullDiskTests.swift#L80)
- Not checked: The disk of the test is small, and shows less then. 34 MB was measured on volumes of 2 to 400 GB.

<b>How long ago the engine last wrote is no sign of it, since a Mac that slept and a slow download look the same.</b>

- app: [ordinary states of an engine that is quiet](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L270) – That the engine has recorded nothing for long isn't taken for a full disk.

<b>Once there is room, the next cycle of the engine tries at once what failed meanwhile, whose pause can have grown to an hour.</b>

- app: [says that the disk is full](../../Nodal/GraphKit/Tests/GraphSyncTests/FullDiskTests.swift#L80)

<b>For that, the engine counts its own temporary files as free.</b>

- app: [a sealed file fills the disk](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L862) – A sealed file fills the disk until it has failed. That isn't room that somebody made, so its wait goes on.

<a name="no-test-5"></a><b>`sync.lock`, `long-write.lock` and `waiting-edit.lock` aren't channels either.</b>

- **Nothing checks this.**
- Not checked: It is about what the programs leave out.

<b>`sync.lock` keeps engines and recoveries apart, and shows clients whether one of them is running.</b>

- app: [lock probes do not see each other](../../Nodal/GraphKit/Tests/GraphStoreTests/EngineLockTests.swift#L9) – A check whether an engine runs takes a shared lock for an instant, so another check at the same time still finds no engine running.
- app: [interrupted](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L285) – Interrupted while it waits, it gives up like after a timeout.
- app: [service is killed](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L326)

## [One engine per database](../../docs/storage-sync-next/processes-on-one-device.md#one-engine-per-database)

<b>The process with an exclusive `flock` on `<graph>/sync.lock` is the engine.</b>

- app: [lock probes do not see each other](../../Nodal/GraphKit/Tests/GraphStoreTests/EngineLockTests.swift#L9)
- Not checked: The test probes mutual exclusion, not the lock path.

<b>It syncs the graph and fetches blobs.</b>

- app: [syncs two devices](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L108)

<b>All the other processes are clients, which read and write the database directly.</b>

- ge: **no test**
- app: [used with ge](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L911)
- Not checked: The test exercises ge and GraphKit on a shared graph.

<b>Two engines would send everything twice and race for the status, so the lock allows only one.</b>

- app: [a lock probe does not keep an engine from starting](../../Nodal/GraphKit/Tests/GraphStoreTests/EngineLockTests.swift#L26) – An engine starting while a probe holds its shared lock for an instant tries again, and starts once the probe lets go; a lock that stays held is reported as held.

<b>So once it has the lock, it reads the configuration entry again, and lets go if that has changed in any way, a pause included.</b>

- app: [paused while the service waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2801) – The service hears of nothing here, and reads the entry itself once it has the lock.
- model: [each rule is needed](../../formalization/test_recovery_marks.py#L436)
- Not checked: The test covers a pause while waiting, not all entry fields.

<b>If the entry has an origin, the graph then goes to its new place before the engine starts</b> (see Rebuilding and recovery: The place of a graph).

- app: [service does the step](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2994) – Whatever could end the request, or would sync the graph where it was, refuses until the service has done the step. That starts one engine, which the step doesn't stop.
- Not checked: The older move protocol records the destination in the database.

<b>Only the service waits to become the engine when another one exits</b>.

- app: [service is killed](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L326)
- Not checked: Other processes are unchecked.

<b>Any other process that can't take the lock doesn't wait for it, apart from a recovery and `ge sync pause`, which wait a limited time</b> (see Rebuilding and recovery: Running a recovery).

- ge: **no test**
- app: [rebuild gives up](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1297) – The service doesn't let go of the graph, so the entry is as it was.
- Not checked: Only rebuild timeout is checked here.

<b>Is an engine running? A client tests the lock with `LOCK_SH | LOCK_NB`.</b>

- ge: **no test**
- app: [lock probes do not see each other](../../Nodal/GraphKit/Tests/GraphStoreTests/EngineLockTests.swift#L9)

<b>The test uses a shared lock so that two clients testing at once don't take each other for an engine.</b>

- ge: **no test**
- app: [lock probes do not see each other](../../Nodal/GraphKit/Tests/GraphStoreTests/EngineLockTests.swift#L9)

<b>If it gets the lock, no engine is running, and it releases the lock at once.</b>

- ge: **no test**
- app: [a lock probe does not keep an engine from starting](../../Nodal/GraphKit/Tests/GraphStoreTests/EngineLockTests.swift#L26)

<b>On a synced graph, `ge` then warns that its changes aren't being uploaded, and says how many changes aren't sent.</b>

- ge: [warns of what the sync service recorded, on a synced graph](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3072)

<b>As soon as it has the lock, it releases it.</b>

- ge: **no test**
- app: [a lock probe does not keep an engine from starting](../../Nodal/GraphKit/Tests/GraphStoreTests/EngineLockTests.swift#L26)

<b>An engine that doesn't wait for the lock retries briefly, because a client may hold it for that instant.</b>

- app: [a lock probe does not keep an engine from starting](../../Nodal/GraphKit/Tests/GraphStoreTests/EngineLockTests.swift#L26)

<b>After the engine stops, a client therefore waits 1 second for another engine before it decides that none is running.</b>

- ge: [notices that the engine stops, and goes on with another](../../cli/src/DAL/Log/Wants.hs#L238) – (needs change notifications)
- app: **no test**
- Not checked: The test covers a 200 ms gap, not the full second.

engine; waits for the lock; <b>reads the credentials and the graph keys</b>, and reads the credential secret, which on a Mac only the app does too, while …

- app: [new credentials reach the service](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L727) – The service has no credentials at first, and gets others later. It also records how far the clock is off.
- app: [key that arrives later](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L344) – The Keychain is read again when a discovery falls due.

<b>embedded engine while the app runs</b>; reads the credentials and the graph keys

- app: [stops and starts again](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L152) – The app goes to the background and comes back. What it sent at last is announced.

<a name="no-test-6"></a><b>client only, never an engine.</b>

- **Nothing checks this.**
- Not checked: No test looks for an engine in the Mac app.

<b>It sets the credentials and the service's configuration, and reports if the service isn't running.</b>

- app: [notices that the engine stops](../../Nodal/NodalTests/GraphSyncStatusTests.swift#L80) – An engine that stops writes nothing.
- Not checked: Only the stopped service indication is checked.

<b>It makes the graph's key when it enables sync</b>, and may show a key after the device owner authenticates

- app: [enables sync](../../Nodal/NodalTests/SyncSettingsTests.swift#L199)

… <b>may show a key after the device owner authenticates</b>

- app: [shows the key code only to the owner](../../Nodal/NodalTests/SyncSettingsTests.swift#L716)

<a name="no-test-7"></a>client only; <b>never reads credentials or graph keys</b>.

- **Nothing checks this.**
- Not checked: It is about what the program leaves out. ge has no code for it.

<b>`ge sync` runs `graph-syncd`</b>

- ge: [runs the program that GRAPH\_SYNCD names, or else the link's](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L269)

## [What the engine reconciles](../../docs/storage-sync-next/processes-on-one-device.md#what-the-engine-reconciles)

<a name="no-test-8"></a><b>The engine doesn't answer requests.</b>

- **Nothing checks this.**
- Not checked: It explains the rules after it, which have tests.

<b>Every change is sent: no row is marked `not_sent`.</b>

- app: [any order](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1704) – Edits, cycles, failures of every kind, stops, copies and restored databases, in any order. In the end every device has the same tables and has sent everything. A change that waited for its file when its disk went back is lost, and if a later one was sent, every device says so.
- app: [service is killed](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L326)

<b>Every wanted blob is in `blobs/`.</b>

- app: [downloads what is wanted](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L45)

<b>Every change that can apply is applied.</b>

- app: [update during maintenance](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1164) – Changes that waited for an update apply once the graph can be written.
- Not checked: Only changes reconsidered after an update are checked here.

<b>Every segment that is announced has been read</b>, and the last complete listing is less than a day old.

- app: [reads all of a log with news](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L159)

… <b>the last complete listing is less than a day old</b>.

- app: [segments that nobody announced](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L646) – What a refused upload left, and a log without a status.

<b>Unfinished work goes on: maintenance, the repair, and requests to retire a device or to rejoin.</b>

- app: [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1724) – The machine loses its power after a request, a transaction or in between, and all that it has is what was on its disk then. The user finds out what became of the request, and asks again if need be.
- app: [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L1040) – Stops after every single request and transaction of a repair. Then the engine goes on by itself, or the user asks again. With a move, a device that is in the new bucket already hears of no loss that isn't one.
- Not checked: Resumption of maintenance is unchecked here.

<b>Changes wait while the device is paused, retired or lacks the graph's key.</b>

- app: [retired device](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1281)
- app: [never uses a wrong key](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L129) – With a wrong key, everything good in the bucket looks like junk.
- app: [service follows marks](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1402) – No engine runs for an entry with a mark, also of a kind that only a newer version knows, and one does once the mark is gone.

## [The macOS service](../../docs/storage-sync-next/processes-on-one-device.md#the-macos-service)

<a name="no-test-9"></a><b>The service comes only with the app, and there is no standalone installation.</b>

- **Nothing checks this.**
- Not checked: Nothing to run: it says how the app is packaged.

<b>`graph-syncd` is an app-like bundle, `graph-syncd.app`.</b>

- app: [plist](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L595)
- app: [embedded launch agent plist matches the service](../../Nodal/NodalTests/LaunchAgentPlistTests.swift#L20) – The Mac Catalyst build embeds `Nodal/LaunchAgents/io.github.lehmacdj.graph-syncd.plist` for `SMAppService`; it must be what `graph-syncd print-plist` prints: `BundleProgram` is the executable of `graph-syncd.app`, which the app embeds at `Contents/Helpers/graph-syncd.app`. The test bundle has a copy of that file, made by the build: Xcode Cloud runs tests without the source code.

<a name="no-test-10"></a><b>It has its own App ID, `io.github.lehmacdj.graph-syncd`, and its own provisioning profile.</b>

- **Nothing checks this.**
- Not checked: Nothing to run: it says how the app is packaged.

<a name="no-test-11"></a><b>It uses Hardened Runtime and no App Sandbox.</b>

- **Nothing checks this.**
- Not checked: Nothing to run: it says how the app is packaged.

<b>The Mac Catalyst app embeds the bundle at `Contents/Helpers/graph-syncd.app`.</b>

- app: [embedded launch agent plist matches the service](../../Nodal/NodalTests/LaunchAgentPlistTests.swift#L20)
- Not checked: The path in the embedded plist, not the bundle itself.

<b>It also embeds `Contents/Library/LaunchAgents/io.github.lehmacdj.graph-syncd.plist`, whose label is `io.github.lehmacdj.graph-syncd` and whose `BundleProgram` is `Contents/Helpers/graph-syncd.app/Contents/MacOS/graph-syncd`.</b>

- app: [plist](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L595)
- app: [embedded launch agent plist matches the service](../../Nodal/NodalTests/LaunchAgentPlistTests.swift#L20)

<b>The app registers the agent with `SMAppService.agent(plistName:)` when the user turns the sync service on, enables sync or joins a graph, and not before.</b>

- app: [turns on the service too](../../Nodal/NodalTests/SyncSettingsTests.swift#L230) – Only when the graph begins to sync, and only if it does.
- Not checked: Only the enable-sync callback is checked.

<a name="no-test-12"></a><b>The iOS build doesn't include the agent.</b>

- **Nothing checks this.**
- Not checked: Nothing to run: it says how the app is packaged.

<b>The app makes the symbolic link `~/Library/Application Support/graph-syncd/program` point to the executable inside its embedded bundle.</b>

- app: [program link](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L644)
- app: [general options](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L110) – The general options for tests may come anywhere, also after the command.
- Not checked: Link mechanics and default path are checked separately.

<b>Turning the service off removes the link if it points into the app.</b>

- app: [program link](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L644)
- Not checked: The app's switch is unchecked.

<b>`ge sync` runs that executable, so `ge` can sync only while the app's service is installed</b>.

- ge: [runs the program that GRAPH\_SYNCD names, or else the link's](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L269)
- ge: [says where it looked](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L278)
- Not checked: The tests also allow GRAPH\_SYNCD to select a program without the installed link.

<a name="no-test-13"></a><b>The user picks a graph's directory in the Mac app once, and the app keeps a bookmark.</b>

- **Nothing checks this.**
- Not checked: It needs the file dialog of the system.

<a name="no-test-14"></a><b>The service is a separate program and doesn't share that bookmark.</b>

- **Nothing checks this.**
- Not checked: Nothing to run: it says how the app is packaged.

<b>When a graph is added or joined in Documents, Desktop or Downloads, `ge sync` and the app warn that the service may not reach it there (`protected-folder`).</b>

- ge: **no test**
- app: [places of graphs](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L298) – The rest is tested in GraphPlacesTests.
- app: [warns of protected folders](../../Nodal/GraphKit/Tests/GraphStoreTests/GraphPlacesTests.swift#L85)
- Not checked: The commands cover Documents but the app's warning is unchecked.

<b>For Documents and Desktop, the warning also says that macOS may sync these folders with iCloud, which can damage the database.</b>

- ge: [warns of a new SQLite graph where macOS may sync it or keep the service out](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L425) – (ge warns only where these folders are protected)
- app: [warns of protected folders](../../Nodal/GraphKit/Tests/GraphStoreTests/GraphPlacesTests.swift#L85)

<b>`ge --new --sqlite`, the import and `ge backup` give the same warning.</b>

- ge: [warns of a new SQLite graph where macOS may sync it or keep the service out](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L425)

<b>Configuration changes. The service keeps running even if no graphs are configured.</b>

- app: [watches the configuration](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2770) – Nobody posts a notification: a program was killed before that, or an editor wrote the file, in place or by replacing it.

<b>Before it first reads its configuration and credentials, it registers for the Darwin notification `io.github.lehmacdj.graph-syncd.configuration-changed`.</b>

- app: [changed while the service registers](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2863) – The change comes while the service registers, which is before it reads the file, so nothing has to tell it.

<b>Programs that change either one post this notification after the change.</b>

- app: [resume always tells](../../Nodal/GraphKit/Tests/GraphSyncTests/RecoveryMarkTests.swift#L321) – An engine that the service hasn't started hears of it.
- Not checked: Only resume's signal is counted.

<b>It also watches the configuration file itself</b>, so it notices an edit by hand, and a program that was killed before it posted.

- app: [watches the configuration](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2770)

<a name="no-test-15"></a><b>The service combines bursts of notifications.</b>

- **Nothing checks this.**
- Not checked: No test posts several at once.

<b>It reads both again and then: - flushes and stops the engine of an entry that was removed, paused, marked or changed;</b>

- app: [service follows the configuration](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2671) – A paused entry whose directory is gone is no problem, and a broken file changes nothing.
- app: [watches the configuration](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2770)
- Not checked: The lock is released but the flush is unchecked.

<b>starts an engine for every entry that is neither paused nor marked and has none, which waits for that graph's lock.</b>

- app: [service follows the configuration](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2671)
- app: [paused while the service waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2801)

<b>The service compares after each notification, and again whenever an engine has ended that it stopped or that let go because its entry had changed.</b>

- app: [changed without news](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2825) – The service looks again once it finds that the entry has changed, and after an engine that it stopped, though nothing tells it of either change.
- model: [each rule is needed](../../formalization/test_recovery_marks.py#L436)

<b>After an engine that ended for another reason, such as a newer database, it waits for the next notification.</b>

- app: [newer database waits for news](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2882) – Only an update of this program helps, so the service doesn't try again by itself.

<a name="no-test-16"></a><b>Such an engine no longer counts as the entry's engine from before it lets go of the lock, so the notification that `ge sync resume` posts always starts a new one.</b>

- app: **no test**
- model: [each rule is needed](../../formalization/test_recovery_marks.py#L436)

<b>restarts the engines that need credentials, if those changed</b>.

- app: [new credentials reach the service](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L727)
- Not checked: The new credential is checked, not which engines restarted.

<b>The service stops on request after it uploads its pending changes.</b>

- app: [runs until it is stopped](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1391) – The loop itself, on the real clock.

<b>That last upload, and the one before an engine stops for a pause, has at most 15 seconds</b>, since launchd ends a service that takes longer than

- app: [last upload has a limit](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1441) – A bucket that never answers doesn't keep the engine from stopping.
- Not checked: The test shortens the configured delay and does not assert fifteen seconds.

<b>A second request to stop doesn't cut it short.</b>

- app: [stopped twice](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1413) – A second stop doesn't cut the last upload short.

<b>What isn't sent by then stays marked as not sent.</b>

- app: [last upload has a limit](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1441)

<b>The service creates nothing in a directory that holds no graph, not even the lock file.</b>

- app: [interrupted join beside the service](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2961) – The service makes nothing where there is no graph, so the join can be repeated.

## [The iOS app](../../docs/storage-sync-next/processes-on-one-device.md#the-ios-app)

<b>On iOS, each graph directory is in the app's own Application Support directory, never in iCloud Drive.</b>

- app: [container moves](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L127) – The file has no path of the app's container, which can be another one after an update.
- Not checked: Relative configuration paths are checked in simulated containers only.

<b>The embedded engine runs while the app runs, started by the same code as in the service</b> (see Commands and configuration: Sync configuration).

- app: [stops and starts again](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L152)
- Not checked: The test drives the embedded service directly.

<b>When the app goes to the background, the engine cuts a segment and finishes uploading it under `beginBackgroundTask`.</b>

- app: [stops and starts again](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L152)
- app: [stop waits for the last upload](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L173) – Nothing is cut short unless the system says that the time is up.
- Not checked: The final upload is checked without the UIKit background task.

<b>Later, a `BGAppRefreshTask` uploads anything still pending and looks for remote changes.</b>

- app: [refreshes](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L292) – In the background, the app sends what waits and looks for what others have sent, and ends.
- Not checked: Task scheduling by iOS is unchecked.

<b>Each such upload must end with the status write.</b>

- app: [refreshes](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L292)
- Not checked: For a refresh, not for an upload in the background.

<b>What isn't sent when the time runs out stays marked as not sent.</b>

- app: [hurries](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L213) – The system gives less time than the last upload takes.

<b>If the first-sync check hasn't ended yet, nothing is sent in the background, and the check goes on at the next start or refresh.</b>

- app: [flush](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L717) – A flush doesn't wait for the check.

<a name="no-test-17"></a><b>A segment of a large change is sent in one request, and sent again whole if the session ends first</b> (see Object storage: Segments).

- **Nothing checks this.**
- Not checked: No test ends a session during the upload of a large segment.
