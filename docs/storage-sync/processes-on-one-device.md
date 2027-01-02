# Processes on one device

Every program on a device opens the same copy of a graph. On a Mac these are `ge`, the sync service and the Mac Catalyst app.

## The database is the channel

**The database is the only channel between processes.** There are no other message formats, sockets or XPC interfaces. Edits are rows of `change` in both modes. Wants, and requests to retire, to rejoin, to repair or to remove downloaded files, are database state too. Clients can read the engine's progress as state: `not_sent` marks, blob files, and errors on wants. A client changes the state, commits it and posts the notification. If it needs the result, it watches the database until the state it wants holds.

**Notifications.** The Darwin notification `io.github.lehmacdj.graph.changed` means only "the database changed, look again" and has no data. A process posts it after it commits something that another process may care about. An engine posts `io.github.lehmacdj.graph.engine-started` when it begins, except for a refresh in the background of iOS, so that a program which shows that syncing isn't running looks again. It posts the same one when the disk becomes full or has room again, which the database can't always tell.

- On receiving it, a process reads again whatever it watches. GraphKit first compares `PRAGMA data_version`, which changes only when another connection commits.
- The notification only saves waiting. Every process reads the database when it starts, so missing one loses nothing.
- The engine changes the database whenever it changes something that a client may be waiting for, such as an applied change, a stored blob or a recorded error. This changes `data_version`, which a blob file on its own wouldn't.
- A client that waits registers for the notification and then checks the state once, so it can't miss a notification in between.

**Why no engine starts, the reader finds out itself.** The database can't say it if the service can't open the graph, may not write it, has no credentials for the bucket or can't make its cache directory. So `ge sync status` and the app check the same things and show the reason. A file in which the service writes its reasons would be another channel, and would go on naming a reason that is over. What macOS denies only the service, they can't see. They warn of a protected folder by its path, and the service's log has the rest. [AGENT CHOICE: reader-finds-the-reason]

**Whether the disk is full, the reader finds out itself too.** An engine can't record it then, and the last status, such as "Up to date", would stay. So while an engine runs, `ge` and the app show `disk-full` if the graph's disk has less than 50 MB free. [AGENT CHOICE: full-disk-by-free-space]

- APFS refuses to write while it still shows about 34 MB as free, so 0 would never be seen. Between the two, syncing can still work although the status says that it doesn't. [AGENT CHOICE: full-disk-by-free-space]
- How long ago the engine last wrote is no sign of it, since a Mac that slept and a slow download look the same. [AGENT CHOICE: full-disk-by-free-space]
- Once there is room, the next cycle of the engine tries at once what failed meanwhile, whose pause can have grown to an hour. [AGENT CHOICE: full-disk-by-free-space]
- For that, the engine counts its own temporary files as free. Otherwise, the end of a sealed file that couldn't be sent would look like new room, and it would be sealed and sent again without a pause. [AGENT CHOICE: full-disk-by-free-space]

`sync.lock`, `long-write.lock` and `waiting-edit.lock` aren't channels either. They are lock files because the kernel releases them if their holder crashes. A row in the database couldn't do that. `sync.lock` keeps engines and recoveries apart, and shows clients whether one of them is running. The other two are described in Writing and applying changes: Waiting writers. [AGENT CHOICE: long-write-lock]

## One engine per database

The process with an exclusive `flock` on `<graph>/sync.lock` is the engine. It syncs the graph and fetches blobs. All the other processes are clients, which read and write the database directly. Two engines would send everything twice and race for the status, so the lock allows only one.

**Whoever gets the lock looks again.** An engine, like a recovery, may have waited for the lock while the user paused the graph or another recovery changed it. So once it has the lock, it reads the configuration entry again, and lets go if that has changed in any way, a pause included. [AGENT CHOICE: recovery-marks] If the entry has an origin, the graph then goes to its new place before the engine starts (see Rebuilding and recovery: The place of a graph). [AGENT CHOICE: place-in-the-entry]

- Only the service and the embedded engine wait to become the engine when another one exits. Any other process that can't take the lock doesn't wait for it, apart from a recovery and `ge sync pause`, which wait a limited time (see Rebuilding and recovery: Running a recovery).
- **Is an engine running?** A client tests the lock with `LOCK_SH | LOCK_NB`. The test uses a shared lock so that two clients testing at once don't take each other for an engine. If it gets the lock, no engine is running, and it releases the lock at once. On a synced graph, `ge` then warns that its changes aren't being uploaded, and says how many changes aren't sent. This needs no heartbeat, since the kernel keeps the state of the lock.
- A client that waits for a blob may also wait for a shared lock, to learn when the engine stops. As soon as it has the lock, it releases it. An engine that doesn't wait for the lock retries briefly, because a client may hold it for that instant.
- **Hand-over time.** A client may get the shared lock before a service that is waiting to take over, even when one is there. After the engine stops, a client therefore waits 1 second for another engine before it decides that none is running. The app waits longer (see Blobs: Wants and pins).

| Process | Role |
|---|---|
| `graph-syncd` on macOS | engine; waits for the lock; reads the credentials and the graph keys, and reads the credential secret, which on a Mac only the app does too, while it looks into the bucket itself |
| Nodal on iOS and iPadOS | embedded engine while the app runs; reads the credentials and the graph keys |
| Nodal on a Mac (Mac Catalyst) | client only, never an engine. It sets the credentials and the service's configuration, and reports if the service isn't running. It makes the graph's key when it enables sync, and may show a key after the device owner authenticates |
| `ge` | client only; never reads credentials or graph keys. `ge sync` runs `graph-syncd` |

## What the engine reconciles

The engine doesn't answer requests. It makes the database and the remote match the state it wants. When it starts, receives a notification or wakes at one of its own times, it looks for anything that differs and fixes it:

- Every change is sent: no row is marked `not_sent`.
- Every wanted blob is in `blobs/`.
- Every change that can apply is applied.
- Every segment that is announced has been read, and the last complete listing is less than a day old.
- Unfinished work goes on: maintenance, the repair, and requests to retire a device or to rejoin.

Changes wait while the device is paused, retired or lacks the graph's key. The chapters on those states say what the engine may still do. It doesn't start work that they forbid.

## The macOS service

The service comes only with the app, and there is no standalone installation. `graph-syncd` is an app-like bundle, `graph-syncd.app`. It has its own App ID, `io.github.lehmacdj.graph-syncd`, and its own provisioning profile. It uses Hardened Runtime and no App Sandbox. It needs the profile because the data protection keychain only allows access to the access group it shares with the app if a profile authorizes the group.

- The Mac Catalyst app embeds the bundle at `Contents/Helpers/graph-syncd.app`. It also embeds `Contents/Library/LaunchAgents/io.github.lehmacdj.graph-syncd.plist`, whose label is `io.github.lehmacdj.graph-syncd` and whose `BundleProgram` is `Contents/Helpers/graph-syncd.app/Contents/MacOS/graph-syncd`.
- The app registers the agent with `SMAppService.agent(plistName:)` when the user turns the sync service on, enables sync or joins a graph, and not before. macOS asks the user to allow it under Login Items. The Mac app is a Catalyst build because `SMAppService` is available on macOS and Mac Catalyst but not on iOS. The iOS build doesn't include the agent.
- The app makes the symbolic link `~/Library/Application Support/graph-syncd/program` point to the executable inside its embedded bundle. Turning the service off removes the link if it points into the app. `ge sync` runs that executable, so `ge` can sync only while the app's service is installed.
- Only the app in `/Applications` changes the registration or the link. macOS has one registration for all copies of the app, so a build started from Xcode would otherwise take the service over, and sync would end when that build is deleted. [AGENT CHOICE: installed-app-owns-service]
- launchd starts the service again after any end (`KeepAlive`). The service ends by itself only in a crash. With a configuration that it can't read, a newer database or a graph that another engine syncs, it keeps running and waits. So only a signal ends it without an error, for example one from Activity Monitor, and if launchd left it off then, nothing would sync until the next login. Turning it off in the app or under Login Items takes it from launchd, so it stays off. [AGENT CHOICE: service-always-restarts]
- After an update, the app registers the service again if it is on. macOS keeps the agent as it was registered, and may not start a changed program otherwise. The old service gets the time for its last upload first. `scripts/install.sh` sees to both. [AGENT CHOICE: register-again-after-update]

The user picks a graph's directory in the Mac app once, and the app keeps a bookmark. The service is a separate program and doesn't share that bookmark. macOS protects Documents, Desktop, iCloud Drive and some other folders from programs the user hasn't approved. Graphs on a Mac therefore live outside these folders, for example in `~/Graphs`, where `ge`, the service and the app can all reach them. When a graph is added or joined in Documents, Desktop or Downloads, `ge sync` and the app warn that the service may not reach it there (`protected-folder`). For Documents and Desktop, the warning also says that macOS may sync these folders with iCloud, which can damage the database. `ge --new --sqlite`, the import and `ge backup` give the same warning.

**Configuration changes.** The service keeps running even if no graphs are configured. Before it first reads its configuration and credentials, it registers for the Darwin notification `io.github.lehmacdj.graph-syncd.configuration-changed`. Programs that change either one post this notification after the change. It also watches the configuration file itself, so it notices an edit by hand, and a program that was killed before it posted. [AGENT CHOICE: configuration-watched] The service combines bursts of notifications. It reads both again and then:

- flushes and stops the engine of an entry that was removed, paused, marked or changed;
- starts an engine for every entry that is neither paused nor marked and has none, which waits for that graph's lock. The service compares after each notification, and again whenever an engine has ended that it stopped or that let go because its entry had changed. After an engine that ended for another reason, such as a newer database, it waits for the next notification. Such an engine no longer counts as the entry's engine from before it lets go of the lock, so the notification that `ge sync resume` posts always starts a new one. [AGENT CHOICE: recovery-marks]
- restarts the engines that need credentials, if those changed.


The service stops on request after it uploads its pending changes. That last upload, and the one before an engine stops for a pause, has at most 15 seconds, since launchd ends a service that takes longer than 20. A second request to stop doesn't cut it short. What isn't sent by then stays marked as not sent. [AGENT CHOICE: last-upload-limit]

The service creates nothing in a directory that holds no graph, not even the lock file. The fields of the configuration and the Keychain item for credentials are in Commands and configuration.

## The iOS app

On iOS, each graph directory is in the app's own Application Support directory, never in iCloud Drive. The embedded engine runs while the app runs, started by the same code as in the service (see Commands and configuration: Sync configuration).

When the app goes to the background, the engine cuts a segment and finishes uploading it under `beginBackgroundTask`. Later, a `BGAppRefreshTask` uploads anything still pending and looks for remote changes. Each such upload must end with the status write. Without it, other devices may find the uploaded segments up to a day later. What isn't sent when the time runs out stays marked as not sent. If the first-sync check hasn't ended yet, nothing is sent in the background, and the check goes on at the next start or refresh. A segment of a large change is sent in one request, and sent again whole if the session ends first (see Object storage: Segments). Applying large changes has no separate rule (see Writing and applying changes: Long transactions). [AGENT CHOICE: ios-large-changes]

**Files are downloaded only while the app is in the foreground,** which ends when the screen goes off, and one that isn't complete by then begins again. So the screen stays on while files arrive that the user waits for: the data of the open node, or every file if the device keeps them all. The files of kept nodes count too. [AGENT CHOICE: screen-stays-on] While those wait for power, what else arrives doesn't count as one of them. [AGENT CHOICE: waiting-for-power] It doesn't stay on for other downloads, such as the texts of labels, nor once nothing has arrived for two minutes, since a lost connection can keep files on their way for hours. [AGENT CHOICE: screen-stays-on]

**If iOS may not refresh the app in the background,** because the user or a restriction of the device forbids it, the details and the sync settings say what that means and where to change it. The small status stays as it is, since syncing works while the app is open. In Low Power Mode they say nothing: iOS pauses the refreshes of every app then, and goes on by itself. [AGENT CHOICE: background-refresh-note]
