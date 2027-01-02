# Commands and configuration

What the commands do and print is in [the manual](../../cli/docs/sqlite-graphs.md) and in `ge sync help`.

## Opening and creating graphs

If two programs create a graph in one place at once, the first one's graph is never changed.

What `fsck` does with a SQLite graph:

- **It checks a copy of the database,** made in one short read, since a check in place would keep one long read open while other programs write. [AGENT CHOICE: fsck-of-sqlite-graphs]
- **It hashes every file of data each time,** not only with an option, since damage is otherwise noticed only when a program reads the file, and by `ge backup` (see Blobs). [AGENT CHOICE: fsck-of-sqlite-graphs] So it takes long with many files, and needs room for the copy. [AGENT CHOICE: fsck-of-sqlite-graphs]
- **Nothing runs such a check by itself.** A weekly one by the sync service was built and dropped. A damaged file is noticed when it is opened or uploaded, and the bucket normally has a good copy. And if the check couldn't run, silence would look as if all were well.
- **It can't notice** a mistake in `ge`'s own merge rules, a last change that vanished without a trace, or a wrong sync state. [AGENT CHOICE: fsck-of-sqlite-graphs]

## How `ge` behaves

- **Each command is one transaction and one change,** in local and synced graphs alike. Each command in a `;` sequence is one, and so is each target of `at p cmd` (see Operations).
- **No transaction waits** for the user, the network, a blob, an editor or a slow reader of the output (see Local database). So questions, downloads, and reading, hashing and storing files come before it, and the output comes after it. If a command runs again because a blob was missing, only the output of the last run is printed.
- **A command that may write checks that it may** before it reads files, asks a question, fetches a URL or starts an editor. This includes dry runs and commands that turn out to change nothing.
- **Reading goes on during maintenance.** A graph that is being removed (`removing`) is the exception: nothing opens it any more but `ge backup`, and `fsck` as the only command.
- **A dry run keeps its request to download a blob** that the command needs, since that isn't an edit.

**Warnings when `ge` opens a synced graph.** Their cases, order and words are in `shared/sync-problems.json`, which the tests of both programs read.

- **With no unsent changes, the warning that no engine runs says nothing of them.** The index that it counts by can lack changes, and nobody may give up a directory because of a wrong 0.
- To say why nothing syncs, `ge` reads the service's configuration file, only when no engine runs, and never writes it. The database doesn't record a pause, since the two could then disagree.

## What `ge` and the app show

- **Times.** Lists show a node's modification time. `ls` has options to show the creation time instead, or both. They are `--created` and `--modified`, and each names a column: `ls --created` shows only the creation time, `ls --created --modified` shows both, the creation time first, and `ls --modified` is the default. [AGENT CHOICE: ls-time-flags] A node without a known time shows none. How times come about is in Merge semantics. Nodes made in the app have times too.
- **Plain labels with the same text** are one group in the app, also while the text isn't on this device, since twins are matched by hash.

## `ge sync`

Everything that sets up syncing on a Mac is `ge sync <command>`, or the same action in the app. Both use the code of `graph-syncd`, which `ge` runs for each command. The CLI never runs an engine, and never reads a credential or a key.

**Waiting.** Interrupting a command that waits for a repair, a move or a merge stops only the waiting, and it says that the work goes on. A retiring or a rejoin that the service hasn't begun is taken back instead (see [Retiring, pausing and rejoining](retiring-pausing-and-rejoining.md)). After 100 seconds without progress, a command gives up waiting. Every change in the database, every part of a file that goes up or arrives, and every page of a complete listing count as progress. What the engine only notes about itself, such as when it last looked into the bucket, doesn't, or an engine that tries the same again and again would keep a command waiting for ever. If files above 20 MB wait for Wi-Fi (see Blobs: Blobs the remote lacks), a repair, a move, a merge and the retiring of this device say so at once, and how to send them (`waiting-for-wifi`), and give up in the same way, while the engine goes on. [AGENT CHOICE: large-uploads-wait] A move and a merge wait for them only in the new bucket, and not in the look at the old one (see [Before a graph leaves a bucket](rebuilding-and-recovery.md#moving-a-graph)). [AGENT CHOICE: large-uploads-wait] A command gives the same warning only once, and an error at its end refers to it. [AGENT CHOICE: large-uploads-wait]

**Questions.** Without a terminal and without `--yes`, a merge or a move is refused before the look at the old bucket, since the look already asks the engine for a repair. `--yes` also agrees to what a second look finds, if something arrived between the look and the step.

**Credentials** that are missing are asked for before that look and the confirmation, so they stay stored if the user then declines. [AGENT CHOICE: credentials-per-bucket] Without a terminal, a join and a move are refused, since they have to read the bucket first. `add` only warns.

**`add`** makes a local graph synced and writes its configuration entry.

- **It looks first whether the bucket holds the graph already.** It refuses if it can't make the directory of a `file:` bucket. [AGENT CHOICE: missing-bucket-folder] If it can't look, it goes on and prints the reason, and the engine's [first-sync check](encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged) stops the graph later. [AGENT CHOICE: first-sync-pending]
- **A graph that is synced already isn't refused,** for example a [backup](rebuilding-and-recovery.md#backups), or the same directory added again after a crash. `add` then changes only the configuration, and a paused graph stays paused. [AGENT CHOICE: directory-copies]
- **The region** isn't in the database. Without bucket options, `add` takes the one of another entry with the same endpoint and bucket, or the one that Amazon's endpoint names, and otherwise `auto`.
- **If the entry names the same graph in another bucket,** a backup from before a move was probably put here. So `add` leaves the entry as it is, unless bucket options name a bucket. If that is another one than the graph synced with, nothing is sent until the user runs `ge sync repair`. [AGENT CHOICE: remote-changed] For a move, `ge sync repair` is better from the start, since it looks at the old bucket first, and `add` says so.
- **If another directory's copy of the graph syncs with another bucket,** `add` says so, since the two won't exchange edits. [AGENT CHOICE: remote-changed]
- **If the directory holds another graph than its entry names,** a backup from before a merge was probably put here. `add` asks whether to sync it as a graph of its own. The default is no, since its edits would reach no device that has merged.
- **While a move or a merge waits,** `add` removes the entry's origin only as the user's own decision: after a yes to this question, or if the bucket options name another bucket than the entry. A database that is still joining is the exception: it doesn't ask, since the origin can't mean it. On a local graph it refuses. It would otherwise make the graph synced under a new device id before it changes the entry, and the merge would be forgotten. [AGENT CHOICE: place-in-the-entry]

**`status`** shows, among other things, whether a long write is running, and how many changes the bucket lacks. With a `<dir>`, it shows only that graph.

**`now [<dir>] [--large-files]`** asks the engine for a look into the bucket before the next one is due, and waits until a look has ended that began after the request, at most 100 seconds. If the look hasn't ended by then, it says so (`look-not-ended`), and sync goes on by itself. It doesn't wait for uploads. A look that was under way already doesn't count, since it can have passed what the user waits for. Without a directory it asks for all graphs at once, and one that can't be looked at, such as a paused one, doesn't keep the others from it; the exit code is 1 then. "Look now" in the app does the same. [AGENT CHOICE: look-now] If changes wait for Wi-Fi with their files, it says how many, and how to send them. [AGENT CHOICE: large-uploads-wait] With `--large-files`, it also lets the files above 20 MB that are here go up over any connection (see Blobs: Blobs the remote lacks). [AGENT CHOICE: large-uploads-wait] It says so before the look, since the permission stays if the look fails. [AGENT CHOICE: large-uploads-wait]

**`forget <dir>`** removes the entry of a graph whose folder is gone, also one that can't be read, and nothing else: the bucket, the graph's key and the credentials stay.

- **It refuses while the folder is there,** since it can hold edits that were never sent. Anything else at the path counts too, and a path where it can't look. [AGENT CHOICE: forget-a-graph]
- **A folder that is gone can be on a drive that isn't connected.** So `forget` says how to add it again, which also sends what wasn't sent. [AGENT CHOICE: forget-a-graph]
- **If a move or a merge waits,** it asks first, since the entry is all that says so. The default is no. [AGENT CHOICE: forget-a-graph]

**The device list,** in `status` and in the app:

- **A row says "behind" only if this device can prove it:** it holds every change that the other device's last ids name, and following the previous ids from them doesn't reach every last id that this device would write itself. If the way back meets a change that waits for an update, it can't tell. Otherwise the row claims nothing, since the other device can still lack an earlier change. [AGENT CHOICE: device-list-behind]
- **It never says that a device is up to date.** Someone who relied on that could discard the only complete copy. [AGENT CHOICE: device-list-behind]
- **For this device,** it says how many changes aren't sent, and how many of them wait for a file, also if that file belongs to a version that isn't current any more. [AGENT CHOICE: files-beside-changes]
- **Devices that have been silent for 30 days** are shown as inactive. [AGENT CHOICE: inactive-after-thirty-days]

## Credentials

The credentials are an access key id and a secret, one pair for each bucket. The devices of one Apple Account share it through iCloud Keychain, as they share the graphs' keys, so it is entered once.

- **A new device needs no setup of its own,** which is worth more than cutting off one device alone. The price: after a theft, every device waits for the new credential, and the stolen one has to leave the Apple Account before that is entered (see [A lost or stolen device](encryption.md#a-lost-or-stolen-device)). Edits wait on their devices meanwhile.
- **It gives access only:** it isn't an encryption key. What it must allow is in Object storage: What a provider must offer.
- **An engine reads the credential again before each try** while the bucket refuses it or none is there, since nothing announces what iCloud Keychain delivers. [AGENT CHOICE: credentials-arrive]
- **No program deletes the item by itself,** since that would delete it on every device. If two devices enter different ones, iCloud Keychain keeps one of them. [AGENT CHOICE: credentials-arrive]
- **They are stored for each bucket,** which is an endpoint and a bucket name, so graphs in one bucket share them. A token may be limited to one bucket, and a move needs the old and the new bucket at once. [AGENT CHOICE: credentials-per-bucket]
- **On Azure,** the secret is the SAS, and the id is the name of its stored access policy, which the program reads from the SAS (`si`). [AGENT CHOICE: azure-credentials] A SAS is part of a request's URL, so no error, log or status ever shows the query of a URL.
- **The secret is read only by engines,** and by a program while it looks into the bucket itself, to list the graphs there or to join one. To show the access key id, a program reads only the item's attributes. The secret isn't shown while the user types it.

The credentials of a bucket are one generic password item in the data protection keychain. The app and `graph-syncd` both read it, so neither can change it alone:

| Field | Value |
|---|---|
| `kSecAttrAccessGroup` | `YJTZ9H869C.io.github.lehmacdj.graph` |
| `kSecAttrService` | `io.github.lehmacdj.graph-syncd` |
| `kSecAttrAccount` | the endpoint, a space, and the bucket, as the configuration entry has them |
| `kSecAttrGeneric` | the access key id, in UTF-8 |
| `kSecValueData` | the secret, in UTF-8 |
| `kSecAttrSynchronizable` | true |
| `kSecAttrAccessible` | `kSecAttrAccessibleAfterFirstUnlock` |

A Mac Catalyst app can use no other keychain, so this group is the only way for the two to share the item. `ge` is not signed, so it can't use this keychain, and runs `graph-syncd` instead.

## Sync configuration

`graph-syncd` keeps its configuration in `~/Library/Application Support/graph-syncd/config.json`, outside the graphs. `ge` and the app read it too. It is a list of graph directories, each with:

- the directory's path, with symbolic links resolved and spelled as the file system has it. Two paths name the same graph if they lead to the same directory, and one directory has only one entry;
- `graph`, the id of the graph that the directory syncs with, in lowercase hex. It is required; [AGENT CHOICE: place-in-the-entry]
- an endpoint URL, a bucket, a region (`auto` for R2), and a prefix (see Object storage). With the graph id, all but the region are the [place](rebuilding-and-recovery.md#the-place-of-a-graph) of the graph;
- `origin`, only while a move or a merge waits: the place that the database comes from, the place that it goes to, the database's device id, whether it is a move or a merge, and for a merge the key id of the target; [AGENT CHOICE: place-in-the-entry]
- `recoveries`, the marks of recoveries that are waiting, running or interrupted, each with a random `id`, its `kind` (`rebuild`, `merge` or `move`) and the date `since` which it is there. The list is absent if it is empty. A mark of a kind that a program doesn't know counts like any other. No engine runs for an entry that has a mark or is paused; [AGENT CHOICE: recovery-marks]
- `pausedSince`, the date since which the graph is paused, in ISO 8601 with seconds and a zone. It is absent while the graph isn't paused.

**An entry that can't be read** doesn't affect the others.

- No engine runs for its directory, also if a readable entry stands beside it.
- A program that rewrites the file keeps it as it is, until a command replaces it.
- A pause or a mark in it is lost then, and only fields that the program doesn't know are kept, since nobody can tell what a broken entry meant. The command says so.

**Fields that a program doesn't know** stay, in an entry and outside of them, so an older program doesn't undo what a newer one wrote. An entry that is replaced passes them on. If several entries for one directory become one, the first wins where they differ.

`ge sync forget`, and "Forget" in the app's list of graphs, remove the entry of a graph whose folder is gone (see [`ge sync`](#ge-sync)). Removing a graph from a device also removes its entry (see [Settings in the app](#settings-in-the-app)).

**On iOS,** the app keeps the same file in its own Application Support directory. An entry there names its graph relative to that directory, since the path of the app's container can change. No other program uses these graphs. So a mark that is there when the app starts belongs to a recovery that was interrupted: the app removes the marks by itself, and a pause of the user's stays. [AGENT CHOICE: ios-configuration-file]

**The file's lock.** A program that changes the file holds a lock on it from reading to saving, so that no change is lost between two programs.

- It never waits for an engine lock meanwhile.
- A command asks its questions, those for credentials included, before it takes the lock, and looks again under it at what they rest on. So a terminal that is left open keeps nobody waiting.
- `add` and `join` hold it until the entry is written, their requests to the bucket included, and `repair` holds it while it asks for the repair. So an engine whose entry has an origin can wait before it starts, for as long as a bucket takes to answer. [AGENT CHOICE: recovery-marks]

**Changes to the file** are announced with a notification, and the service makes its engines match (see [Processes on one device](processes-on-one-device.md)).

## Settings in the app

The app's sync settings carry out their actions with the same code as `ge sync`. On iOS, they use the embedded engine. Where a text of `ge sync` names a command, the app says which of its buttons does the same, and where that is. An iPhone and an iPad have no sync service, so there the app says what it does itself. [AGENT CHOICE: names-in-the-app] Before "Enable sync" or joining a graph turns the sync service on, the app says so. "Rejoin as a new device" is offered on a retired device too. Rebuilding, merging and repairing each ask for confirmation and say what they do.

**Joining a graph.** On a device that has the credentials of a bucket, the app offers that bucket and the graphs in it, so that nothing has to be typed. It finds them by listing the bucket, and stores no list of its own that could be out of date. [AGENT CHOICE: join-in-the-app] The app stores the credentials only after the bucket has accepted them, since another graph may already use that bucket with good ones. If the graph's key isn't on the device, it says that the key may still arrive through the iCloud Keychain, and takes the key code. The graph's id can also be entered. [AGENT CHOICE: join-in-the-app] A merge asks for the key code of the other graph in the same way. [AGENT CHOICE: join-in-the-app]

**Removing a graph from this device.** The app offers "Remove from this device" for every SQLite graph. An iPhone and an iPad delete it. On a Mac, its directory goes to the Trash, with all that is in it. The bucket and the other devices keep everything. A graph of node files has no such action, since its folder may be in iCloud Drive, where deleting it deletes it on every device. The app can forget such a folder instead.

- **A synced graph:** the question names the bucket that everything is sent to, and says that if the graph has moved to another one, this device should move there first. If this device is retired already, it says that nothing more is sent. If no other device syncs the graph, it says that only the key can read what the bucket has, and offers the key code, or says that this device lacks the key. [AGENT CHOICE: removing-a-graph] Then the app retires this device, so every change and file is sent first (see Retiring, pausing and rejoining: Retiring this device), and deletes the local copy.
- **If not everything can be sent,** it says how many changes and files are only on this device, and asks a second time. Changes that a complete listing didn't find in the bucket (`missing_changes`) and that this device holds count too, also if they were sent once. [AGENT CHOICE: removing-a-graph] If only files above 20 MB that wait for Wi-Fi are in the way, with the changes that name them, the question offers first to send them over mobile data now, then to wait for Wi-Fi, and only then to lose them. [AGENT CHOICE: removing-a-graph] It comes as soon as nothing else is left to send. [AGENT CHOICE: removing-a-graph] It offers neither if the log has lost changes, or if the bucket lacks some that were sent, since something can be lost then all the same. [AGENT CHOICE: removing-a-graph] Once they are sent, the graph goes without another question. [AGENT CHOICE: removing-a-graph] If the graph stays after all, for example since the user stops the wait, the permission to send them ends, and the app says whether anything was sent by then. [AGENT CHOICE: removing-a-graph] If the app is stopped before, the permission stays, since the user agreed to send these files. [AGENT CHOICE: removing-a-graph] To wait for Wi-Fi ends the removal, and the user removes the graph later, since the app would have to stay open until then. [AGENT CHOICE: removing-a-graph] It also asks if nothing confirms that the bucket has everything, for example if this device was retired before. To go on, the user types the graph's name. [AGENT CHOICE: removing-a-graph] If more is only here by then than the question said, it asks again first, while this device can still send it. [AGENT CHOICE: removing-a-graph] Then it retires this device as `--force` does, so that the other devices don't go on showing it. If that fails, it says that they do, and that it can be retired from one of them. If the graph stays although this device was retired, since the user declined or the deletion failed, the app says that it no longer syncs and how it rejoins. [AGENT CHOICE: removing-a-graph]
- **A graph that isn't synced,** or that has sent nothing yet: the app says that this may be the only copy, and the user types the graph's name.
- **On a Mac,** the app first asks macOS for the Trash of the graph's disk. If there is none, it refuses before it asks the user anything or retires this device, and it never deletes the directory instead. Later it stops the engine with the mark and takes the engine lock, as below. Then it holds the database's write lock while it looks once more that nothing was added and moves the directory. So the database needs no mark, which would stay in a directory that the user can put back. What is in the Trash is an ordinary retired graph: once it is back, `ge sync add` and then `ge sync rejoin` let it sync again. A program that still has it open fails at its next write (`graph-moved`). [AGENT CHOICE: removing-a-graph]
- **If the app is stopped on a Mac,** nothing finishes it by itself, since nothing can be lost. Before the move, the entry keeps the mark until the user resumes syncing. After it, only the entry is left, until the user forgets it, and the status says that the directory may be in the Trash. In each case, the status names only the command that helps. [AGENT CHOICE: removing-a-graph]
- **Before it deletes,** as on an iPhone, the app stops the graph's engine with a mark of its own kind in the entry, and takes the engine lock. In one transaction, it looks once more that nothing was added since the question, and sets `maintenance = 'removing'`, so that no program can write to the graph any more. If something was added, it asks again. A device that is still joining takes no edits anyway, so its `maintenance` stays `joining`. During any other maintenance, the app refuses. [AGENT CHOICE: removing-a-graph]
- **Deleting:** the app renames the directory to a hidden name beside it, deletes the directory, the database last, and removes the entry. Deleting in place could leave half a graph that looks damaged. If the entry can't be removed then, the graph is deleted all the same. The hidden name has the graph's id and a random part. If the app can't write in the parent directory, it refuses before it asks anything. It deletes all that is in the directory, which belongs to the graph, but of a link only the link. [AGENT CHOICE: removing-a-graph]
- **If it is stopped before the directory has its hidden name,** the next start of the app takes it back: it clears `maintenance` if that is `removing`, and takes its mark away. So a graph with an ordinary name is never deleted then, for example a restored copy that is marked `removing`. [AGENT CHOICE: removing-a-graph]
- **If it is stopped after that,** the next start finishes it. It deletes a directory only if its name is such a hidden one, and if the database in it has the graph's id of that name and is marked `removing` or `joining`. A graph that is still joining has no edits of this device, and no merge can have brought any. Without a database, it removes the directory only if that is empty. Whatever else has such a name stays, and the app says so. These three show whose the directory is without a note of its path and inode number, which could be lost or out of date. Then it removes each entry with the mark of a removal whose directory is gone, whatever graph it names. [AGENT CHOICE: removing-a-graph]
- **A graph that can't be read,** since its database is damaged, isn't removed, as nobody can tell what is only in it. If it has an entry, the app names "Rebuild this graph", after which it can be removed. [AGENT CHOICE: removing-a-graph]
- **What stays:** the graph's key in the iCloud Keychain, which the other devices need, and the credentials of the bucket. [AGENT CHOICE: removing-a-graph]
- **It refuses** while the graph is paused, a move or a merge waits or a recovery has a mark, and names what ends them. [AGENT CHOICE: removing-a-graph]

**The small status** is one symbol in the toolbar of every screen of a synced graph, so that it takes no space on a phone, and quiet while nothing goes on. Each state has a symbol of its own, since color alone doesn't reach everyone. A tap shows the details: one line, the problems with their codes, the files on their way, the last look, and the other devices.

- **Red** is for what someone has to do something about, and grey for what passes by itself or was chosen, such as a lost connection, a pause or a running repair.
- **If there are several problems,** a red one comes first. [AGENT CHOICE: small-status-colors]
- **If no engine runs** for more than a few seconds, or syncing isn't set up here, it is red, since the edits then reach no other device.
- **After a day of failures** it is red for whatever reason, since a mistyped address looks like a lost connection too. The time during which the graph was paused or stopped by a mark doesn't count. On a Mac, neither does a time of more than half an hour in which the service tried nothing, since the Mac slept or the service didn't run. [AGENT CHOICE: failures-of-a-sleeping-mac] Otherwise a Mac that lost its connection before a weekend asleep would be red when it wakes. Nothing of such a time counts, since a sleeping Mac wakes now and then for a try, and those parts would add up. So a failure is red after a day in which the Mac was awake. [AGENT CHOICE: failures-of-a-sleeping-mac] Of each time in which the iOS app wasn't open, background refreshes included, only the first six hours count. [AGENT CHOICE: failures-of-a-closed-app] Otherwise an app that was left without a connection would be red when it is opened days later. If nothing of it counted, a failure that lasts would hardly ever be red in an app that is open for a few minutes each day. [AGENT CHOICE: failures-of-a-closed-app]
- **Files that alone get no answer,** while discovery works, stay grey. [AGENT CHOICE: errors-of-downloads] The edits are safe and arrive meanwhile. The app's background sync fetches no files, so a red line would stay there although it may no longer be true. [AGENT CHOICE: errors-of-downloads]
- **The line and the symbol follow the same state,** so the symbol never shows a graph as up to date when the line doesn't.
- **"Up to date, 1 minute ago" speaks of what this device knows:** nothing waits to be sent, and the time is that of the last complete look. It claims nothing about other devices.
- **If the last complete listing lacked changes that this device holds, the line says so,** also after the notice was dismissed: dismissing hides the notice, not the state. [AGENT CHOICE: small-status-line]
- **While a pause or a recovery lasts,** the line names it. [AGENT CHOICE: small-status-line]
- **Files are named by a link to their node,** since they have no names. [AGENT CHOICE: small-status-line]
- **The service's code decides and words it,** for the app and for `ge sync status`, so that neither has rules of its own.

**Files above 20 MB that wait for Wi-Fi** before they are sent are a line of the status, such as "3 changes wait for Wi-Fi because of 1 large file (340 MB)", and the symbol is grey. [AGENT CHOICE: large-uploads-wait] The details, the sync settings and the screen of an action that runs have a button that sends them over mobile data, with their size. [AGENT CHOICE: large-uploads-wait] The text beside it says that an import waits as a whole. [AGENT CHOICE: large-uploads-wait] It asks nothing more, since it says how much it sends. [AGENT CHOICE: large-uploads-wait] A file that was added seconds before goes too, and can be missing in that size. [AGENT CHOICE: large-uploads-wait]

**Keeping all files** on this device is off by default. It covers replaced versions too, so that a backup made on this device is complete. Turning it on says how much is to be downloaded, and warns if that doesn't fit on the disk. It isn't refused then: the engine stops in time (see Blobs: Wants and pins), and the user can make space later. [AGENT CHOICE: space-left-free] On mobile data and the like, and in Low Power Mode on battery, the files wait (see Blobs: Wants and pins), and the app asks whether to wait or to load them now. `ge sync all-files` only says that they wait. [AGENT CHOICE: loading-anywhere] While files wait, the sync settings offer the same question again. [AGENT CHOICE: loading-anywhere] `ge` has no command for keeping single nodes or for removing files. [AGENT CHOICE: pinning-commands]

**Keeping a node** (see Blobs: Keeping nodes). In a synced graph, the menu of a node has "Keep on this iPhone", or iPad or Mac, with a tick while the node is on this device's list. [AGENT CHOICE: keeping-in-the-app] It offers the depths in words: “Only this”, “This and what it links to”, and “One step further”. [OPEN: depths-to-offer]

- Before it is turned on, the app says how many files and bytes the node covers and how much of that is still to be downloaded. On mobile data and the like, and in Low Power Mode on battery, it asks whether to wait or to load them now, as for all files. [AGENT CHOICE: keeping-in-the-app]
- **The sync settings list the kept nodes,** each with its depth, its size and with "all here" or "12 of 214 to come", so that somebody sees before a flight what is missing. `#offline` is a row like the others. Taking it off turns it off for this device alone, and the menu of the tag turns it on again. [AGENT CHOICE: keeping-in-the-app]
- **A file that isn't here** is shown with its size, the reason why it doesn't come, such as no connection or the wait for Wi-Fi, and the button that keeps its node. [AGENT CHOICE: keeping-in-the-app]

**Removing downloaded files** (see Blobs: Removing downloaded files). On an iPhone and an iPad, the sync settings say how much space the files take, and have the button "Remove downloaded files…".

- **Its question says that the bucket may then have the only copy** of a file, and that turning on "Keep all files" on a Mac guards against that.
- **Before the bucket is deleted,** the graph has to be moved, or "Keep all files" turned on until all files are here. This question says so, and so does the one before this device is retired, since retiring fetches no file. [AGENT CHOICE: freeing-space-in-the-app]
- It also says how much can go at most, that what is kept or isn't in the bucket stays, and, if sync is failing, since when. The bucket is asked only afterwards, so the size is an upper bound. [AGENT CHOICE: freeing-space-in-the-app]
- At the end, the app says how many files and bytes went, and how many stayed for which reason, also if the user has left the screen meanwhile. [AGENT CHOICE: freeing-space-in-the-app]
- The errors `not-enough-space` and `disk-full` lead to this button, since nothing is removed by itself. [AGENT CHOICE: freeing-space-in-the-app]