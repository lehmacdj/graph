# Commands and configuration

## Opening and creating graphs

- A directory that contains `graph.sqlite3` is a SQLite graph. Any other directory is a node-file graph. `ge <dir>` opens either.
- `ge --new --sqlite <dir>` creates an empty local graph, with its graph id and device id, in a missing or empty directory, or one that holds only what an interrupted creation left (see Local database: Schema). Where a finished graph is, it opens that graph and changes nothing. If two programs create a graph in one place at once, the first one's graph is never changed. The other opens it or fails with `graph-exists` or `target-exists`. `--new` doesn't go with `--dry-run`, since a graph would have to be made first. It writes operations from its first command. `--sqlite` without `--new` is refused.
- `ge --import-node-files <src.g> <dir>` imports a node-file graph (see Imports, types and migration).
- `fsck` on a SQLite graph checks the database, its log, the tables against the log, and the files of data. It changes nothing, names what helps against the damage it finds, and says what it could not check. Damage makes it fail, and so does a main part that it could not check (`check-incomplete`). Files that a synced graph hasn't downloaded are only listed. It can't notice a mistake in `ge`'s own merge rules, a last change that vanished without a trace, or a wrong sync state. [AGENT CHOICE: fsck-of-sqlite-graphs] It checks a copy of the database, which it makes in the directory for temporary files in one short read, since a check in place would keep one long read open while other programs write. [AGENT CHOICE: fsck-of-sqlite-graphs] It reads and hashes every file of data each time, not only with an option, since nothing else notices a damaged file. [AGENT CHOICE: fsck-of-sqlite-graphs] So it takes long with many files, and needs room for the copy. [AGENT CHOICE: fsck-of-sqlite-graphs] `fix` is for damage between node files: on a SQLite graph it repairs nothing and says so.

## How `ge` behaves

**Changes.** Each command is one transaction and one change, in local and synced graphs alike. Each command in a `;` sequence is a change of its own. `at p cmd` makes one change for each target (see Operations). Making sure that the system nodes exist is a change of its own. A command that changes nothing writes no operation.

**Transactions.** No transaction waits for the user, the network, a blob, an editor or a slow reader of the output (see Local database). `ge` prints a command's output after its transaction ends. It fetches URLs, asks questions, and reads, hashes and stores files before the transaction. `vi` reads and writes in separate transactions. If a command is run again because a blob was missing, only the output of the last run is printed.

**Writing.** Before any work, and at the start of its transaction, a command that may write checks that it may write. This includes dry runs and commands that turn out to change nothing. `ge` checks before it reads files, asks a question, fetches a URL or starts an editor. Writes are refused during maintenance (`graph-in-maintenance`), and when the schema is newer than `ge` knows (`newer-database`). In the second case, opening the graph is refused too, even for reading. For writers that wait for a large change, see Writing and applying changes. A command that only reads never waits for a writer. `ls` and `cd` with a URL in their path may import it, so they count as commands that write.

**Reading during maintenance** goes on. `ge` warns once that what it reads may be incomplete, and adds no missing system nodes. A graph that is being removed (`removing`) is the exception: nothing opens it any more but `ge backup`.

**`--dry-run`** runs each command in a transaction that is rolled back, and prints what it would have changed. A request to download a blob that the command needs is kept, since it isn't an edit. `vi` writes nothing.

**`vi`** gives the editor a temporary copy of the data. It stores what the editor saved, byte for byte, except for data of the type `text/noeol` (see Imports, types and migration: Text without a final newline), even if the editor fails or is interrupted. Removing the file removes the data. If the data can't be stored, for example because maintenance started meanwhile, `ge` keeps the saved file in `unsaved/` in its data directory (`$XDG_DATA_HOME/ge`, by default `~/.local/share/ge`). The error says where it is (`vi-edit-kept`).

**`ge backup <graph> <new directory>`** copies a graph that is in use (see Rebuilding and recovery: Backups).

**Missing data** is fetched through the sync engine (see Processes on one device). The error codes are `sync-service-not-running`, `sync-service-stopped`, `blob-download-failed` and `blob-download-timeout`. The message also has the blob's hash.

**Warnings when `ge` opens a synced graph:**

- No engine runs, so nothing syncs. The warning says how many changes wait to be sent, also if there are none (above 100,000 it says "at least 100000"), and names `ge sync status` (`sync-service-not-running`). If the device is retired, it says so instead, and names `ge sync rejoin <dir>`, except for the cases of `move-pending` and `remote-changed` below, which come first. If the graph is paused, it says since when, and names `ge sync resume <dir>`. It names that command too if the entry has a recovery's mark. [AGENT CHOICE: recovery-marks] If a move or a merge waits, it says so (`move-pending`). [AGENT CHOICE: place-in-the-entry] If the entry names another place than the database, it names both and the ways out, as the engine would (`remote-changed`, see Rebuilding and recovery: The place of a graph). [AGENT CHOICE: remote-changed] A local graph with an entry gets these last two warnings too. If the configuration has no entry for the graph, it says that syncing isn't set up for it on this device, and names `ge sync add <dir>`. For all of these, `ge` reads the service's configuration file (see Sync configuration), only when no engine runs, and never writes it. It compares directories with symbolic links resolved. If it can't read the file, it gives the ordinary warning. The database doesn't record a pause, since the two could then disagree. With an engine running, the notice says that the device is retired.
- This device's clock differs from the object storage's by more than half of `maxDrift`. The warning says by how much it is ahead or behind, and that edits made here will show a wrong time (`clock-offset`).
- The engine recorded an error (`sync-error`).
- There are notices, each with `ge sync dismiss <dir>` as the way to dismiss them (`sync-notice`). A notice of an invalid change also says how many there are (`invalid-changes`).

## What `ge` and the app show

- **Times.** Lists show a node's modification time, with a dot if it differs from the creation time: `2025-03-14•`. They don't show both times by default. A node without a known time shows none. How times come about is in Merge semantics. The app can sort by creation time or by modification time, and reads both with the node. Nodes made in the app have times too.
- **Finding nodes by date** with `%created(…)` and `%modified(…)`, with ranges, in local time and with `Z` for UTC, comes later, as does date parsing. So does the path language in the app, which has no date search.
- **Node-file graphs** go on reading and writing the date tree while they can be edited.
- **Labels, stubs, conflicts and types** are shown as the earlier chapters say. The app shows plain labels with the same text as one group, also while the text isn't on this device, since twins are matched by hash.
- **Data that is not on the device** is shown in the app as available remotely until it arrives.

## `ge sync`

Everything that sets up syncing on a Mac is `ge sync <command>`, or the same action in the app. `ge` runs the `graph-syncd` executable for each command. Its parser defines the commands, and it shares the code that carries them out with the app. Only engines read credentials, and a program while it looks into the bucket itself (see Credentials). The CLI never runs an engine, and never reads a credential or a key.

**Running it.** Before anything else, `ge` replaces itself with the executable, with `ge sync` as `argv[0]`. The working directory, environment, standard streams and exit status are unchanged. The program uses `argv[0]` in its usage and errors, so they say `ge sync`.

`ge` finds the executable in this order:

1. `$GRAPH_SYNCD`, if it is set, for tests and for running a build directly.
2. The target of the symbolic link `~/Library/Application Support/graph-syncd/program`, which the app maintains (see Processes on one device). `ge` resolves the link first, so that the program runs from inside its bundle.

If it finds none, it fails with one of these errors:

```
ge sync: the sync service, graph-syncd, isn't installed on this Mac (sync-service-not-found): open the Nodal app and turn the sync service on in a graph's sync settings
ge sync: the sync service, graph-syncd, isn't at <target>, where <link> leads (sync-service-not-found): open the Nodal app and turn the sync service on in a graph's sync settings
ge sync: there is no graph-syncd at <path>, which GRAPH_SYNCD names (sync-service-not-found)
```

If the executable is there but can't be run, the code is `sync-service-not-started`.

A graph directory named `sync` is written `./sync`. Elsewhere on the command line, a bare `sync` is refused (`graph-named-sync`). `ge --help` has the line `ge sync <command> sets up syncing on this Mac; ge sync help lists the commands.`

The service ships only with the app, so `ge` can sync only while the app's service is installed. A single sync from the CLI without the service may come later.

**Commands.** `--endpoint`, `--bucket`, `--prefix` and optionally `--region` together are the **remote options**.

| Command | What it does |
|---|---|
| `set-credentials [--endpoint <url> --bucket <name>] [--access-key-id <id>]` | stores the credentials of a bucket (below) |
| `add <dir> [remote options] [--yes]` | syncs a SQLite graph, switching a local graph to synced. It refuses if the bucket already holds the graph. For one that is synced already, such as a [backup](rebuilding-and-recovery.md#backups), it only writes the configuration entry [AGENT CHOICE: directory-copies] |
| `join <dir> <graph id> [remote options]` | makes a missing or empty directory a new device of that graph (see Rebuilding and recovery) |
| `join --merge <dir> <graph id> [remote options] [--yes]` | merges the graph at `<dir>`, local or synced, into that graph (see Rebuilding and recovery) |
| `status [<dir>]` | shows the state of all graphs, or of one (below) |
| `dismiss <dir>` | dismisses the notices of a graph |
| `repair <dir> [remote options] [--yes]` | puts back into the bucket every change and file that this device holds and the bucket lacks. With the remote options of another bucket, it moves the graph there, after a question (see Rebuilding and recovery: Moving a graph) [AGENT CHOICE: look-before-leaving] |
| `rebuild <dir>` | computes the tables again from the log (see Rebuilding and recovery) |
| `retire <dir> [--force]`, `retire <dir> <device> [--yes]` | retires this device, or another one (see Retiring, pausing and rejoining) |
| `rejoin <dir>` | gives this database a new device id, so that a retired device syncs again (see Retiring, pausing and rejoining) |
| `pause <dir>`, `resume <dir>` | stop and resume syncing, keeping the device's id and membership (see Retiring, pausing and rejoining) |
| `all-files <dir> on\|off` | keeps every file on this device, or stops doing so (see Settings in the app) [AGENT CHOICE: pinning-commands] |
| `help` | lists the commands |

`run` and `print-plist` are for launchd and tests, and are not in the help. So are the options `--config <file>`, `--credentials-file <file>` and `--keys-file <file>` (credentials and graph keys from a file instead of the Keychain) and `--no-launchctl`. With them, messages name the file and not the Keychain.

`ge blob gc`, a later command that deletes unused blobs, is a `ge` command and not a `ge sync` command (see Blobs).

A command in a message that the user may run, in a shell or in `ge`, stands between backticks, on one line and quoted so that it runs as it is: a key of the terminal can then paste it at the prompt. A command with a placeholder, such as `<dir>`, gets none, and neither does the bare name of a command.

Errors are readable sentences with their code in parentheses, and Keychain errors also have the raw `OSStatus`. The repair and the recovery commands wait for the outcome and show progress. So does `join`, until the whole history is read. Interrupting one stops only the waiting, and it says that the work goes on. A recovery that hasn't done its local step gives up instead, and says that nothing was changed. After 100 seconds without progress, a command gives up waiting. Parts of a file that go up or arrive count as progress (`upload_progress_ms`). It then says why, and that the work goes on (`stopped-waiting`). If no engine runs, the command says that the work finishes when the sync service runs (`sync-service-not-running`). Retiring and rejoining are different: they end with their command.

**Exit statuses:** 0 if the work is done, or finishes later without the command; 64 (`EX_USAGE`) for a mistake in the arguments; 130 if the command was interrupted; and 1 for everything else, also if the user answers a question with no, or if the command gives up waiting.

**Questions.** `--yes` answers the question of a merge or a move, also the one that `ge sync repair` asks when the entry already names another bucket. It also answers the question that `add` asks (below). Without a terminal and without `--yes`, these commands refuse with `needs-confirmation` and change nothing. They refuse before they look at the old bucket, since the look already asks the engine for a repair. The refusal names both places. `--yes` also agrees to what a second look finds, if something arrived between the look and the step. What each look finds is printed.

**`add`** makes the graph synced (see Local database and Encryption), writes its configuration entry, and posts the configuration notification. It prints the graph id, and how another device joins it. The remote options are required unless the graph is configured already. If the endpoint needs credentials and none are stored for the bucket, `add` asks for them on a terminal, as `set-credentials` does. Otherwise it warns with `no-credentials`. `join`, `join --merge` and a move with `repair` ask in the same way for those of the bucket that they go to, but without a terminal they refuse with `no-credentials`, since they have to read that bucket first. They ask before the look at the old bucket and the confirmation, so the credentials stay stored if the user then declines. [AGENT CHOICE: credentials-per-bucket]

**If the bucket already holds a graph of this id,** and `<dir>` is a local graph, `add` refuses before it changes anything, and prints the command that merges this copy into it. That happens when a local graph was copied and the other copy was added first:

```
ge sync: the bucket already holds graph 5e0c…, so another copy of it was added before (graph-already-exists). To merge this copy into it, which can't be undone, run:
  `ge sync join --merge ~/graph 5e0c1f2a9b3d4c6e8f7a1b2c3d4e5f60 --endpoint … --bucket graphs --prefix main`
```

`add` looks with one listing of `<prefix>/<graph id hex>/`. If there are no credentials for the bucket yet, it asks for them first on a terminal. If it can't look, because the bucket can't be reached, there are still no credentials, or the provider refuses them, it goes on and prints the reason, and the engine's [first-sync check](encryption.md#keys-when-a-graph-is-first-synced-joined-or-merged) stops the graph later. [AGENT CHOICE: first-sync-pending] The same merge command then works.

The database doesn't record the region. `ge sync add` without remote options takes the one of another entry with the same endpoint and bucket, and otherwise `auto`. Where a message suggests remote options and the region isn't known, it says to add `--region` if the bucket needs another one than `auto`.

A graph that is synced already isn't refused, for example a backup, or the same directory added again after a crash. `add` then changes only the configuration, and a paused graph stays paused. [AGENT CHOICE: directory-copies] Without remote options, it takes the bucket that the graph's database records, if the directory has no entry yet.

**If the entry names the same graph in another bucket,** `add` without remote options leaves the entry as it is, and names both buckets and the way out: a backup from before a move was probably put here (see Rebuilding and recovery: The place of a graph). With remote options, it writes the bucket that they name. If that is another one than the graph synced with, nothing is sent until the user runs `ge sync repair`. [AGENT CHOICE: remote-changed] To move a graph, `ge sync repair` with the new remote options is better, since it looks at the old bucket first, and `add` says so. If another entry's database has the same graph id and another bucket, `add` says this too, since the two won't exchange edits. [AGENT CHOICE: remote-changed]

**If the directory holds another graph than its entry names,** a backup from before a merge was probably put here. `add` names both graphs and the merge, and asks whether to sync this one as a graph of its own. The default is no, which changes nothing, and `--yes` answers yes, for scripts.

```
$ ge sync add ~/graph
~/graph holds graph 5e0c…, but its configuration names graph 91d2…
If 5e0c… was merged into 91d2…, answer no and run this, or its edits reach no device that has merged:
  `ge sync join --merge ~/graph 91d27f3c5b8a4e60a1c4d7e2f9b03586 --endpoint … --bucket graphs --prefix main`
Sync 5e0c… as a graph of its own instead? [y/N]
```

**While a move or a merge waits,** `add` removes the entry's origin only as the user's own decision: after a yes to this question, or if the remote options name another bucket than the entry. If the step to the new place was done while it asked, it changes nothing and fails with `configuration-changed`. A database that is still joining is the exception: it doesn't ask, since the origin can't mean it. On a local graph it refuses with `move-pending`. It would otherwise make the graph synced under a new device id before it changes the entry, and the merge would be forgotten. [AGENT CHOICE: place-in-the-entry]

It refuses these:

- a node-file graph (`not-a-sqlite-graph`). The error names `ge --import-node-files`.
- a directory that doesn't exist (`no-graph-directory`). The error names `ge --new --sqlite` and `ge sync join`.

It warns about a folder that macOS protects from background programs. On a Mac, graphs belong outside such folders, for example in `~/Graphs` (see Processes on one device).

```
$ ge sync add ~/graph --endpoint https://0123abcd.r2.cloudflarestorage.com --bucket graphs --prefix main
No credentials for bucket graphs are stored on this Mac yet.
Access key id: 3c1f…
Secret access key:
Stored the credentials 3c1f… for bucket graphs in the Keychain
Switched ~/graph from local to synced
Syncing ~/graph (graph 5e0c1f2a9b3d4c6e8f7a1b2c3d4e5f60) with https://0123abcd.r2.cloudflarestorage.com bucket graphs prefix main
On another device: ge sync join <dir> 5e0c1f2a9b3d4c6e8f7a1b2c3d4e5f60 --endpoint … --bucket graphs --prefix main
```

**`join`** checks `devices/v1/directory` and the graph's key before it changes anything, so a mistyped id doesn't create an empty graph. If the directory is absent, it refuses:

```
ge sync: graph 5e0c… has nothing at https://… bucket graphs prefix main (graph-not-found): check the id (ge sync status on a device that syncs it shows it), or wait for a syncing device to repair a temporarily missing directory
```

If the directory object is damaged or fails to open under the key, it refuses with `invalid-directory`, and it refuses a missing key with `key-not-here` as Encryption says. Remote options are required for a new directory. `--merge` is required if `<dir>` already holds a graph (`merge-needed`), since a merge can't be undone.

**`status`** shows, at the top:

- whether the app's service is installed, and whether launchd has it loaded;
- for each bucket of a configured graph that needs credentials, `stored for <access key id>`, read from the item's attributes only, or `none` with the `ge sync set-credentials` command that stores them, and never the secret;
- the configuration file.

For each graph, it shows:

- its graph id, whether its engine runs, and its last error;
- which recoveries have a mark, and `ge sync resume`; [AGENT CHOICE: recovery-marks]
- a move or a merge that waits, with both places (`move-pending`); [AGENT CHOICE: place-in-the-entry]
- the places of the entry and the database if they differ, with the ways out (`remote-changed`); [AGENT CHOICE: remote-changed]
- for an entry whose directory holds no graph, the `ge sync join` to run again; [AGENT CHOICE: place-in-the-entry]
- `paused since <date>` for a paused graph. For a retired one, the retirement and `ge sync rejoin` stand in place of the other reasons why it doesn't sync;
- how many changes aren't sent, how many are invalid, and whether a long write is running;
- a repair or a join in progress, with how many segments are read;
- how many changes wait for an update;
- how many changes the bucket lacks, how many of them this device holds, when this was last checked, and `ge sync repair` (see Discovery and upload: What the bucket lacks);
- the clock offset;
- its notices and other problems, each as a line that begins with `problem:` and ends with its code;
- the size of the log, such as `log: 412,118 changes, 27 MB`;
- its key id and whether the key is needed (see Encryption);
- its devices, and when each last synced (below).

With a `<dir>`, it shows only that graph, even if it isn't configured.

**The device list,** here and on the sync page, has a row for every device in the `device` table, with its label (see Devices and the directory) and "synced" with how long ago. A row also says "behind" if this device holds every change that the device's last ids name, and following the previous ids from them doesn't reach every last id that this device would write itself. If it lacks one of them, or if the way back meets a change that waits for an update, it can't tell. Otherwise it claims nothing, since the other device can still lack an earlier change. [AGENT CHOICE: device-list-behind] So it never says that a device is up to date: someone who relied on that could discard the only complete copy. [AGENT CHOICE: device-list-behind] For this device it says how many changes aren't sent, and how many of them wait for a file, also if that file belongs to a version that isn't current any more. [AGENT CHOICE: files-beside-changes] This device comes first. Devices that have been silent for 30 days are shown as inactive. [AGENT CHOICE: inactive-after-thirty-days] Retired devices come last, as "retired <date> from <label>", and the app's page collapses them.

**`retire` and `rejoin`.** `retire` takes another device as a prefix of its hex id with at least 6 digits, which is the length of the short id, or as its exact name, both without spaces around it. If several devices match, it refuses and lists them. It refuses this device's own id, and names the form without a device. `--force` is refused with a device, and `--yes` without one. Retiring another device asks for confirmation on a terminal, or takes `--yes`: the device stops syncing when it next connects, can rejoin as a new device, and keeps its changes made since. It also says that retiring doesn't remove the device's access, so a device being given away must be erased or have its bucket credential revoked. Both commands wait for the engine's outcome, and fail with `sync-service-not-running` if no engine runs. The app's sync page has the same actions and confirmations.

## Credentials

The credentials are an access key id and a secret. On Azure, the secret is the SAS, and the id is the name of its stored access policy, which the program reads from the SAS (`si`), so only the SAS is asked for. [AGENT CHOICE: azure-credentials] A SAS is part of a request's URL. So no error, log or status ever shows the query of a URL. Each device has its own bucket token, so each can be revoked on its own. The token gives access only. It isn't an encryption key, and nothing is encrypted more than once for it (see Encryption). It must allow reading, listing and writing. A device stores credentials for each bucket, which is an endpoint and a bucket name, so graphs in one bucket share them. A token may be limited to one bucket, and a move needs the old and the new bucket at once. [AGENT CHOICE: credentials-per-bucket]

The credentials of a bucket are one generic password item in the data protection keychain:

| Field | Value |
|---|---|
| `kSecUseDataProtectionKeychain` | `true` |
| `kSecAttrAccessGroup` | `YJTZ9H869C.io.github.lehmacdj.graph` |
| `kSecAttrService` | `io.github.lehmacdj.graph-syncd` |
| `kSecAttrAccount` | the endpoint, a space, and the bucket, as the configuration entry has them |
| `kSecAttrGeneric` | the access key id, in UTF-8 |
| `kSecValueData` | the secret, in UTF-8 |
| `kSecAttrAccessible` | `kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly` |

Nodal, on iOS and as a Mac Catalyst app, and `graph-syncd.app` list the group in `keychain-access-groups`, and their provisioning profiles authorize it. A Mac Catalyst app can use no other keychain, so this group is the only way for them to share the item.

The secret is read by engines (the app's on iOS, `graph-syncd` on a Mac), and by a program while it looks into the bucket itself, to list the graphs there or to join one. The Mac app is such a program too. To show the access key id, it reads only the attributes. `ge` is not signed, so it can't use this keychain. It runs `graph-syncd set-credentials` instead.

**`set-credentials`** stores the credentials of the bucket that `--endpoint` and `--bucket` name. Without them, it takes the bucket of the configured graphs, if those that need credentials all use the same one. Paused graphs count too. Otherwise it refuses with `which-bucket`, and lists them, or says that both options are needed if there are none. [AGENT CHOICE: credentials-per-bucket] It replaces what is stored for that bucket and touches no other. On a terminal, it asks for the access key id, unless it is given, and then for the secret, without showing it. Otherwise `--access-key-id` is required, and the secret is read from standard input. It stores the item, posts the configuration notification, and prints `Stored the credentials <id> for bucket <bucket> in the Keychain`. Its errors use the `SecBase.h` constants:

- `errSecMissingEntitlement` (-34018): `this graph-syncd isn't signed with the Keychain group that the sync service uses (keychain-group-missing, OSStatus -34018): use the graph-syncd.app that Xcode builds, with its provisioning profile`
- `errSecInteractionNotAllowed` (-25308) and `errSecNotAvailable` (-25291): `the Keychain of this Mac isn't available (keychain-not-available, OSStatus …): log in at the Mac's screen first`
- any other status: `can't store the credentials in the Keychain: <SecCopyErrorMessageString> (keychain-error, OSStatus <n>)`

## Sync configuration

`graph-syncd` keeps its configuration in `~/Library/Application Support/graph-syncd/config.json`, outside the graphs. It is a list of graph directories, each with:

- the directory's path, with symbolic links resolved and spelled as the file system has it. Two paths name the same graph if they lead to the same directory, whatever their links and capitals, and one directory has only one entry;
- `graph`, the id of the graph that the directory syncs with, in lowercase hex. It is required, so an entry without it can't be read (see below); [AGENT CHOICE: place-in-the-entry]
- an endpoint URL, a bucket, a region (`auto` for R2), and a prefix (see Object storage). With the graph id, the endpoint, the bucket and the prefix are the [place](rebuilding-and-recovery.md#the-place-of-a-graph) of the graph;
- `origin`, only while a move or a merge waits: the place that the database comes from, the place that it goes to, the database's device id, whether it is a move or a merge, and for a merge the key id of the target; [AGENT CHOICE: place-in-the-entry]
- `recoveries`, a list of the marks of recoveries that are waiting, running or interrupted, each with a random `id`, its `kind` (`rebuild`, `merge` or `move`) and the date `since` which it is there. The list is absent if it is empty. A mark of a kind that a program doesn't know counts like any other. The service runs no engine for an entry that has a mark or is paused; [AGENT CHOICE: recovery-marks]
- `pausedSince`, the date since which the graph is paused, in ISO 8601 with seconds and a zone. Fractions of a second are accepted. Its presence is the `paused` flag, and it is absent while the graph isn't paused. `ge sync pause` sets it.

**Each entry is read by itself.** One that can't be read, for example because a field is missing, doesn't affect the others. The service runs no engine for it, and `ge sync status` shows it as a problem of its directory, whose text names `ge sync add` (`unreadable-entry`). If a directory has a readable entry beside one that can't be read, neither counts: no engine runs for it, and the status shows it once. A program that rewrites the file keeps it as it is, after the readable ones, until `add`, `join` or `join --merge` replaces it, or a `resume` that ends a merge. A pause or a mark in it is lost then, and only fields that the program doesn't know are kept, since nobody can tell what a broken entry meant. The command says so (`stop-lost`). If a region is lost with it, the command names it, and the command that sets it again (`region-lost`).

An entry of a graph that isn't used any more can stay paused. No command removes one, but the user can delete it from the file, also one with an origin whose directory holds no graph any more.

A program that rewrites the file keeps every field that it doesn't know, in an entry and outside of them, so an older program doesn't undo what a newer one wrote. An entry that is replaced, also by a move or a merge, passes them on. If several entries for one directory become one, the first wins where they differ.

An endpoint may also be a `file:` URL of a local directory that holds buckets. It behaves like object storage, conditional writes included. Tests use it to sync processes on one machine without a network.

**On iOS,** the app keeps the same file in its own Application Support directory, and runs the service's code itself while it runs. An entry there names its graph relative to that directory, since the path of the app's container can change. No other program uses these graphs. So a mark that is there when the app starts belongs to a recovery that was interrupted: the app removes the marks by itself, and a pause of the user's stays. [AGENT CHOICE: ios-configuration-file]

**The file's lock.** A program that changes the file holds a lock on it from reading to saving, so that no change is lost between two programs. It never waits for an engine lock meanwhile. A command asks its questions, those for credentials included, before it takes the lock, and looks again under it at what they rest on. So a terminal that is left open keeps nobody waiting. `add` and `join` then hold it until the entry is written, their requests to the bucket included, and `repair` holds it while it asks for the repair. A move and a merge hold it from their check under the engine lock until the entry is written. Whoever starts an engine holds it during the step to a new place, which can take seconds on a large graph. Other commands that change the configuration wait for that, also those for other graphs, and say after a second what they wait for. An engine whose entry has an origin waits too before it starts, for as long as a bucket takes to answer such a command. [AGENT CHOICE: recovery-marks]

**Reloading.** Whoever changes the configuration or the credentials then posts the Darwin notification `io.github.lehmacdj.graph-syncd.configuration-changed`. The service registers for it before it first reads either, then reads both when it starts and after each notification. It handles a burst of notifications together. It also watches the configuration file for changes, which the system reports, and handles them in the same way. So it notices an edit by hand, and a program that was killed before it posted. [AGENT CHOICE: configuration-watched] Then it makes its engines match:

- If an entry is gone, paused, marked or changed, it stops its engine, after flushing it.
- If an entry is neither paused nor marked and has no engine, it starts one, which waits for the graph's lock. If the entry has an origin, the step to the new place comes first (see Rebuilding and recovery: The place of a graph). The engine then counts as started with the entry that the step has left, so the step doesn't stop it. [AGENT CHOICE: place-in-the-entry] The service looks again whenever an engine has ended that it stopped or that let go because its entry had changed, but not after one that ended for another reason, such as a newer database. Such an engine no longer counts as the entry's engine from before it lets go of the lock, so the notification that `ge sync resume` posts always starts a new one. [AGENT CHOICE: recovery-marks]
- If the directory at an entry's path isn't the one that its engine has open, for example after the user moved it away and joined again, it stops that engine and starts one for the directory that is there. `join` posts the notification when the graph is there.
- If the credentials changed, it restarts each engine whose bucket needs them. If it can't read them, it logs that, and the engines go on with those they have.

The service keeps running when nothing is configured. No command restarts it through launchd. A program that runs a recovery stops the engine of only that graph, while the others go on syncing.

## Settings in the app

The app has one screen with the sync settings of a graph, on iOS and on the Mac. On the Mac, it carries out its actions with the same code as `ge sync`, through the service's configuration. On iOS, it uses the embedded engine. Its sections are:

- **Graph:** its id and mode, and "Enable sync".
- **Object storage:** the endpoint, bucket, region and prefix. On a Mac, these are the graph's entry in the service's configuration. Changing the bucket of a synced graph moves it, as `ge sync repair` with remote options does.
- **Credentials:** the access key id and the secret for the graph's bucket. The screen says "Not set: enter the access key id and secret of your bucket", or "Saved on this device for <id>; leave empty to keep them". After they change, iOS restarts its engine, and the Mac posts the configuration notification.
- **Sync service** (Mac only): whether it is installed and running, with "Turn on" and "Turn off" (see Processes on one device). "Enable sync" and joining a graph turn it on too, after saying so.
- **Status and notices:** what `ge sync status` shows for the graph, from the same code. Notices can be dismissed.
- **Devices:** the devices, with their actions to retire, rejoin, pause and resume. "Rejoin as a new device" is offered on a retired device, and where an error names it. On iOS there is also a field for this device's name (see Devices and the directory, and Retiring, pausing and rejoining).
- **Keep all files on this device** (below).
- **Keys:** showing the graph's key code after device authentication (see Encryption).
- **Recovery:** rebuilding, merging into another graph and, for a synced graph, repairing the bucket. Each asks for confirmation and says what it does (see Rebuilding and recovery).

**Joining a graph.** Where the app opens and creates graphs, it also offers "Join a synced graph". It asks for the object storage and the credentials as above, shows the graphs that it finds under the prefix, and creates the chosen one in a new directory, with the same code and checks as `ge sync join` (see Rebuilding and recovery: New devices). It stores the credentials only after the bucket has accepted them, since another graph may already use that bucket with good ones. If the graph's key isn't on the device, it says that the key may still arrive through the iCloud Keychain, and takes the key code. The graph's id can also be entered. [AGENT CHOICE: join-in-the-app]

**Removing a graph from this device.** In the sync settings of the open graph, the app offers "Remove from this device" for every SQLite graph. The bucket and the other devices keep everything. A graph of node files has no such action, since its folder may be in iCloud Drive, where deleting it deletes it on every device. The app can forget such a folder instead, which leaves the files alone: it remembers only the one that is open, and the folder button closes and forgets it.

- **A synced graph:** the app first asks. The question names the bucket that everything is sent to, and says that if the graph has moved to another one, this device should move there first. Then it retires this device as "Retire this device" does, so every change and file is sent first (see Retiring, pausing and rejoining: Retiring this device), and deletes the local copy.
- **If not everything can be sent,** it says how many changes and files are only on this device, and asks a second time. Changes that a complete listing didn't find in the bucket (`missing_changes`) and that this device holds count as only on this device, also if they were sent once. [AGENT CHOICE: removing-a-graph] If the user agrees, it retires this device as `--force` does, so that the other devices don't go on showing it, and deletes the local copy. If this device couldn't be retired, it says that the other devices go on showing it, and that it can be retired from one of them. If the user declines after this device was retired, the graph stays, and the app says that it no longer syncs and offers to rejoin. [AGENT CHOICE: removing-a-graph]
- **A graph that isn't synced:** the app says that this may be the only copy, and the user types the graph's name.
- **Before it deletes,** the app stops the graph's engine with a mark of its own kind in the configuration entry, as a recovery does, and takes the engine lock. It notes in a file of its own which directory it removes, by path and by the directory's identity (device and inode number). In one transaction, it looks once more that nothing was added since the question, and sets `maintenance = 'removing'`, so that no program can write to the graph any more. If something was added, it begins again. If `maintenance` is set already, for example to `joining`, no program edits the graph anyway, and the value stays. [AGENT CHOICE: removing-a-graph]
- **Deleting:** the app renames the directory to a hidden name beside it, removes the graph's entry from the configuration, deletes the directory, and removes its note. If it is stopped in between, it finishes at its next start, but only what its note names, and only if that is still the same directory. If it gives up, it clears `maintenance` if that is `removing`, and takes its mark and its note away. A graph marked `removing` without such a note, for example a restored copy, is never deleted: programs say what the mark means, and the app offers to use the graph again, which clears it. If it can't write in the parent directory, it refuses before it asks anything. It deletes only the files of the graph. If the directory holds others, those stay in it, and the app says where. Deleting in place could leave half a graph that looks damaged. [AGENT CHOICE: removing-a-graph]
- **What stays:** the graph's key in the iCloud Keychain, which the other devices need, and the credentials of the bucket. [AGENT CHOICE: removing-a-graph]
- **It refuses** while the graph is paused, a move or a merge waits or a recovery has a mark, and names what ends them. [AGENT CHOICE: removing-a-graph]

**The small status.** While a synced graph is open, the app also shows a small status outside of this screen: when this device last synced, how many changes aren't sent, and any problem, which comes first. It says a problem in a few words, and leaves codes and technical details to the full view, which opens when it is chosen and shows what `ge sync status` shows for the graph. It is red for what someone has to do something about, and grey for what passes by itself or was chosen, such as a lost connection or a pause. If syncing has gone on failing for a day (24 hours), counted from the first failure (`sync_state.failing_since_ms`) without the time during which the graph was paused or stopped by a mark, it is red for whatever reason, since a mistyped address looks like a lost connection too. Files that alone get no answer, while discovery works, are the exception and stay grey. [AGENT CHOICE: errors-of-downloads] The edits are safe and arrive meanwhile. The app's background sync fetches no files, so a red line would stay there although it may no longer be true. [AGENT CHOICE: errors-of-downloads] If no engine runs for more than a few seconds, or syncing isn't set up here, it is red, since the edits then reach no other device. A repair that runs is shown in grey too. If there are several problems, a red one comes first. [AGENT CHOICE: small-status-colors] The service's code decides what the state is and words it, for the app and for `ge sync status`, so that neither has rules of its own. The warnings that `ge` prints when it opens a graph come from other code. They use the same cases, codes and words, which shared test cases check. This status is there before the owner's real data syncs.

The app's large-merge question has the same text as in `ge`.

**Keeping all files.** `ge sync all-files <dir> on|off`, or the switch "Keep all files on this device", sets `meta.pin_all` (see Blobs: Wants and pins). It is off by default. It covers replaced versions too, so that a backup made on this device is complete. Turning it on first shows how much will be downloaded, and how much of it is for replaced versions. Turning it off deletes nothing. Version 1 has no command for pinning single nodes. [AGENT CHOICE: pinning-commands]