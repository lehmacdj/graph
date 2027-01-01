# Commands and configuration

[The document](../../docs/storage-sync-next/commands-and-configuration.md) · [All documents](README.md)

<details><summary>14 of 108 rules have no test</summary>

- It checks a copy of the database, made in one short read, since a check in place would keep one long read open while other programs write. [↓](#no-test-1)
- A node without a known time shows none. [↓](#no-test-2)
- The CLI never runs an engine, and never reads a credential or a key. [↓](#no-test-3)
- A graph of node files has no such action, since its folder may be in iCloud Drive, where deleting it deletes it on every device. [↓](#no-test-4)
- Then the app retires this device, so every change and file is sent first (see Retiring, pausing and rejoining: Retiring this device), and deletes the local copy. [↓](#no-test-5)
- If not everything can be sent, it says how many changes and files are only on this device, and asks a second time. [↓](#no-test-6)
- Changes that a complete listing didn't find in the bucket (`missing_changes`) and that this device holds count too, also if they were sent once. [↓](#no-test-7)
- A graph that isn't synced: the app says that this may be the only copy, and the user types the graph's name. [↓](#no-test-8)
- In one transaction, it looks once more that nothing was added since the question, and sets `maintenance = 'removing'`, so that no program can write to the graph any more. [↓](#no-test-9)
- It deletes only the files of the graph. [↓](#no-test-10)
- If it is stopped in between, it finishes at its next start, but only what its note names, and only if that is still the same directory. [↓](#no-test-11)
- A graph marked `removing` without such a note, for example a restored copy, is never deleted: programs say what the mark means, and the app offers to use the graph again, which clears it. [↓](#no-test-12)
- What stays: the graph's key in the iCloud Keychain, which the other devices need, and the credentials of the bucket. [↓](#no-test-13)
- It refuses while the graph is paused, a move or a merge waits or a recovery has a mark, and names what ends them. [↓](#no-test-14)

</details>

<details><summary>Sections</summary>

- [Opening and creating graphs](#opening-and-creating-graphs)
- [How `ge` behaves](#how-ge-behaves)
- [What `ge` and the app show](#what-ge-and-the-app-show)
- [`ge sync`](#ge-sync)
- [Credentials](#credentials)
- [Sync configuration](#sync-configuration)
- [Settings in the app](#settings-in-the-app)

</details>

## [Opening and creating graphs](../../docs/storage-sync-next/commands-and-configuration.md#opening-and-creating-graphs)

If two programs create a graph in one place at once, <b>the first one's graph is never changed</b>.

- ge: [creates a graph once, when several programs do it at once](../../cli/src/DAL/Log/StoreSpec.hs#L563)
- app: [simultaneous creations](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L178) – One of several programs creates the graph, and the others say so.
- Not checked: The content isn't compared, and in ge the id isn't either.

<a name="no-test-1"></a>It checks a copy of the database, made in one short read, <b>since a check in place would keep one long read open while other programs write</b>.

- **Nothing checks this.**
- Not checked: No test looks for a long read.

<b>It hashes every file of data each time</b>, not only with an option, since damage is otherwise noticed only when a …

- ge: [a file that is missing or damaged, which a copy of it cures](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L854)

It can't notice <b>a mistake in `ge`'s own merge rules, a last change that vanished without a trace, or a wrong sync state</b>.

- ge: [loses sight of the last changes,, in cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L586)
- Not checked: Only the change that vanished is tried.

## [How `ge` behaves](../../docs/storage-sync-next/commands-and-configuration.md#how-ge-behaves)

Each command is one transaction and one change, <b>in local and synced graphs alike. Each command in a `;` sequence is one, and so is each target of `at p cmd`</b> (see Operations).

- ge: [runs tag, mg and a command with a URL in two paths, each as one operation](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2633)
- ge: [makes a change of each command of a line and each target of at, up to one that fails](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2567)
- ge: [is one operation, or none when it fails or only reads](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L285)
- Not checked: Only checked on a local graph.

So <b>questions, downloads, and reading, hashing and storing files come before it, and the output comes after it</b>.

- ge: [fetches a URL before the transaction that imports it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L991)
- ge: [stores what at imports from a URL before the transaction that imports it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1317)
- ge: [leaves the blobs that an :import refused in its transaction stored](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1294)
- ge: [asks about a dualized graph before a URL's transaction, holding up no writer](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L897)
- ge: [prints what a command prints after its transaction, holding up no writer](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L860)

If a command runs again because a blob was missing, <b>only the output of the last run is printed</b>.

- ge: [warns of a path once when the transaction of a command with URLs runs again](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1347)
- Not checked: The test looks at a warning, and not at the standard output. No blob has to be downloaded there.

A command that may write checks that it may <b>before it reads files, asks a question, fetches a URL or starts an editor</b>.

- ge: [refuses :import while the graph can't be written, before it reads a file](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1184)
- ge: [refuses ls and cd of a path with a URL while the graph is maintained, before it fetches](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1332)
- Not checked: Questions and the editor are not tried.

A graph that is being removed (`removing`) is the exception: <b>nothing opens it any more but `ge backup`, and `fsck` as the only command</b>.

- ge: [doesn't open a graph that is being removed](../../cli/src/DAL/Log/StoreSpec.hs#L671)
- ge: [refuses a graph that a newer program removes from this device, also to read it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1456)
- ge: [copies a graph that the app removes, without the mark that says so](../../cli/src/Executable/GraphEditor/BackupSpec.hs#L487)
- ge: [a graph in maintenance: , in cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L871)
- app: [refuses a graph that is being removed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L421) – Nor can it be read.
- app: [opens no graph that is being removed](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L1185) – The store was open already when the removal began. Other maintenance only keeps from writing.
- app: [runs no engine on a graph that is removed](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2666) – The app marks it while it has the lock, for which the service waits.

<b>A dry run keeps its request to download a blob</b> that the command needs, since that isn't an edit.

- ge: [keeps the request for a file that a dry run lacks](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3662)

<b>Their cases, order and words are in `shared/sync-problems.json`</b>, which the tests of both programs read.

- ge: [warns as in the shared case: …](../../cli/src/DAL/Log/SyncWarningsSpec.hs#L63)
- app: [shared cases](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L54)

<b>With no unsent changes, the warning that no engine runs says nothing of them.</b>

- ge: [warns as in the shared case: …](../../cli/src/DAL/Log/SyncWarningsSpec.hs#L63)
- app: [shared cases](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L54)

To say why nothing syncs, <b>`ge` reads the service's configuration file, only when no engine runs, and never writes it</b>.

- ge: [says why the sync service doesn't sync a graph, by its configuration](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3464)
- Not checked: That it doesn't read the file while an engine runs isn't checked.

## [What `ge` and the app show](../../docs/storage-sync-next/commands-and-configuration.md#what-ge-and-the-app-show)

<b>Lists show a node's modification time.</b>

- ge: [lists when nodes were last changed, and with --created when they were created](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1097)
- app: [times follow the nodes](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L577) – Each link shows the time of its node, also while its row stays.
- other check: [check reading, in formalization/import/check.py](../../formalization/import/check.py#L357) – What ge lists at every node, in both graphs. A node has the tags that it had, and maybe more, and stays in the lists that it was in.

They are `--created` and `--modified`, and each names a column: <b>`ls --created` shows only the creation time, `ls --created --modified` shows both, the creation time first, and `ls --modified` is the default.</b>

- ge: [lists when nodes were last changed, and with --created when they were created](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1097)

<a name="no-test-2"></a><b>A node without a known time shows none.</b>

- ge: **no test**
- app: **no test**
- other check: [check reading, in formalization/import/check.py](../../formalization/import/check.py#L357)

Plain labels with the same text <b>are one group in the app, also while the text isn't on this device</b>, since twins are matched by hash.

- app: [twins are one label](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L492)
- Not checked: The text is on the device in the test.

## [`ge sync`](../../docs/storage-sync-next/commands-and-configuration.md#ge-sync)

<a name="no-test-3"></a><b>The CLI never runs an engine, and never reads a credential or a key.</b>

- **Nothing checks this.**
- Not checked: It is about what the program leaves out. ge has no code for it.

<b>Interrupting a command that waits for a repair, a move or a merge stops only the waiting, and it says that the work goes on.</b>

- app: [interruptions](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L386) – An interruption ends a wait, and leaves nothing stopped.
- Not checked: That the command says that the work goes on isn't checked.

<b>After 100 seconds without progress, a command gives up waiting.</b>

- app: [repair stops waiting](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1608) – An error of the engine that stays ends the wait.
- Not checked: The test has a shorter time.

<b>Every change in the database, every part of a file that goes up or arrives, and every page of a complete listing count as progress.</b>

- app: [slow listing](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L792) – The listing goes on for longer than the command waits without news, and the command that asked for it is gone. The next one goes on with the same listing.
- app: [listings that fail at one page](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L836) – A program that waits gives up on listings that always fail at one page.
- app: [notes progress](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L40) – A long upload is noted at most every 30 seconds, without waking anybody.
- app: [large download](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L427) – A large file arrives in pieces, which the database doesn't show, while something else is wrong.
- app: [changes keep a command waiting](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1564) – Any other change of the database is progress, also if the caller sees no difference.
- Not checked: A temporary file timestamp stands for download progress.

<b>What the engine only notes about itself, such as when it last looked into the bucket, doesn't</b>, or an engine that tries the same again and again would keep a command waiting for ever.

- app: [looks dont keep a command waiting](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1546) – An engine that finds nothing new, again and again, doesn't get on with anything.

Without a terminal and without `--yes`, <b>a merge or a move is refused before the look at the old bucket</b>, since the look already asks the engine for a repair.

- app: [moves and goes back](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L480)
- app: [merges a local graph](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L407)
- Not checked: The refusal is tested, but not that it comes before the look.

<b>`--yes` also agrees to what a second look finds</b>, if something arrived between the look and the step.

- app: [shows every look](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L938) – With --yes too, the user sees what every look finds. A file that can't be read turns up between the first one and the step.

<b>Without a terminal, a join and a move are refused, since they have to read the bucket first.</b>

- app: [moves between providers](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L900) – The look at the old bucket has the old credentials, and the rest the new ones. What the look finds is shown also with --yes.
- app: [commands that need credentials](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L984) – Without a terminal, whoever has to read the bucket first refuses and changes nothing. On one, it asks.

<b>`add` only warns.</b>

- app: [credentials](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L429)

<b>It looks first whether the bucket holds the graph already.</b>

- app: [add asks before it changes anything](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L840) – The look into the bucket needs them, and finds what an earlier copy has put there.

<b>It refuses if it can't make the directory of a `file:` bucket.</b>

- app: [add and move make the buckets folder](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2376) – Only these make the folder of a `file:` bucket.

<b>If it can't look, it goes on and prints the reason</b>, and the engine's first-sync check stops the graph later.

- app: [credentials](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L429)
- app: [add without a network](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L667) – The bucket can't be reached, so `add` goes on, and the check stops a copy whose original was added before.

<b>`add` then changes only the configuration, and a paused graph stays paused.</b>

- app: [adds with the recorded bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L204) – A graph that is synced already goes on with the bucket that its database names. An entry with another one stays, since the database can be an old backup in its place.
- app: [first of several entries](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1754) – Of several entries for a directory, the first one counts, also if another one has the path that the command gives.
- app: [adds a local graph](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L174)
- app: [add ends a request](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3495) – Only a yes, or the options of another bucket, end what waits.
- Not checked: The database is not compared as a whole.

Without remote options, `add` <b>takes the one of another entry with the same endpoint and bucket, and otherwise `auto`</b>.

- app: [adds with the recorded bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L204)
- Not checked: The test has another entry's region, not `auto`.

So <b>`add` leaves the entry as it is, unless remote options name a bucket</b>.

- app: [adds with the recorded bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L204)

<b>If that is another one than the graph synced with, nothing is sent until the user runs `ge sync repair`.</b>

- app: [move is no problem of itself](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1552) – The engine has said that the configuration names another bucket, and how to go there. While that is done, it is no problem any more.
- app: [entry changed meanwhile](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L244) – The graph has a history of its own in the bucket that the entry names now. Read into this device, the two would mix, and could never be told apart again.

If another directory's copy of the graph syncs with another bucket, <b>`add` says so, since the two won't exchange edits</b>.

- app: [adds with the recorded bucket](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L204)

<b>`add` asks whether to sync it as a graph of its own. The default is no</b>, since its edits would reach no device that has merged.

- app: [asks about another graph](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3450) – The directory holds another graph than its entry names. Nothing tells a backup from before a merge from a graph that the user means to sync here, so `add` asks.

While a move or a merge waits, <b>`add` removes the entry's origin only as the user's own decision</b>: after a yes to this question, or if the remote options name another bucket than the entry.

- app: [add ends a request](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3495)
- app: [add asks again](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3590) – Another program names yet another graph while the user is asked, or asks for the merge. The answer isn't about that.

<b>A database that is still joining is the exception: it doesn't ask, since the origin can't mean it.</b>

- app: [unfinished join while it waits](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3357) – A backup of a device that was still joining is put back while a move or a merge waits, and the request goes. Both ways that the message names lead on: back to the old place, where the join ends and the same can be asked for again, and to the new one as a new device.

<b>On a local graph it refuses.</b>

- app: [add keeps the merge of a local graph](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3546) – The switch to synced would give the database another device id, and the merge that waits would be forgotten.

`status` shows, among other things, <b>whether a long write is running</b>, and how many changes the bucket lacks.

- app: [status during a long write](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2009)

… <b>how many changes the bucket lacks</b>.

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L972) – A change that this device read and the bucket lost, and one that only a status names.
- app: [status while the bucket lacks a change](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2763) – Also after the user has dismissed the notice of it.

<b>With a `<dir>`, it shows only that graph.</b>

- app: [status of several](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1788)
- Not checked: That it leaves other configured graphs out isn't tried.

`now [<dir>]` asks the engine for a look into the bucket before the next one is due, and <b>waits until a look has ended that began after the request, at most 100 seconds</b>.

- app: [looks now](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2308)
- app: [waits for the answer to its request](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2502) – Two ask, and each gets the answer to its own request.
- app: [stops waiting for a look](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2523) – An older engine doesn't know of requests. Whatever else goes on doesn't prolong the wait.
- app: [stops waiting to ask for a look](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2546)
- app: [a pause ends the wait for a look](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2627) – The engine stops, and the next one looks anyway.
- app: [answers what was asked during the cycle](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L583) – Each look answers what was asked before it began, also the first of an engine, and the one after an upload.

<b>If the look hasn't ended by then, it says so (`look-not-ended`), and sync goes on by itself.</b>

- app: [stops waiting for a look](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2523)

<b>A look that was under way already doesn't count, since it can have passed what the user waits for.</b>

- app: [looks when it is asked](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L487) – Another program asks.

<b>Without a directory it asks for all graphs at once, and one that can't be looked at, such as a paused one, doesn't keep the others from it; the exit code is 1 then</b>.

- app: [looks into every graph](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2603) – A paused one is left alone, and doesn't keep the others from it.
- app: [asks the others while one is held up](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2556)

A row says "behind" only if this device can prove it: <b>it holds every change that the other device's last ids name</b>, and following the previous ids from them doesn't reach every last id that …

- app: [behind only if all its last IDs are held](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1016) – A device that names a change which isn't here can be ahead.

For this device, <b>it says how many changes aren't sent, and how many of them wait for a file</b>, also if that file belongs to a version that isn't current any more.

- app: [status counts what the index lacks](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2798) – The index by which the engine finds what to send lacks a change, or is missing.
- Not checked: No test reads the number that waits for a file in what is printed.

Devices that have been silent for 30 days <b>are shown as inactive</b>.

- app: [silent devices](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2120) – The user is to see that nothing came from it for long, and nothing more happens to it.

## [Credentials](../../docs/storage-sync-next/commands-and-configuration.md#credentials)

<b>An engine reads the credential again before each try</b> while the bucket refuses it or none is there, since nothing announces what …

- app: [engine takes what arrives](../../Nodal/GraphKit/Tests/SyncServiceTests/SharedCredentialTests.swift#L89) – The service hears of nothing, and nobody runs a command. It has no credentials at first. Later the bucket refuses those that it has, until others arrive.
- app: [asks again with other credentials](../../Nodal/GraphKit/Tests/SyncServiceTests/SharedCredentialTests.swift#L179) – Requests that are under way at once all go on, and the Keychain is read only once the bucket has refused one. From then on, it is read before the next try too.

<b>They are stored for each bucket</b>, which is an endpoint and a bucket name, so graphs in one bucket share them.

- app: [credentials of several buckets](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L790) – Two buckets at one endpoint, and one of the same name at another.

On Azure, the secret is the SAS, and the id is the name of its stored access policy, <b>which the program reads from the SAS (`si`)</b>.

- app: [credentials of azure](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L468) – On Azure, only the SAS is asked for, in any of its forms, also without a terminal.

A SAS is part of a request's URL, so <b>no error, log or status ever shows the query of a URL</b>.

- app: [never shows ASAS](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L501) – A SAS in the wrong place is refused without being shown.
- app: [problems with azure dont show the SAS](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L701) – The service can't reach the storage account, and says so everywhere without the SAS.

<b>To show the access key id, a program reads only the item's attributes.</b>

- app: [credentials item](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L127) – The item is the one of commands-and-configuration.md, Credentials.

<b>The secret isn't shown while the user types it.</b>

- app: [credentials](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L429)
- Not checked: Whether the terminal shows the secret is not tried.

<b>the endpoint, a space, and the bucket, as the configuration entry has them</b>

- app: [credentials item](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L127)

<b>`kSecAttrAccessibleAfterFirstUnlock`</b>

- app: [credentials item](../../Nodal/GraphKit/Tests/SyncServiceTests/KeychainTests.swift#L127)
- Not checked: Only with a fake Keychain.

## [Sync configuration](../../docs/storage-sync-next/commands-and-configuration.md#sync-configuration)

<b>Two paths name the same graph if they lead to the same directory, and one directory has only one entry</b>;

- ge: [says why the sync service doesn't sync a graph, by its configuration](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3464)
- app: [several names](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L692) – A symbolic link, and other capitals on a volume that ignores them.
- app: [symbolic links](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1711) – The same graph through a symbolic link has the same entry.

<b>It is required</b>;

- ge: [reads the shared entry: …](../../cli/src/DAL/Log/ServiceConfigurationSpec.hs#L29)
- app: [shared entries](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L316) – `ge` reads the same cases (DAL/Log/ServiceConfigurationSpec.hs).

<b>`origin`, only while a move or a merge waits</b>: the place that the database comes from, the place that it goes to, the …

- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98) – The request is one write, and nothing else has happened then. The step begins with what the file says on stable storage, and ends before the request goes.

<b>The list is absent if it is empty.</b>

- app: [marks](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L274) – A newer version can have other kinds of recoveries, and more to say of them.

<b>A mark of a kind that a program doesn't know counts like any other.</b>

- ge: [reads the shared entry: …](../../cli/src/DAL/Log/ServiceConfigurationSpec.hs#L29)
- app: [marks](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L274)
- app: [service follows marks](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1403) – No engine runs for an entry with a mark, also of a kind that only a newer version knows, and one does once the mark is gone.
- Not checked: What ge says of such a mark isn't tried.

<b>No engine runs for an entry that has a mark or is paused</b>;

- app: [service follows marks](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1403)
- app: [watches the configuration](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2976) – Nobody posts a notification: a program was killed before that, or an editor wrote the file, in place or by replacing it.

An entry that can't be read <b>doesn't affect the others</b>.

- ge: [says why the sync service doesn't sync a graph, by its configuration](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3464)
- app: [unreadable entries](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L424) – One that can't be read doesn't affect the others, and stays as it is.
- app: [entry that cant be read](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L542) – The other graphs go on, and `add` replaces it.

<b>No engine runs for its directory, also if a readable entry stands beside it.</b>

- app: [entry beside an unreadable one](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L367) – Nobody knows what the one that can't be read meant.
- app: [entry that cant be read](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L542)

<b>A program that rewrites the file keeps it as it is, until a command replaces it.</b>

- app: [unreadable entries](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L424)
- app: [replaces an entry that cant be read](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L619) – Its successor doesn't stop the graph, and the command says so.
- app: [add leaves one entry](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L665) – Of an entry that can be read and one that can't, `add` leaves one. It treats another bucket as it does without the second entry.

<b>A pause or a mark in it is lost then, and only fields that the program doesn't know are kept</b>, since nobody can tell what a broken entry meant.

- app: [unreadable entries](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L424)
- app: [replaces an entry that cant be read](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L619)
- app: [says what an unreadable entry had](../../Nodal/NodalTests/GraphJoiningTests.swift#L232) – The directory was configured before, in a way that this version can't read, and paused.

<b>Fields that a program doesn't know stay, in an entry and outside of them</b>, so an older program doesn't undo what a newer one wrote.

- app: [unknown fields stay](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1022) – Every command that rewrites the configuration keeps what it doesn't know.

<b>An entry that is replaced passes them on.</b>

- app: [unknown fields stay](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1022)

<b>If several entries for one directory become one, the first wins where they differ.</b>

- app: [first of several entries](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1754)

<b>An entry there names its graph relative to that directory</b>, since the path of the app's container can change.

- app: [container moves](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L153) – The file has no path of the app's container, which can be another one after an update.

So a mark that is there when the app starts belongs to a recovery that was interrupted: <b>the app removes the marks by itself, and a pause of the user's stays</b>.

- app: [finishes interrupted recoveries](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L517) – Whatever has a mark when the app starts was interrupted. The user's pause stays.

A program that changes the file <b>holds a lock on it from reading to saving, so that no change is lost between two programs</b>.

- app: [configuration changed at once](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L834) – Programs that change the configuration at once lose nothing.
- app: [changes at once](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncServiceTests.swift#L204) – Several programs that change it at once lose nothing.

<b>A command asks its questions, those for credentials included, before it takes the lock</b>, and looks again under it at what they rest on.

- app: [add looks again after its question](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L865) – Other programs can change the configuration while the user is asked. If it names another bucket then, that one's credentials are asked for too.
- app: [add asks again](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L3590)

## [Settings in the app](../../docs/storage-sync-next/commands-and-configuration.md#settings-in-the-app)

Before "Enable sync" or joining a graph <b>turns the sync service on, the app says so</b>.

- app: [turns on the service too](../../Nodal/NodalTests/SyncSettingsTests.swift#L301) – Only when the graph begins to sync, and only if it does.
- app: [joins by the key code](../../Nodal/NodalTests/GraphJoiningTests.swift#L55)
- Not checked: What the app says before is not looked at.

<b>"Rejoin as a new device" is offered on a retired device too.</b>

- app: [offers to rejoin where an error names it](../../Nodal/NodalTests/SyncSettingsTests.swift#L290)
- app: [does not retire while the bucket lacks changes](../../Nodal/NodalTests/SyncSettingsTests.swift#L444) – Repairing the bucket comes first, and the page says so with its own names.

Rebuilding, merging and repairing <b>each ask for confirmation and say what they do</b>.

- app: [explains first](../../Nodal/NodalTests/SyncSettingsTests.swift#L394)
- app: [merges and opens again](../../Nodal/NodalTests/SyncSettingsTests.swift#L518)
- app: [rebuilds a graph that damage keeps from opening](../../Nodal/NodalTests/SyncSettingsTests.swift#L731)
- Not checked: What the explanations say isn't checked.

On a device that has the credentials of a bucket, <b>the app offers that bucket and the graphs in it, so that nothing has to be typed</b>.

- app: [joins with nothing typed](../../Nodal/NodalTests/GraphJoiningTests.swift#L105) – The key and the credentials came from iCloud Keychain.
- app: [says which graphs there are](../../Nodal/GraphKit/Tests/SyncServiceTests/SharedCredentialTests.swift#L264) – Nothing is chosen for the user, who can take one of the commands.

<b>The app stores the credentials only after the bucket has accepted them</b>, since another graph may already use that bucket with good ones.

- app: [stores only accepted credentials](../../Nodal/NodalTests/GraphJoiningTests.swift#L181)
- app: [keeps stored credentials until the bucket accepts others](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L83) – A mistyped secret, and a cancellation while the bucket is asked and when it has just answered.

<b>The graph's id can also be entered.</b>

- app: [takes a copied graph ID](../../Nodal/NodalTests/SyncSettingsTests.swift#L1223)
- Not checked: The test has no field.

<b>A merge asks for the key code of the other graph in the same way.</b>

- app: [merges by the key code](../../Nodal/NodalTests/SyncSettingsTests.swift#L548) – iCloud Keychain hasn't brought the key of the graph to merge into.
- app: [secrets are entered in secure fields](../../Nodal/NodalTests/SyncSettingsTests.swift#L1090) – Each field that takes a secret is the system's for passwords, and is empty after the app was in the background.

<a name="no-test-4"></a><b>A graph of node files has no such action</b>, since its folder may be in iCloud Drive, where deleting it deletes it on every device.

- **Nothing checks this.**
- Not checked: The app has no action yet that deletes a graph.

<a name="no-test-5"></a>Then the app retires this device, <b>so every change and file is sent first (see Retiring, pausing and rejoining: Retiring this device), and deletes the local copy</b>.

- **Nothing checks this.**
- Not checked: The app has no action yet that deletes a graph.

<a name="no-test-6"></a>If not everything can be sent, <b>it says how many changes and files are only on this device, and asks a second time</b>.

- **Nothing checks this.**
- Not checked: The app has no action yet that deletes a graph.

<a name="no-test-7"></a><b>Changes that a complete listing didn't find in the bucket (`missing_changes`) and that this device holds count too</b>, also if they were sent once.

- **Nothing checks this.**
- Not checked: The app has no action yet that deletes a graph.

<a name="no-test-8"></a>A graph that isn't synced: the app says that this may be the only copy, and <b>the user types the graph's name</b>.

- **Nothing checks this.**
- Not checked: The app has no action yet that deletes a graph.

<a name="no-test-9"></a>In one transaction, <b>it looks once more that nothing was added since the question, and sets `maintenance = 'removing'`</b>, so that no program can write to the graph any more.

- **Nothing checks this.**
- Not checked: The app has no action yet that deletes a graph.

<a name="no-test-10"></a><b>It deletes only the files of the graph.</b>

- **Nothing checks this.**
- Not checked: The app has no action yet that deletes a graph.

<a name="no-test-11"></a>If it is stopped in between, <b>it finishes at its next start, but only what its note names, and only if that is still the same directory</b>.

- **Nothing checks this.**
- Not checked: The app has no action yet that deletes a graph.

<a name="no-test-12"></a><b>A graph marked `removing` without such a note, for example a restored copy, is never deleted</b>: programs say what the mark means, and the app offers to use the graph again, which clears it.

- **Nothing checks this.**
- Not checked: The app has no action yet that deletes a graph.

<a name="no-test-13"></a>What stays: <b>the graph's key in the iCloud Keychain, which the other devices need, and the credentials of the bucket</b>.

- **Nothing checks this.**
- Not checked: The app has no action yet that deletes a graph.

<a name="no-test-14"></a>It refuses <b>while the graph is paused, a move or a merge waits or a recovery has a mark, and names what ends them</b>.

- **Nothing checks this.**
- Not checked: The app has no action yet that deletes a graph.

<b>Each state has a symbol of its own, since color alone doesn't reach everyone</b>.

- app: [has a symbol for each state](../../Nodal/NodalTests/GraphSyncStatusTests.swift#L163)

Red <b>is for what someone has to do something about, and grey for what passes by itself or was chosen</b>, such as a lost connection, a pause or a running repair.

- app: [shared cases](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L54)
- Not checked: The kinds are checked, but not the colours that the app gives them.

If there are several problems, <b>a red one comes first</b>.

- app: [in short](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L372)

If no engine runs for more than a few seconds, <b>or syncing isn't set up here, it is red</b>, since the edits then reach no other device.

- app: [shared cases](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L54)
- app: [notices that the engine stops](../../Nodal/NodalTests/GraphSyncStatusTests.swift#L92) – An engine that stops writes nothing.
- app: [an engine that is starting is not missing](../../Nodal/NodalTests/GraphSyncStatusTests.swift#L107) – As when the app was just opened.
- app: [an app in the background misses no engine](../../Nodal/NodalTests/GraphSyncStatusTests.swift#L119) – iOS lets no engine run then. The app would come back with a warning that is over at once.
- Not checked: The colour itself isn't checked, nor how long the few seconds are.

After a day of failures <b>it is red for whatever reason, since a mistyped address looks like a lost connection too</b>.

- app: [in short](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L372)
- app: [failing since](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L160) – The first error says since when, however it changes, until there is none.

<b>The time during which the graph was paused or stopped by a mark doesn't count.</b>

- app: [shared cases](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L54)

On a Mac, <b>neither does a time of more than half an hour in which the service tried nothing</b>, since the Mac slept or the service didn't run.

- app: [failures of a sleeping mac](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L875) – Time in which nothing was tried doesn't count for a failure: a Mac slept, also if it woke for a try now and then, or no service ran.
- app: [failures of a stopped service](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L339) – The service of a Mac leaves out all of the time in which it didn't run, and that of a pause once.

<b>Of each time in which the iOS app wasn't open, background refreshes included, only the first six hours count.</b>

- app: [failures of a closed app](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L275) – Of a time in which the app isn't open, only the first hours count for a failure, however long it is, also if the app has ended meanwhile, and if the system lets it refresh more often than that.
- app: [failures of an app that is hardly open](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L321) – A failure that lasts shows also in an app that is open for only a few minutes each day.
- app: [pause of a closed app](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L366) – The end of the pause leaves out all of its time, and nothing is left out twice.

Files that alone get no answer, <b>while discovery works, stay grey</b>.

- app: [files that do not come](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1014) – Discovery works, and no request for a file gets an answer. The status says so until one comes, also that of the next engine.

<b>The line and the symbol follow the same state, so the symbol never shows a graph as up to date when the line doesn't.</b>

- app: [has a symbol for each state](../../Nodal/NodalTests/GraphSyncStatusTests.swift#L163)

"Up to date, 1 minute ago" speaks of what this device knows: <b>nothing waits to be sent, and the time is that of the last complete look</b>.

- app: [says what goes on in one line](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L222)
- app: [says when it looked last](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L449) – The status in the bucket is as old as the last change, which may be long ago.
- app: [a look that finds out is not complete](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L471) – It reads no further then, so nobody may take that for a complete look.

<b>If the last complete listing lacked changes that this device holds, the line says so, also after the notice was dismissed</b>: dismissing hides the notice, not the state.

- app: [says what goes on in one line](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L222)

<b>While a pause or a recovery lasts, the line names it.</b>

- app: [says what is in the way in one line](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L275)
- Not checked: Only the pause is tried.

<b>Files are named by a link to their node, since they have no names.</b>

- app: [name of a file](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L52)

<b>It covers replaced versions too</b>, so that a backup made on this device is complete.

- app: [keeps all files](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L107) – A device that keeps every file has those of replaced versions too, and of the changes that come later.
- app: [all files](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1968)

<b>On mobile data and the like, the files wait for Wi-Fi (see Blobs: Wants and pins), and the app asks whether to wait or to load them now.</b>

- app: [all files on a metered connection](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L185) – On a metered connection, the user chooses whether the files wait. `ge` only says that they do.
- app: [asks on mobile data](../../Nodal/NodalTests/SyncSettingsTests.swift#L345) – The files wait for Wi-Fi unless the user lets them load at once.

<b>`ge sync all-files` only says that they wait.</b>

- app: [all files on a metered connection](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphActionsTests.swift#L185)
