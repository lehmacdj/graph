# Local database

[The document](../../docs/storage-sync-next/local-database.md) · [All documents](README.md)

<details><summary>2 of 105 rules have no test</summary>

- It is built with the options that the release has by default, never with options of our own. [↓](#no-test-1)
- A program raises `user_version` before older ones would misread its edits. It does so in the transaction in which it first writes a change that programs … [↓](#no-test-2)

</details>

<details><summary>Sections</summary>

- [Connections and transactions](#connections-and-transactions)
- [Durability](#durability)
- [Schema](#schema)
  - [Sync state](#sync-state)
- [The log](#the-log)
- [Modes](#modes)

</details>

<b>A directory that contains `graph.sqlite3` is a SQLite graph. Any other directory is a node-file graph, unless its database is gone.</b>

- ge: [creates a SQLite graph with --new --sqlite, and opens it as one](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L163)
- app: [lists only graphs](../../Nodal/NodalTests/GraphJoiningTests.swift#L302) – What an interrupted creation leaves isn't shown as a graph, and its name can be used.

<b>The database is gone if a directory has no node files, but something that only a SQLite graph has beside its database: a `-wal`, `-shm` or `-journal` of it, one of the lock files, or a blob under its hash.</b>

- ge: [refuses a graph whose database is gone, and no other directory](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L734) – GraphKit has the same cases (LogStoreTests.swift)
- app: [tells a graph without its database](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L102) – `ge` has the same cases (SQLiteGraphSpec.hs).
- app: [a graph without its database is no graph of node files](../../Nodal/NodalTests/Tests.swift#L49) – Only the directory of a SQLite graph whose database is gone is refused, and nothing is written.

<b>Then every program refuses the directory without writing (`database-missing`)</b>, since new system nodes would make it a node-file graph and hide the loss.

- ge: [refuses a graph whose database is gone, and no other directory](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L734)
- app: [tells a graph without its database](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L102)
- app: [refuses a graph without its database](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L264)

So <b>nothing creates, joins, adds or restores a graph in iCloud Drive: `ge`, `ge sync` and the app refuse it with `target-in-icloud`</b>, and a network drive with `target-on-network-drive`.

- ge: [makes no SQLite graph in iCloud Drive, by any name](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L449)
- ge: [refuses iCloud Drive and network drives and warns of folders in the shared words](../../cli/src/DAL/Log/PlacesSpec.hs#L13)
- app: [places of graphs](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L298) – The rest is tested in GraphPlacesTests.
- app: [creates nothing in i cloud drive](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L150)
- app: [refuses i cloud drive by any name](../../Nodal/GraphKit/Tests/GraphStoreTests/GraphPlacesTests.swift#L34)

… <b>a network drive with `target-on-network-drive`</b>.

- ge: [makes no SQLite graph on a network drive](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L485) – (elsewhere ge can't tell, see 'isOnLocalDisk')
- ge: [refuses iCloud Drive and network drives and warns of folders in the shared words](../../cli/src/DAL/Log/PlacesSpec.hs#L13)
- app: [places of graphs](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L298)
- app: [refuses network drives by any name](../../Nodal/GraphKit/Tests/GraphStoreTests/GraphPlacesTests.swift#L54)
- app: [knows local disks](../../Nodal/GraphKit/Tests/GraphStoreTests/GraphPlacesTests.swift#L74) – macOS mounts its automounter there, which has no local disk, as a network drive has none.
- Not checked: The tests use the automounter's directory or a stand-in, and no real network drive.

<b>`ge backup` refuses both too</b>: a backup for such a place is made on a local disk and copied there.

- ge: [makes no SQLite graph in iCloud Drive, by any name](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L449)
- ge: [makes no SQLite graph on a network drive](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L485)

## [Connections and transactions](../../docs/storage-sync-next/local-database.md#connections-and-transactions)

<b>`ge`, the sync service and the app hold the same SQLite, compiled from the source that sqlite.org releases, which is never patched.</b>

- ge: [is as sqlite.org released it, and a change is noticed](../../cli/src/DAL/SQLite/LibrarySpec.hs#L28)
- ge: [is the only SQLite of ge and of these tests](../../cli/src/DAL/SQLite/LibrarySpec.hs#L41)
- app: [have only our SQ lite](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L260) – What `swift test` has built: the service, and the bundles of tests, each a process of its own.
- app: [process has only our SQ lite](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L26) – The app and these tests are one process, which may have only our copy of SQLite, and only once (shared/sqlite/README.md). Only the code in the bundle of the app counts: Core Data and the like load the system's for databases of their own.

<a name="no-test-1"></a><b>It is built with the options that the release has by default, never with options of our own.</b>

- **Nothing checks this.**
- Not checked: Nothing compares the options of a built program, since the list differs by platform.

<b>No program opens a graph through the system's library</b>: Apple's flushes with `F_BARRIERFSYNC` where `fullfsync = 1` asks for …

- ge: [is the only SQLite of ge and of these tests](../../cli/src/DAL/SQLite/LibrarySpec.hs#L41)
- ge: [is told from the system's, from a second copy and from another version](../../cli/src/DAL/SQLite/LibrarySpec.hs#L50)
- app: [have only our SQ lite](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L260)
- app: [process has only our SQ lite](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L26)

<b>A program has only one copy, since closing a file through a second one would drop the first one's locks.</b>

- ge: [is the only SQLite of ge and of these tests](../../cli/src/DAL/SQLite/LibrarySpec.hs#L41)
- ge: [is told from the system's, from a second copy and from another version](../../cli/src/DAL/SQLite/LibrarySpec.hs#L50)
- app: [have only our SQ lite](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L260)
- app: [process has only our SQ lite](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L26)

<b>While a program has a graph open, it opens `graph.sqlite3` and its `-wal` and `-shm` files in no other way, not even to read, copy or hash them.</b>

- ge: [refuses :import of the open graph's own database, by whatever path, before it opens a file](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1223)
- ge: [keeps the edits of another program after an :import of its own directory](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1261)
- app: **no test**
- Not checked: Only `:import` is tried in ge, and nothing in the app or the service.

<b>The database is in WAL mode, with `foreign_keys` off</b> and `synchronous = NORMAL`, except for transactions that write changes of this …

- ge: [sets on every connection what makes commits durable](../../cli/src/DAL/Log/StoreSpec.hs#L593)
- app: [every connection flushes fully](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L269) – SQLite's own defaults would flush nothing fully, so each kind of connection sets it: one that creates a graph, opens it, or only reads, and each before it commits.
- Not checked: For GraphKit, only that `foreign_keys` is off.

<b>Every connection that can write sets `PRAGMA checkpoint_fullfsync = 1`</b>, so that a checkpoint that any process runs moves commits into `graph.sqlite3` with `F_FULLFSYNC`.

- ge: [sets on every connection what makes commits durable](../../cli/src/DAL/Log/StoreSpec.hs#L593)
- app: [connection settings](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L223)
- app: [every connection flushes fully](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L269)

<b>Both flush settings come before the first statement that reads the database, since that one can already recover what an interrupted program left.</b>

- ge: [sets both flushes before the first statement that reads the database](../../cli/src/DAL/Log/StoreSpec.hs#L616) – That statement can already recover what an interrupted program left. It fails here, and ends the script.
- app: [flushes fully before the first read](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L235) – The first statement that reads the database can already recover what an interrupted program left, so both are set by then. It fails here, and ends the script.

<b>Every connection sets a busy timeout of 5 seconds for what doesn't wait by the rules of Waiting writers, and every one that can write also `PRAGMA journal_size_limit = 67108864` (64 MiB).</b>

- ge: [sets on every connection what makes commits durable](../../cli/src/DAL/Log/StoreSpec.hs#L593)
- app: [connection settings](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L223)
- Not checked: No test of the app looks at the busy timeout. What the limit does to the WAL is for SQLite to test.

<b>No connection changes SQLite's checkpoint threshold of 1,000 pages.</b>

- ge: [sets on every connection what makes commits durable](../../cli/src/DAL/Log/StoreSpec.hs#L593)
- app: [journals](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L402) – Only the table of what is listed does without a journal in a file.

<b>Concurrent writers therefore wait, and none fails while upgrading a read lock.</b>

- ge: [reads the time only when it holds the write lock](../../cli/src/DAL/Log/StoreSpec.hs#L92)
- ge: [waits for a large change of another program, and for no other](../../cli/src/DAL/Log/StoreSpec.hs#L299)
- app: [time is read under the write lock](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1052) – The time before a wait for the lock could be before that of a change that another program wrote meanwhile.

<b>It refuses to write, with a readable message, if the version is newer than it knows or if maintenance is in progress.</b>

- ge: [refuses to write once a newer program has raised the version](../../cli/src/DAL/Log/StoreSpec.hs#L676)
- ge: [reads a graph that the sync service maintains, saying it may be incomplete](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1375)
- app: [refuses newer schema and maintenance](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L401)

<b>A transaction that only reads checks `user_version` in the same way</b>, so that a program that has been open for long doesn't misread what a newer one wrote.

- ge: [refuses to write once a newer program has raised the version](../../cli/src/DAL/Log/StoreSpec.hs#L676)
- app: [reading checks the version too](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L208) – A program that has been open for long must not misread it.

<b>The writer also reads the device id, the clock and its previous change inside the transaction</b>, since another process may have changed them.

- ge: [reads the time only when it holds the write lock](../../cli/src/DAL/Log/StoreSpec.hs#L92)
- app: **no test**
- Not checked: No test changes the device id or the previous change by another program right before a write.

<b>The local number of a change never changes and is never used again.</b>

- ge: [keeps every change under its number, whatever is deleted or fails](../../cli/src/DAL/Log/StoreSpec.hs#L196)
- app: [numbers stay](../../Nodal/GraphKit/Tests/GraphLogStoreTests/ChangeNumberTests.swift#L13) – Changes of every kind keep their numbers through whatever empties other tables, and later ones get new numbers.

So <b>a program may read tags in one transaction and write them in a later one</b>, as `vi` and the app do.

- ge: [sets the data that vi edited also when the graph is rebuilt meanwhile](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1886)
- app: [edits replace what was seen](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L735) – An edit replaces the versions that the user saw, not one that arrived while they edited.

<b>A program refuses to open a database whose `user_version` is newer than it knows.</b>

- ge: [refuses databases of the prototypes and of newer programs](../../cli/src/DAL/Log/StoreSpec.hs#L664)
- app: [refuses newer schema and maintenance](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L401)

<a name="no-test-2"></a><b>A program raises `user_version` before older ones would misread its edits.</b> It does so in the transaction in which it first writes a change that programs …

- **Nothing checks this.**
- Not checked: There is no newer version yet that a program could raise it to.

<b>An engine that is running stops when it sees the newer version.</b>

- app: [newer database](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L506) – The engine of the old program lets go of a database that a newer one has changed.

Apart from that, <b>only the program that creates or migrates a database changes its schema</b>.

- ge: **no test**
- app: [other databases stay](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L162)

The one exception is the index of the changes that aren't sent: <b>the service makes it again if it is missing or damaged</b>, since it would hide edits from the upload (see Discovery and upload).

- app: [mended once a day](../../Nodal/GraphKit/Tests/GraphSyncTests/UnsentIndexTests.swift#L163) – The engine finds out with its next complete listing, and only then reads the whole table.

<b>A command collects what it prints and writes it after its transaction ends.</b>

- ge: [prints what a command prints after its transaction, holding up no writer](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L860)

<b>It fetches URLs and asks questions before its transaction.</b>

- ge: [lists a path with a URL after its transaction, holding up no writer](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L877)
- ge: [asks about a dualized graph before a URL's transaction, holding up no writer](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L897)

<b>A command that needs a blob it doesn't have, or that edits data in an editor, does that before its write transaction.</b>

- ge: [keeps what is written while the editor runs](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4067)
- Not checked: Nothing looks whether the wait for a blob holds a lock.

<b>A transaction holds the write lock for at most about a second</b>, except for the long transactions listed under Long transactions (see Writing …

- ge: **no test**
- app: [a backlog is applied in several transactions](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L931) – A backlog holds up other writers only for a moment at a time. The segment counts as read with the last of its changes.
- Not checked: The test counts transactions and measures no time.

## [Durability](../../docs/storage-sync-next/local-database.md#durability)

<b>Each transaction that writes a change of this device commits with `synchronous = FULL` and `fullfsync = 1`, in local and in synced graphs.</b>

- ge: [sets on every connection what makes commits durable](../../cli/src/DAL/Log/StoreSpec.hs#L593)
- app: [own changes are flushed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L536) – Own changes are on stable storage when `write` returns.

<b>The device's other commits use `synchronous = NORMAL` and can roll back, which costs only work</b>: what came from the bucket is read again, and what was sent is sent again.

- app: [after each commit](../../Nodal/GraphKit/Tests/GraphSyncTests/PowerFailureTests.swift#L15) – The power fails after each commit of a device that edits, sends and reads. Commits that aren't flushed can then be lost, but no later one without those before it, since SQLite reads its log up to the first frame that isn't whole. Files count as flushed once they have their names. That they are is tested with the store of files.

<b>A program flushes a commit in the same way before it does anything outside the database that relies on it.</b>

- app: [is flushed](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L264) – The step is on stable storage before anything relies on it, and so is the end of the check.
- app: [request](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L178) – It names no bucket, so it can only be about the one where the graph is.
- app: [order](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L98) – The request is one write, and nothing else has happened then. The step begins with what the file says on stable storage, and ends before the request goes.
- Not checked: The step to a new place is checked, and not a new device id before its status is written.

In the other direction, <b>it flushes a changed configuration file before it commits anything that relies on it</b>, such as that step, or a new graph that `ge sync join` creates.

- app: [entry is flushed first](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L273) – The database would outlast an entry that a power failure takes.
- app: [file that can not be flushed](../../Nodal/GraphKit/Tests/GraphSyncTests/PlaceOfAGraphTests.swift#L202) – Without a request on stable storage, a power failure could take the database to a place that no entry names. So no engine starts, and nothing has happened.

After the first commit, <b>the program that creates a graph flushes the graph's directory, and then the parent of each directory that it made</b>.

- ge: **no test**
- app: [flushes the names of what it makes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L60) – Else a loss of power could take a new graph with the edits in it. Here the first directory that is there can't be opened for a flush, while others can be made and found in it.
- other check: [join](../../formalization/flushes/check.py#L199)

<b>A program that makes `blobs/` again flushes the graph's directory too.</b>

- app: [flushes the name of blobs](../../Nodal/GraphKit/Tests/GraphLogStoreTests/BlobFlushTests.swift#L55) – Someone can have deleted all of `blobs/`. The graph's directory holds the name of the new one.

<b>The parent of a directory that was there isn't flushed</b>: the user may have let the app open only that directory.

- ge: **no test**
- app: [flushes the names of what it makes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L60)

## [Schema](../../docs/storage-sync-next/local-database.md#schema)

<b>Programs for it refuse databases of versions 1 to 3, which held only test data, all with the code `prototype-database`.</b>

- ge: [refuses a graph of a prototype, and leaves it alone](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L239)
- app: [prototype databases](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L393)

<b>A `graph.sqlite3` with `user_version` 0 and no tables is an interrupted creation and counts as no graph.</b>

- ge: [goes on with an interrupted creation, which is no graph](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L713)
- app: [interrupted creation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L78) – What a creation leaves that was interrupted, before and after the first page was written.

<b>The app doesn't list it.</b>

- app: [lists only graphs](../../Nodal/NodalTests/GraphJoiningTests.swift#L302)

<b>Creating a graph there goes on with it, in one transaction that writes all tables and `user_version`.</b>

- ge: [goes on with a creation that was interrupted](../../cli/src/DAL/Log/StoreSpec.hs#L571)
- ge: [creates a graph once, when several programs do it at once](../../cli/src/DAL/Log/StoreSpec.hs#L563)
- app: [interrupted creation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L78)
- app: [simultaneous creations](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L178) – One of several programs creates the graph, and the others say so.

<b>A program that fails to create a graph deletes only files that it made itself.</b>

- ge: **no test**
- app: [other databases stay](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L162)
- Not checked: The test has a foreign database, and no other files.

Local tables are not permanent, but <b>both implementations use the same ones, because several programs open one database</b>.

- ge: [has the schema of the specification](../../cli/src/DAL/Log/StoreSpec.hs#L55)
- app: [schema](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L27) – The schema is the one in the specification.

<b>`` 1 from the writing of a change, in local -- graphs too, until a status that -- announces it was accepted or a repair -- finds it in the bucket ``</b>

- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L453)
- app: [syncs two devices](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L108)

<b>A transaction that writes a change first inserts its row, with `id` NULL and `state` 3, and uses the number in the tables.</b>

- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L453)
- Not checked: Only the row after the commit is looked at.

<b>When the change arrives, it fills in the row.</b>

- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L879) – A change applies whatever is missing before it, and only once.

<b>No program deletes a row of `change` or gives its number to another change.</b>

- ge: [keeps every change under its number, whatever is deleted or fails](../../cli/src/DAL/Log/StoreSpec.hs#L196)
- app: [numbers stay](../../Nodal/GraphKit/Tests/GraphLogStoreTests/ChangeNumberTests.swift#L13)

<b>If the number of missing rows isn't `given_up`, the log has lost changes since the last rebuild.</b>

- ge: [finds what the log has lost:, in cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L506) – fsck and a rebuild go by the same
- ge: [nothing where a rebuild gave it up already](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L559)
- app: [check numbers, in formalization/engine/swift/LostChanges.swift](../../formalization/engine/swift/LostChanges.swift#L65) – Whether each number that was ever given has a change or was given up. Only damage takes a change out of the log.
- app: [last numbers](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift#L166) – SQLite would take the highest number that is left.

<b>`AUTOINCREMENT` also keeps an edit from getting the number of a lost change</b>, which a segment may still name, so that it would count as sent.

- app: [refusal](../../Nodal/GraphKit/Tests/GraphSyncTests/LostChangeTests.swift#L130) – Only the tables still name the change, so a rebuild refuses. An edit made then gets a number of its own, so nothing takes it for sent, and what the refusal says keeps it.
- app: [check number, in formalization/engine/swift/LostChanges.swift](../../formalization/engine/swift/LostChanges.swift#L51) – Whether something says of a new edit that a segment has it, which is so for a lost change.

<b>In a graph whose definition of `change` doesn't say `AUTOINCREMENT`, as older programs made it, nobody compares these numbers.</b>

- ge: [in an older graph what something names, and no damage in the definition](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L570)
- app: [older graph](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LostChangesTests.swift#L180) – It works as it did, though nobody sees that its newest change is gone if nothing names it.

<b>`previous`, `device`, `hlc_wall` and `hlc_counter` are NULL in the states 0, 2 and 4</b>, since the program can't read or trust them.

- app: [changes that wait for an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1102)
- app: [invalid changes apply as nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1315)
- Not checked: `previous`, `hlc_counter` and the columns in state 0 are unchecked.

There is one exception: <b>an invalid change (state 4) has its `device` if its key 1 is 16 bytes</b>, so that a device knows an invalid change of its own.

- app: [invalid changes apply as nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1315)

<b>A deletion that is a node's only current version keeps its row.</b>

- ge: [deletes a node's data with it, if it has any](../../cli/src/DAL/Log/StoreSpec.hs#L185)
- shared case: [deletion](../../docs/storage-sync-vectors/merge.json#L1254) – It stays as a version. The node doesn't exist.

<b>It keeps a row for every node that an applied action touched, whether or not the node still exists.</b>

- shared case: [deletion](../../docs/storage-sync-vectors/merge.json#L1254)

A change larger than the item cap (see Operations: Limits) <b>has `bytes` NULL, and its bytes in `change_part` rows of at most the item cap each</b>, which are written in the transaction that writes its row.

- ge: [keeps a large change in rows, which hold the operation's bytes](../../cli/src/DAL/Log/StoreSpec.hs#L261)
- app: [large changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1390) – A change over the item cap is written in rows, and the same bytes come out of them on both sides.

A program may divide the bytes into rows as it likes, and <b>every reader joins rows of any size</b> (see the comparison of both stores).

- ge: [keeps a large change in rows, which hold the operation's bytes](../../cli/src/DAL/Log/StoreSpec.hs#L261)
- app: [rows of any size](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1415) – A program may divide a change into rows as it likes.
- other check: [large run, in formalization/stores/compare.py](../../formalization/stores/compare.py#L752) – Commands of ge whose changes are larger than the item cap
- Not checked: ge is compared only in formalization/stores, which check.sh does not run.

<b>Every BLOB value in the database is at most the item cap.</b>

- ge: **no test**
- app: [large changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1390)
- Not checked: Only the bytes of changes are looked at, and not inline data, `last_ids` or received changes in ge.

<b>It is written in the transaction that stores the last of the segment's changes.</b>

- app: [a backlog is applied in several transactions](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L931)
- app: [segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L905) – What a segment holds is recorded, also of changes that were there.

<b>An invalid segment, and one of an unknown format version, gets no row.</b>

- app: [invalid segments and changes without an ID](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1339)
- Not checked: The test has no segment of an unknown version.

<b>When a complete listing no longer holds a segment, its row goes, with its `segment_change` rows.</b>

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L972) – A change that this device read and the bucket lost, and one that only a status names.
- Not checked: The test sees only that the lost changes count as missing then.

<b>A client writes `retire_requested_ms`, in the device's own row to retire this device, renews it while it waits, and clears it when it stops waiting</b> (see Retiring, pausing and rejoining: Requests end with their command).

- app: [renewal](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L536) – Renewing keeps a request, tells nobody, and brings none back.
- app: [interrupted request](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2689)

<b>Once the row of the device's own id is retired, its retirement is never cleared, whatever the bucket says later</b> (see Devices and the directory).

- app: [is final](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L393) – The database remembers it, also if the bucket has lost the status.
- app: [own retirement](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1127) – Nothing is read any more, and the retirement stays.

<b>`ge` can't read the bucket, so it takes every device's name from this table.</b>

- ge: [tells devices apart whose names look the same](../../cli/src/DAL/Log/StoreSpec.hs#L548)

### [Sync state](../../docs/storage-sync-next/local-database.md#sync-state)

INTEGER: <b>when the engine last finished a complete listing and had read every segment in it</b>.

- app: [listing that fails](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L863) – Any step of a listing fails, and nothing is recorded or reported wrongly.
- app: [segment that cannot be fetched](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1275) – A segment that can't be fetched at all: nothing is reported as missing, and the error stays until it can.

INTEGER: <b>when the last complete look into the bucket began, by this device's clock. The beginning, since what came into the bucket after it can be missing here. A device that finds itself retired doesn't write it.</b>

- app: [says when it looked last](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L449) – The status in the bucket is as old as the last change, which may be long ago.
- app: [a look that finds out is not complete](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L471) – It reads no further then, so nobody may take that for a complete look.

INTEGER: <b>the number of the last request for a look before the next one is due. A client raises it, and nothing deletes it</b>

- app: [looks when it is asked](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L487) – Another program asks.
- app: [asks again only after a while](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L645) – Somebody who opens the app again and again asks for one look.

TEXT: <b>the request that the engine had read before its last look began, and why that look isn't complete, if so. It answers that request and all before it.</b>

- app: [looks when it is asked](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L487)
- app: [answers what was asked during the cycle](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L583) – Each look answers what was asked before it began, also the first of an engine, and the one after an upload.
- app: [answers if it may not look](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L633) – The configuration names another bucket, so this engine doesn't look.

<b>While files are under way it is written at most every 10 seconds</b>, since each write wakes the programs that show it.

- app: [a long upload](../../Nodal/GraphKit/Tests/GraphSyncTests/ActivityReportTests.swift#L62) – Once files have been under way for one pause, and then once in each at most. The engine doesn't wake from that.
- Not checked: The ten seconds themselves are not checked, since the test ends the pauses itself.

<b>An engine leaves it at its end, killed or not, and the next one replaces it, so readers believe it only while that process lives and the engine lock is held.</b>

- app: [of the engine before](../../Nodal/GraphKit/Tests/GraphSyncTests/ActivityReportTests.swift#L286) – The end of an engine waits for nothing that is only shown, so the next one of the process clears it.
- app: [an end doesnt wait for the database](../../Nodal/GraphKit/Tests/GraphSyncTests/ActivityReportTests.swift#L298)
- app: [of an engine that was killed](../../Nodal/GraphKit/Tests/GraphSyncTests/ActivityReportTests.swift#L315) – What it was doing isn't believed, also while another program holds its lock.
- app: [of an engine that was killed before a rebuild](../../Nodal/GraphKit/Tests/GraphSyncTests/ActivityReportTests.swift#L336) – Nobody but the rebuild may write then, and it has to end.

1: <b>the bucket is to be repaired, and the engine doesn't know yet what it lacks, so it uploads nothing and writes no status of its own</b>.

- app: [report after stops](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L1162) – Stops after every request and transaction. A flush comes first then. The numbers are those of a repair that nothing stopped.
- app: [request during the repair](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L982) – A new request at any time makes the engine begin again, and is never lost: what the bucket loses before it is brought back.
- model: [a repair leaves nothing out](../../formalization/test_repair.py#L166)
- Not checked: No test looks for an upload or a status in the first stage of a repair.

<b>These three are written in its last transaction.</b>

- app: [report after stops](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L1162)

<b>The report calls something uploaded only by these numbers, never because no notice is there</b>, since the user can dismiss a notice.

- app: [report without its notice](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L681) – The user can dismiss the notice, and the report still says what wasn't sent. The file is of a version that isn't current any more.

<b>The client that asks for a repair deletes the key in the same transaction.</b>

- app: [request drops the report](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L1239) – Of an earlier repair, whether it has ended or not.
- Not checked: That it is one transaction is not looked at together with the report.

<b>The step that joins, merges, switches to synced or moves writes it</b>

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- app: [moves and goes back](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L480)

INTEGER 1: <b>a repair met changes that wait for an update, so the user is asked for another one after it</b>

- app: [changes that wait for an update](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L847) – A change of a newer version may need files that this one can't tell.

TEXT: <b>the changes that the last complete listing showed as missing, without those that a segment from the bucket has brought since</b>, as a JSON array of ranges `[first, last]` of `change.n`, ascending and not adjacent.

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L972)
- app: [late changes](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L1051) – Changes that were reported as missing were only late.

<b>The engine adds one when it sends a change whose file neither it nor the bucket has, or when a wanted file turns out to be missing in the bucket. It removes one once the bucket has it</b>, which it checks at each complete listing.

- app: [missing files](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L515) – One notice for all, also for changes of other devices, until the bucket has the files. It is made again after a restart.
- app: [retries later](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L308)

At each discovery, and before this device retires, <b>it looks whether it holds one of them by now, and uploads it</b>.

- app: [file that turned up](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L202) – The bucket and this device had lost a file, and the notice says so. The user stores it again, which writes no change, since the node names it already. Without `retires`, the next discovery uploads it. A retirement without --force has to do that too.

After each complete listing, <b>the engine takes out those that are no longer missing, and deletes the key when none is left</b>

- app: [losses](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L972)
- Not checked: No test has some of the dismissed changes come back and others stay away.

<b>It stays while any error lasts, and is deleted when `last_error` is</b>.

- app: [failing since](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L160) – The first error says since when, however it changes, until there is none.

<b>It isn't set while the only errors are of `downloads`.</b>

- app: [failing since](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L160)

<b>Whatever moves `failing_since_ms` on sets it to that moment, so that no time is left out twice.</b>

- app: [failures of a stopped service](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L319) – The service of a Mac leaves out all of the time in which it didn't run, and that of a pause once.

INTEGER: <b>when the engine last got a part of an upload or a page of a complete listing through, written at most every 30 seconds</b>.

- app: [notes progress](../../Nodal/GraphKit/Tests/GraphSyncTests/FileUploadsTests.swift#L40) – A long upload is noted at most every 30 seconds, without waking anybody.
- app: [slow listing](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L792) – The listing goes on for longer than the command waits without news, and the command that asked for it is gone. The next one goes on with the same listing.

INTEGER: <b>the time in ms at which a client that asked this device to rejoin last said that it waits</b>

- app: [expiry](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L315) – The clock can be set, so a time in the future counts too.
- app: [renewal](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L536)

TEXT: the id, in lowercase hex, of the device whose retired status the engine is writing, <b>from right before the write until its outcome is known</b>

- app: [stops during the write](../../Nodal/GraphKit/Tests/GraphSyncTests/RequestTests.swift#L391) – The program that asked ends, and the engine is stopped before the write, or after it and before it knows. The next one finds out, and doesn't write again.

<b>The engine deletes the key when the join ends</b>, or that reading

- app: [reads the history](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L62)

TEXT: the names of the objects that the last complete listing found and that can't be read or need an update, as a JSON object, <b>at most 1,000 of each kind</b>.

- app: [many unusable](../../Nodal/GraphKit/Tests/GraphSyncTests/LeavingTests.swift#L391)

<b>It outlives the notice, so that a dismissed one stays away</b>: the error of a want doesn't, since a client that asks again clears it.

- app: [notices files that are of no use](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L358) – One notice says it of all files. One that the user has dismissed comes back for another file, and not because the same one fails again.

<b>A file goes when it is here, when nobody wants it any more, or when the bucket turns out to lack it and nothing of it is here</b>

- app: [notices files that are of no use](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L358)
- app: [notices no file that is no longer kept](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L406) – Only what somebody still wants is noticed.
- app: [keeps a file that cannot be read](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L442)

TEXT: <b>the 16-byte key id of the graph's key, in lowercase hex, used to look up the graph's Keychain item</b> (see Encryption)

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)

INTEGER 1: <b>set by `ge sync add` until the engine creates `devices/v1/directory` or confirms it already created it, or until the graph is merged</b>; forces the engine through the first-sync check after a crash

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- app: [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L830) – Stops after every request, transaction and use of the key store. Another device may join before the first one goes on.
- app: [two copies](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L752) – Two copies are added at once, and one goes on at any request of the other. One syncs, and the other stops, with one key and with two. The step of a merge then brings everything together.
- model: [one copy goes on and the other can merge](../../formalization/test_first_sync.py#L224)

<b>The engine adds each notice once and keeps the latest 50.</b>

- app: [latest notices](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1661)

## [The log](../../docs/storage-sync-next/local-database.md#the-log)

<b>It keeps every change it writes and every change it receives, from every device, and deletes none. It keeps invalid changes and those that wait too, with their bytes.</b>

- app: [changes that wait for an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1102)
- app: [invalid changes apply as nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1315)
- app: [numbers stay](../../Nodal/GraphKit/Tests/GraphLogStoreTests/ChangeNumberTests.swift#L13)

So <b>any device, and any copy of its directory, can bring back what the bucket loses</b>.

- app: [any loss](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L1297) – Edits, cycles, failures, stops, copies, restored disks and repairs, while the bucket is emptied, goes back or loses any of its objects. One repair on each device then brings back all that some device has.
- app: [backup repairs the bucket](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1034) – No device is left, and the bucket has lost some objects, or all of them. A repair of the backup brings back what it holds.
- model: [a repair leaves nothing out](../../formalization/test_repair.py#L166)

## [Modes](../../docs/storage-sync-next/local-database.md#modes)

<b>Every write makes a change in both modes, and the writer posts the change notification in both</b>, since another program may have the graph open.

- ge: [posts the notification also when it is interrupted as it commits](../../cli/src/DAL/Log/StoreSpec.hs#L714) – (any other program that changes a graph posts it too, so this tells nothing while one does) (needs change notifications)
- app: [changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1190)
- Not checked: The notification is tried only in local graphs.

Switching a local graph to synced (`ge sync add`) <b>sets `mode`, stores or reuses the graph's key in the Keychain, records `sync_state.key_id`</b>, and sets `first_sync_pending = 1`.

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- app: [reuses the key](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L324) – One good item is used, whatever else is there.
- app: [adds a local graph](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L174)

<b>It also gives the database a new device id</b>, and forgets any earlier bucket, which sets `repair = 1` (see Rebuilding and …

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)

… <b>forgets any earlier bucket, which sets `repair = 1`</b> …

- app: [forgets an earlier bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L246) – What a graph remembers of an earlier bucket goes.
- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)

<b>It commits in one short transaction</b>, and the upload is background work.

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- app: [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L830)

<b>`ge sync add` refuses before any of this if the bucket already holds the graph</b> (see Commands and configuration).

- app: [adds no second copy](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L377) – Another copy of the graph was added first.
- app: [refusals](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L281) – Nothing changes, neither here nor in the key store nor in the bucket.

<b>If the graph is there already and isn't this device's own create, the engine stops with `graph-already-exists`</b>, and `ge sync join --merge` is the way on.

- app: [two copies](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L752)
- app: [copies added at once](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1107) – Copies of a local graph are added to one place, on devices with the same key or with one each, and neither `add` finds anything there, since no service has sent anything yet. The services then begin at once. One goes on, and the other stops and is merged.
- model: [one copy goes on and the other can merge](../../formalization/test_first_sync.py#L224)

<b>The repair then sends whatever the bucket lacks, which is the whole log if the bucket is empty</b> (see Rebuilding and recovery: The repair).

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)

Nothing is rewritten: <b>no tag changes, and every fact keeps the change that created it</b>.

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- Not checked: Only the ids of the changes are compared.

<b>The whole import is the first change of its log</b> (see Imports, types and migration).

- ge: [carries over nodes, edges, data, times, types and URLs](../../cli/src/Graph/Import/NodeFilesSpec.hs#L81)
