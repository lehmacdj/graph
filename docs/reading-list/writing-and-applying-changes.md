# Writing and applying changes

[The document](../../docs/storage-sync-next/writing-and-applying-changes.md) · [All documents](README.md)

<details><summary>7 of 109 rules have no test</summary>

- It encodes and hashes each action as it makes it, and buffers the encoded actions in rows of the transaction, each at most the item cap. [↓](#no-test-1)
- Only the engine applies received changes and retries those that wait. Clients never do. [↓](#no-test-2)
- The engine posts the change notification after it commits. [↓](#no-test-3)
- A change that doesn't fit in a background session is applied when the app is in the foreground. [↓](#no-test-4)
- The app adds that it has to stay open, since the latest edits may otherwise be lost: nothing keeps an edit on disk that isn't written yet. [↓](#no-test-5)
- On iOS, the app asks for time in the background until it is. [↓](#no-test-6)
- In the app, an edit that waits can't be cancelled. [↓](#no-test-7)

</details>

<details><summary>Sections</summary>

- [Writing a change](#writing-a-change)
- [Applying a change](#applying-a-change)
  - [Receiving](#receiving)
  - [The steps](#the-steps)
- [After an upgrade](#after-an-upgrade)
- [Long transactions](#long-transactions)
- [Waiting writers](#waiting-writers)
- [Tombstones](#tombstones)

</details>

A change is written, and applied on every other device, <b>whole and in one transaction</b> (see Operations).

- ge: [writes nothing when nothing changes, or when the change fails](../../cli/src/DAL/Log/StoreSpec.hs#L124)
- app: [nothing changed or failed writes nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L549)
- app: [undoes only the change that fails](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1237) – A change that fails half-way leaves nothing of itself.
- Not checked: Rollback is checked without observing intermediate reads.

## [Writing a change](../../docs/storage-sync-next/writing-and-applying-changes.md#writing-a-change)

It makes the <b>checks every write transaction makes</b> (see Local database: Connections and transactions).

- ge: [goes on as usual after a transaction that was refused](../../cli/src/DAL/Log/StoreSpec.hs#L702)
- app: [refuses newer schema and maintenance](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L401)
- Not checked: Only maintenance and schema checks are identified here.

It inserts the change's row in `change`, <b>without an id and in state 3</b>, which gives the change its local number.

- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L453)
- Not checked: The initial id and state before actions are not inspected.

So <b>an action that kills a tag of the same change leaves no tombstone</b>.

- ge: [names what the same change created by its index, and leaves no tombstone](../../cli/src/DAL/Log/StoreSpec.hs#L105)
- shared case: [own tag removed](../../docs/storage-sync-vectors/merge.json#L312) – A change removes what it added itself, and adds it again.

It <b>advances the clock once, as one local event</b>.

- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L453)
- app: [receive run, in formalization/stores/compare.py](../../formalization/stores/compare.py#L415)
- Not checked: The comparison checks the exact event for Swift writes.

<b>The change carries the timestamp.</b>

- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L453)

It <b>applies the change's actions to the tables in order, by the same rules as for received changes</b>, and updates the node times.

- ge: [names what the same change created by its index, and leaves no tombstone](../../cli/src/DAL/Log/StoreSpec.hs#L105)
- ge: [edit, in formalization/stores/compare.py](../../formalization/stores/compare.py#L558) – Runs one edit and checks the changes that it wrote.
- app: [large changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1390) – A change over the item cap is written in rows, and the same bytes come out of them on both sides.
- app: [edit, in formalization/stores/compare.py](../../formalization/stores/compare.py#L558)
- Not checked: Final states do not pin the internal sequence.

… <b>updates the node times</b>.

- ge: [edit, in formalization/stores/compare.py](../../formalization/stores/compare.py#L558)
- app: [times](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L826)
- app: [edit, in formalization/stores/compare.py](../../formalization/stores/compare.py#L558)

<a name="no-test-1"></a>It <b>encodes and hashes each action as it makes it</b>, and buffers the encoded actions in rows of the transaction, each at most the item cap.

- **Nothing checks this.**
- Not checked: It is about how the writer works. The tests see only the result.

… <b>buffers the encoded actions in rows of the transaction, each at most the item cap</b>.

- ge: [keeps a large change in rows, which hold the operation's bytes](../../cli/src/DAL/Log/StoreSpec.hs#L261)
- app: [large changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1390)

Before it applies an action with a list of tags, it checks each tag: it refuses the change if <b>a tag belongs to a live row of another fact than the action names</b>, or to a change that isn't applied here.

- shared case: [edge for another edge](../../docs/storage-sync-vectors/writer-tags.json#L77) – The edge has another sink.
- shared case: [data for an edge](../../docs/storage-sync-vectors/writer-tags.json#L107) – The data is that of an end of the edge.
- shared case: [node for its data](../../docs/storage-sync-vectors/writer-tags.json#L157) – A node and its data are different facts.
- shared case: [after a right action](../../docs/storage-sync-vectors/writer-tags.json#L197) – Nothing of the change is written, its first action included.
- shared case: [one wrong tag of two](../../docs/storage-sync-vectors/writer-tags.json#L177) – The other tag is right.

… <b>to a change that isn't applied here</b>.

- shared case: [change not here](../../docs/storage-sync-vectors/writer-tags.json#L207) – Its change never arrived.
- shared case: [change of a newer program](../../docs/storage-sync-vectors/writer-tags.json#L217) – Its change waits for an update of the program.

<b>A tag that is no longer live passes</b>, since a user may save over a version that has been replaced meanwhile.

- shared case: [replaced version](../../docs/storage-sync-vectors/writer-tags.json#L37) – The version that the user saw was replaced meanwhile.
- shared case: [dead tag of another fact](../../docs/storage-sync-vectors/writer-tags.json#L47) – It isn't live, so nothing is lost.
- shared case: [dead tag of the same change](../../docs/storage-sync-vectors/writer-tags.json#L67) – It was replaced already.

… the number of actions before the actions, and the import flag, the random bytes, the program and the zone after them, <b>as rows of their own, so that no action row is cut again</b>.

- ge: **no test**
- app: [large changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1390)
- Not checked: Part count does not establish the exact boundaries.

<b>It computes the id, and fills in the change's row, with `not_sent = 1`</b>.

- ge: [read, in formalization/import/result.py](../../formalization/import/result.py#L34)
- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L453)

<b>It records the change in `meta.previous`.</b>

- ge: [read, in formalization/import/result.py](../../formalization/import/result.py#L34)
- ge: [edit, in formalization/stores/compare.py](../../formalization/stores/compare.py#L558)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L453)

<b>It decodes and validates what it encoded, with the same code that validates received changes.</b>

- ge: [writes no change that a reader would refuse](../../cli/src/DAL/Log/StoreSpec.hs#L216)
- app: [writes no invalid change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/WrittenChangeTests.swift#L13) – A program that takes the zone for seconds writes a change that every reader would refuse. The edit fails, and the graph is as it was before.

<b>If anything fails, it rolls the change back and gives a readable error that keeps the code.</b>

- ge: [writes no change that a reader would refuse](../../cli/src/DAL/Log/StoreSpec.hs#L216)
- app: [writes no invalid change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/WrittenChangeTests.swift#L13)

<b>A transaction that changes nothing writes no change.</b>

- ge: [writes nothing when nothing changes, or when the change fails](../../cli/src/DAL/Log/StoreSpec.hs#L124)
- app: [nothing changed or failed writes nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L549)

<b>A change larger than 512 MiB is refused</b> (see Operations: Limits).

- ge: [refuses a change over 512 MiB, and writes nothing of it](../../cli/src/DAL/Log/StoreSpec.hs#L274)
- app: [refuses too large changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1632) – By the actions, as soon as they are too large, and by the whole size at the end.

<b>The commit is flushed to disk before the command reports success</b> (see Local database: Durability).

- ge: [sets on every connection what makes commits durable](../../cli/src/DAL/Log/StoreSpec.hs#L593)
- app: [own changes are flushed](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L536) – Own changes are on stable storage when `write` returns.
- app: [after each commit](../../Nodal/GraphKit/Tests/GraphSyncTests/PowerFailureTests.swift#L15) – The power fails after each commit of a device that edits, sends and reads. Commits that aren't flushed can then be lost, but no later one without those before it, since SQLite reads its log up to the first frame that isn't whole. Files count as flushed once they have their names. That they are is tested with the store of files.
- Not checked: Flush settings and simulated loss do not exercise real power failure.

After it, in both modes, <b>the writer posts the Darwin notification `io.github.lehmacdj.graph.changed`</b>, so that the engine and other programs that have the graph open learn of the …

- ge: [posts the notification also when it is interrupted as it commits](../../cli/src/DAL/Log/StoreSpec.hs#L714) – (any other program that changes a graph posts it too, so this tells nothing while one does) (needs change notifications)
- app: **no test**
- Not checked: The listener does not establish the exact ordering relative to commit.

<b>The engine also scans when it starts.</b>

- app: [stops and starts again](../../Nodal/GraphKit/Tests/SyncServiceTests/EmbeddedServiceTests.swift#L174) – The app goes to the background and comes back. What it sent at last is announced.

## [Applying a change](../../docs/storage-sync-next/writing-and-applying-changes.md#applying-a-change)

<a name="no-test-2"></a><b>Only the engine applies received changes and retries those that wait. Clients never do.</b>

- **Nothing checks this.**
- Not checked: It is about what the clients leave out.

<b>Changes apply in any order, each whole and in one transaction.</b>

- app: [undoes only the change that fails](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1237)
- proof: [convergence](../../formalization/lean/Graph.lean#L548) – Devices that hold the same changes show the same graph, also if one of them had to wait for a newer program first. The order of rows may differ.
- shared case: [edge removed](../../docs/storage-sync-vectors/merge.json#L53) – Without node tags, nothing is left.
- shared case: [data replaced](../../docs/storage-sync-vectors/merge.json#L1206) – The later version is the only one.
- Not checked: No program is killed in the middle of a large change: a kill leaves what was committed before, and a large change is one transaction too.

<b>Nothing waits for an earlier change of the same device</b>, so a removal may arrive before the add it removes, and the tables are the same in the end.

- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L879) – A change applies whatever is missing before it, and only once.
- Not checked: The old position model waits for gaps.

### [Receiving](../../docs/storage-sync-next/writing-and-applying-changes.md#receiving)

A fetched segment reaches the database <b>only once it has opened whole and passed its checks</b> (see Object storage: Segments).

- app: [invalid segments and changes without an ID](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1339)
- Not checked: An invalid trailing byte exercises frame rejection after a valid change.

For each change in it, the engine <b>computes the id and looks it up in `change`</b>:

- app: [segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L905) – What a segment holds is recorded, also of changes that were there.
- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L879)

It is there <b>in any state but 0: the device has it already, and it is skipped</b>.

- app: [change that is held](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1012) – A change that the database holds, because it wrote it or received it before.
- app: [receive run, in formalization/stores/compare.py](../../formalization/stores/compare.py#L415)
- shared case: [waits twice](../../docs/storage-sync-vectors/merge.json#L5966) – It still waits the second time.
- Not checked: No isolated repeated pending change is asserted.

It has no id: <b>it is skipped with a notice</b>.

- app: [invalid segments and changes without an ID](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1339)

Otherwise <b>its bytes are stored, and it is classified</b> (see Unknown and invalid operations).

- app: [large changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1390)
- app: [changes that wait for an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1102)
- app: [invalid changes apply as nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1315)

<b>If it waits for an upgrade, it gets state 2.</b> If it is invalid, it gets state 4 and has no other effect, except that …

- app: [changes that wait for an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1102)

<b>If it is invalid, it gets state 4 and has no other effect</b>, except that tombstones of its tags are deleted, since those tags never exist.

- app: [invalid changes apply as nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1315)
- proof: [holds finish](../../formalization/lean/Graph.lean#L461) – An invalid change has no effect, except that its tags never exist.
- shared case: [invalid change](../../docs/storage-sync-vectors/merge.json#L3854) – An invalid change applies as nothing: it adds nothing, kills nothing and gives no time. A tag of it needs no tombstone. The last id must be 12 characters long.

… <b>tombstones of its tags are deleted</b> …

- app: [invalid changes apply as nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1315)
- proof: [holds finish](../../formalization/lean/Graph.lean#L461)

<b>Otherwise it is applied by the steps below, whatever its timestamp.</b>

- app: [change from far ahead](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L953) – Such a change applies at once, and doesn't move the clock there.
- shared case: [far ahead](../../docs/storage-sync-vectors/merge.json#L6165) – It applies like any other, and its time doesn't count.
- Not checked: The change-set model can wait for a clock.

The changes of a segment, <b>the rows of `segment_change` and the row of `segment` are saved together</b>, in one transaction.

- app: [segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L905)
- app: [after each commit](../../Nodal/GraphKit/Tests/GraphSyncTests/PowerFailureTests.swift#L15)
- Not checked: The crash check assumes one entry per position in its generated segments.

If a segment is too much for one transaction of about a second, <b>its changes go first, and its row and the last of them in the last transaction</b>.

- app: [a backlog is applied in several transactions](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L931) – A backlog holds up other writers only for a moment at a time. The segment counts as read with the last of its changes.
- Not checked: An interrupted batch excludes early marking but does not pin the last commit boundary.

### [The steps](../../docs/storage-sync-next/writing-and-applying-changes.md#the-steps)

<b>Apply the change's actions in array order</b>, each as `Store.act` in Graph.lean says.

- shared case: [own tag removed](../../docs/storage-sync-vectors/merge.json#L312)
- Not checked: The resulting facts alone cannot distinguish every application order.

<b>Update the times of the nodes that the change touched.</b>

- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530) – The device computes what the set of its changes amounts to, whatever arrives, in whatever order, and however often.
- shared case: [label not touched](../../docs/storage-sync-vectors/merge.json#L3484) – An edge touches its ends, not its label.
- shared case: [killed add counts](../../docs/storage-sync-vectors/merge.json#L3570) – An action touches its nodes whatever happens to its tag, also if the tag was killed before.
- Not checked: Lean finishes before updating times and the Python reference updates times per action.

<b>Advance the clock once, by the receive rule</b>, from the change's timestamp.

- app: [receive run, in formalization/stores/compare.py](../../formalization/stores/compare.py#L415)
- shared case: [two in a row](../../docs/storage-sync-vectors/merge.json#L6072) – The clock takes a step for each.
- shared case: [valid](../../docs/storage-sync-vectors/merge.json#L5812) – Its time counts, and its zone doesn't.
- Not checked: The Python store model advances the clock before applying actions.

<b>Delete the tombstones of the change's own tags</b>, and set its state to

- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L879)
- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530)
- shared case: [edge removed](../../docs/storage-sync-vectors/merge.json#L53)
- Not checked: Lean prunes before updating node times.

Delete the tombstones of the change's own tags, and <b>set its state to 3</b>. So killing a tag deletes its row wherever it is, and leaves a tombstone if …

- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L879)

So <b>killing a tag deletes its row wherever it is</b>, and leaves a tombstone if its change isn't decided yet.

- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530)
- shared case: [tag of a node](../../docs/storage-sync-vectors/merge.json#L420) – A remove-edge kills a node tag, and a remove-node kills the tag of an edge.
- shared case: [replaces an edge](../../docs/storage-sync-vectors/merge.json#L2027) – A replaces list kills the tag of an edge.
- shared case: [removal kills a version](../../docs/storage-sync-vectors/merge.json#L2093) – A remove-node kills a version.

<b>No step compares timestamps to choose a version.</b>

- shared case: [order by time](../../docs/storage-sync-vectors/merge.json#L2145) – Versions are listed by the time of their change, not by the order of arrival.
- shared case: [conflict](../../docs/storage-sync-vectors/merge.json#L1297) – Two devices set the data concurrently.

<a name="no-test-3"></a><b>The engine posts the change notification after it commits.</b>

- **Nothing checks this.**
- Not checked: No test looks at the order.

<b>A larger change gets a transaction of its own, announced as a long write</b> (see Long transactions).

- app: [readers see the graph before](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LargeChangeReadersTests.swift#L14) – The clock is read once the change's actions are applied. At that moment another program reads the graph.

Until that transaction commits, <b>other processes read the state before the change</b>.

- ge: **no test**
- app: [readers see the graph before](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LargeChangeReadersTests.swift#L14)

## [After an upgrade](../../docs/storage-sync-next/writing-and-applying-changes.md#after-an-upgrade)

After an upgrade, the engine <b>classifies the changes in state 2 again and applies those that the new program knows</b>, by the ordinary rules.

- app: [after an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1120) – As if an older program had received changes that this one knows.
- app: [changes that wait for an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1102)
- app: [clock after an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1032) – A change that waited for an update of the program moves the clock once it applies.

<b>It says which devices' waiting changes applied.</b>

- app: [after an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1120)
- app: [update during maintenance](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1236) – Changes that waited for an update apply once the graph can be written.

<b>If `sync_state.repair_unread` is set and no change waits any more, it adds the notice `repair again`</b>, which asks for another repair, since the earlier one couldn't tell which …

- app: [changes that wait for an update](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L847) – A change of a newer version may need files that this one can't tell.
- Not checked: The last waiting change succeeds without another still pending.

<b>The engine then clears the key.</b>

- app: [changes that wait for an update](../../Nodal/GraphKit/Tests/GraphSyncTests/RepairTests.swift#L847)

## [Long transactions](../../docs/storage-sync-next/writing-and-applying-changes.md#long-transactions)

<b>A large change is one that is larger than the item cap.</b>

- ge: **no test**
- app: [lack of space](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1254)
- Not checked: The exact boundary is not tested.

<b>All other long work is split.</b>

- ge: **no test**
- app: [many tiny changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1750) – Applying them again takes several transactions too.

<b>Small changes are applied in batches, which are limited by the number of changes as well as by their size (see Waiting writers)</b>, so that thousands of tiny ones, or entries without an id, don't make one long transaction.

- app: [a backlog is applied in several transactions](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L931)

… <b>limited by the number of changes</b> …

- app: [many tiny entries](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1732) – They come in several transactions, and there is one notice for all. While a new device joins, nobody else can write, so these are larger.
- app: [many tiny changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1750)

… <b>as well as by their size</b> …

- app: [a backlog is applied in several transactions](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L931)

An import of node files writes its graph <b>in a directory that no other process opens until the graph is complete</b>, so it blocks nobody.

- ge: [leaves alone what appears at the target during the import](../../cli/src/Graph/Import/NodeFilesSpec.hs#L1030)

<b>Before the engine applies a large change, it checks that the volume has about that much free space.</b>

- app: [lack of space](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1254)

If not, <b>it records a readable error</b>, such as "applying a change of 540 MB from \<device\> needs about 6.5 GB of free …

- app: [update without space](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L479) – A change that waited for an update needs space first. It applies once there is some.
- app: [lack of space](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1254)
- Not checked: The error code and amounts are asserted separately from the wording.

… <b>retries with the download backoff</b>.

- app: [update without space](../../Nodal/GraphKit/Tests/GraphSyncTests/EngineFaultsTests.swift#L479)
- Not checked: A forced retry does not check the delay.

<b>Other changes go on applying meanwhile</b>, since changes apply in any order.

- app: [lack of space](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1254)

<b>The same holds for any change that can't be applied now</b>, for example because its stored bytes are damaged.

- app: [goes on after a damaged change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1195) – One change that can't be read doesn't hold up the others.
- app: [undoes only the change that fails](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1237)

<b>Writers refuse a change that is larger than 512 MiB, with a readable error that keeps the code.</b>

- ge: [refuses a change over 512 MiB, and writes nothing of it](../../cli/src/DAL/Log/StoreSpec.hs#L274)
- app: [refuses too large changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1632)

<b>A writer warns when a change it writes is larger than 64 MiB, and the change goes ahead.</b>

- ge: [says that a change is over 64 MiB once its transaction has ended](../../cli/src/DAL/Log/StoreSpec.hs#L727)
- app: [warns once of a large change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1597)
- app: [warns of the whole size](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1612) – What the change has besides its actions counts too.
- Not checked: Configured thresholds do not pin the default.

<b>If the session ends before the transaction commits, the change rolls back</b>, and the engine applies it again from the start in a later session.

- app: [stops anywhere](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1702) – The engine is stopped after every single request and transaction, also between a request and its answer, and another one goes on.

… <b>the engine applies it again from the start in a later session</b>.

- app: [lack of space](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1254)

<a name="no-test-4"></a><b>A change that doesn't fit in a background session is applied when the app is in the foreground.</b>

- **Nothing checks this.**
- Not checked: It needs the background of iOS, which no test has.

A program that both runs the engine and reads the graph, such as the iOS app, <b>reads through a connection other than the engine's</b>.

- app: [readers see the graph before](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LargeChangeReadersTests.swift#L14)

<b>Its reads then go on, on the committed state, while the engine applies a large change.</b>

- app: [readers see the graph before](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LargeChangeReadersTests.swift#L14)

## [Waiting writers](../../docs/storage-sync-next/writing-and-applying-changes.md#waiting-writers)

Long writes are announced <b>through a lock file, `<graph>/long-write.lock`</b>.

- ge: [waits for a large change of another program, and for no other](../../cli/src/DAL/Log/StoreSpec.hs#L299)
- app: [long work is announced](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1532) – Who waits for them is to know that they can take long, until others can write.
- Not checked: The tests share the implementation's file name.

A process that has begun its write transaction (<b>after `BEGIN IMMEDIATE`) takes an exclusive `flock`</b> on the file as soon as it knows that the transaction may be long.

- ge: **no test**
- app: [long work is announced](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1532)
- Not checked: Exclusion is checked without the SQL ordering.

<b>It keeps the lock until the transaction ends.</b>

- ge: **no test**
- app: [long work is announced](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1532)
- app: [announcements are tried again](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1558) – Whoever looks at the file has the lock for an instant, in which an announcement fails.

<b>before it applies a large change</b>;

- app: [readers see the graph before](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LargeChangeReadersTests.swift#L14)
- Not checked: The test looks after the actions, not before them.

<b>before it marks what has to be sent again or looked at</b>, empties the tables for a rebuild, or drops the records of segments that are gone;

- app: [long work is announced](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1532)
- Not checked: Only the end of a listing is tested.

… <b>empties the tables for a rebuild, or drops the records of segments that are gone</b>;

- app: [long work is announced](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1532)
- Not checked: The test looks when the transaction commits, not when the work begins.

<b>when a change it writes grows beyond the item cap</b>.

- ge: **no test**
- app: [announcements are tried again](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1558)

<b>A process whose edit finds the database busy holds it shared until its transaction has begun.</b>

- ge: [says that it waits, so that the engine lets it write first](../../cli/src/DAL/Log/StoreSpec.hs#L336)
- app: [edits that wait say so](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2157) – Only an edit says that it waits, and only until it has begun or failed.

<b>Once its transaction for received changes has begun, and before it writes, it looks whether somebody holds that lock. If so, it rolls back and tries again.</b>

- app: [edits between received changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1814) – An edit that waits for the database writes before the next transaction of received changes, each of which is small.
- app: [an edit that waits after the engine writes before it](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1843) – Also one that begins to wait while the engine waits too, for the same program.

<b>After 5 seconds it stops looking, so that neither a stopped program nor edits without end hold up sync for good, and has another 5 seconds to begin.</b>

- app: [edits do not hold up received changes for good](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1891) – Nor does one that never ends, as in a program that was stopped, or many that follow each other. A long write that has stopped too changes nothing, once others can write.

<b>It then gives up until its next round.</b>

- app: [the engine waits for a long write too](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1914) – Without telling the user of it. While that runs, the engine begins its two rounds anew: edits go first again if it ends in the first one, or else after the next transaction.
- Not checked: That the next round tries again isn't checked.

While others may write, <b>one of its transactions has at most 100 changes or 128 KiB, unless a single change is larger.</b>

- app: [edits between received changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1814)
- app: [a larger entry after an empty one](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2189) – The limit on the size counts what is there already, however small.

<b>A join and a rebuild keep transactions of about a second and look for no edit, since nobody else may write then.</b>

- app: [edits do not hold up a rebuild or a join](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1937) – While nobody else can write, no edit is waited for: it would only be refused, and may need this store to end its wait.
- Not checked: How long a transaction takes isn't checked.

<b>They try to begin again and again, and look at the lock files between the tries:</b>

- ge: [waits for a large change of another program, and for no other](../../cli/src/DAL/Log/StoreSpec.hs#L299)
- app: [waiting for a long write](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1490) – A writer that finds the database locked waits if the holder announced a long write, and fails otherwise.

<b>An edit says after 5 seconds that it waits, and fails after about 30 seconds with a readable error.</b>

- ge: [waits for a large change of another program, and for no other](../../cli/src/DAL/Log/StoreSpec.hs#L299)
- ge: [reads while another program writes, and says to try again a write that waited](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1463)
- app: [waiting for a long write](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1490)
- Not checked: The waits are counted at 10 ms each; no clock is read.

<b>Only the time counts in which it is the next one of its program, since a program's edits keep their order.</b>

- app: [each edit has its own time](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2040) – The time that an edit waits for an earlier one doesn't count.
- app: [edits keep their order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2204) – While an edit waits, the app can read, and later edits wait their turn, since they may rely on it. One that the user cancels makes way.

<b>Other writers fail after 5 seconds.</b>

- app: [the engine waits for a long write too](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1914)
- Not checked: Only receiving is checked.

<b>While a long write is announced, nobody gives up.</b>

- ge: [waits for a large change of another program, and for no other](../../cli/src/DAL/Log/StoreSpec.hs#L299)
- app: [waiting for a long write](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1490)
- app: [the engine waits for a long write too](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1914)

<b>The message says that a lot is being written to the graph and that this can take minutes.</b>

- ge: [lets the user interrupt vi's wait for …, and keeps the edit](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1756)
- app: **no test**
- Not checked: Only the start of the message is checked in ge, and nothing in the app.

<a name="no-test-5"></a><b>The app adds that it has to stay open, since the latest edits may otherwise be lost: nothing keeps an edit on disk that isn't written yet.</b>

- **Nothing checks this.**
- Not checked: No test reads this text.

<a name="no-test-6"></a><b>On iOS, the app asks for time in the background until it is.</b>

- **Nothing checks this.**
- Not checked: It needs the background of iOS, which no test has.

Failed edits in the app <b>are told over any screen until the user dismisses them, also after the app was started again.</b>

- app: [failures of edits](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L424) – Whoever made an edit may be on another screen when it fails, or iOS may have ended the app.

<b>An edit that was going on when the app ended is told then too, as one to check, since it may have been written.</b>

- app: [failures of edits](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L424)

<b>In `ge`, the user can interrupt it.</b>

- ge: [says that it waits, so that the engine lets it write first](../../cli/src/DAL/Log/StoreSpec.hs#L336)
- ge: [lets the user interrupt vi's wait for …, and keeps the edit](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1756)

<a name="no-test-7"></a><b>In the app, an edit that waits can't be cancelled.</b>

- **Nothing checks this.**
- Not checked: The app has no button for it.

<b>Whoever is cancelled while it waits writes nothing, except a rebuild that has begun, which goes on.</b>

- ge: [says that it waits, so that the engine lets it write first](../../cli/src/DAL/Log/StoreSpec.hs#L336)
- app: [who is cancelled while waiting writes nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2010) – A cancellation counts also if it comes just after the pause between two tries, while the store does something else. Who doesn't have to wait writes all the same.
- app: [a cancelled rebuild waits](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2074) – Also while another program writes for a moment. Before it has begun, it can be stopped.
- app: [a rebuild goes on though cancelled](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2108) – Nobody could write while it is half done.

<b>No process waits for one of the two files, since a stopped program could hold it for good.</b>

- ge: [waits for a large change of another program, and for no other](../../cli/src/DAL/Log/StoreSpec.hs#L299)
- app: [edits do not hold up received changes for good](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1891)
- app: [announcements are tried again](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1558)
- app: [waiting for a long write](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1490)

<b>A program that can't make or lock a file goes on without it.</b>

- ge: [writes though it can't say that it waits: …locked…read-only](../../cli/src/DAL/Log/StoreSpec.hs#L365)
- app: [edits that cannot announce themselves](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2122) – An edit goes on without its announcement: if an engine was stopped while it looked, or if the file can't be made.
- app: [announcements are tried again](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1558)

<b>The kernel releases a lock if its holder crashes, which is why they are files.</b>

- ge: **no test**
- app: [service is killed](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L326) – The service is killed while it sends, and another one goes on. A second service waits.
- Not checked: Only sync.lock is tested.

`flock` locks belong to an open file description, <b>so every connection opens the files itself.</b>

- ge: **no test**
- app: [long work is announced](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1532)
- app: [edits that wait say so](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2157)

<b>Readers never wait.</b>

- ge: **no test**
- app: [readers see the graph before](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LargeChangeReadersTests.swift#L14)
- app: [edits that cannot announce themselves](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L2122)

`ge sync status` and the app <b>show waiting changes by reason</b>, and whether a long write is running.

- ge: [changes that wait](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L1924) – By their reasons: an update, or what the error says.
- app: **no test**

… <b>whether a long write is running</b>.

- ge: **no test**
- app: [status during a long write](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L2008)

## [Tombstones](../../docs/storage-sync-next/writing-and-applying-changes.md#tombstones)

A tombstone records that a tag was killed whose change hasn't been applied yet, so that <b>a late add of that tag stays dead</b>.

- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L879)
- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530)
- shared case: [edge removed](../../docs/storage-sync-vectors/merge.json#L53)

<b>That the change was received isn't enough, since it may wait.</b>

- app: [removal before an add that waits](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1151) – A removal arrives before what it removes, which waits for an update meanwhile.
- shared case: [change of a newer program](../../docs/storage-sync-vectors/merge.json#L3938) – A change with an unknown action waits and applies as nothing until the program is updated. A tag of it is a tombstone until then.

<b>Once the change is applied, it never applies again, and its tombstones go.</b>

- ge: **no test**
- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L879)
- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530)

<b>Its tombstone then stays</b>, which is harmless.

- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530)
- shared case: [tag that never arrives](../../docs/storage-sync-vectors/merge.json#L475) – It stays as a tombstone.

## Definitions in [lean/Graph.lean](../../formalization/lean/Graph.lean)

<b>`` let rows := s.rows.filter (·.1 ∉ a.kills) ``</b>

- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530)
- shared case: [both tags removed](../../docs/storage-sync-vectors/merge.json#L214) – A removal can list several tags.
- shared case: [tag of a node](../../docs/storage-sync-vectors/merge.json#L420)
- shared case: [conflict resolved](../../docs/storage-sync-vectors/merge.json#L1606) – One version replaces both.
- shared case: [replaces an edge](../../docs/storage-sync-vectors/merge.json#L2027)

<b>`` a.kills.filter fun t => t.change ∉ s.done ∧ t.change ≠ id ``</b>

- ge: [names what the same change created by its index, and leaves no tombstone](../../cli/src/DAL/Log/StoreSpec.hs#L105)
- app: [invalid changes apply as nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1315)
- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530)
- shared case: [tag that never arrives](../../docs/storage-sync-vectors/merge.json#L475)
- shared case: [change of a newer program](../../docs/storage-sync-vectors/merge.json#L3938)
- shared case: [own tag removed](../../docs/storage-sync-vectors/merge.json#L312)
- Not checked: That a tag of the same change gets a tombstone which is deleted again would pass.

<b>`` | some f => if ⟨id, index⟩ ∈ tombstones then rows ``</b>

- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530)
- shared case: [node removed](../../docs/storage-sync-vectors/merge.json#L802) – Its times stay.
- shared case: [edge removed](../../docs/storage-sync-vectors/merge.json#L53)
- shared case: [data](../../docs/storage-sync-vectors/merge.json#L1121) – A node with data exists without a node tag.
- shared case: [data replaced](../../docs/storage-sync-vectors/merge.json#L1206)
- shared case: [removal kills a version](../../docs/storage-sync-vectors/merge.json#L2093)
