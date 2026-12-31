# Identifiers and clocks

[The document](../../docs/storage-sync-next/identifiers-and-clocks.md) · [All documents](README.md)

<details><summary>2 of 73 rules have no test</summary>

- Every other new node gets a random id, plain label nodes included. [↓](#no-test-1)
- … a segment with one in its framing, is invalid. [↓](#no-test-2)

</details>

<details><summary>Sections</summary>

- [Identifiers](#identifiers)
- [Integers](#integers)
- [The hybrid logical clock](#the-hybrid-logical-clock)
- [What the clock is for](#what-the-clock-is-for)
- [Drift](#drift)

</details>

## [Identifiers](../../docs/storage-sync-next/identifiers-and-clocks.md#identifiers)

Node id, or NID: <b>12 base62 characters</b> (`0`–`9`, `A`–`Z`, `a`–`z`), compared exactly.

- shared case: [node too short](../../docs/storage-sync-vectors/operations.json#L2540) – A node id of 11 characters.
- shared case: [node too long](../../docs/storage-sync-vectors/operations.json#L2547) – A node id of 13 characters.
- shared case: [node not base62](../../docs/storage-sync-vectors/operations.json#L2561) – A node id with a hyphen.
- shared case: [node not ascii](../../docs/storage-sync-vectors/operations.json#L2568) – A node id of 12 characters and 13 bytes.

… <b>12 base62 characters (`0`–`9`, `A`–`Z`, `a`–`z`), compared exactly</b>.

- shared case: [node not base62](../../docs/storage-sync-vectors/operations.json#L2561)

<b>The origin is `000000000000`.</b>

- shared case: [nodes](../../docs/storage-sync-vectors/system-nodes.json#L3)
- shared case: [edge removed](../../docs/storage-sync-vectors/merge.json#L53) – Without node tags, nothing is left.

<b>Every node field of a change (node, source, label, sink) must be a NID</b>.

- shared case: [node line feed](../../docs/storage-sync-vectors/operations.json#L2554) – A node id with a line feed after its 12 characters.
- shared case: [edge label text](../../docs/storage-sync-vectors/operations.json#L2526) – The label is text, not a node.
- shared case: [edge source bytes](../../docs/storage-sync-vectors/operations.json#L2533) – A node id as a byte string.
- shared case: [add edge sink false](../../docs/storage-sync-vectors/operations.json#L2092) – No known field can be false.

<b>System nodes have fixed ids</b> that programs know, in a table in each implementation.

- shared case: [nodes](../../docs/storage-sync-vectors/system-nodes.json#L3)
- shared case: [edges](../../docs/storage-sync-vectors/system-nodes.json#L43)
- shared case: [texts](../../docs/storage-sync-vectors/system-nodes.json#L255)

`shared/system-nodes.json` defines every system node, and <b>all programs use it</b>.

- shared case: [nodes](../../docs/storage-sync-vectors/system-nodes.json#L3)
- Not checked: The resulting ids are checked independently of which table was used.

<a name="no-test-1"></a><b>Every other new node gets a random id, plain label nodes included.</b>

- **Nothing checks this.**
- Not checked: No test looks at the ids of new nodes.

<b>No command creates a node with an id that the user chose or that was derived from text.</b>

- ge: [mk a/@7 without node 7 is refused, and says which node](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L461)
- app: **no test**

Change id: <b>16 bytes, computed from the change's bytes</b> (see Operations: The id of a change).

- shared case: [change ids](../../docs/storage-sync-vectors/change-ids.json#L2)

<b>A device keeps the ids of the changes that it has applied, and skips a change that is among them.</b>

- app: [segments](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L878) – What a segment holds is recorded, also of changes that were there.
- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L852) – A change applies whatever is missing before it, and only once.
- shared case: [one two one](../../docs/storage-sync-vectors/merge.json#L6103) – The device has the first one still.

Tag: `(change id, index)`, where `index` is <b>the position of an action in its change's action array, counted from 0</b>. A tag identifies the fact that an add action or a set-data action creates: an …

- ge: [names what the same change created by its index, and leaves no tombstone](../../cli/src/DAL/Log/StoreSpec.hs#L105)
- shared case: [two tags of one edge](../../docs/storage-sync-vectors/merge.json#L259) – One change adds an edge twice.
- shared case: [order by index](../../docs/storage-sync-vectors/merge.json#L2369) – The index decides within a change, as a number.

So <b>a removal can only name facts that its writer saw</b>.

- shared case: [change not here](../../docs/storage-sync-vectors/writer-tags.json#L207) – Its change never arrived.
- shared case: [edge for another edge](../../docs/storage-sync-vectors/writer-tags.json#L77) – The edge has another sink.
- shared case: [own facts](../../docs/storage-sync-vectors/writer-tags.json#L27) – Each action lists the tags of what it names.
- Not checked: Already dead tags are permitted and do not prove observation.

<b>Locally, a small integer stands for the change id</b> (see Local database: Schema).

- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L852)

Device id: <b>16 random bytes, generated for each new database and stored in it</b>.

- app: [creates and opens](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L45)
- shared case: [device short](../../docs/storage-sync-vectors/operations.json#L2267) – A device of 15 bytes.
- Not checked: Persistence and length do not establish fresh randomness.

<b>All programs on one device that open the same database share its device id</b>: on a Mac, the CLI, the sync service and the app.

- ge: [edit, in formalization/stores/compare.py](../../formalization/stores/compare.py#L558) – Runs one edit and checks the changes that it wrote.
- app: [edit, in formalization/stores/compare.py](../../formalization/stores/compare.py#L558)
- Not checked: The Swift store and ge edit the same database without the app UI.

A device id names a log in the bucket and a row in the device list, and <b>nothing depends on only one database using it</b> (see Copies and device identity).

- ge: [gives the changes of two copies different ids](../../cli/src/DAL/Log/StoreSpec.hs#L467)
- app: [equal edits are two changes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L500) – Two edits that are the same but for their random bytes.
- Not checked: Only the distinct edits are checked here.

Graph id: <b>16 random bytes, generated when the graph is created</b>.

- shared case: [graph short](../../docs/storage-sync-vectors/operations.json#L3854) – A graph id of 15 bytes.
- Not checked: Only the encoded length is covered.

<b>It names the graph's prefix in object storage.</b>

- app: [takes only graphs](../../Nodal/GraphKit/Tests/SyncServiceTests/GraphJoinTests.swift#L56) – Others can keep something there too, and a page can be empty before the last one.
- Not checked: Only listing graphs is checked, not the names of what is written.

Together with the graph's encryption key (see Encryption), <b>it guards against syncing a database with another graph's bucket</b>.

- shared case: [another graph](../../docs/storage-sync-vectors/operations.json#L3684) – It names another graph.
- shared case: [status of another graph](../../docs/storage-sync-vectors/encryption.json#L1090) – Sealed with this graph's keys, but the plaintext names another graph id.
- shared case: [directory of another graph](../../docs/storage-sync-vectors/encryption.json#L1102) – Sealed with this graph's keys, but the plaintext names another graph id.
- Not checked: These are object checks, not the entire setup flow.

<b>No field of a change or an action holds a graph id</b>, so the logs of two graphs can be united.

- shared case: [add edge](../../docs/storage-sync-vectors/operations.json#L12) – One add-edge. The label is a node.
- shared case: [set data inline](../../docs/storage-sync-vectors/operations.json#L654) – The 5 bytes "hello", carried inline. The id is computed with their hash in their place.
- Not checked: Sample encodings exclude graph fields.

<b>Segments and statuses do name their graph</b>, and an upload writes them for the bucket it uploads to.

- shared case: [another graph](../../docs/storage-sync-vectors/operations.json#L3684)
- shared case: [status of another graph](../../docs/storage-sync-vectors/encryption.json#L1090)

… <b>an upload writes them for the bucket it uploads to</b>.

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)

<b>A graph keeps its id for good</b>, and no command changes the id that a synced graph uses.

- ge: **no test**
- app: [creates and opens](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L45)
- Not checked: Reopening does not cover every command.

A database takes another graph id in only one case: <b>when it merges into another graph, it takes that graph's id</b> (which is also how a graph moves to a new key; see Encryption).

- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)

## [Integers](../../docs/storage-sync-next/identifiers-and-clocks.md#integers)

<b>Every unsigned integer of format version 1 is below 2^63</b>, so that it fits SQLite's signed 64-bit `INTEGER` exactly.

- shared case: [size 2^63](../../docs/storage-sync-vectors/operations.json#L2820) – The size of a content is below 2^63.
- shared case: [kind 2^63](../../docs/storage-sync-vectors/operations.json#L2519) – No kind is 2^63 or more, known or not.
- shared case: [tag index 2^63](../../docs/storage-sync-vectors/operations.json#L2785) – The index of a tag is below 2^63.
- shared case: [largest integers](../../docs/storage-sync-vectors/operations.json#L1299) – Every integer at its largest, and indexes at each width of their encoding.

<b>A change whose format version is larger has no id</b> (see Operations: The operation map).

- shared case: [version 2^63](../../docs/storage-sync-vectors/operations.json#L2919) – Format versions are below 2^63.

<b>A change with a larger value in another known field</b>, or a segment with one in its framing, is invalid.

- shared case: [size 2^63](../../docs/storage-sync-vectors/operations.json#L2820)
- shared case: [kind 2^63](../../docs/storage-sync-vectors/operations.json#L2519)
- shared case: [tag index 2^63](../../docs/storage-sync-vectors/operations.json#L2785)

<a name="no-test-2"></a>… <b>a segment with one in its framing, is invalid</b>.

- **Nothing checks this.**
- Not checked: The maximum valid position does not test rejection above the limit.

The format version of a segment, a status or the directory is the exception: <b>any value but 1 is an unknown version</b> (see Object storage: How readers check a segment).

- shared case: [version 2^63](../../docs/storage-sync-vectors/operations.json#L2919)
- shared case: [version largest](../../docs/storage-sync-vectors/encryption.json#L1658) – The largest uint, 2^64 - 1.
- shared case: [version 0](../../docs/storage-sync-vectors/encryption.json#L1634) – Any uint other than 1 is an unknown version.

<b>A value under a key that the reader doesn't know may be any CBOR</b>, so the change waits for an upgrade instead (see Unknown and invalid operations).

- shared case: [values of other types](../../docs/storage-sync-vectors/operations.json#L1824) – Values of every type under unknown keys.

<b>Wall times are signed, wherever they occur</b>: in the clock of a change, in an add-node's time field and in a status.

- shared case: [wall smallest](../../docs/storage-sync-vectors/operations.json#L187) – The smallest wall time, -2^63.
- shared case: [add node time smallest](../../docs/storage-sync-vectors/operations.json#L237) – The smallest wall time of a node, -2^63.
- shared case: [retired at smallest time](../../docs/storage-sync-vectors/encryption.json#L1259) – A retirement at -2^63.
- shared case: [order before 1970](../../docs/storage-sync-vectors/merge.json#L2885) – Times are signed.

A wall time is <b>milliseconds since the Unix epoch</b>, at least −2^63 and below 2^63, and compares as a signed number.

- ge: [reads the time only when it holds the write lock](../../cli/src/DAL/Log/StoreSpec.hs#L92)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L436)
- Not checked: The unit of the real clock isn't looked at.

<b>A change with a wall time outside this range is invalid.</b>

- shared case: [wall 2^63](../../docs/storage-sync-vectors/operations.json#L2309) – A wall time is below 2^63.
- shared case: [wall below smallest](../../docs/storage-sync-vectors/operations.json#L2316) – The wall time is below -2^63.
- shared case: [time too large](../../docs/storage-sync-vectors/operations.json#L2624) – The wall time is below 2^63 here too.

<b>Arithmetic on wall times, such as adding `maxDrift`, must not overflow.</b>

- shared case: [local largest at the limit](../../docs/storage-sync-vectors/cbor-and-clocks.json#L602)
- shared case: [receive largest state smallest remote](../../docs/storage-sync-vectors/cbor-and-clocks.json#L1502)
- proof: [far ahead saturates](../../formalization/lean/Clock.lean#L481)

<b>The clock's counter is below 2^32</b>.

- shared case: [counter 2^32](../../docs/storage-sync-vectors/operations.json#L2344) – The counter is below 2^32.
- shared case: [time counter 2^32](../../docs/storage-sync-vectors/operations.json#L2610) – The counter is below 2^32 here too.

## [The hybrid logical clock](../../docs/storage-sync-next/identifiers-and-clocks.md#the-hybrid-logical-clock)

<b>Every change carries a timestamp `(wall, counter)`</b> from a hybrid logical clock (HLC).

- shared case: [wall missing](../../docs/storage-sync-vectors/operations.json#L1994) – No wall.
- shared case: [counter missing](../../docs/storage-sync-vectors/operations.json#L2008) – No counter.

<b>Changes are ordered by `(wall, counter, change id)`, with the ids compared bytewise, so the order is total</b>.

- ge: [orders versions by time, then by id, then by index](../../cli/src/DAL/Log/StoreSpec.hs#L540)
- shared case: [order by time](../../docs/storage-sync-vectors/merge.json#L2145) – Versions are listed by the time of their change, not by the order of arrival.
- shared case: [order by counter](../../docs/storage-sync-vectors/merge.json#L2209) – The counter decides between equal times, as a number.
- shared case: [order by id](../../docs/storage-sync-vectors/merge.json#L2289) – The ids of the changes decide between equal clocks, bytewise.

<b>No order uses a change's local number</b>, which differs between devices.

- ge: [orders versions by time, then by id, then by index](../../cli/src/DAL/Log/StoreSpec.hs#L540)
- shared case: [order by id](../../docs/storage-sync-vectors/merge.json#L2289)

<b>The clock's state `(wall, counter)` is stored in the database.</b>

- ge: [edit, in formalization/stores/compare.py](../../formalization/stores/compare.py#L558)
- app: [edit, in formalization/stores/compare.py](../../formalization/stores/compare.py#L558)

<b>It begins at `(0, 0)`</b> and advances in the same transaction that writes the change, so two programs …

- ge: **no test**
- app: [clock of a new graph](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L958)

… <b>advances in the same transaction that writes the change</b> …

- shared case: [after a right action](../../docs/storage-sync-vectors/writer-tags.json#L197) – Nothing of the change is written, its first action included.
- Not checked: Failed writes check rollback of state, not crash timing.

<b>The device's time is read once the transaction holds the write lock</b>, since a writer may have waited long for it.

- ge: [reads the time only once no other program can write](../../cli/src/DAL/Log/StoreSpec.hs#L721)
- ge: [reads the time only when it holds the write lock](../../cli/src/DAL/Log/StoreSpec.hs#L92)
- app: [time is read under the write lock](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1025) – The time before a wait for the lock could be before that of a change that another program wrote meanwhile.

<b>Two steps advance the clock: one for each edit's change, and one for each received change that is applied.</b>

- shared case: [two in a row](../../docs/storage-sync-vectors/merge.json#L6072) – The clock takes a step for each.
- shared case: [no actions](../../docs/storage-sync-vectors/merge.json#L5856) – A change without actions is one like any other.
- shared case: [import](../../docs/storage-sync-vectors/merge.json#L5834) – The import flag is about the times of nodes.

<b>An edit's change carries the new state as its timestamp</b>, and a received change keeps its own.

- ge: [edit, in formalization/stores/compare.py](../../formalization/stores/compare.py#L558)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L436)
- app: [edit, in formalization/stores/compare.py](../../formalization/stores/compare.py#L558)

<b>An invalid change doesn't advance the clock</b>, since its timestamp cannot be trusted.

- shared case: [invalid](../../docs/storage-sync-vectors/merge.json#L5878) – The time of an invalid change counts for nothing.
- shared case: [invalid zone](../../docs/storage-sync-vectors/merge.json#L5997) – The time of a change with an invalid zone counts for nothing.

<b>Nor does a change that waits for an update, until it is applied</b>, or one that the database already holds.

- app: [clock after an upgrade](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1005) – A change that waited for an update of the program moves the clock once it applies.
- shared case: [waits](../../docs/storage-sync-vectors/merge.json#L5900) – Nor does that of a change that waits for an update.

… <b>or one that the database already holds</b>.

- app: [change that is held](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L985) – A change that the database holds, because it wrote it or received it before.
- shared case: [twice](../../docs/storage-sync-vectors/merge.json#L6041) – The device has it already the second time.

## [What the clock is for](../../docs/storage-sync-next/identifiers-and-clocks.md#what-the-clock-is-for)

<b>A change is applied when it arrives, whatever its timestamp.</b>

- app: [change from far ahead](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L926) – Such a change applies at once, and doesn't move the clock there.
- shared case: [far ahead](../../docs/storage-sync-vectors/merge.json#L6165) – It applies like any other, and its time doesn't count.

<b>Which edges, nodes and data exist after a set of changes doesn't depend on the clock</b> (`Live` in Graph.lean).

- shared case: [conflict](../../docs/storage-sync-vectors/merge.json#L1297) – Two devices set the data concurrently.
- shared case: [concurrent add survives](../../docs/storage-sync-vectors/merge.json#L156) – A removal kills only the tags that it lists.
- Not checked: The same histories are not replayed with every timestamp reassigned.

A command may read it, though: where data is in conflict, <b>`split` leaves the oldest content on the node</b>.

- ge: [gives each content its own node with split](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3649)

<b>A change that could have seen another has a larger timestamp, as long as every device's clock is always within half of `maxDrift` of the real time.</b>

- ge: **no test**
- app: [check order, in formalization/engine/swift/main.swift](../../formalization/engine/swift/main.swift#L462) – Nothing that the device has read may be as new as its newest change, unless the writer's clock was a year ahead of this one.
- proof: [causes before](../../formalization/lean/Clock.lean#L292)
- proof: [half is enough](../../formalization/lean/Clock.lean#L316)
- Not checked: Lean's runs have no limits of wall times, which matter only in the last millisecond.

## [Drift](../../docs/storage-sync-next/identifiers-and-clocks.md#drift)

<b>`maxDrift` is 60 seconds</b>.

- shared case: [max drift](../../docs/storage-sync-vectors/cbor-and-clocks.json#L3)
- shared case: [local at the limit](../../docs/storage-sync-vectors/cbor-and-clocks.json#L485)
- shared case: [local 1 ms too far](../../docs/storage-sync-vectors/cbor-and-clocks.json#L524)

<b>It is not part of any stored format</b>, and can change without a migration.

- shared case: [add edge](../../docs/storage-sync-vectors/operations.json#L12)
- Not checked: Only sample change encodings pin the fields.

The Mac's next edit has the right time again, since <b>a state that is far ahead doesn't count</b>.

- ge: [leaves a time that is far ahead, even the last one](../../cli/src/DAL/Log/StoreSpec.hs#L710)
- app: [check time, in formalization/engine/swift/main.swift](../../formalization/engine/swift/main.swift#L446) – The newest change must have a time that its device's clock allows.
- app: [own clock far ahead](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L947) – A clock that was set back takes the graph's clock with it.
- shared case: [local ten years ahead](../../docs/storage-sync-vectors/cbor-and-clocks.json#L550)

<b>Other devices don't take the wrong year over.</b>

- shared case: [receive remote ten years ahead](../../docs/storage-sync-vectors/cbor-and-clocks.json#L1247)
- proof: [stamp near](../../formalization/lean/Clock.lean#L351)

If the clock was ahead, <b>the nodes that the edit touched show the wrong year as their modification time</b>, until an edit has a later date than that.

- ge: **no test**
- app: [times of a wrong clock](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L826) – The clock is wrong for one edit. The next one is dated right again, but a later date stays.

<b>New nodes have it as their creation time too.</b>

- ge: **no test**
- app: [change from far ahead](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L926)

If the clock was behind, <b>the creation time of the nodes that the edit added is too early</b>.

- ge: **no test**
- app: [times of a wrong clock](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L826)

<b>The modification time is right again after the next edit.</b>

- ge: **no test**
- app: [times of a wrong clock](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L826)

<b>The engine records the offset between its clock and the `Date` header</b> of object-storage responses, in `sync_state.clock_offset_ms`.

- app: [clock skew](../../Nodal/GraphKit/Tests/GraphSyncTests/HTTPObjectStoreTests.swift#L240)
- app: [clock offsets](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1643) – A difference of a few seconds isn't worth a write, unless the warning comes or goes with it.
- Not checked: Measurement and storage are tested separately.

The engine and the CLI <b>warn when the offset exceeds half of `maxDrift`</b>.

- ge: [warns of what the sync service recorded, on a synced graph](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3072)
- app: [in short](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L331)
- app: [shared cases](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L54)

<b>Only a time before or after the whole request counts as an offset</b>, since the body of an answer can take minutes to come after its `Date`, and a …

- app: [clock offset of a slow request](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L358)
- app: [clock that was corrected](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L396) – Also if the first request after that is slow.

<b>The last offset stays as long as it fits the request</b>, since a request that is longer than the offset can't tell it, and the warning would come and go.

- app: [clock offset after a slow request](../../Nodal/GraphKit/Tests/GraphSyncTests/ObjectStoreTests.swift#L372) – A request that is longer than the offset can't tell it, and says nothing against it. One that can does.

<b>The warning is computed from that number and goes by itself</b>, so there is nothing to dismiss.

- ge: **no test**
- app: [clock offsets](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1643)
- Not checked: Returning to the threshold updates storage without checking the displayed warning disappears.

It says that this device's <b>edits will show a time that is wrong by about that much</b>.

- ge: [warns of what the sync service recorded, on a synced graph](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3072)
- app: [in short](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncProblemTests.swift#L331)
- app: [new credentials reach the service](../../Nodal/GraphKit/Tests/SyncServiceTests/SyncCommandTests.swift#L727) – The service has no credentials at first, and gets others later. It also records how far the clock is off.

<b>It is never used to stamp changes.</b>

- ge: **no test**
- app: [times of a wrong clock](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L826)
- Not checked: The test is of the clock alone, without an offset from a bucket.

## Definitions in [lean/Clock.lean](../../formalization/lean/Clock.lean)

<b>`` if t.counter < maxCounter then some ⟨t.wall, t.counter + 1⟩ ``</b>

- shared case: [local clock behind](../../docs/storage-sync-vectors/cbor-and-clocks.json#L368)
- shared case: [local equal](../../docs/storage-sync-vectors/cbor-and-clocks.json#L381)
- shared case: [local at the limit](../../docs/storage-sync-vectors/cbor-and-clocks.json#L485)

<b>`` else if t.wall < maxWall then some ⟨t.wall + 1, 0⟩ ``</b>

- shared case: [local counter full](../../docs/storage-sync-vectors/cbor-and-clocks.json#L446)
- shared case: [local at the limit counter full](../../docs/storage-sync-vectors/cbor-and-clocks.json#L511)

<b>`` -- The database's new state. none: refused with `clock-at-its-end`. ``</b>

- app: [clock at its end](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L962)
- shared case: [local end clock at the end](../../docs/storage-sync-vectors/cbor-and-clocks.json#L732)
- proof: [edit refused](../../formalization/lean/Clock.lean#L414)
- Not checked: The printed error code is not compared.

<b>`` if now > state.wall ∨ FarAhead now state then some ⟨now, 0⟩ ``</b>

- ge: [leaves a time that is far ahead, even the last one](../../cli/src/DAL/Log/StoreSpec.hs#L710)
- shared case: [local 1 ms too far](../../docs/storage-sync-vectors/cbor-and-clocks.json#L524)
- shared case: [local clock ahead](../../docs/storage-sync-vectors/cbor-and-clocks.json#L355)
- proof: [local event](../../formalization/lean/Clock.lean#L118)

<b>`` let near := [state, remote].filter fun t => ¬ FarAhead now t ``</b>

- shared case: [receive only the state too far](../../docs/storage-sync-vectors/cbor-and-clocks.json#L1332)
- shared case: [receive only the remote too far](../../docs/storage-sync-vectors/cbor-and-clocks.json#L1349)
- shared case: [receive remote at the limit full](../../docs/storage-sync-vectors/cbor-and-clocks.json#L1196)
- proof: [past the limit](../../formalization/lean/Clock.lean#L373)

<b>`` (near.filterMap next).foldr later ⟨now, 0⟩ ``</b>

- shared case: [receive now largest](../../docs/storage-sync-vectors/cbor-and-clocks.json#L788)
- shared case: [receive state largest](../../docs/storage-sync-vectors/cbor-and-clocks.json#L805)
- shared case: [receive remote largest](../../docs/storage-sync-vectors/cbor-and-clocks.json#L822)
- shared case: [receive remote full](../../docs/storage-sync-vectors/cbor-and-clocks.json#L1026)
- shared case: [receive end remote](../../docs/storage-sync-vectors/cbor-and-clocks.json#L1587)
- shared case: [receive end state](../../docs/storage-sync-vectors/cbor-and-clocks.json#L1604)
- shared case: [receive end both](../../docs/storage-sync-vectors/cbor-and-clocks.json#L1621)
- proof: [receiving](../../formalization/lean/Clock.lean#L129)
- proof: [receive in range](../../formalization/lean/Clock.lean#L440)

<b>`` (a.id < b.id ∨ a.id = b.id ∧ a.index < b.index) ``</b>

- ge: [orders versions by time, then by id, then by index](../../cli/src/DAL/Log/StoreSpec.hs#L540)
- shared case: [order by index](../../docs/storage-sync-vectors/merge.json#L2369)
