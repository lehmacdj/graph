# Copies and device identity

[The document](../../docs/storage-sync-next/copies-and-device-identity.md) · [All documents](README.md)

<details><summary>2 of 16 rules have no test</summary>

- A removal names what its writer saw, so it can't hit a change of the other database. [↓](#no-test-1)
- Both must then also make the same edit at the same clock, and the two edits count as one. [↓](#no-test-2)

</details>

<b>The copy and the original then share a device id, and both may go on.</b>

- ge: **no test**
- app: [copies](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L262) – A database and its copy have one device id, and write to one log.

<b>Two databases that write different changes give them different ids.</b>

- ge: [gives the changes of two copies different ids](../../cli/src/DAL/Log/StoreSpec.hs#L456)
- app: [copies](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L262)

<a name="no-test-1"></a><b>A removal names what its writer saw, so it can't hit a change of the other database.</b>

- ge: **no test**
- app: **no test**
- model: [the same edit again after a restored disk](../../formalization/test_change_sets.py#L962) – The device's clock state is ahead, so the time of its next edit doesn't depend on when it is made.
- model: [check, in formalization/test\_change\_sets.py](../../formalization/test_change_sets.py#L743)
- Not checked: The model checks live facts with abstract change ids.

<b>Both may write to one log in the bucket, since a status write is refused if the other one wrote in between, and each then sends again at the next free positions</b> (see Discovery and upload: Upload).

- app: [copies](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L262)

<b>Both read the log, so each gets the other's changes.</b>

- app: [restored database](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1608) – A disk that goes back to an earlier state gets back what it had sent, and what it does then is sent too.
- Not checked: The restored copy reads back its log, with no simultaneous writers in this check.

<b>Both may send the same unsent changes, and every reader takes them once.</b>

- app: [segment with the changes of others](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L495) – A later program writes a segment with the changes of two others, and may delete those. All that are there are read, and each change counts once.
- Not checked: The duplicates come from overlapping segments.

<b>The device gets back what the bucket holds, its own changes included, like any other device's.</b>

- app: [restored database](../../Nodal/GraphKit/Tests/GraphSyncTests/SyncEngineTests.swift#L1608)
- model: [go, in formalization/test\_change\_sets.py](../../formalization/test_change_sets.py#L718) – With a bucket that keeps everything

<b>In the device list, the two show as one device, with the name of the last one to write.</b>

- ge: **no test**
- app: [copies](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L262)
- Not checked: The copies have one name in the test.

<b>Retiring it retires both.</b>

- app: [copies](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1260) – Of two copies with one id, both stop, and each can rejoin with an id of its own.

<b>To tell them apart, the user runs `ge sync rejoin <dir>` in one of them, which gives it a new device id</b> (see Retiring, pausing and rejoining).

- ge: **no test**
- app: [copies](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L1260)
- Not checked: Only copies that were retired first are checked.

<b>No database takes a new id because it is a copy.</b>

- ge: [gives the changes of two copies different ids](../../cli/src/DAL/Log/StoreSpec.hs#L456)
- app: [copies](../../Nodal/GraphKit/Tests/GraphSyncTests/UploaderTests.swift#L262)
- Not checked: The older model renumbers copies.

<b>Once one of them is synced, `ge sync add` refuses the other and names `ge sync join --merge`, which brings the edits of both together</b> (see Rebuilding and recovery: Merging graphs).

- ge: **no test**
- app: [copies added at once](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L1168) – Copies of a local graph are added to one place, on devices with the same key or with one each, and neither `add` finds anything there, since no service has sent anything yet. The services then begin at once. One goes on, and the other stops and is merged.
- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- app: [two copies](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L752) – Two copies are added at once, and one goes on at any request of the other. One syncs, and the other stops, with one key and with two. The step of a merge then brings everything together.
- model: [one copy goes on and the other can merge](../../formalization/test_first_sync.py#L223)
- Not checked: The refusal's directions to the user are unchecked.

<b>Each gets a device id of its own when it is added or merged, so they show as two devices.</b>

- app: [sends everything](../../Nodal/GraphKit/Tests/GraphSyncTests/FirstSyncTests.swift#L150)
- app: [merges](../../Nodal/GraphKit/Tests/GraphSyncTests/MergingTests.swift#L68)
- model: [controls](../../formalization/test_first_sync.py#L232)

<b>One engine at a time still holds for one directory</b>, since the engine lock is a file in it (see Processes on one device).

- app: [a lock probe does not keep an engine from starting](../../Nodal/GraphKit/Tests/GraphStoreTests/EngineLockTests.swift#L26) – An engine starting while a probe holds its shared lock for an instant tries again, and starts once the probe lets go; a lock that stays held is reported as held.
- Not checked: The lock is tested in one directory only.

<b>The previous id, the clock and 8 random bytes make that sure for copies, for restored disks and for clocks that were set back.</b>

- ge: [gives the changes of two copies different ids](../../cli/src/DAL/Log/StoreSpec.hs#L456)
- model: [the same edit again after a restored disk](../../formalization/test_change_sets.py#L962)
- shared case: [change ids](../../docs/storage-sync-vectors/change-ids.json#L2)
- Not checked: The vectors check hashing, not the source or freshness of the eight bytes.

<a name="no-test-2"></a><b>Both must then also make the same edit at the same clock, and the two edits count as one.</b>

- **Nothing checks this.**
- Not checked: It explains why that never happens: the random bytes of two changes would have to be equal too.
