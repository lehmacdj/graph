# Compaction and snapshots

[The document](../../docs/storage-sync-next/compaction-and-snapshots.md) · [All documents](README.md)

<details><summary>3 of 9 rules have no test</summary>

- Version 1 merges no segments. [↓](#no-test-1)
- Version 1 has no snapshots. [↓](#no-test-2)
- So a loss can only come from outside, and one repair on each device and backup is enough. [↓](#no-test-3)

</details>

<a name="no-test-1"></a><b>Version 1 merges no segments.</b>

- **Nothing checks this.**
- Not checked: Nothing to run: version 1 has no such thing.

<a name="no-test-2"></a><b>Version 1 has no snapshots.</b>

- **Nothing checks this.**
- Not checked: Nothing to run: version 1 has no such thing.

<b>A joining device reads every segment.</b>

- app: [reads the history](../../Nodal/GraphKit/Tests/GraphSyncTests/JoiningTests.swift#L62)

<b>Version 1 deletes nothing in the bucket.</b>

- app: [deletes nothing in the bucket](../../Nodal/GraphKit/Tests/GraphSyncTests/RetiringTests.swift#L360) – One repair is enough only as long as every loss comes from outside.

<a name="no-test-3"></a>So a loss can only come from outside, and <b>one repair on each device and backup is enough</b>.

- app: **no test**
- model: [go and repair, in formalization/test\_change\_sets.py](../../formalization/test_change_sets.py#L760) – With losses, and then one repair by each device, and by each backup of a database that someone opens again. Meanwhile devices write, merge and repair, and writes land late.
- Not checked: The model bounds histories and assumes repairs can finish.

## [What the format keeps open](../../docs/storage-sync-next/compaction-and-snapshots.md#what-the-format-keeps-open)

<b>Version 1 ignores the directory and reads every segment under `ops/v1/` itself.</b>

- app: [newer formats](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L898)
- Not checked: The test checks the upgrade notice, not a join with a competing merged copy.

<b>Version-1 programs ignore this directory too.</b>

- app: [newer formats](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L898)

Version-1 readers read a segment under `ops/v1/` that holds the changes of other segments <b>like any other, skip the changes that they have</b>, and list again when a listed segment is gone.

- app: [segment with the changes of others](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L495) – A later program writes a segment with the changes of two others, and may delete those. All that are there are read, and each change counts once.

… <b>list again when a listed segment is gone</b>.

- app: [segments that are gone](../../Nodal/GraphKit/Tests/GraphSyncTests/DiscoveryTests.swift#L533) – A listed segment is gone when it is fetched, since it was merged.
