# Data conflicts in use

[The document](../../docs/storage-sync-next/data-conflicts-in-use.md) · [All documents](README.md)

<details><summary>3 of 59 rules have no test</summary>

- A version from the import shows the time of the import's operation, like any other version, although node times leave that time out. [↓](#no-test-1)
- A child whose data is in conflict has a badge on its row. [↓](#no-test-2)
- Each node then has an edge only from the other (see Commands that rearrange facts). [↓](#no-test-3)

</details>

<details><summary>Sections</summary>

- [What is a conflict](#what-is-a-conflict)
- [Naming and showing a version](#naming-and-showing-a-version)
- [`ge`](#ge)
- [The app](#the-app)
- [Nodes that dropped out of view](#nodes-that-dropped-out-of-view)
- [Garbage collection](#garbage-collection)

</details>

## [What is a conflict](../../docs/storage-sync-next/data-conflicts-in-use.md#what-is-a-conflict)

<b>A node's data is in conflict when its current versions have two or more different contents.</b>

- ge: [has versions that saw nothing of each other in conflict](../../cli/src/DAL/Log/StoreSpec.hs#L224)
- app: [concurrent data is a conflict](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L695)
- shared case: [conflict](../../docs/storage-sync-vectors/merge.json#L1297) – Two devices set the data concurrently.
- shared case: [conflict with a deletion](../../docs/storage-sync-vectors/merge.json#L1366) – An edit and a deletion conflict.

<b>The same content written concurrently is one value, and two deletions are no conflict.</b>

- app: [equal contents are one value](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L719) – The same content written twice is no conflict, whichever version carries it.
- shared case: [equal contents](../../docs/storage-sync-vectors/merge.json#L1435) – Two versions, but one value.
- shared case: [equal deletions](../../docs/storage-sync-vectors/merge.json#L1549) – Two deletions are no conflict.

It is not part of the format: <b>every device stores all the current versions, and the next write replaces all those that its writer saw</b>.

- app: [edits replace what was seen](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L735) – An edit replaces the versions that the user saw, not one that arrived while they edited.
- shared case: [conflict](../../docs/storage-sync-vectors/merge.json#L1297)
- shared case: [conflict resolved](../../docs/storage-sync-vectors/merge.json#L1606) – One version replaces both.

<b>A conflict is always shown with every content. No rule, such as taking the latest, resolves it silently.</b>

- ge: [refuses to choose between versions, and lists them](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3920)
- app: [data in conflict](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L313)
- app: [keeping all versions](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L361)
- app: [another order hides no conflict](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L609) – Otherwise the data would look as if it only couldn't be read.

## [Naming and showing a version](../../docs/storage-sync-next/data-conflicts-in-use.md#naming-and-showing-a-version)

<b>`ge` prints 6 hex digits, or as many more as it needs to tell the node's contents apart.</b>

- ge: [names a content by as many digits as it needs](../../cli/src/Graph/Versions.hs#L233)

<b>It accepts any prefix of at least one digit, in upper or lower case, that matches exactly one of the contents.</b>

- ge: [finds a content by any digits that only it begins with](../../cli/src/Graph/Versions.hs#L237)

<b>Otherwise it fails with `no-such-version` or `ambiguous-version`, and lists the contents.</b>

- ge: [finds a content by any digits that only it begins with](../../cli/src/Graph/Versions.hs#L237)
- Not checked: That the error lists the contents is checked only for a conflict.

<b>On a node whose data is not in conflict, the name of its only content is accepted.</b>

- ge: [writes neither edges nor data that stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2701)

What is shown with a version: <b>the device's name, the time it was written, and its size</b>.

- ge: [lists the contents in columns](../../cli/src/Graph/Versions.hs#L242)
- app: [keeping a version leaves what arrived since](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L345)
- Not checked: No test of the app looks at the size. The time isn't checked.

<b>`ge` adds `(this device)` after its own device's name.</b>

- ge: [refuses to choose between versions, and lists them](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3920)
- ge: [lists the contents in columns](../../cli/src/Graph/Versions.hs#L242)

<b>The time is that of the version's operation, in local time.</b>

- ge: [shows when each version was written by the offset of that time](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3963)
- app: [times of versions](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L508)
- Not checked: The app's test gives the zone itself.

A version that restates another, when a conflict is resolved by choosing a version or in `split`, <b>shows the device and time of the operation that restates it</b>.

- ge: [shows when each version was written by the offset of that time](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3963)
- app: **no test**
- Not checked: Only the time after sd is tried, not the device.

<b>If a time is ambiguous in the list, seconds are shown too, and the year is shown if it isn't the current one.</b>

- ge: [lists the contents in columns](../../cli/src/Graph/Versions.hs#L242)
- app: [times of versions](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L508)

<b>`ge` reads names from its local table</b> (see Local database), since it has neither credentials nor keys.

- ge: [tells devices apart whose names look the same](../../cli/src/DAL/Log/StoreSpec.hs#L548)

<b>Listing never downloads anything.</b>

- ge: **no test**
- app: [downloads what the user looks at](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L39) – Data that is only on another device shows when it comes, and until then why it doesn't.
- Not checked: The app's list is checked, not ge's.

<a name="no-test-1"></a><b>A version from the import shows the time of the import's operation, like any other version, although node times leave that time out.</b>

- **Nothing checks this.**
- Not checked: No test shows a conflict with a version of an import.

<b>Contents are listed by the earliest current version of each content</b>, whose device and time are the ones shown: by its change's \`(wall, counter, …

- ge: [orders versions by time, then by id, then by index](../../cli/src/DAL/Log/StoreSpec.hs#L534)
- app: [order of versions](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L755) – By time, id and index, on every device.
- shared case: [conflicts](../../docs/storage-sync-vectors/merge.json#L1358)

<b>A version that another one replaced doesn't count, also if it had the same content.</b>

- shared case: [content written again](../../docs/storage-sync-vectors/merge.json#L1733) – One device writes b, and replaces it with a. Another writes b again without having seen that. The first b is gone, so a is listed first.
- Not checked: No list of a conflict has a replaced version with the same content.

<b>It uses the change's own timestamp even if the import flag says that its clock counts for no node's times.</b>

- shared case: [conflict with an import](../../docs/storage-sync-vectors/merge.json#L1880) – The time of an import counts for no node's times, but for the order of the contents, like that of any other change.
- Not checked: The vector covers merging, not the list.

## [`ge`](../../docs/storage-sync-next/data-conflicts-in-use.md#ge)

<b>A command that needs the data of a node whose data is in conflict fails before it changes anything, unless it is given a version.</b>

- ge: [refuses to choose between versions, and lists them](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3920)

<b>The error lists the contents and says how to name one</b>:

- ge: [refuses to choose between versions, and lists them](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3920)
- ge: [lists the contents in columns](../../cli/src/Graph/Versions.hs#L242)

<b>The quoted text is the start of the first line, if the content is UTF-8 text on this device.</b>

- ge: [quotes the start of a large text, which it reads to its end](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L330)
- Not checked: No test has a file that is missing.

<b>print that version, or show it as an image. `^deleted` is refused (`deleted-version`)</b>

- ge: [shows and keeps a version](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3982)
- Not checked: No test shows a version as an image, or prints `^deleted`.

<b>edits that version. `^deleted` starts empty. Saving resolves the conflict</b>

- ge: [settles the conflict when the editor saves a version, also unchanged](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4034)
- Not checked: No test edits `^deleted`.

<b>resolves it. It fails if the data of `p`'s node is in conflict</b>

- ge: [refuses to choose between versions, and lists them](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3920)
- ge: [replaces every current version of the nodes whose data it changes, and no other](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3987)

<b>fails if the data of either node is in conflict</b>

- ge: [refuses to choose between versions, and lists them](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3920)
- Not checked: Only one of the two nodes has a conflict in the test.

<b>fails, with or without `--keep`</b>

- ge: [refuses data that is in conflict](../../cli/src/DAL/Log/MergeSpec.hs#L78)
- Not checked: No test has `--keep` with data in conflict.

<b>goes ahead. Its deletion replaces every version</b>

- ge: [replaces every current version of the nodes whose data it changes, and no other](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3987)
- app: [deleting a node in conflict](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L679) – Otherwise a version would stay, and with it the node.

<b>`cat [^v]` prints the data of the current node unchanged.</b>

- ge: [prints data unchanged](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3916)

On a node in conflict, <b>`vi ^v` first prints the versions that saving will replace, from the same read</b>, since one can have arrived after the user last listed them.

- ge: [says before the editor starts which versions saving will replace](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4044)

<b>Its set-data replaces exactly the versions that it read before the editor started.</b>

- ge: [says before the editor starts which versions saving will replace](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4044)
- ge: [keeps what is written while the editor runs](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4067)

<b>A version that arrives meanwhile therefore stays, and `vi` says so after saving</b>: `the data of @1 changed on iPhone while you edited it; it is now in conflict between 2 versions`.

- ge: [keeps what is written while the editor runs](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4067)
- ge: [says so also when that has a content that was there](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4111)

<b>If the node was deleted or merged away meanwhile, what was saved is still its data, and nothing leads to it. `vi` says so, with the command that links the node again or finishes the merge.</b>

- ge: [says how to find a node … data that is deleted while the editor runs](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4081)
- ge: [says how to finish the merge of a node … data that is merged away while the editor runs](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4092)

<b>Saving data that has not changed writes nothing.</b>

- ge: [stores no type that it finds only to show the data](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L546)
- ge: [writes neither edges nor data that stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2701)
- Not checked: No test saves the same data on a node without a conflict and then looks at the log.

The exception is saving one version of a conflict with `vi ^v`: <b>it resolves the conflict even if the content is the same. Leaving the editor without saving writes nothing and resolves nothing.</b>

- ge: [settles the conflict when the editor saves a version, also unchanged](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4034)

<b>`ls` marks each target whose data is in conflict with `(data in conflict)` at the end of its line, after its tags.</b>

- ge: [refuses to choose between versions, and lists them](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3920)
- Not checked: No target in the tests has both the marker and tags.

A dry run <b>says which versions it would replace</b>: `would set the data of @1 (12 bytes), replacing 2 versions`.

- ge: [says in a dry run how many versions it would replace](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4203)

Resolving <b>writes a version with the chosen content, or a deletion, that replaces every current version the writer saw</b>.

- ge: [shows and keeps a version](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3982)
- ge: [removes the data in conflict](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4030)
- ge: [replaces every current version of the nodes whose data it changes, and no other](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3987)
- app: [keeping a version leaves what arrived since](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L345)
- shared case: [conflict resolved](../../docs/storage-sync-vectors/merge.json#L1606)

<b>It must not only kill the other versions</b>: if two devices then chose differently, each would kill the other's choice, …

- ge: [replaces every current version of the nodes whose data it changes, and no other](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3987)
- shared case: [resolved twice](../../docs/storage-sync-vectors/merge.json#L1659) – Two devices resolve a conflict in opposite ways, which is a conflict again.

<b>`split` and every version name but `^deleted` are refused there (`no-versions-on-node-files`)</b>.

- ge: [says that node files have no versions](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4248)
- ge: [cli/test/golden/ge/data/set-data-version.golden](../../cli/test/golden/ge/data/set-data-version.golden)
- ge: [cli/test/golden/ge/data/set-data-deleted.golden](../../cli/test/golden/ge/data/set-data-deleted.golden)

## [The app](../../docs/storage-sync-next/data-conflicts-in-use.md#the-app)

<b>Each content has a row with its device, time and size, and a preview</b>: the first lines of a text, or a thumbnail of an image that is on the device.

- app: [keeping a version leaves what arrived since](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L345)
- app: [times of versions](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L508)
- Not checked: Nothing checks the screen itself, with the sizes, the previews and the words for a deletion.

<b>A tap shows the whole version, and downloads it if needed.</b>

- app: [downloads what the user looks at](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L39)

Keep both, or Keep all if there are more than two, <b>when at least two contents are not deletions</b>.

- app: [a content and a deletion are not split](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L896)
- app: [split](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L793)

<b>This is `split`, with the oldest content that is not a deletion kept.</b>

- app: [keeping all versions](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L361)
- app: [split](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L793)
- app: [split keeps no deletion](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L880) – The node must not lose its data because a deletion is the oldest version.

<a name="no-test-2"></a><b>A child whose data is in conflict has a badge on its row.</b>

- **Nothing checks this.**
- Not checked: No test looks at how a row is drawn.

<b>If a label's name is in conflict, it also has a badge, and its screen shows the versions of the name node with the same actions.</b>

- app: [names in conflict](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L378) – A label is marked where it is on an edge, and its own screen shows the conflict.

<b>Keeping a version replaces exactly the versions that the screen showed.</b>

- app: [keeping a version leaves what arrived since](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L345)

<b>Deleting a node whose data is in conflict goes ahead, as `rmnf` does.</b>

- app: [deleting a node in conflict](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L679)

## [Nodes that dropped out of view](../../docs/storage-sync-next/data-conflicts-in-use.md#nodes-that-dropped-out-of-view)

<b>The node still exists, but the deletion removed the edges that led to it.</b>

- shared case: [deleted node with a new edge](../../docs/storage-sync-vectors/merge.json#L888) – A concurrent edge survives the deletion of a node, and the node with it.
- model: [deletion](../../formalization/test_commands.py#L556)

<a name="no-test-3"></a><b>Each node then has an edge only from the other</b> (see Commands that rearrange facts).

- ge: **no test**
- app: **no test**
- model: [moves under each other](../../formalization/test_commands.py#L311)

## [Garbage collection](../../docs/storage-sync-next/data-conflicts-in-use.md#garbage-collection)

<b>It only lists them.</b>

- ge: [lists the nodes that nothing or only system nodes lead to](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4504)
- Not checked: No test looks whether the graph is unchanged after a list.

<b>The nodes are in three groups, by what still leads to them</b>:

- ge: [lists the nodes that nothing or only system nodes lead to](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4504)
- ge: [lists those that tags lead to when asked](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4506)
- app: [unreached nodes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1074) – The graph of `spec_unreachedNodes` in `ge`, where `gc` lists 2, 3, 9 and 8.
- Not checked: The app has no list. It only asks before the last way to a node goes.

<b>A node counts as reached if a path of any length leads to it.</b>

- ge: [lists the nodes that nothing or only system nodes lead to](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4504)
- app: [unreached nodes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1074)
- Not checked: No path in the tests is longer than one edge from the origin.

<b>The walk from the origin stops at `tags`</b>, which the hierarchy links to.

- ge: [doesn't count what tags lead to as reached, also if the origin leads to tags](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4508)

<b>A walk from a system node stops at the origin and at `tags`.</b>

- ge: [lists the nodes that nothing or only system nodes lead to](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4504)

<b>It leaves out system nodes, labels (every node that labels an edge) with their names and descriptions, and the nodes that make up the trees of tags, types, extensions and import URLs.</b>

- ge: [lists the nodes that nothing or only system nodes lead to](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4504)
- app: [unreached nodes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1074)
- Not checked: No test has a description, an extension or the domain of an import URL.

It also leaves out the stubs of merges, <b>if they have one redirect and no other live edge or data</b>, since those are unreachable on purpose.

- ge: [leaves out stubs](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4512)
- Not checked: No stub in the tests has something else, and none has a deletion that `mg` left.

<b>The list shows these nodes separately in each group, as deleted or merged but still in use.</b>

- ge: [lists the nodes that nothing or only system nodes lead to](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4504)
- Not checked: Only the first group has such a node.

<b>It includes stubs that have reappeared.</b>

- ge: [lists a stub that another device used](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4519)
