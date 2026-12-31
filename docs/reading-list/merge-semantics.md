# Merge semantics

[The document](../../docs/storage-sync-next/merge-semantics.md) · [All documents](README.md)

<details><summary>1 of 45 rules have no test</summary>

- The union of two logs is a log, and its state is what the two histories give as concurrent edits: [↓](#no-test-1)

</details>

<details><summary>Sections</summary>

- [State is a function of the operations](#state-is-a-function-of-the-operations)
- [Adds, removals and tombstones](#adds-removals-and-tombstones)
- [Edges](#edges)
- [Explicit adds and ensure writes](#explicit-adds-and-ensure-writes)
- [Node existence](#node-existence)
- [Deleting a node](#deleting-a-node)
- [Node data](#node-data)
- [Node times](#node-times)
- [Label text and twins](#label-text-and-twins)

</details>

## [State is a function of the operations](../../docs/storage-sync-next/merge-semantics.md#state-is-a-function-of-the-operations)

<b>The state of a graph is a function of its set of changes, whatever order they were applied in.</b>

- ge: [cli/src/DAL/Log/ReplaySpec.hs](../../cli/src/DAL/Log/ReplaySpec.hs)
- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L879) – A change applies whatever is missing before it, and only once.
- app: [random histories](../../Nodal/GraphKit/Tests/GraphLogStoreTests/ConvergenceTests.swift#L103) – Devices that edit a few nodes and get each other's changes late, twice and out of order all come to the state that the definition gives.
- proof: [convergence](../../formalization/lean/Graph.lean#L548) – Devices that hold the same changes show the same graph, also if one of them had to wait for a newer program first. The order of rows may differ.
- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530) – The device computes what the set of its changes amounts to, whatever arrives, in whatever order, and however often.
- model: [formalization/test\_lean\_graph.py](../../formalization/test_lean_graph.py)

<b>Every device applies a change once</b>: its state changes in the same transaction, and a rebuild empties the tables first.

- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L879)
- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530)

<a name="no-test-1"></a><b>The union of two logs is a log, and its state is what the two histories give as concurrent edits</b>:

- app: **no test**
- proof: [live union](../../formalization/lean/Graph.lean#L631) – Unions. In two histories put together, a fact stays unless a change of either lists its tag. So what one side added survives whatever the other did without having seen it.

<b>A node's creation time is the earliest that either side recorded.</b>

- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530)
- shared case: [created first](../../docs/storage-sync-vectors/merge.json#L2949) – The creation time is the earliest of all add-nodes, the modification time the latest change.

## [Adds, removals and tombstones](../../docs/storage-sync-next/merge-semantics.md#adds-removals-and-tombstones)

<b>A listed tag is killed wherever it is, whatever node or edge the listing action names.</b>

- shared case: [tag of another edge](../../docs/storage-sync-vectors/merge.json#L360) – A removal kills the tags that it lists, whatever edge it names.
- shared case: [tag of a node](../../docs/storage-sync-vectors/merge.json#L420) – A remove-edge kills a node tag, and a remove-node kills the tag of an edge.
- shared case: [replaces another node](../../docs/storage-sync-vectors/merge.json#L1960) – A replaces list kills the version of another node. No writer does this. The other node isn't touched.
- shared case: [replaces an edge](../../docs/storage-sync-vectors/merge.json#L2027) – A replaces list kills the tag of an edge.
- shared case: [removal kills a version](../../docs/storage-sync-vectors/merge.json#L2093) – A remove-node kills a version.

<b>A tag that is killed before its change is applied is recorded as a tombstone, and a fact whose tag has a tombstone is not made live when it arrives.</b>

- app: [any order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L879)
- app: [removal before an add that waits](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L1151) – A removal arrives before what it removes, which waits for an update meanwhile.
- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530)
- shared case: [tag that never arrives](../../docs/storage-sync-vectors/merge.json#L475) – It stays as a tombstone.

## [Edges](../../docs/storage-sync-next/merge-semantics.md#edges)

<b>An edge `(source, label, sink)` exists while at least one of its tags is live.</b>

- shared case: [concurrent add survives](../../docs/storage-sync-vectors/merge.json#L156) – A removal kills only the tags that it lists.
- shared case: [both tags removed](../../docs/storage-sync-vectors/merge.json#L214) – A removal can list several tags.

<b>A remove-edge lists the tags of the edge that its writer saw, and kills exactly those.</b>

- ge: [removes an edge with every tag that it has](../../cli/src/DAL/Log/StoreSpec.hs#L145)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L453)
- app: [removes every tag of an edge](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L699) – Two devices add an edge at once. A tag that the removal didn't list would bring the edge back on every device.
- shared case: [concurrent add survives](../../docs/storage-sync-vectors/merge.json#L156)

<b>Concurrent renames of one edge, or concurrent moves, therefore leave both new edges.</b>

- shared case: [concurrent renames](../../docs/storage-sync-vectors/merge.json#L572) – Both new edges stay.
- shared case: [concurrent moves](../../docs/storage-sync-vectors/merge.json#L640) – The same for its ends.

## [Explicit adds and ensure writes](../../docs/storage-sync-next/merge-semantics.md#explicit-adds-and-ensure-writes)

An add that the user asks for, such as inserting an edge or adding a node, <b>writes a fresh tag even when the fact already exists</b>.

- ge: [writes nothing when nothing changes, or when the change fails](../../cli/src/DAL/Log/StoreSpec.hs#L124)
- ge: [removes an edge with every tag that it has](../../cli/src/DAL/Log/StoreSpec.hs#L145)
- app: [explicit adds survive removals](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L644) – Only an add that the user asks for is written again.

<b>A write that only makes sure a fact exists writes nothing when it already exists.</b>

- ge: [adds the system nodes once](../../cli/src/DAL/Log/LabelsSpec.hs#L22)
- app: [system nodes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L69)
- app: [nothing changed or failed writes nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L549)

<b>These are the system nodes and their edges, a plain label for a text, and the add-node actions for the endpoints of an inserted edge or for a node whose data is set.</b>

- ge: [creates a plain label once for a text, compared in NFC](../../cli/src/DAL/Log/LabelsSpec.hs#L43)
- ge: [adds the system nodes once](../../cli/src/DAL/Log/LabelsSpec.hs#L22)
- ge: [writes nothing when nothing changes, or when the change fails](../../cli/src/DAL/Log/StoreSpec.hs#L124)
- app: [creates a plain label once](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L293)
- app: [system nodes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L69)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L453)

A command that rearranges facts (merging, renaming, moving or deduplicating) <b>never removes and re-adds a fact that stays, and never sets a node's data to the value it already has, except in the two cases that `mg` needs</b>.

- ge: [writes neither edges nor data that stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2191)
- app: **no test**
- model: [formalization/test\_commands.py](../../formalization/test_commands.py)

## [Node existence](../../docs/storage-sync-next/merge-semantics.md#node-existence)

<b>That includes the label of a live edge</b>, but not a node that has nothing but deletions of its data.

- shared case: [edge](../../docs/storage-sync-vectors/merge.json#L5) – An edge makes its ends and its label exist.
- shared case: [deleted label](../../docs/storage-sync-vectors/merge.json#L1068) – A node that is only a label exists while an edge has it.

<b>Inserting an edge also writes an add-node for each endpoint that doesn't exist yet</b>, so the endpoints stay when the edge is removed later.

- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L453)

## [Deleting a node](../../docs/storage-sync-next/merge-semantics.md#deleting-a-node)

<b>a remove-edge for every live incident edge, in both directions;</b>

- ge: [deletes a node with every edge that it is part of](../../cli/src/DAL/Log/StoreSpec.hs#L174)
- app: [deleting a node](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L655)

<b>a remove-edge for every live edge that the node labels;</b>

- ge: [deletes a node with every edge that it is part of](../../cli/src/DAL/Log/StoreSpec.hs#L174)
- app: [deleting a node](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L655)

<b>A node without data, or with only deletions, gets none.</b>

- ge: [deletes a node's data with it, if it has any](../../cli/src/DAL/Log/StoreSpec.hs#L185)
- app: [deleting a node](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L655)

<b>If it had data before, both the edit and the deletion are current versions, and the node is in conflict.</b>

- app: [concurrent data is a conflict](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L695)
- shared case: [conflict with a deletion](../../docs/storage-sync-vectors/merge.json#L1366) – An edit and a deletion conflict.

If the user deletes the node then, <b>it comes back when the missing change arrives, with what that change added</b>.

- shared case: [deleted before all arrived](../../docs/storage-sync-vectors/merge.json#L970) – The deleting device lacked an earlier change, which brings the node back.

## [Node data](../../docs/storage-sync-next/merge-semantics.md#node-data)

<b>Each set-data lists the versions it replaces, so the current versions are a function of the operations applied.</b>

- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530)
- shared case: [data replaced](../../docs/storage-sync-vectors/merge.json#L1206) – The later version is the only one.
- shared case: [conflict](../../docs/storage-sync-vectors/merge.json#L1297) – Two devices set the data concurrently.

<b>A deletion is a version.</b>

- shared case: [deletion](../../docs/storage-sync-vectors/merge.json#L1254) – It stays as a version. The node doesn't exist.
- shared case: [equal deletions](../../docs/storage-sync-vectors/merge.json#L1549) – Two deletions are no conflict.

<b>So two devices that concurrently write the same content, or that both delete, make no conflict.</b>

- app: [equal contents are one value](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L719) – The same content written twice is no conflict, whichever version carries it.
- proof: [holds contents](../../formalization/lean/Graph.lean#L598)
- shared case: [equal contents](../../docs/storage-sync-vectors/merge.json#L1435) – Two versions, but one value.
- shared case: [equal contents of other sizes](../../docs/storage-sync-vectors/merge.json#L1492) – The hash alone tells contents apart. A wrong size is a writer's mistake.
- shared case: [equal deletions](../../docs/storage-sync-vectors/merge.json#L1549)

<b>A set-data replaces exactly the versions of its node that its writer saw.</b>

- ge: [has versions that saw nothing of each other in conflict](../../cli/src/DAL/Log/StoreSpec.hs#L224)
- ge: [replaces every current version of the nodes whose data it changes, and no other](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3472)
- app: [edits replace what was seen](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L735) – An edit replaces the versions that the user saw, not one that arrived while they edited.

<b>A write that would not change the value writes nothing, provided the node is not in conflict.</b>

- ge: [writes nothing when nothing changes, or when the change fails](../../cli/src/DAL/Log/StoreSpec.hs#L124)
- ge: [writes neither edges nor data that stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2191)
- app: [nothing changed or failed writes nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L549)
- app: [concurrent data is a conflict](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L695)
- app: [equal data is written only in a conflict](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L573) – A write of the same content would undo a concurrent edit. In a conflict it is the user's choice, and has to be written.

<b>Resolving a conflict writes one new version with the chosen content, or a deletion, that replaces all the versions the writer saw.</b>

- ge: [replaces every current version of the nodes whose data it changes, and no other](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3472)
- app: [concurrent data is a conflict](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L695)
- shared case: [conflict resolved](../../docs/storage-sync-vectors/merge.json#L1606) – One version replaces both.
- shared case: [resolved twice](../../docs/storage-sync-vectors/merge.json#L1659) – Two devices resolve a conflict in opposite ways, which is a conflict again.

<b>A node whose only current versions are deletions keeps them in the local tables.</b>

- shared case: [deletion](../../docs/storage-sync-vectors/merge.json#L1254)

## [Node times](../../docs/storage-sync-next/merge-semantics.md#node-times)

<b>The date of an imported file (key 6) doesn't count.</b>

- shared case: [folder date](../../docs/storage-sync-vectors/merge.json#L3268) – The date of a file counts for nothing in an ordinary change either. The add-node gives the change's time.
- shared case: [import date after creation](../../docs/storage-sync-vectors/merge.json#L3348) – In an import, one that is later.

<b>An edge touches its source and sink, but not its label.</b>

- shared case: [label not touched](../../docs/storage-sync-vectors/merge.json#L3484) – An edge touches its ends, not its label.

<b>An action touches its nodes whatever happens to the tags it adds or lists.</b>

- shared case: [killed add counts](../../docs/storage-sync-vectors/merge.json#L3570) – An action touches its nodes whatever happens to its tag, also if the tag was killed before.
- shared case: [replaces another node](../../docs/storage-sync-vectors/merge.json#L1960)

<b>The creation time is also unknown while no applied add-node names the node</b>, for example until the operation that created it arrives.

- shared case: [times of a missing node](../../docs/storage-sync-vectors/merge.json#L3811) – The creation time of a node that no add-node names is unknown.

<b>Times are kept for every node that any applied operation touched, whether or not the node exists now.</b>

- shared case: [node removed](../../docs/storage-sync-vectors/merge.json#L802) – Its times stay.

## [Label text and twins](../../docs/storage-sync-next/merge-semantics.md#label-text-and-twins)

<b>Every writer converts label text to Unicode NFC before writing it.</b>

- ge: [creates a plain label once for a text, compared in NFC](../../cli/src/DAL/Log/LabelsSpec.hs#L43)
- shared case: [docs/storage-sync-vectors/label-texts.json](../../docs/storage-sync-vectors/label-texts.json)

<b>A typed text is converted to NFC and matched by its SHA-256 hash</b>, through the index on the hashes of current versions (see Labels and system nodes: Typing labels).

- ge: [doesn't read a text over 64 KiB, and finds its label](../../cli/src/DAL/Log/LabelsSpec.hs#L243)
- app: [long label texts](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L307)

<b>Readers compare plain labels by hash, count twins as one label and read them together.</b>

- ge: **no test**
- app: [twins are one label](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L492)
- Not checked: Nothing formal defines what a reader shows for twins.

A writer uses one of them, <b>the one whose id comes first in code point order</b>.

- ge: [uses the first of the plain labels with one text](../../cli/src/DAL/Log/LabelsSpec.hs#L181)
- app: [twins are one label](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L492)

## Definitions in [lean/Graph.lean](../../formalization/lean/Graph.lean)

<b>`` ∃ a, c.actions[t.index]? = some a ∧ a.creates = some f ``</b>

- shared case: [edge](../../docs/storage-sync-vectors/merge.json#L5)
- shared case: [node](../../docs/storage-sync-vectors/merge.json#L762) – A node tag alone makes a node exist.
- shared case: [data](../../docs/storage-sync-vectors/merge.json#L1121) – A node with data exists without a node tag.
- shared case: [two tags of one edge](../../docs/storage-sync-vectors/merge.json#L259) – One change adds an edge twice.

<b>`` Created cs t f ∧ ¬Killed cs t ``</b>

- proof: [receiveAll holds](../../formalization/lean/Graph.lean#L530)
- shared case: [own tag removed](../../docs/storage-sync-vectors/merge.json#L312) – A change removes what it added itself, and adds it again.

<b>`` | .addNode m (some t) => if m = n then [clamp t c] else [] ``</b>

- shared case: [created given](../../docs/storage-sync-vectors/merge.json#L3025) – An add-node can give an earlier time.
- shared case: [created clamped](../../docs/storage-sync-vectors/merge.json#L3065) – A time after the change's counts as the change's.
- shared case: [created clamped by its counter](../../docs/storage-sync-vectors/merge.json#L3105) – The time is after the change's by its counter alone.
- shared case: [import clamped](../../docs/storage-sync-vectors/merge.json#L3388) – Times are clamped in an import too.

<b>`` | .addNode m none => if m = n ∧ ¬c.isImport then [c.time] else [] ``</b>

- shared case: [created first](../../docs/storage-sync-vectors/merge.json#L2949)
- shared case: [import without times](../../docs/storage-sync-vectors/merge.json#L3145) – An import gives no times of its own.

<b>`` (if ¬c.isImport ∧ c.actions.any (·.touches n) then [c.time] else []) ``</b>

- shared case: [edit after an import](../../docs/storage-sync-vectors/merge.json#L3428) – An edit gives a modification time.
- shared case: [import with times](../../docs/storage-sync-vectors/merge.json#L3209) – The earliest time given is the creation, the latest the modification. The date of the file counts for nothing.

<b>`` | .edge s l o => s == n || l == n || o == n ``</b>

- shared case: [edge](../../docs/storage-sync-vectors/merge.json#L5)
- shared case: [deleted node with a new edge](../../docs/storage-sync-vectors/merge.json#L888) – A concurrent edge survives the deletion of a node, and the node with it.

<b>`` | .node m => m == n ``</b>

- shared case: [node](../../docs/storage-sync-vectors/merge.json#L762)
- shared case: [node removed](../../docs/storage-sync-vectors/merge.json#L802)
- shared case: [concurrent node tag](../../docs/storage-sync-vectors/merge.json#L838) – Another node tag survives.

<b>`` | .data m (.bytes _ _) => m == n ``</b>

- shared case: [data](../../docs/storage-sync-vectors/merge.json#L1121)
- shared case: [deletion](../../docs/storage-sync-vectors/merge.json#L1254)

<b>`` n = origin ∨ ∃ t f, Live cs t f ∧ f.keeps n ``</b>

- shared case: [edge removed](../../docs/storage-sync-vectors/merge.json#L53) – Without node tags, nothing is left.
