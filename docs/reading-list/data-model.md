# Data model

[The document](../../docs/storage-sync-next/data-model.md) · [All documents](README.md)

<details><summary>2 of 14 rules have no test</summary>

- Version 1 doesn't look for such nodes or report them. [↓](#no-test-1)
- Text must be bound to SQLite with its explicit byte length. [↓](#no-test-2)

</details>

<details><summary>Sections</summary>

- [Scope](#scope)
- [The graph and its log](#the-graph-and-its-log)
- [Labels are nodes](#labels-are-nodes)
- [Comparing ids and text](#comparing-ids-and-text)

</details>

## [Scope](../../docs/storage-sync-next/data-model.md#scope)

Blob contents are partial: <b>a device downloads a blob when it is needed, or on request for offline use</b> (see Blobs).

- app: [two devices sync](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L272) – The engine and the commands in processes of their own, with a bucket in a directory.
- app: [downloads what is wanted](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L44)
- app: [keeps all files](../../Nodal/GraphKit/Tests/GraphSyncTests/BlobTransfersTests.swift#L81) – A device that keeps every file has those of replaced versions too, and of the changes that come later.

<b>Everything in object storage is encrypted and authenticated</b> (see Encryption).

- app: [used with ge](../../Nodal/GraphKit/Tests/EndToEndTests/EndToEndTests.swift#L954) – Two devices that are used with `ge` only. Nothing in the bucket is in the clear.
- shared case: [docs/storage-sync-vectors/encryption.json](../../docs/storage-sync-vectors/encryption.json)

## [The graph and its log](../../docs/storage-sync-next/data-model.md#the-graph-and-its-log)

<b>An edge is a plain set member, with no count and no attributes</b>: data about an edge is modelled with ordinary nodes.

- shared case: [two tags of one edge](../../docs/storage-sync-vectors/merge.json#L259) – One change adds an edge twice.

A graph is the set of its operations, and <b>every graph keeps its log, local graphs included</b>.

- ge: [writes a change as one operation](../../cli/src/DAL/Log/StoreSpec.hs#L61)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L436)

<b>The tables are a function of those operations and can be rebuilt from them</b> (see Rebuilding and recovery).

- ge: [uses a graph that has changes in every state](../../cli/src/DAL/Log/StoreSpec.hs#L469)
- app: [every kind of change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/ConvergenceTests.swift#L228) – Every kind of change that can arrive, in two orders. With `GRAPHS_TO_KEEP`, the graphs stay there for a check by another program.
- app: [random histories](../../Nodal/GraphKit/Tests/GraphLogStoreTests/ConvergenceTests.swift#L103) – Devices that edit a few nodes and get each other's changes late, twice and out of order all come to the state that the definition gives.
- proof: [convergence](../../formalization/lean/Graph.lean#L548) – Devices that hold the same changes show the same graph, also if one of them had to wait for a newer program first. The order of rows may differ.

<b>The complete history is kept.</b>

- ge: [keeps every change under its number, whatever is deleted or fails](../../cli/src/DAL/Log/StoreSpec.hs#L187)
- app: [keeps every change](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L569) – A change that is gone from the log is gone for good, if no other device has it.

<b>Each edge is stored once, by its source, with a row for each live tag. Queries see it as one triple, however many tags it has.</b>

- ge: [writes nothing when nothing changes, or when the change fails](../../cli/src/DAL/Log/StoreSpec.hs#L120)
- ge: [lists an edge that two devices added once](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3630)
- app: [explicit adds survive removals](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L617) – Only an add that the user asks for is written again.
- app: [removes every tag of an edge](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L640) – Two devices add an edge at once. A tag that the removal didn't list would bring the edge back on every device.
- shared case: [two tags of one edge](../../docs/storage-sync-vectors/merge.json#L259)

<b>That is never a reason to refuse a write that came from another device.</b>

- ge: [reads and edits a graph in which system nodes have an unexpected shape](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3641)
- app: [takes what an edit refuses](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L136) – An edit refuses these, but another device has written them already. Without its changes this device would show another graph for good.

<a name="no-test-1"></a><b>Version 1 doesn't look for such nodes or report them.</b>

- **Nothing checks this.**
- Not checked: Nothing to run: version 1 has no such thing.

## [Labels are nodes](../../docs/storage-sync-next/data-model.md#labels-are-nodes)

<b>Every label is a node, and any node may label an edge.</b>

- shared case: [edge](../../docs/storage-sync-vectors/merge.json#L5) – An edge makes its ends and its label exist.

<b>Every label's text is stored on every device when it travels inline; a longer text is a blob, fetched when it is used.</b>

- ge: [skips labels without their texts in a regex, or waits for the texts](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2707)
- app: [long label texts](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L299)
- Not checked: No test has a second device fetch the text of a label.

## [Comparing ids and text](../../docs/storage-sync-next/data-model.md#comparing-ids-and-text)

<b>Node ids, and texts whose content is present, are compared exactly, as sequences of code points</b> (equivalently, as UTF-8 bytes).

- ge: [orders labels as their texts](../../cli/src/Graph/TextLabels.hs#L152)
- app: [text sorts by code points](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L810) – `String`'s `<` finds these equal.
- app: [listing order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L683)
- Not checked: Only the order of labels is checked, and not every place that compares texts.

<a name="no-test-2"></a><b>Text must be bound to SQLite with its explicit byte length.</b>

- **Nothing checks this.**
- Not checked: Labels with U+0000 are tested, but their texts are data and no text values of SQLite.

<b>Label text is normalized when it is written, and a typed label text is matched by its hash</b> (see Merge semantics: Label text and twins).

- ge: [creates a plain label once for a text, compared in NFC](../../cli/src/DAL/Log/LabelsSpec.hs#L43)
- app: [creates a plain label once](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L285)
- shared case: [normalization](../../docs/storage-sync-vectors/label-texts.json#L3)
