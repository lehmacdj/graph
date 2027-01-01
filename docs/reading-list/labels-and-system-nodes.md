# Labels and system nodes

[The document](../../docs/storage-sync-next/labels-and-system-nodes.md) · [All documents](README.md)

<details><summary>5 of 129 rules have no test</summary>

- An unused plain label labels only its own membership edge, and listings of a label's uses leave that edge out. [↓](#no-test-1)
- Our commands and our app never make a plain label node a name. [↓](#no-test-2)
- No program refuses one that a user makes by hand, and it is shown like any name. [↓](#no-test-3)
- Listings of a label's uses leave it out. [↓](#no-test-4)
- Searches that walk backwards from a node, such as the one that finds its tags, do not go through `plain-labels`, `labels` or the other large system nodes. [↓](#no-test-5)

</details>

<details><summary>Sections</summary>

- [Kinds of labels](#kinds-of-labels)
- [Plain labels](#plain-labels)
- [Semantic labels](#semantic-labels)
- [The label index](#the-label-index)
- [System nodes](#system-nodes)
  - [System labels](#system-labels)
  - [The hierarchy](#the-hierarchy)
  - [Naming system nodes in `ge`](#naming-system-nodes-in-ge)
- [Membership, tags, descriptions and lists](#membership-tags-descriptions-and-lists)
- [Typing labels](#typing-labels)
- [Label texts on a device](#label-texts-on-a-device)
- [Deleting a label node](#deleting-a-label-node)

</details>

## [Kinds of labels](../../docs/storage-sync-next/labels-and-system-nodes.md#kinds-of-labels)

<b>The kind and texts of a label are worked out from the current state at every read. Nothing records them on an edge</b>, so nothing needs repair when an operation or a text arrives late, or when a text is edited.

- ge: **no test**
- app: [names in conflict](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1014)
- app: [removal while a text arrives](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L553) – The user saw the edge before the label's text arrived, and removes it after that, or the other way round.

<b>Plain labels with the same text count as one label.</b>

- ge: [takes the edges of every twin of a label away, and of one that has an id](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2956)
- app: [twins are one label](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L492)

What makes a node a semantic label is <b>being used as a label without being a plain label or a system label</b>.

- ge: [finds a label by its keys, and not by its names](../../cli/src/DAL/Log/LabelsSpec.hs#L192)
- ge: [uses the first of the plain labels with one text](../../cli/src/DAL/Log/LabelsSpec.hs#L181)
- app: **no test**

## [Plain labels](../../docs/storage-sync-next/labels-and-system-nodes.md#plain-labels)

<b>An edge `plain-labels -P-> R` with `R ≠ P` makes nothing a plain label.</b>

- ge: [uses the first of the plain labels with one text](../../cli/src/DAL/Log/LabelsSpec.hs#L181)
- app: **no test**

<a name="no-test-1"></a>An unused plain label labels only its own membership edge, and <b>listings of a label's uses leave that edge out</b>.

- **Nothing checks this.**
- Not checked: No test lists the uses of a label that has only this edge.

<b>Writes under `@plain-labels` by path are refused</b>, as other writes into system nodes are (`plain-labels-by-path`).

- ge: [refuses to change which nodes are plain labels by path](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L519)
- app: [refuses changes of system nodes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L120)

<b>Twins have the same data hash, and they are matched by it, without needing their content.</b>

- ge: [doesn't read a text over 64 KiB, and finds its label](../../cli/src/DAL/Log/LabelsSpec.hs#L243)
- app: [long label texts](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L307)
- Not checked: No test has twins whose text is not on the device.

<b>A command that takes away an edge takes away every edge with the same source and sink whose label is a twin.</b>

- ge: [takes the edges of every twin of a label away, and of one that has an id](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2956)
- app: [twins are one label](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L492)

<b>A path that names one twin by its id acts only on that one.</b>

- ge: [takes the edges of every twin of a label away, and of one that has an id](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2956)

<b>A writer uses the one with the smallest node id, in code point order.</b>

- ge: [uses the first of the plain labels with one text](../../cli/src/DAL/Log/LabelsSpec.hs#L181)
- ge: [labels an edge with the first of several twins, not the hierarchy's own](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3072)
- app: [twins are one label](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L492)

<b>They are never merged automatically.</b>

- ge: [takes the edges of every twin of a label away, and of one that has an id](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2956)
- app: **no test**
- Not checked: The test shows only that `rm` leaves twins apart.

<b>It converts the text to NFC (see Merge semantics). A text that contains U+0000 is refused</b> (`label-with-nul`).

- ge: [creates a plain label once for a text, compared in NFC](../../cli/src/DAL/Log/LabelsSpec.hs#L43)
- app: [creates a plain label once](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L293)
- shared case: [normalization](../../docs/storage-sync-vectors/label-texts.json#L3)

<b>In the same change it writes the membership edge and a set-data with the text.</b>

- ge: [creates a plain label once for a text, compared in NFC](../../cli/src/DAL/Log/LabelsSpec.hs#L43)
- app: [creates a plain label once](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L293)
- Not checked: That both are in one change is unchecked.

<b>The membership edge and the text are written only for a new node</b>: they only make sure that the plain label exists.

- ge: [creates a plain label once for a text, compared in NFC](../../cli/src/DAL/Log/LabelsSpec.hs#L43)
- app: [creates a plain label once](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L293)
- Not checked: That nothing is written for a node that is there is unchecked.

A plain label is created only when the command is certain to write its edge, so <b>a refused or ambiguous construction creates nothing</b>.

- ge: **no test**
- app: [refused edits leave nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L994) – Some fail only after they have written something.
- app: [ambiguous texts create nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L602) – The new nodes would stay without the edge that they were made for.

`rn`, `mv` and similar commands <b>never change a plain label's text</b>.

- ge: [leaves the text of a label when its edges get another one](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2988)
- app: **no test**

<b>It does not change its twins, which from then on are labels with another text</b>, and no longer its twins.

- ge: [leaves the twins of a label whose text vi changes](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3000)
- app: **no test**

<b>Every index entry keyed by the node follows its new text.</b>

- ge: [goes by the text that the user gives a system label](../../cli/src/DAL/Log/LabelsSpec.hs#L161)
- app: [texts of the hierarchy](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L102)

Concurrent edits are an ordinary data conflict, and <b>until it is resolved the label is found by either text</b>.

- ge: [finds a label in conflict by either text](../../cli/src/DAL/Log/LabelsSpec.hs#L155)
- app: **no test**

The app shows such a label in a row of its own, and <b>removing an edge there removes only edges whose labels have the same set of texts</b>.

- app: [removal with a label in conflict](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L674) – The app shows a label in conflict in a row of its own. Removing that edge, or one with a text of it, must not take the other rows along.

## [Semantic labels](../../docs/storage-sync-next/labels-and-system-nodes.md#semantic-labels)

<a name="no-test-2"></a><b>Our commands and our app never make a plain label node a name.</b>

- **Nothing checks this.**
- Not checked: No test looks at what kind of node a name is.

<a name="no-test-3"></a><b>No program refuses one that a user makes by hand, and it is shown like any name.</b>

- **Nothing checks this.**
- Not checked: Only run by hand, with ge.

<b>The one shown is the first known name in code point order.</b>

- ge: [writes a label that a text doesn't find with its id, and takes it back](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2878)
- app: [names in conflict](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1014)
- Not checked: No test has two names in an order that would tell.

<b>A name never makes a text find its node.</b>

- ge: [finds a label by its keys, and not by its names](../../cli/src/DAL/Log/LabelsSpec.hs#L192)
- app: [indexed labels](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L570) – A label with a name of its own, found under a key.

## [The label index](../../docs/storage-sync-next/labels-and-system-nodes.md#the-label-index)

<b>A reader counts an entry only when its key is a plain label whose data it knows (the hash is enough) and its sink is not a plain label.</b>

- ge: [finds a label by its keys, and not by its names](../../cli/src/DAL/Log/LabelsSpec.hs#L192)
- app: **no test**
- Not checked: No test has an entry whose sink is a plain label.

<b>Keys that are twins count as one key.</b>

- ge: [counts the twins of a key as one, and takes an entry from all of them](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3015)
- app: **no test**

<a name="no-test-4"></a><b>Listings of a label's uses leave it out.</b>

- **Nothing checks this.**
- Not checked: No test lists the uses of a label with an entry.

<b>If the sink is a stub, readers resolve it to its survivor with the rules for stub ids. They refuse at cycles and forks.</b>

- ge: [finds a merged label by the index entries of its stub](../../cli/src/DAL/Log/MergeSpec.hs#L190)
- app: [stubs as labels](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L721)
- Not checked: No test has a stub in a cycle or at a fork there.

`mk @labels/author/@S` indexes `S` under `author`, and <b>`rm @labels/author/@S` removes the entry, from every twin of the key</b>.

- ge: [counts the twins of a key as one, and takes an entry from all of them](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3015)
- app: **no test**

<b>A construction step out of `labels` resolves a bare text only to the plain label for that text, never to an indexed label.</b>

- ge: [gives a new entry of the index a plain key, however its path gets to labels](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2899)
- ge: [says of a path to labels and to another node which label the edge would have](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2936)
- app: [indexed labels](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L570)

Any other write under `labels` is refused with a readable error: <b>an entry whose key is not a plain label (`index-key-not-plain`), or whose sink is a plain label (`index-plain-sink`)</b>.

- ge: [refuses index entries that readers would not count](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L513)

If two devices index two labels under one text, <b>a construction with that text is refused as ambiguous until the user removes an entry or merges the labels</b>.

- ge: **no test**
- app: [indexed labels](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L570)
- Not checked: The indexes of two devices are not merged in the test.

<b>An entry whose key was deleted concurrently has no effect.</b>

- ge: [finds no label by a key that another device deleted](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4401)
- app: [key deleted concurrently](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L622) – The text would lead to a label whose key nobody can see any more. If the key's text was changed too, its data outlives the deletion.

## [System nodes](../../docs/storage-sync-next/labels-and-system-nodes.md#system-nodes)

<b>Every program takes its table from this file, so that all use the same ids and texts.</b>

- shared case: [nodes](../../docs/storage-sync-vectors/system-nodes.json#L3)
- shared case: [edges](../../docs/storage-sync-vectors/system-nodes.json#L43)
- shared case: [texts](../../docs/storage-sync-vectors/system-nodes.json#L255)

<b>A SQLite graph has no `import-dates` node and no `file-hashes` node.</b>

- shared case: [nodes](../../docs/storage-sync-vectors/system-nodes.json#L3)

Every program makes sure that the system nodes, the hierarchy and the index entries (see System labels) exist: <b>when it creates or opens a graph that it may write</b>.

- ge: [adds the system nodes once](../../cli/src/DAL/Log/LabelsSpec.hs#L22)
- app: [system nodes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L69)
- Not checked: The tests add the system nodes themselves; creating and opening a graph are unchecked.

These writes only make sure that something exists, so <b>they write nothing that is already there</b>.

- ge: [adds the system nodes once](../../cli/src/DAL/Log/LabelsSpec.hs#L22)
- app: [system nodes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L69)

<b>During maintenance, and when a program only looks at a graph without offering edits, such as a comparison or a dry run, opening writes nothing.</b>

- ge: [says what a dry run would change, and changes nothing](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L824)
- ge: [reads a graph that the sync service maintains, saying it may be incomplete](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1375)
- app: **no test**
- Not checked: No test of the app opens a graph without edits.

<b>A system node that was deleted is therefore repaired the next time a program opens the graph to write it.</b>

- ge: [adds the system nodes once](../../cli/src/DAL/Log/LabelsSpec.hs#L22)
- app: [repairs system nodes but not their texts](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L91)

<b>`ge` never deletes a system node with `rmnf`, and never merges one away.</b>

- ge: [cli/test/golden/ge/damaged/rmnf-system-node.golden](../../cli/test/golden/ge/damaged/rmnf-system-node.golden)
- ge: [makes a system node the survivor, and refuses two](../../cli/src/DAL/Log/MergeSpec.hs#L41)

<b>No program finds a system node or a system label by its name or by a label's text</b>, except where it looks up what the user typed.

- ge: [describes nodes whatever the user calls the label for that](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3086)
- ge: [goes by the text that the user gives a system label](../../cli/src/DAL/Log/LabelsSpec.hs#L161)
- app: [texts of the hierarchy](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L102)

<b>`ge` and the app refuse to change the data of the nodes in the table above, the origin included, and of the member label's description.</b>

- ge: [refuses to change the data of system nodes, the origin included](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L502)
- app: [refuses changes of system nodes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L120)
- Not checked: The member label's description is not tried in ge. The app's test tries only the origin's data.

The plain labels of the hierarchy are labels like any other in this, <b>so their texts can be edited</b>.

- ge: [refuses to change the data of system nodes, the origin included](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L502)
- app: [texts of the hierarchy](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L102)

<b>Every description stays one, and `desc` goes on working.</b>

- ge: [describes nodes whatever the user calls the label for that](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3086)
- Not checked: That the app shows a description from before stays unchecked.

<b>If the user gives `description` the text `name`, a construction with `name` is refused as ambiguous until one of them is changed.</b>

- ge: **no test**
- app: [indexed labels](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L570)

When a program ensures a hierarchy label, it creates the node and its membership, and <b>it sets the text only if the node has no current version</b>.

- ge: [leaves the text of a system node that has another one](../../cli/src/DAL/Log/LabelsSpec.hs#L36)
- app: [repairs system nodes but not their texts](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L91)

<b>The text that a program has for a fixed id never changes between its versions</b>: a new text gets a new id.

- shared case: [texts](../../docs/storage-sync-vectors/system-nodes.json#L255)
- Not checked: The vectors would have to be changed too, but nothing compares them with an earlier version.

<b>If one of these nodes has data in a node-file graph, the origin included, an import moves the data to a new node (`system-node-data`, see Importing node files).</b>

- ge: [lists all that stops an import at once, before it reads data](../../cli/src/Graph/Import/NodeFilesSpec.hs#L169)
- other check: [check refusal, in formalization/import/check.py](../../formalization/import/check.py#L182) – What an import without a terminal says: each kind with its number

### [System labels](../../docs/storage-sync-next/labels-and-system-nodes.md#system-labels)

<b>If the label has keys in the index and the canonical name is no longer one of them, the user has renamed it. It is then shown by its first key in code point order.</b>

- ge: [goes by the text that the user gives a system label](../../cli/src/DAL/Log/LabelsSpec.hs#L161)
- app: [texts of the hierarchy](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L102)
- Not checked: The order is unchecked, since the tests have only one other key.

… to is in the node it comes from.` The description is an ordinary one, on a node with a fixed id (`kRexjxFKjOSg\`), and <b>programs create it with the system nodes. That node counts as a system node.</b>

- shared case: [edges](../../docs/storage-sync-vectors/system-nodes.json#L43)
- shared case: [nodes](../../docs/storage-sync-vectors/system-nodes.json#L3)

Because `merged-into` is a system label, <b>an edge that a user writes with the text `merged-into` never redirects anything</b>, unless the user has indexed the system label under a text by hand.

- shared case: [edges](../../docs/storage-sync-vectors/system-nodes.json#L43)
- Not checked: The vectors show only that the label has no index entry.

<b>Every program ensures index entries for `name`, `description`, `favorites`, `worse` and `kind-of`</b>, each keyed by the hierarchy's plain label for its name.

- ge: [finds the system labels that are indexed](../../cli/src/DAL/Log/LabelsSpec.hs#L213)
- shared case: [edges](../../docs/storage-sync-vectors/system-nodes.json#L43)

<b>An entry that a user adds for them by hand works like any other.</b>

- ge: [matches only the member label by a step ., and keeps the white space of a tag](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4209)
- app: **no test**

<b>A program that doesn't know a system label, because a newer program added it, reads it like any other label that is not plain.</b>

- ge: [reads the system label of a newer program like any other that isn't plain](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4412)
- app: **no test**

`*` means any edge, and <b>`mk` never creates an edge for it</b>.

- ge: [cli/test/golden/ge/path/spec-mk-wildcard-label.golden](../../cli/test/golden/ge/path/spec-mk-wildcard-label.golden)

As in any step, <b>a bare text in a label position finds a system label only through its index entry</b>.

- ge: [finds the system labels that are indexed](../../cli/src/DAL/Log/LabelsSpec.hs#L213)
- app: [texts of the hierarchy](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L102)

### [The hierarchy](../../docs/storage-sync-next/labels-and-system-nodes.md#the-hierarchy)

<b>`system-nodes` links directly to each other system node, with an edge labelled by its name. There are five exceptions</b>: `system-edges` links to the system labels, `historical-special-nodes` links …

- ge: [has a parent for every node but the root](../../cli/src/Graph/SystemNodes/Shared.hs#L126)
- ge: [has the system labels, and only them, in system-edges](../../cli/src/Graph/SystemNodes/Shared.hs#L129)
- shared case: [edges](../../docs/storage-sync-vectors/system-nodes.json#L43)

<b>Each has its membership edge and its text.</b>

- ge: [has a plain label for every name in the hierarchy](../../cli/src/Graph/SystemNodes/Shared.hs#L123)
- shared case: [edges](../../docs/storage-sync-vectors/system-nodes.json#L43)
- shared case: [texts](../../docs/storage-sync-vectors/system-nodes.json#L255)

<b>The hierarchy is the first thing written in every graph, an imported one included. So an edge with one of its texts uses the hierarchy's plain label</b>, and the text has no twin from the first day.

- ge: [uses the plain labels of the hierarchy like any others](../../cli/src/DAL/Log/LabelsSpec.hs#L53)
- ge: [gives edges the labels that they have in a SQLite graph](../../cli/src/Graph/Import/NodeFiles/Plan.hs#L692)
- app: [system nodes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L69)

If a twin arises later, <b>the usual rules for twins apply, and the hierarchy's label has no precedence</b>.

- ge: [labels an edge with the first of several twins, not the hierarchy's own](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3072)
- app: **no test**

<a name="no-test-5"></a>Searches that walk backwards from a node, such as the one that finds its tags, <b>do not go through `plain-labels`, `labels` or the other large system nodes</b>.

- **Nothing checks this.**
- Not checked: Not tested: another way would only be slower.

### [Naming system nodes in `ge`](../../docs/storage-sync-next/labels-and-system-nodes.md#naming-system-nodes-in-ge)

<b>Each means the same as the node's id written with `@`, in every path and in both kinds of graphs.</b>

- ge: [cli/test/golden/ge/directives/system-nodes.golden](../../cli/test/golden/ge/directives/system-nodes.golden)
- Not checked: The golden runs on node files only.

<b>Where `ge` takes only an id and not a path, as in `!{@…}`, a directive is a parse error.</b>

- ge: [pPath, in cli/src/Models/Path/Parse.hs](../../cli/src/Models/Path/Parse.hs#L414)

## [Membership, tags, descriptions and lists](../../docs/storage-sync-next/labels-and-system-nodes.md#membership-tags-descriptions-and-lists)

<b>Every writer writes it, and readers of SQLite graphs count only the member label as membership</b>, so `x/.` finds every member.

- ge: [writes membership as .](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3722)
- ge: [lists a node with every name of the tags that it is a member of](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4257)
- app: [tags and lists](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L541)
- app: [tags](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1041)

<b>Tag nodes of one name are read as one tag, and a writer uses the first by node id in code point order.</b>

- ge: [tags with the first of several nodes that are one tag](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3098)
- app: [removing tags](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1145)

<b>`tag #t x` creates what is missing, then adds the member edge to `T`</b> as `mk` would.

- ge: [tags with the first of several nodes that are one tag](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3098)

<b>The app trims white space from the start and end of tag names, and normalizes them to NFC.</b>

- app: [tags](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1041)
- Not checked: NFC is untried in the app.

`ge` normalizes them too, but <b>keeps white space that the user typed inside quotes</b>.

- ge: [matches only the member label by a step ., and keeps the white space of a tag](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4209)

<b>In the app, "Remove tag" in the menu of a row deletes the member edges from all tag nodes of that name.</b>

- app: [removing tags](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1145)

<b>The backlinks leave out exactly the member edges that have a row under Tags.</b>

- app: [each tag node has a row](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L705) – The backlinks leave out exactly the edges that have a row among the tags.

<b>If nothing else leads to the node from the origin or a tag, as plain `gc` in `ge` counts it, the app asks first</b>, and says that the node and its data stay in the graph.

- app: [removing links and tags](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L668) – The app asks only about the last way to a node, and then nothing has changed yet.
- app: [removing the last link is refused](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1110)
- app: [unreached nodes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1074) – The graph of `spec_unreachedNodes` in `ge`, where `gc` lists 2, 3, 9 and 8.
- app: [same edits make the same graph](../../Nodal/GraphKit/Tests/GraphLogStoreTests/CompareWithGeTests.swift#L21)

<b>If the user has left the screen before the app knows, it says instead that nothing was removed.</b>

- app: [a removal that the screen cannot ask about](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L493) – The write can have waited until the row is gone, which would have asked.
- Not checked: No test sees that a row that is gone counts as one that can't ask.

<b>Removing the last link from a parent also takes the node out of that parent's favorites and worse lists.</b>

- app: [removing one of two links](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1136) – With another link left, the node stays in the list.
- app: [removing a tag also removes it from the lists](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1170) – A tag has lists as any node does, and they lead to the node too.
- app: [removing the last link is refused](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1110)

<b>The question says both numbers, and that they go on every device.</b>

- app: [edges deleted with a node](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L648) – Each edge counts once, whichever places the node has in it.
- app: [the question before deleting a label](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L1197) – The screen of a label shows only the links from and to it.

<b>Its screen says that the node was deleted, whichever device deleted it, and offers no edits.</b>

- app: [the screen of a deleted node says so](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L1209) – It looks like an empty node otherwise.
- Not checked: The test sees that the screen knows of the deletion, not what it shows.

<b>The member label is shown as a symbol and the word "member", not as `.`.</b>

- app: [system labels have their own look](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L758)

<b>`desc` links the current node to a new node that holds the text, with the system label `description`</b>.

- ge: [describes nodes whatever the user calls the label for that](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3086)

<b>It adds the member edge from the list node to the child as an explicit add.</b>

- app: [lists](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1052)
- Not checked: That the add is explicit is not looked at.

<b>If there are several list nodes, it uses the first by node id in code point order. If there is none, it creates one with a random id.</b>

- app: [lists](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1052)
- app: [a list node is used again](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L789) – Taking a child out keeps the list node, which is used the next time.
- app: [uses the first of several lists](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1097) – Two devices can make a list at once. If each went on with another one, the user would have two lists for good.

<b>Taking a child out removes its member edges from every list node of that list.</b>

- app: [a list is the union of its list nodes](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L814) – Two devices may each create a list node of the same list.
- app: [lists](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1052)

## [Typing labels](../../docs/storage-sync-next/labels-and-system-nodes.md#typing-labels)

<b>A typed text is converted to NFC and hashed.</b>

- ge: [creates a plain label once for a text, compared in NFC](../../cli/src/DAL/Log/LabelsSpec.hs#L43)
- app: [creates a plain label once](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L293)

So <b>a label is found, used and not duplicated even when its text is long and is not on this device</b>.

- ge: [doesn't read a text over 64 KiB, and finds its label](../../cli/src/DAL/Log/LabelsSpec.hs#L243)
- ge: [finds and uses a label whose long text isn't on this device](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3135)
- app: [long label texts](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L307)

<b>A name alone never matches, and neither does other data with the same hash.</b>

- ge: [finds a label by its keys, and not by its names](../../cli/src/DAL/Log/LabelsSpec.hs#L192)
- ge: [uses the first of the plain labels with one text](../../cli/src/DAL/Log/LabelsSpec.hs#L181)
- app: [indexed labels](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L570)

<b>A plain label or a name whose data is in conflict has the text of each of its current versions.</b>

- ge: [finds a label in conflict by either text](../../cli/src/DAL/Log/LabelsSpec.hs#L155)
- app: [names in conflict](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L378) – A label is marked where it is on an edge, and its own screen shows the conflict.

`text@N` <b>is refused unless the text is one of the texts of `N`</b>.

- ge: [refuses a text with the id of a label that doesn't have it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2951)
- ge: [finds a label by its id, and refuses another text with it](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L442)

In a query, <b>a bare text matches every label found by it, of any kind</b>.

- ge: [finds both the plain label and what the index has under a text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2887)
- ge: [finds what the index has under a text, beside the plain label](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L450)

<b>The member label's text is `.`, so `regex:"m"` doesn't find it</b> and `regex:".*"` does.

- ge: [finds the system labels that are indexed](../../cli/src/DAL/Log/LabelsSpec.hs#L213)
- Not checked: The regex steps themselves are not tried.

<b>A query step `.` matches only the member label.</b>

- ge: [matches only the member label by a step ., and keeps the white space of a tag](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4209)
- Not checked: No test queries with a step `.`.

<b>One label that is not plain is used, so `mk x/description` uses the system label. Several such labels are refused as ambiguous</b>, with each listed as `text@N`.

- ge: **no test**
- app: [indexed labels](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L570)
- Not checked: No test of ge types a text with several indexed labels.

<b>A label whose text is not on the device is offered as `*@id`.</b>

- ge: [offers the other labels at a node with one whose text can't be read](../../cli/src/Executable/GraphEditor/Completion.hs#L396)
- Not checked: The test has a text that can't be read, not a missing one.

<b>A plain label with the text `.` is written `"."`, and any other text that would not be read back is quoted.</b>

- ge: [is written in a listing as typing it back needs](../../cli/src/Models/Label.hs#L323)
- ge: [writes membership as .](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3722)

<b>Otherwise it is written `text@L`.</b>

- ge: [writes a label that a text doesn't find with its id, and takes it back](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2878)
- ge: [is written in a listing as typing it back needs](../../cli/src/Models/Label.hs#L323)

<b>Then the plain label is written `text@P`, since the bare text would mean the indexed label in a construction.</b>

- ge: [finds both the plain label and what the index has under a text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2887)
- ge: [is written in a listing as typing it back needs](../../cli/src/Models/Label.hs#L323)

<b>Labels are sorted by the text they are shown by, in code point order, and then by label id and target id. Labels with no text come last.</b>

- ge: [is sorted by the text it is shown by, and last without one](../../cli/src/Models/Label.hs#L361)
- ge: [orders labels as their texts](../../cli/src/Graph/TextLabels.hs#L152)
- app: [listing order](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L742)
- app: [text sorts by code points](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L1235) – `String`'s `<` finds these equal.
- app: [labels without text come last](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L1255)
- Not checked: The order by id is unchecked.

<b>If a label's name is in conflict, `ge` writes the label with its id and adds one note</b> that gives the versions and how to keep one on the name node.

- ge: [says how to settle a conflict between names of a label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3699)

When `mk` or `tag` creates a plain label, <b>it prints `created 1 plain label` instead of the lines for the membership edge and index entry</b>.

- ge: [says how many plain labels a command created](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2873)

## [Label texts on a device](../../docs/storage-sync-next/labels-and-system-nodes.md#label-texts-on-a-device)

<b>A text may have any length, and none is refused for its length.</b>

- ge: [doesn't read a text over 64 KiB, and finds its label](../../cli/src/DAL/Log/LabelsSpec.hs#L243)
- app: [long label texts](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L307)

<b>Writers include a text of at most 1 KiB inline in its set-data. A longer text is a blob</b>, and is stored, encrypted and fetched like any node data (see Operations and Blobs).

- ge: **no test**
- app: [long label texts](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L307)
- Not checked: The limit itself is not tried with a label.

A program that shows a label whose text is a missing blob <b>wants the blob as a client does, shows the label by its id, and goes on</b>.

- ge: [says how many labels have a text that isn't on this device](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3107)
- app: [a tag whose text is not here](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L1111) – The app shows its id, and not as if that were its name (\``EdgeLabelText`\`).
- app: [downloads what the user looks at](../../Nodal/NodalTests/EmbeddedServiceTests.swift#L39) – Data that is only on another device shows when it comes, and until then why it doesn't.
- app: [the texts of all labels that show are asked for](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L1009) – Those of edges in both directions, and those of the tags in a row, which reads no edges. What couldn't be asked for is asked for later.

<b>During maintenance, the program only notes that the text is missing.</b>

- ge: [says how many labels have a text that isn't on this device](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3107)
- app: [the texts of all labels that show are asked for](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L1009)

<b>Regex steps skip labels whose texts are missing or over 64 KiB, and say how many they skipped.</b>

- ge: [skips labels without their texts in a regex, or waits for the texts](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3420)
- ge: [skips a label whose text is too long in a regex, and says so only there](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3208)

<b>If a command that changes the graph needs a single node or edge there, as `rn` does, and a step skipped a label, it refuses, since the skipped one could match too.</b>

- ge: [refuses to change the one place that a path leads to if a regex skipped a label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3284)

<b>The error says why, and names the ways out: the id, waiting for the texts, or `label-texts = skip` written out</b>, which takes what matches among the labels that could be tested.

- ge: [refuses to change the one place that a path leads to if a regex skipped a label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3284)
- Not checked: Of the ways out, the test looks for the id and for waiting.

<b>Commands that take many go on with those that match.</b>

- ge: [refuses to change the one place that a path leads to if a regex skipped a label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3284)

If a text doesn't arrive within the time that a client waits for a file, or no engine runs, <b>the command fails with the error of the wanted file, before it writes anything</b>.

- ge: [skips labels without their texts in a regex, or waits for the texts](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3420)
- ge: [waits for the texts of the one place that a path leads to if it says so](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3354)

`ge` shows the label as `*@N`, and <b>adds one note after the command's output on stderr</b>: `the text of 2 labels is not on this device (label-text-missing)`.

- ge: [says how many labels have a text that isn't on this device](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3107)

<b>The app shows the label's full node id</b>, all 12 characters, in secondary grey and monospaced.

- app: [a tag whose text is not here](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L1111)
- Not checked: The color, the font and the cloud symbol are not looked at.

<b>Without a known hash, the label matches no typed text.</b>

- ge: [finds a label whose text hasn't arrived by its id, and by no text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3378)
- app: **no test**

<b>Constructions aren't refused for it, unless a regex step on the way to a single target skipped a label (see above). `mk` goes ahead with a note</b> when a step's source has labels whose text is unknown.

- ge: [finds a label whose text hasn't arrived by its id, and by no text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3378)
- ge: [refuses to change the one place that a path leads to if a regex skipped a label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3284)
- app: **no test**

<b>A merge of a plain label with a label whose kind is not known yet is refused until its operations arrive.</b>

- ge: [merges a plain label only into one with the same text](../../cli/src/DAL/Log/MergeSpec.hs#L85)
- Not checked: The test has a node that is no plain label, and none whose creation is still to come.

A text whose file is damaged or can't be read <b>counts as one that is missing, so it never stops a command that doesn't ask for the text itself. The label is shown by its id, typed text still finds it by its hash, and a regex step skips it.</b>

- ge: [goes on without a label text that it can't read, and says why](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3149)
- ge: [finds a label by its text and id also without the file of the text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3238)
- app: [unreadable label texts](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L321) – It counts as missing, whether the file holds something else or can't be opened.

<b>The note says why, with the path and the system's reason for a file that can't be read.</b>

- ge: [goes on without a label text that it can't read, and says why](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3149)

<b>A damaged file is fetched again like a missing one (see Blobs).</b>

- ge: [has the sync service bring a missing or damaged label text, not one it can't read](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3171)
- app: [unreadable label texts](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L321)
- app: [damage makes no text too long](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L345) – A damaged file can have any length. The label's text isn't too long because of that, so it is fetched again. Only an intact file shows that the version understates its length.
- Not checked: In the app, the test sees only that it asks for the file.

<b>One that can't be read isn't, since it is there.</b>

- ge: [has the sync service bring a missing or damaged label text, not one it can't read](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3171)
- app: **no test**
- Not checked: The app asks for the file, and shows the cloud symbol.

<b>The same holds for a text in the database whose bytes don't give its hash: no download helps, so `ge` names the damage, and the app shows the label without the cloud symbol.</b>

- ge: [takes no text from bytes that aren't what their hash says](../../cli/src/DAL/Log/LabelsSpec.hs#L117)
- ge: [reads a text that one version has here and another not](../../cli/src/DAL/Log/LabelsSpec.hs#L134)
- app: [damaged texts in the database](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L362) – A label never gets a text that its hash doesn't confirm, so that it isn't taken for a twin of the label that has it.
- Not checked: In the app, the test sees that no text counts as missing, not the symbol.

<b>Only `label-texts = wait` fails, and reading the label's data, as with `cat` or `vi`.</b>

- ge: [goes on without a label text that it can't read, and says why](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3149)
- Not checked: Not tried with `vi`.

<b>Data that is not valid UTF-8, or not in NFC, counts as no text.</b>

- ge: [tells a text that is missing from data that is no text](../../cli/src/DAL/Log/LabelsSpec.hs#L219)
- app: [texts that are none](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L470)

<b>A text over 64 KiB is shown in the same way</b>, and programs don't read it to show a node, since a label's data can be a file of any size.

- ge: [doesn't read a text over 64 KiB, and finds its label](../../cli/src/DAL/Log/LabelsSpec.hs#L243)
- app: [texts that are not read](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L437) – The label is shown by its id, and all else goes by the hash of its text.

A command of `ge` that gives a plain label or a name node its data (`vi`, `text`, `sd`, `swd`, `split`, `mg`) <b>stores text composed, and says so if that changed its bytes (`label-text-composed`).</b>

- ge: [composes the text that a command gives a label, and no other data](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1744)
- ge: [composes the text of a name that split or mg copies](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1869)

<b>Only the text of a label, or the name of a node, is changed: all other data keeps the bytes that it was given</b>, since a user may want to store a text in either form.

- ge: [keeps decomposed text in data that isn't a label's, whichever command stores it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1790)

<b>Data that isn't UTF-8, or has U+0000 in it, stays as it is, since composing makes no typed text of it.</b>

- ge: [says that data which vi or text stored is no text for a label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1724)

<b>So does text over 64 KiB that is copied from another node, which would have to be read for it.</b>

- ge: [composes a long text of a label that vi saves, but none over 64 KiB that is copied](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1845)

<b>A node that becomes a label or a name later keeps its data, until `vi` saves it.</b>

- ge: [composes the text that a label had only when vi saves it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1828)

<b>`vi` drops the final newline that an editor such as vim adds, but only for data of the type `text/noeol`</b>, which labels have (see Imports, types and migration: Text without a final newline).

- ge: [stores what vi's editor saved, but for the newline after a label's text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1698)
- ge: [drops the newline that an editor adds to text/noeol](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L641)

<b>When `vi` or `text` gives a label data that isn't UTF-8, or a text with U+0000, `ge` stores it and warns that no typed text finds the label by it (`label-not-text`).</b>

- ge: [says that data which vi or text stored is no text for a label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1724)

<b>For characters that both know, they must agree</b>, which the shared vectors check.

- shared case: [normalization](../../docs/storage-sync-vectors/label-texts.json#L3)

## [Deleting a label node](../../docs/storage-sync-next/labels-and-system-nodes.md#deleting-a-label-node)

<b>`rmnf` of a label node also removes every edge it labels.</b>

- ge: [deletes a node with every edge that it is part of](../../cli/src/DAL/Log/StoreSpec.hs#L174)
- app: [deleting a node](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L655)

<b>`rmnf` lists them: `un-indexed @S from author`. They are not moved to a twin.</b>

- ge: [says which entries of the index went with a label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3863)
- Not checked: No test has a twin of the deleted label.

<b>The edge survives, and so does the label node, but without its membership edge and its text.</b>

- shared case: [deleted label](../../docs/storage-sync-vectors/merge.json#L1068) – A node that is only a label exists while an edge has it.
- Not checked: The vector has the edge and no membership or text.
