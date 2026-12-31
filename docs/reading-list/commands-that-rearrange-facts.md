# Commands that rearrange facts

[The document](../../docs/storage-sync-next/commands-that-rearrange-facts.md) · [All documents](README.md)

<details><summary>6 of 102 rules have no test</summary>

- The results follow from add-wins edges: [↓](#no-test-1)
- Two devices that run the same `rn` leave one edge with two tags. [↓](#no-test-2)
- So every redirect that `mg` writes leads to a smaller id or to a system node, and merges can't form a cycle. [↓](#no-test-3)
- It adds the edge `a -merged-into-> b` as an explicit add, even if the edge exists already. [↓](#no-test-4)
- Apart from the first two rows, the results are visible and can be finished by hand: [↓](#no-test-5)
- Two devices that split the same conflict each make their own new nodes. The duplicates are accepted, nothing is lost, and the user can merge them. [↓](#no-test-6)

</details>

<details><summary>Sections</summary>

- [Rules for every command](#rules-for-every-command)
- [`rn`, `cl`, `mv`, `cp` and `dd`](#rn-cl-mv-cp-and-dd)
- [`mg`](#mg)
  - [A node that was already merged](#a-node-that-was-already-merged)
  - [Data in `mg`](#data-in-mg)
  - [`mg` on labels](#mg-on-labels)
  - [Large merges](#large-merges)
- [Stubs](#stubs)
- [`split`](#split)
- [`sd` and `swd`](#sd-and-swd)
- [`rmnf`](#rmnf)

</details>

<b>None of these commands needs an action kind of its own.</b>

- ge: [writes only what mg changes: the survivor's other edges stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1898)
- ge: [writes only what rn and mv change](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2218)
- Not checked: The actions of `split`, `sd` and `swd` are not looked at.

## [Rules for every command](../../docs/storage-sync-next/commands-that-rearrange-facts.md#rules-for-every-command)

<b>Each command is one transaction and one change</b> (see Changes).

- ge: [runs tag, mg and a command with a URL in two paths, each as one operation](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2123)
- app: [one change is one operation](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L436)
- Not checked: Not every command is tried.

For each edge it takes away, <b>a remove-edge action that lists every live tag of that edge</b>.

- ge: [removes an edge with every tag that it has](../../cli/src/DAL/Log/StoreSpec.hs#L140)
- app: [removes every tag of an edge](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L691) – Two devices add an edge at once. A tag that the removal didn't list would bring the edge back on every device.

<b>This includes each edge that reads as the same edge because its label is a twin</b> (see Labels and system nodes: Plain labels).

- ge: [takes the edges of every twin of a label away, and of one that has an id](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2449)
- app: [twins are one label](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L484)

For data, <b>set-data actions that replace exactly the versions that the writer saw</b>.

- ge: [says before the editor starts which versions saving will replace](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3530)
- ge: [replaces every current version of the nodes whose data it changes, and no other](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3472)
- app: [edits replace what was seen](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L708) – An edit replaces the versions that the user saw, not one that arrived while they edited.

<b>A rearranging command never removes and adds again a fact that stays</b>, and never sets data to the value a node already has when its data is not in conflict.

- ge: [writes only what rn and mv change](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2218)
- ge: [writes only what mg changes: the survivor's other edges stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1898)
- ge: [writes neither edges nor data that stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2191)

… <b>never sets data to the value a node already has when its data is not in conflict</b>.

- ge: [writes only what mg changes: the survivor's other edges stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1898)
- ge: [writes neither edges nor data that stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2191)
- app: [nothing changed or failed writes nothing](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L522)
- app: [equal data is written only in a conflict](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L546) – A write of the same content would undo a concurrent edit. In a conflict it is the user's choice, and has to be written.

<b>Creating a plain label, system nodes and the endpoints of an edge are ensure writes.</b>

- ge: [creates a plain label once for a text, compared in NFC](../../cli/src/DAL/Log/LabelsSpec.hs#L43)
- ge: [adds the system nodes once](../../cli/src/DAL/Log/LabelsSpec.hs#L22)
- app: [creates a plain label once](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L285)
- app: [system nodes](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L69)

## [`rn`, `cl`, `mv`, `cp` and `dd`](../../docs/storage-sync-next/commands-that-rearrange-facts.md#rn-cl-mv-cp-and-dd)

`rn p q` <b>removes the selected edge and adds the destination edge, or one for each parent with `--all-parents`</b>.

- ge: [cli/test/golden/ge/path/rename-all-parents.golden](../../cli/test/golden/ge/path/rename-all-parents.golden)
- ge: [cli/test/golden/ge/path/rename-single-parent.golden](../../cli/test/golden/ge/path/rename-single-parent.golden)
- ge: [writes only what rn and mv change](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2218)

<b>A destination that equals the original is left as it is.</b>

- ge: [writes only what rn and mv change](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2218)

<b>`cl` writes only the adds.</b>

- ge: [cli/test/golden/ge/path/clone-to-prefix.golden](../../cli/test/golden/ge/path/clone-to-prefix.golden)

`mv p q` <b>removes the last edge of every match, and adds it again with `q`'s one node as its source, or as its sink for a reversed step</b>.

- ge: [writes only what rn and mv change](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2218)
- ge: [cli/test/golden/ge/path/move-incoming.golden](../../cli/test/golden/ge/path/move-incoming.golden)

<b>`cp` writes only the adds.</b>

- ge: [cli/test/golden/ge/directives/cp-targets.golden](../../cli/test/golden/ge/directives/cp-targets.golden)
- ge: [cli/test/golden/ge/path/copy-incoming.golden](../../cli/test/golden/ge/path/copy-incoming.golden)

<b>If an edge at the destination was itself selected, it isn't removed. It is still added again if another selected edge moves onto it</b>, as any destination edge is.

- ge: [writes only what rn and mv change](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2218)

`dd l` takes the targets of the `l` edges of the current node, <b>in node id order</b>.

- ge: [numbers the targets of dd in node id order, the same on two devices](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3864)
- Not checked: No test says which target gets which number.

<b>With fewer targets, it writes nothing.</b>

- ge: [writes only what dedup changes: nothing for a label with one target](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2175)

<b>The destination edges that `rn`, `cl`, `mv`, `cp` and `dd` add are explicit adds.</b>

- ge: [writes only what rn and mv change](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2218)
- model: [destination edges](../../formalization/test_commands.py#L288)
- model: [opposite renames](../../formalization/test_commands.py#L297)
- model: [dedup and removal](../../formalization/test_commands.py#L304)
- Not checked: In ge it is checked for `rn` and `mv` only.

<b>Its plain label node, if it must be created, is created in the same change.</b>

- ge: [makes a new label in the change that renames an edge](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3714)

<a name="no-test-1"></a><b>The results follow from add-wins edges</b>:

- ge: **no test**
- app: **no test**
- model: [rename table](../../formalization/test_commands.py#L319)
- model: [moves under each other](../../formalization/test_commands.py#L311)
- Not checked: It is checked in the model only, and not with two copies of a graph that ge changes.

<a name="no-test-2"></a><b>Two devices that run the same `rn` leave one edge with two tags.</b>

- ge: **no test**
- app: **no test**
- model: [rename table](../../formalization/test_commands.py#L319)
- Not checked: The model compares the visible edges, not the two tags.

<b>Two concurrent runs of `dd` that saw the same targets give the same numbering.</b>

- ge: [numbers the targets of dd in node id order, the same on two devices](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3864)
- app: **no test**
- Not checked: The model numbers the targets in one order, but no test runs `dd` on two devices.

## [`mg`](../../docs/storage-sync-next/commands-that-rearrange-facts.md#mg)

<b>It moves what its writer saw, and nothing that arrives for `a` later.</b>

- ge: [marks a stub that has something new, until the merge is finished](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3278)
- model: [merge table](../../formalization/test_commands.py#L336)

<b>Each argument must reach at least one node, and together they must reach at least two.</b>

- ge: [cli/test/golden/ge/mg/not-single-node.golden](../../cli/test/golden/ge/mg/not-single-node.golden)
- ge: [cli/test/golden/ge/mg/one-node.golden](../../cli/test/golden/ge/mg/one-node.golden)
- ge: [cli/test/golden/ge/mg/duplicate-arguments.golden](../../cli/test/golden/ge/mg/duplicate-arguments.golden)

<b>A system node is never merged away. If one of the nodes is a system node, it survives. Two system nodes are refused.</b>

- ge: [makes a system node the survivor, and refuses two](../../cli/src/DAL/Log/MergeSpec.hs#L41)

<b>Otherwise the node with the smallest id survives, in code point order (digits, capitals, lowercase).</b>

- ge: [writes only what mg changes: the survivor's other edges stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1898)
- ge: [moves every edge to the first node by id, wherever the other one stood](../../cli/src/DAL/Log/MergeSpec.hs#L21)

<b>`--keep` doesn't change this.</b>

- ge: [gives the survivor the data, or that of the node to keep](../../cli/src/DAL/Log/MergeSpec.hs#L48)

<a name="no-test-3"></a>So every redirect that `mg` writes leads to a smaller id or to a system node, and <b>merges can't form a cycle</b>.

- ge: **no test**
- app: **no test**
- model: [merges form no cycle](../../formalization/test_commands.py#L383)
- model: [stubs bring their survivor](../../formalization/test_commands.py#L437) – Two devices settle a fork in opposite directions. Each removes the edge that the other one only leaves alone.

<b>Afterwards the current location is the survivor.</b>

- ge: [leaves a stub, whose id then means the survivor](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3230)

<b>It removes every edge that has `a` as source, sink or label, listing all its live tags. For each, it adds the edge with `b` in place of `a`, wherever `a` stood.</b>

- ge: [moves every edge to the first node by id, wherever the other one stood](../../cli/src/DAL/Log/MergeSpec.hs#L21)
- ge: [writes only what mg changes: the survivor's other edges stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1898)
- Not checked: No edge in the tests has two tags.

<b>The adds are explicit, even when `b` already has the edge.</b>

- ge: [writes only what mg changes: the survivor's other edges stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1898)
- model: [merge table](../../formalization/test_commands.py#L336)

<b>the `merged-into` edges out of any merged node. Those out of `a`, except to `b`, and those out of `b` are removed.</b>

- ge: [refuses a stub without what it was merged into, and settles a fork](../../cli/src/DAL/Log/MergeSpec.hs#L136)
- ge: [ends a circle at the node that survives](../../cli/src/DAL/Log/MergeSpec.hs#L157)
- model: [stubs refuse](../../formalization/test_commands.py#L458) – mg refuses until a node that the stub leads to is named.

<b>the membership edge of a merged plain label, which is only removed</b>.

- ge: [merges a plain label only into one with the same text](../../cli/src/DAL/Log/MergeSpec.hs#L85)

<b>Nothing reads the uses of a stub as uses of its survivor.</b>

- ge: [refuses a merged label for a new edge, and removes the edges that it has](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3324)
- Not checked: No test lists the uses of the survivor.

<b>Index entries that a merged plain label keys move in the same way</b>, and mean the same since the survivor is a twin.

- ge: [merges a plain label only into one with the same text](../../cli/src/DAL/Log/MergeSpec.hs#L85)

<b>It removes all of `a`'s node tags.</b>

- ge: [writes only what mg changes: the survivor's other edges stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1898)

<a name="no-test-4"></a>It adds the edge `a -merged-into-> b` <b>as an explicit add, even if the edge exists already</b>.

- ge: **no test**
- model: [opposite settlements](../../formalization/test_commands.py#L449) – Two devices settle a fork in opposite directions. Each removes the edge that the other one only leaves alone.
- Not checked: No test of ge finishes a merge and looks at the redirect in the log.

It <b>writes one add-node of `b` that carries `a`'s creation time</b>, and so the survivor takes the earlier creation time.

- ge: [is as old as the oldest node](../../cli/src/DAL/Log/MergeSpec.hs#L162)
- ge: [writes only what mg changes: the survivor's other edges stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1898)
- shared case: [created given](../../docs/storage-sync-vectors/merge.json#L3025) – An add-node can give an earlier time.
- Not checked: No test merges several nodes away that have different times, or none.

<b>A later `mg b c` rewrites every edge that touches `b`, so the edge `a -merged-into-> b` becomes `a -merged-into-> c`.</b>

- ge: [leads the stub of an earlier merge to the new survivor](../../cli/src/DAL/Log/MergeSpec.hs#L149)

### [A node that was already merged](../../docs/storage-sync-next/commands-that-rearrange-facts.md#a-node-that-was-already-merged)

<b>If none of the nodes that `a` leads to is part of the merge, `mg` refuses and lists them.</b>

- ge: [refuses a node that was merged into one that isn't part of the merge](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3317)
- ge: [refuses a stub without what it was merged into, and settles a fork](../../cli/src/DAL/Log/MergeSpec.hs#L136)
- model: [stubs refuse](../../formalization/test_commands.py#L458)
- model: [merging a stub](../../formalization/test_commands.py#L475) – 5 was merged into 1. A path, unlike an id, still reaches 5.

<b>It follows redirects transitively</b>, so if `a` leads to `b` and `b` to `c`, naming `c` is enough:

- ge: [refuses a stub without what it was merged into, and settles a fork](../../cli/src/DAL/Log/MergeSpec.hs#L136)
- model: [stubs refuse](../../formalization/test_commands.py#L458)

If `a` also led to nodes in another branch of a fork, they stay nodes of their own, and <b>`mg` says which redirects it dropped</b>: `@5 no longer leads to @4`.

- ge: [refuses a stub without what it was merged into, and settles a fork](../../cli/src/DAL/Log/MergeSpec.hs#L136)
- Not checked: The test looks at the plan and not at what is printed.

### [Data in `mg`](../../docs/storage-sync-next/commands-that-rearrange-facts.md#data-in-mg)

<b>`mg` writes a set-data with that content that replaces the survivor's current versions, even if the survivor already has the content</b>.

- ge: [writes again what the survivor has, so that what another device does to it takes nothing away](../../cli/src/DAL/Log/MergeSpec.hs#L169)
- ge: [gives the survivor the data, or that of the node to keep](../../cli/src/DAL/Log/MergeSpec.hs#L48)
- ge: [replaces every current version of the nodes whose data it changes, and no other](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3472)
- model: [keeping different data](../../formalization/test_commands.py#L525)
- model: [data that a merge keeps](../../formalization/test_commands.py#L538) – Every pair of merges with --keep, on graphs with one content per node. The content that each kept still shows.

<b>The data of the other nodes is discarded, with a warning that names them.</b>

- ge: [cli/test/golden/ge/mg/keep-middle.golden](../../cli/test/golden/ge/mg/keep-middle.golden)
- ge: [cli/test/golden/ge/mg/keep-first.golden](../../cli/test/golden/ge/mg/keep-first.golden)
- Not checked: The goldens run on node files.

<b>`--keep` on a node without data is refused, and so is `--keep` on a node whose only current version is a deletion.</b>

- ge: [gives the survivor the data, or that of the node to keep](../../cli/src/DAL/Log/MergeSpec.hs#L48)
- Not checked: No test keeps a deletion.

<b>A node whose data is empty can be kept</b>, since the user names it.

- ge: [gives the survivor the data, or that of the node to keep](../../cli/src/DAL/Log/MergeSpec.hs#L48)

<b>If the survivor is a system node, so is `--keep` on another node.</b>

- ge: [cli/test/golden/ge/mg/origin-keep-error.golden](../../cli/test/golden/ge/mg/origin-keep-error.golden)
- Not checked: The golden runs on node files.

Without `--keep`, <b>at most one of the nodes may have data. An empty file is data like any other here</b>, so that it isn't dropped without a word.

- ge: [counts data as data whatever its size](../../cli/src/DAL/Log/MergeSpec.hs#L64)
- ge: [gives the survivor the data, or that of the node to keep](../../cli/src/DAL/Log/MergeSpec.hs#L48)

If the survivor is not that node, <b>`mg` writes a set-data on the survivor with the same hash and size, and with the inline content if the source has it</b>.

- ge: [writes the size that a version has, whatever the length of its damaged file](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3619)
- ge: [merges nodes whose data isn't on this device, moving it by its hash](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1915)
- ge: [gives the survivor the data, or that of the node to keep](../../cli/src/DAL/Log/MergeSpec.hs#L48)

<b>If the survivor is a system node, which can't have its data written, `mg` refuses with `system-node-data`</b>, and the user first moves or deletes the other node's data.

- ge: [makes a system node the survivor, and refuses two](../../cli/src/DAL/Log/MergeSpec.hs#L41)

Twins have the same data, so there is nothing to choose, and <b>`mg` refuses `--keep`. Nothing is written to the survivor's data.</b>

- ge: [merges a plain label only into one with the same text](../../cli/src/DAL/Log/MergeSpec.hs#L85)

<b>For each merged-away node with data, it writes a deletion that replaces its current versions.</b>

- ge: [merges nodes whose data isn't on this device, moving it by its hash](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1915)
- ge: [gives the survivor the data, or that of the node to keep](../../cli/src/DAL/Log/MergeSpec.hs#L48)
- ge: [replaces every current version of the nodes whose data it changes, and no other](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3472)
- model: [merge and edit](../../formalization/test_commands.py#L489)

If the data of any of the nodes is in conflict, <b>`mg` fails with `data-conflict`, with or without `--keep`</b>.

- ge: [refuses data that is in conflict](../../cli/src/DAL/Log/MergeSpec.hs#L78)
- Not checked: No test has `--keep` with data in conflict.

With `--keep`, <b>the warning also names the types of the discarded data that stay on the survivor</b> and that the kept data's node didn't have.

- ge: [says which types of discarded data mg --keep leaves](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L514)

### [`mg` on labels](../../docs/storage-sync-next/commands-that-rearrange-facts.md#mg-on-labels)

<b>A plain label may be merged only into a twin.</b>

- ge: [merges a plain label only into one with the same text](../../cli/src/DAL/Log/MergeSpec.hs#L85)

One case is allowed: <b>finishing a merge, where a stub that has reappeared is merged into the survivor its `merged-into` edge names, although the stub lost its text and membership in the first merge</b>.

- ge: [merges a plain label only into one with the same text](../../cli/src/DAL/Log/MergeSpec.hs#L85)

<b>Two semantic labels can be merged. The survivor then has the names, the description, the index entries and the uses of both.</b>

- ge: [moves every edge to the first node by id, wherever the other one stood](../../cli/src/DAL/Log/MergeSpec.hs#L21)
- ge: [gives the survivor what both semantic labels have](../../cli/src/DAL/Log/MergeSpec.hs#L107)

### [Large merges](../../docs/storage-sync-next/commands-that-rearrange-facts.md#large-merges)

<b>Above 10,000 edges, `mg` states the size and asks before it starts, outside any transaction.</b>

- ge: [asks before it merges a node with very many edges, unless told not to](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3353)

<b>`n`, `N`, `no` and the end of input cancel with `cancelled!`. After any other answer it asks again</b> with `please enter (y/n): `.

- ge: [cancels on no](../../cli/src/Graph/Command.hs#L188)
- ge: [asks again after another answer](../../cli/src/Graph/Command.hs#L190)
- ge: [cancels at the end of the input](../../cli/src/Graph/Command.hs#L193)

<b>`mg --yes` skips the question</b>, for scripts.

- ge: [asks before it merges a node with very many edges, unless told not to](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3353)

## [Stubs](../../docs/storage-sync-next/commands-that-rearrange-facts.md#stubs)

Where a node is expected, <b>the id of a stub resolves to its survivor, at read time only. Nothing is written.</b>

- ge: [leaves a stub, whose id then means the survivor](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3230)
- app: [stubs as labels](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L713)
- Not checked: The app resolves only the sinks of index entries, and no test looks whether a read writes something.

<b>Each reader follows `merged-into` edges transitively. It prints a note of one line</b>: `@a was merged into @b`.

- ge: [follows a chain to its end](../../cli/src/Graph/Stubs.hs#L130)
- ge: [leaves a stub, whose id then means the survivor](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3230)

<b>The same goes for the node that `back` returns to, and for the one where a prompt of `ge` stands when it is merged away.</b>

- ge: [goes back to the survivor of a node that was merged away, and runs nothing after that in the line](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3252)
- ge: [leaves a node at the prompt for its survivor when another ge merges it away, and doesn't run the line typed for it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3260)

What was typed for the merged node doesn't run at the survivor, since `rmnf @` would then delete that: <b>a line ends at such a `back`, and a line that was typed before `ge` said that the prompt has moved isn't run.</b>

- ge: [goes back to the survivor of a node that was merged away, and runs nothing after that in the line](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3252)
- ge: [leaves a node at the prompt for its survivor when another ge merges it away, and doesn't run the line typed for it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3260)

<b>A prompt that walked to a stub stays there.</b>

- ge: [stays at the prompt at a stub that the user walked to](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3273)

<b>If it meets a cycle or a fork, it refuses and lists the candidates</b>: `@a was merged into @b and @c; name one`.

- ge: [lists the candidates at a fork and in a circle](../../cli/src/Graph/Stubs.hs#L133)
- Not checked: No test types the id of such a stub in a command.

<b>Creating an edge whose label is a stub is refused with `label-is-merged`, and the message names the survivor.</b>

- ge: [refuses a merged label for a new edge, and removes the edges that it has](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3324)
- app: [stubs as labels](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L713)
- Not checked: That ge's message names the survivor is unchecked.

<b>This includes `mv` and `cp` of an edge that a stub labels, and `split` of a node with such an edge</b>, since they keep the label.

- ge: [refuses to move, copy or split what a merged label is on, and renames it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3332)

<b>`rmnf` of a stub's id deletes the stub. The redirect is gone and the survivor is not changed.</b>

- ge: [leaves a stub, whose id then means the survivor](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3230)
- ge: [deletes a stub by its id, with what is new on it, and nothing else](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3289)

<b>Deleting the survivor instead removes the redirects into it, like all its edges.</b>

- ge: [leaves out stubs](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L4001)

<b>There a stub's id names the stub itself when another argument is its survivor, or one of the candidates at a cycle or a fork.</b>

- ge: [marks a stub that has something new, until the merge is finished](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3278)
- Not checked: No test types the id of a stub at a fork or in a cycle.

<b>If `mg` refuses because a stub's data is in conflict, its message gives this path.</b>

- ge: [says how to reach a stub whose data is in conflict](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3307)

<b>A stub has reappeared when it has anything besides one `merged-into` edge.</b>

- ge: [marks a stub that has something new, until the merge is finished](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3278)
- ge: [merges a plain label only into one with the same text](../../cli/src/DAL/Log/MergeSpec.hs#L85)
- app: [stubs as labels](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L713)
- app: [a reappeared stub is marked on its own screen](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L503)
- Not checked: New data, two redirects and a cycle are not tried.

<b>A node tag alone doesn't count, for example from a creation that arrives after the merge, and neither does a deletion of its data.</b>

- ge: [finds nothing new on a stub in a deletion of its data or a node tag](../../cli/src/DAL/Log/MergeSpec.hs#L33)
- app: **no test**

`ls` <b>marks a reappeared stub with `(merged, has new changes)`</b> at the end of its line, after its tags.

- ge: [marks a stub that has something new, until the merge is finished](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3278)
- app: [a reappeared stub is marked on its own screen](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L503)

<b>It moves everything except the stub's own `merged-into` edges, by the rules above, and removes the survivor's own `merged-into` edges.</b>

- ge: [marks a stub that has something new, until the merge is finished](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3278)
- ge: [ends a circle at the node that survives](../../cli/src/DAL/Log/MergeSpec.hs#L157)

<b>`merged-into` edges are not hidden.</b>

- ge: [marks a stub that has something new, until the merge is finished](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3278)
- app: **no test**

<a name="no-test-5"></a><b>Apart from the first two rows, the results are visible and can be finished by hand</b>:

- ge: **no test**
- app: **no test**
- model: [merge table](../../formalization/test_commands.py#L336)
- model: [merge and edit](../../formalization/test_commands.py#L489)
- model: [keeping different data](../../formalization/test_commands.py#L525)

<b>Then the stub regains its membership edge and text, and has reappeared.</b>

- ge: [marks a stub when the creation of its label arrives after the merge](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3877)
- app: **no test**

## [`split`](../../docs/storage-sync-next/commands-that-rearrange-facts.md#split)

<b>The current node keeps the content `v`, or the oldest content if none is given.</b>

- ge: [gives each content its own node with split](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3649)
- app: [split](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L785)
- model: [splitting a conflict](../../formalization/test_commands.py#L510)
- Not checked: No test splits with a version.

<b>Its set-data replaces every current version.</b>

- ge: [gives each content its own node with split](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3649)
- app: [split](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L785)
- model: [splitting a conflict](../../formalization/test_commands.py#L510)

<b>Each other content becomes the data of a new node with a random id: an add-node, and a set-data that replaces nothing.</b>

- ge: [gives each content its own node with split](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3649)
- app: [split](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L785)
- app: [keeping all versions](../../Nodal/NodalTests/LogGraphRepositoryTests.swift#L377)
- model: [splitting a conflict](../../formalization/test_commands.py#L510)

<b>A loop becomes a loop on the new node.</b>

- ge: **no test**
- app: [split](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L785)
- model: [splitting a conflict](../../formalization/test_commands.py#L510)

<b>Edges that the node labels are not copied.</b>

- ge: [leaves the edges that a node labels to it when it is split](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3661)
- app: **no test**

<b>Inline content is copied from the source, so no blob is read.</b>

- ge: [gives each content its own node with split](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3649)
- app: **no test**

<b>`split ^deleted` is refused with `deleted-version`. If only one content is not a deletion, `split` changes nothing and fails with `nothing-to-split`.</b>

- ge: [splits no deletion off, nor a plain label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3669)
- app: **no test**
- model: [splitting a conflict](../../formalization/test_commands.py#L510)

On a node whose data is not in conflict, <b>`split` creates one new node with a random id, the same data if there is any, and copies of every edge into and out of the node</b>.

- ge: [splits no deletion off, nor a plain label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3669)
- ge: [copies the types to the nodes that split makes](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L675)
- app: [split](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L785)

<b>A version argument is allowed only if it names the node's value.</b>

- ge: [copies a node without a conflict, and takes only the name of its value](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3676)

Some edges stay on the original only and are not copied: <b>`merged-into` edges in either direction, and index entries</b>.

- ge: [gives a copy no entry of the index, also in a dualized graph](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3724)
- app: [split](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L785)
- model: [split and redirects](../../formalization/test_commands.py#L495) – 5 was merged into 1, and 1 is split. 5 still means one node.

<b>`split` refuses a plain label with `split-plain-label`, with or without a conflict.</b>

- ge: [splits no deletion off, nor a plain label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3669)
- app: [split refuses plain labels](../../Nodal/GraphKit/Tests/GraphLogStoreTests/GraphEditorTests.swift#L1019)
- Not checked: The label in the tests has no conflict.

<b>An edge it removes stays on the new node, whose copy has its own tag.</b>

- ge: [copies a node without a conflict, and takes only the name of its value](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3676)
- app: **no test**
- Not checked: The edge is removed after the split, not by another device.

<a name="no-test-6"></a><b>Two devices that split the same conflict each make their own new nodes. The duplicates are accepted, nothing is lost</b>, and the user can merge them.

- ge: **no test**
- app: **no test**
- model: [splitting a conflict](../../formalization/test_commands.py#L510)

## [`sd` and `swd`](../../docs/storage-sync-next/commands-that-rearrange-facts.md#sd-and-swd)

`sd ^3fa2c1` <b>sets the data to that version of the current node, and `sd ^deleted` removes the data</b>.

- ge: [shows and keeps a version](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3467)
- ge: [removes the data in conflict](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3516)
- ge: [cli/test/golden/ge/data/set-data-deleted.golden](../../cli/test/golden/ge/data/set-data-deleted.golden)

<b>It is refused if that node has no data</b>, so that a mistyped path can't remove data.

- ge: [cli/test/golden/ge/data/set-data-source-without-data.golden](../../cli/test/golden/ge/data/set-data-source-without-data.golden)

<b>Either node may have none, and then the other one is left with a deletion.</b>

- ge: [cli/test/golden/ge/data/swap-data-one-side.golden](../../cli/test/golden/ge/data/swap-data-one-side.golden)
- ge: [cli/test/golden/ge/data/swap-data.golden](../../cli/test/golden/ge/data/swap-data.golden)
- Not checked: That the data is a deletion then is not looked at.

<b>Each writes the hash, the size and any inline content, so neither needs a download.</b>

- ge: [writes the size that a version has, whatever the length of its damaged file](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3619)
- ge: [copies and swaps data without reading blobs](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L305)
- Not checked: Only `mg` is tried with a file that is missing. `split` is unchecked.

<b>Then every write resolves the conflict.</b>

- ge: [shows and keeps a version](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3467)

`sd` can't know which versions the user saw in an earlier list, so <b>on a conflict it prints each content that it replaces, with its device and time</b>.

- ge: [shows and keeps a version](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3467)

After `sd`, `swd` or `vi`, <b>`ge` corrects the node's types if the content leaves no doubt</b>, such as a PNG that became an MP3 (see Imports, types and migration: When a file changes).

- ge: [corrects a type that fitted the old data and contradicts the new, in one change](../../cli/src/Executable/GraphEditor/SQLiteTypesSpec.hs#L272)

## [`rmnf`](../../docs/storage-sync-next/commands-that-rearrange-facts.md#rmnf)

`rmnf` <b>removes every edge of each target node, its node tags, and every edge it labels, and deletes its data</b> (see Merge semantics).

- ge: [deletes a node with every edge that it is part of](../../cli/src/DAL/Log/StoreSpec.hs#L169)
- ge: [deletes a node's data with it, if it has any](../../cli/src/DAL/Log/StoreSpec.hs#L180)
- app: [deleting a node](../../Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#L628)

<b>If any target is a system node, `rmnf` deletes nothing.</b>

- ge: [cli/test/golden/ge/damaged/rmnf-system-node.golden](../../cli/test/golden/ge/damaged/rmnf-system-node.golden)
- ge: [cli/test/golden/ge/directives/system-nodes.golden](../../cli/test/golden/ge/directives/system-nodes.golden)

<b>With `--dry-run`, it lists what it would delete, including the edges a node labels.</b>

- ge: [lists the edges that a node labels among those that rmnf would delete](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L827)

<b>`rmnf` of a node whose data is in conflict goes ahead, and its deletion replaces every current version that it saw.</b>

- ge: [replaces every current version of the nodes whose data it changes, and no other](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3472)
- app: **no test**
