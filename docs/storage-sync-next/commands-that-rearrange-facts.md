# Commands that rearrange facts

This chapter covers `rn`, `cl`, `mv`, `cp`, `dd`, `mg`, `split`, `sd`, `swd` and `rmnf`, down to the actions they write. `vi` and the reading commands are in Data conflicts in use. None of these commands needs an action kind of its own.

## Rules for every command

Each command is one transaction and one change (see Changes). It reads the state in that transaction and writes the following:

- **For each edge it takes away,** a remove-edge action that lists every live tag of that edge. An edge that was added twice has two. This includes each edge that reads as the same edge because its label is a twin (see Labels and system nodes: Plain labels).
- **For each edge it puts somewhere,** an add-edge action with a fresh tag, as the sections below say.
- **For data,** set-data actions that replace exactly the versions that the writer saw.
- **For a fact that ends where it started,** nothing. A rearranging command never removes and adds again a fact that stays, and never sets data to the value a node already has when its data is not in conflict. There are two exceptions, both in `mg`: `--keep` (see Data in `mg`), and the redirect of a stub, which is written again. Adding it again under a new tag would undo concurrent edits on other devices.

An **explicit add** writes a fresh tag even if the fact exists, so that it survives a concurrent removal that did not see it. An **ensure write** makes sure that a fact exists, and writes nothing if it does (see Merge semantics). Creating a plain label, system nodes and the endpoints of an edge are ensure writes.

An edge is only its three node ids, and edges have no times of their own. Two devices that rearrange the same edge concurrently can therefore leave two edges. No removal kills tags that its writer did not see, and version 1 has no action that removes them in bulk.

## `rn`, `cl`, `mv`, `cp` and `dd`

- **`rn p q`** removes the selected edge and adds the destination edge, or one for each parent with `--all-parents`. A destination that equals the original is left as it is. `cl` writes only the adds.
- **`mv p q`** removes the last edge of every match, and adds it again with `q`'s one node as its source, or as its sink for a reversed step. An edge whose moved form is itself is left as it is. `cp` writes only the adds. The edges keep their label nodes. If an edge at the destination was itself selected, it isn't removed. It is still added again if another selected edge moves onto it, as any destination edge is.
- **`dd l`** takes the targets of the `l` edges of the current node, in node id order. If there are at least two, it removes those edges and adds `l1`, `l2` and so on in their place. The new labels are the plain labels of those texts. With fewer targets, it writes nothing.

**Destination edges.** The destination edges that `rn`, `cl`, `mv`, `cp` and `dd` add are explicit adds. Otherwise the connection can be lost. Suppose `x` has the edges `x -a-> o` and `x -b-> o`. One device renames `a` to `b`, while another removes `b`. If the rename does not add `b` again, no edge from `x` to `o` is left.

**A new label** is resolved as in a construction (see Labels and system nodes: Typing labels). Its plain label node, if it must be created, is created in the same change.

**Concurrent edits.** The results follow from add-wins edges:

| Another device concurrently | Result |
|---|---|
| renames the same edge to another label | both new edges (see Merge semantics) |
| moves the same edge to another node | both new edges (see Merge semantics) |
| removes the original edge | the new edge stays |
| removes an existing destination edge of `rn` or `mv` | the destination edge stays |
| adds the original edge again | both edges |
| deletes an endpoint | the new edge stays, and keeps the node, without the node's deleted data |
| merges an endpoint away | the new edge is on the stub, which has reappeared |
| moves the new parent of a moved node under that node | each node is under the other, and nothing else may lead to them (see Data conflicts in use: Nodes that dropped out of view) |

Two devices that run the same `rn` leave one edge with two tags. Two concurrent runs of `dd` that saw the same targets give the same numbering. If they saw different targets, every edge is kept, but a number may lead to two targets, which the user tidies. A target that another device adds concurrently keeps the label `l`.

## `mg`

`mg` is copy plus stub. It merges a node `a` into the **survivor** `b`. In this chapter's examples, `mg a b` does that because `b` has the smaller id. It moves what its writer saw, and nothing that arrives for `a` later. It doesn't forward later facts, and it adds no merge action, no representative of a set of nodes and no lookup table. Forwarding would put node identity in the format for good. A merge action with a version vector of what its writer saw does not give every device the same state when merges are concurrent, unless it has a permanent routing rule and stores the original ids.

**Which node survives.** Each argument must reach at least one node, and together they must reach at least two. A node that is reached more than once counts once.

- A system node is never merged away. If one of the nodes is a system node, it survives. Two system nodes are refused.
- Otherwise the node with the smallest id survives, in code point order (digits, capitals, lowercase).

`--keep` doesn't change this. It chooses only whose data is kept (see Data in `mg`). So every redirect that `mg` writes leads to a smaller id or to a system node, and merges can't form a cycle. Someone who wants to go on using the other id can, since it leads to the survivor.

The order of the arguments doesn't matter. Two devices that merge the same nodes concurrently therefore do the same merge. For plain-label twins, the survivor is also the twin that other writers use.

Afterwards the current location is the survivor.

**What it writes,** all in one change, for each merged-away node `a` and the survivor `b`:

1. **Edges.** It removes every edge that has `a` as source, sink or label, listing all its live tags. For each, it adds the edge with `b` in place of `a`, wherever `a` stood. Edges between merged nodes become loops. The adds are explicit, even when `b` already has the edge. Otherwise, if another device concurrently removes `b`'s edge, the connection disappears from both nodes. These edges are not copied:
   - the `merged-into` edges out of any merged node. Those out of `a`, except to `b`, and those out of `b` are removed. Without this, finishing a merge would leave a loop on the survivor, and the redirect would be lost. Such a redirect is given up only to finish a merge or to settle a fork or a cycle (see A node that was already merged).
   - the membership edge of a merged plain label, which is only removed.
2. **Uses of a label.** The edges that `a` labels are moved as in step 1. Nothing reads the uses of a stub as uses of its survivor. Moving a use costs about 120 bytes. Index entries that a merged plain label keys move in the same way, and mean the same since the survivor is a twin. Index entries that point to `a` are ordinary edges into it, so `b` can then be found by `a`'s keys.
3. **Data.** See Data in `mg`, below.
4. **Node tags.** It removes all of `a`'s node tags.
5. **The stub.** It adds the edge `a -merged-into-> b` as an explicit add, even if the edge exists already. Otherwise, if another device concurrently settles a fork the other way and removes the edge, `a` leads nowhere.
6. **Times.** The change has no import flag. It writes one add-node of `b` that carries `a`'s creation time, and so the survivor takes the earlier creation time. If several nodes are merged away, one add-node carries the earliest of their creation times. If none is known, it writes none. The earlier time then stays on the survivor for good, and a later split cannot take it back. Later deletions of the survivor also list the add-node's tag.

A later `mg b c` rewrites every edge that touches `b`, so the edge `a -merged-into-> b` becomes `a -merged-into-> c`. So chains of merges made one after another need no rule of their own.

### A node that was already merged

A path in `mg` can reach a stub `a`. If none of the nodes that `a` leads to is part of the merge, `mg` refuses and lists them. It follows redirects transitively, so if `a` leads to `b` and `b` to `c`, naming `c` is enough:

```
@5 was merged into @1; add @1 to this merge, or finish that merge first
```

If at least one of them is named, the merge goes ahead. If `a` also led to nodes in another branch of a fork, they stay nodes of their own, and `mg` says which redirects it dropped: `@5 no longer leads to @4`. So `mg` never cuts off or changes a node without naming it. An id that is typed isn't affected, since it already means the survivor (see Stubs).

### Data in `mg`

- **With `--keep`,** on at most one argument that reaches exactly one node, the survivor ends with that node's data. `mg` writes a set-data with that content that replaces the survivor's current versions, even if the survivor already has the content. If two devices merge the same nodes and keep different data, the survivor then shows a conflict between the two. The cost is that a concurrent edit of the survivor conflicts with the old value. The data of the other nodes is discarded, with a warning that names them. `--keep` on a node without data is refused, and so is `--keep` on a node whose only current version is a deletion. [AGENT CHOICE: keep-needs-data] A node whose data is empty can be kept, since the user names it. If the survivor is a system node, so is `--keep` on another node.
- **Without `--keep`,** at most one of the nodes may have data. An empty file is data like any other here, so that it isn't dropped without a word. If the survivor is not that node, `mg` writes a set-data on the survivor with the same hash and size, and with the inline content if the source has it. It replaces the survivor's current versions, such as an old deletion. It reads no blob. If the survivor is a system node, which can't have its data written, `mg` refuses with `system-node-data`, and the user first moves or deletes the other node's data. If several nodes have data, `mg` changes nothing, names them, and suggests a `--keep`.
- **Twins** have the same data, so there is nothing to choose, and `mg` refuses `--keep`. Nothing is written to the survivor's data.
- For each merged-away node with data, it writes a deletion that replaces its current versions.
- If the data of any of the nodes is in conflict, `mg` fails with `data-conflict`, with or without `--keep`. `--keep` names a node and not a version, so it could discard an edit that nobody has seen. The user first resolves the conflict.
- Edges that give a file its types and extensions move like any other edge. With `--keep`, the warning also names the types of the discarded data that stay on the survivor and that the kept data's node didn't have. Leaving them behind would need a rule for the type tree alone. [AGENT CHOICE: mg-discarded-types]

### `mg` on labels

A plain label may be merged only into a twin. `mg` refuses any other merge that involves a plain label, with a readable error and its code. This covers two plain labels with different texts, and a plain label with a node that is not plain. One case is allowed: finishing a merge, where a stub that has reappeared is merged into the survivor its `merged-into` edge names, although the stub lost its text and membership in the first merge. Further twins of that survivor may join the same merge. Use `rn` to move uses to a label with another text. Merging twins changes nothing a user sees except that the duplicate is gone. The merged twin becomes a stub, and its uses move.

Two semantic labels can be merged. The survivor then has the names, the description, the index entries and the uses of both.

### Large merges

Above 10,000 edges, `mg` states the size and asks before it starts, outside any transaction. It counts edges into and out of the merged nodes, as well as uses:

```
merging @a into @b copies 48,210 edges (about 6 MB to sync)
proceed (y/n): 
```

`y`, `Y` and `yes` proceed. `n`, `N`, `no` and the end of input cancel with `cancelled!`. After any other answer it asks again with `please enter (y/n): `. The prompt about a dualized graph also takes the end of input as no. `mg --yes` skips the question, for scripts.

## Stubs

A **stub** is the node `a` that a merge leaves, with its edge `a -merged-into-> b`. It exists as the source of that edge. Each merge leaves one stub node and one edge. A program without this rule would show a stub as an ordinary node.

**Typed and stored ids.** Where a node is expected, the id of a stub resolves to its survivor, at read time only. Nothing is written. This applies to ids that a user types, and to stored ids such as the sinks of index entries. Each reader follows `merged-into` edges transitively. It prints a note of one line: `@a was merged into @b`. A walk that reaches the stub, for example through a backlink, reaches the stub itself.

The same goes for the node that `back` returns to, and for the one where a prompt of `ge` stands when it is merged away. Otherwise the next command would write to a stub that nothing leads to. What was typed for the merged node doesn't run at the survivor, since `rmnf @` would then delete that: a line ends at such a `back`, and a line that was typed before `ge` said that the prompt has moved isn't run. A prompt that walked to a stub stays there. [AGENT CHOICE: merged-current-node]

If it meets a cycle or a fork, it refuses and lists the candidates: `@a was merged into @b and @c; name one`. A fork comes from merges of one node into two. No rule picks one of them, since nobody said that the two belong together. `mg` never makes a cycle, but edges written by hand can, or programs that know different system nodes.

There are three exceptions:

- **As a label in a query,** `*@a` means the stub itself. Stray uses are listed this way, can be typed back, and can be removed with `rm x/*@a`. Creating an edge whose label is a stub is refused with `label-is-merged`, and the message names the survivor. This includes `mv` and `cp` of an edge that a stub labels, and `split` of a node with such an edge, since they keep the label. `rn` gives it another label.
- **`rmnf` of a stub's id deletes the stub.** The redirect is gone and the survivor is not changed. Deleting the survivor instead removes the redirects into it, like all its edges. Its stubs then lead nowhere, and those that have nothing else no longer exist. It prints `removed stub @a (merged into @b); @b is unchanged`.
- **`mg` with a stub and its survivor** finishes a merge (below). There a stub's id names the stub itself when another argument is its survivor, or one of the candidates at a cycle or a fork. [AGENT CHOICE: naming-a-stub] In other commands, a user reaches a stub by walking to it from its survivor, against its `merged-into` edge: `cd @3/~*@4EaGEVNlNrqz`. If several nodes were merged into one survivor, the walk reaches all of them, and `at` runs a command at each. If `mg` refuses because a stub's data is in conflict, its message gives this path. With several stubs, `cd` can't open one of them alone, and `at` stops at the first that lacks a named version, so keeping one version may not work there. `sd ^deleted` works at all of them, but deletes the data of each. [AGENT CHOICE: naming-a-stub]

**Reappeared stubs.** A stub has **reappeared** when it has anything besides one `merged-into` edge. These can be an edge or data that another device added concurrently, a concurrent use as a label, two `merged-into` edges, or its part in a cycle. A node tag alone doesn't count, for example from a creation that arrives after the merge, and neither does a deletion of its data.

- A stub that has not reappeared gets no marker, warning or badge.
- `ls` marks a reappeared stub with `(merged, has new changes)` at the end of its line, after its tags. [AGENT CHOICE: listing-markers] Only the wording and the place are the agents' choice: that `ls` marks it is the owner's decision. `cd` to a reappeared stub warns and names the command that finishes the merge, and the app shows a badge.
- **Finishing the merge** is an ordinary `mg` that names the survivor, such as `mg a b` again. It moves everything except the stub's own `merged-into` edges, by the rules above, and removes the survivor's own `merged-into` edges. For a fork, the user names one of the targets. Finishing a cycle needs no rule of its own: the node that survives loses its own redirect. Finishing is offered, and never happens automatically: several devices would do it at once, and each would write its own copies.

**Where stubs show.** `merged-into` edges are not hidden. They show among the backlinks of the survivor, which are less prominent than forward links. Stubs also show in lists of all nodes, though they can't be reached from the origin.

**Concurrent edits.** Apart from the first two rows, the results are visible and can be finished by hand:

| Another device concurrently, during `mg a b` | Result |
|---|---|
| removes an edge of `a` | the edge comes back, on `b` |
| runs `rmnf a` | the edges and data that were copied stay on `b`, so the deletion is undone |
| removes `b`'s copy of an edge that `a` also has | the edge stays on `b` |
| runs `rmnf b` | `b` keeps what came from `a` |
| adds an edge to `a`, or uses it as a label | it stays on `a`, and the stub has reappeared. A use shows as `*@a` |
| renames or moves an edge of `a` | the copied edge and the new edge are both there. If the new edge touches `a`, the stub has reappeared |
| edits `a`'s data | `a` has the edit. If `mg` deleted data on `a`, the edit and the deletion are in conflict. `b` has the version that `mg` saw |
| runs the same `mg a b` | one stub, and one `merged-into` edge with two tags |
| merges the same nodes, but keeps the other one's data with `--keep` | the same merge, and `b` has a conflict between the two contents |
| merges `b` into `c` | `b` reappears with the edges of `a`, and the stubs form the chain `a`, `b`, `c` |
| merges `a` into `c` | the edges of `a` are on both `b` and `c`, and the stub forms a fork |
| merges `q` into `a` | the edges of `q` are on `a`, and the stubs form the chain `q`, `a`, `b` |

The first two results are accepted: both keep edges rather than lose them, and both can be seen afterwards. The operations that create a merged label can also arrive after the merge. Then the stub regains its membership edge and text, and has reappeared.

There is no unmerge command. `split` is the way to undo a merge by hand.

## `split`

`split [^v]` gives the other versions of the current node's data nodes of their own. A conflict never causes a split on its own. If each device that saw the conflict split the node, each would create its own new nodes. It needs no change to the format.

On a node whose data is in conflict, in one change:

- The current node keeps the content `v`, or the oldest content if none is given. Its set-data replaces every current version.
- Each other content becomes the data of a new node with a random id: an add-node, and a set-data that replaces nothing. The new node also gets copies of every edge into and out of the current node, as explicit adds, with the new node in its place. A loop becomes a loop on the new node. Edges that the node labels are not copied.
- Inline content is copied from the source, so no blob is read.

A deletion is never given a node, and the current node does not keep it by default. `split ^deleted` is refused with `deleted-version`. If only one content is not a deletion, `split` changes nothing and fails with `nothing-to-split`. It suggests `sd ^v` to keep the content and `sd ^deleted` to delete it. [AGENT CHOICE: split-and-deletions]

On a node whose data is not in conflict, `split` creates one new node with a random id, the same data if there is any, and copies of every edge into and out of the node. A version argument is allowed only if it names the node's value. The user then removes the edges from each node that belong to the other. This is how to undo a merge by hand. It does not bring back the merged node's id, which belongs to the stub. [AGENT CHOICE: split-without-conflict] That `split` works on such a node is the owner's decision, and only what it writes there is the agents' choice. [AGENT CHOICE: split-without-conflict]

Some edges stay on the original only and are not copied: `merged-into` edges in either direction, and index entries. A copied redirect would lead an old id to two nodes, and a copied index entry would make constructions with its key ambiguous. A user who wants the new node in the index adds an entry by hand.

`split` refuses a plain label with `split-plain-label`, with or without a conflict. The new node would not be a plain label, and nothing says which edges meant which text. The message says what to do instead: choose one text with `sd`, then move the edges that should have the other text with `rn`. `rn` alone changes nothing before the conflict is resolved, since both texts find the same label. `split` therefore can't undo a merge of twins, which changes nothing a user sees.

```
$ ge -e 'cd notes; split'
@1 keeps ^3fa2c1 (Devins-MacBook-Pro (this device), Oct 28 14:03)
@New1 has ^9b07e2 (iPhone, Oct 28 14:05)
```

**Concurrent edits.** An edge that another device adds to the node stays on that node only. An edge it removes stays on the new node, whose copy has its own tag. An edit of the node's data is in conflict with the version that `split` kept. Two devices that split the same conflict each make their own new nodes. The duplicates are accepted, nothing is lost, and the user can merge them.

## `sd` and `swd`

`sd` (`set-data`) sets the data of the current node. `swd` (`swap-data`) exchanges its data with another node's. To change another node, use `at`.

- **`sd ^3fa2c1`** sets the data to that version of the current node, and **`sd ^deleted`** removes the data.
- **`sd p`** sets the data to that of the one node that `p` reaches. It is refused if that node has no data, so that a mistyped path can't remove data. Removing data is always explicit, with `sd ^deleted`.
- **`swd p`** exchanges the data of the current node with that of the one node that `p` reaches. Either node may have none, and then the other one is left with a deletion.
- Each writes the hash, the size and any inline content, so neither needs a download. A blob that is on the device is read only for the warning about types below. The set-data replaces every version that the writer saw.
- Setting the value that a node already has writes nothing, unless its data is in conflict. Then every write resolves the conflict. `sd` can't know which versions the user saw in an earlier list, so on a conflict it prints each content that it replaces, with its device and time. A version that arrived in between then shows. Each has one line, such as `replaced ^7692c3 (this device, Dec 23 2026 19:00:00)`. [AGENT CHOICE: sd-output]

After `sd`, `swd` or `vi`, `ge` corrects the node's types if the content leaves no doubt, such as a PNG that became an MP3 (see Imports, types and migration: When a file changes). [AGENT CHOICE: types-and-extensions-together] `ge check-types` lists the types that no longer fit.

## `rmnf`

`rmnf` removes every edge of each target node, its node tags, and every edge it labels, and deletes its data (see Merge semantics). Each removal lists all the live tags it saw. For the edges that a node labels, the index entries it keys, and stubs, see Labels and system nodes: Deleting a label node, and Stubs. If any target is a system node, `rmnf` deletes nothing. With `--dry-run`, it lists what it would delete, including the edges a node labels. `rmnf` of a node whose data is in conflict goes ahead, and its deletion replaces every current version that it saw.
