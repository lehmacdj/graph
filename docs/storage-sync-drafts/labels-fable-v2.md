# Edges labelled by nodes: design, second draft (fable)

Status: revision of `docs/storage-sync-drafts/labels-fable.md` after the owner's feedback of 2026-10-27 and the answers of 2026-10-28 (decision log, "Labels as nodes"). Nothing here is built; examples are proposed output and were not run. Section 12 says what changed from the first draft and why.

## 0. Summary

**Every label is a node.** An edge is `(source, label node, sink)`; the operation format has one kind of edge, labelled by a NID, and knows nothing of what kind of node the label is. Two kinds of label node exist as graph data:

- a **plain label node** has a text as its data and hangs under the system node `plain-labels`. Its text never changes, and the text is how it is found: `mk a/author` finds the plain label node whose text is `author` or creates one. An edge labelled by it behaves exactly as a text label does today: renaming the edge moves it to another plain label node, and nothing else changes.
- a **semantic label node** hangs under the system node `labels`, has one or more **name nodes** (`L -<name>-> N`, `N`'s data the text) and is identified by its id. Renaming it (changing a name node's data) renames every edge that uses it. Several semantic labels may share a name; a description on the label node says what each means.
- **System labels** are label nodes with fixed ids, written `<member>`, `<name>`, `<description>`, `<favorites>`, `<worse>`; their display text comes from the program's table. They are system nodes, in a hierarchy that `ls` can read (section 3).

Label texts (plain texts and names) are node data, so the format gets a **compact inline form for small data** (set-data with the content in the operation instead of a blob hash, for content of at most T bytes, T = 4,096 recommended). Section 7 evaluates it: without it every distinct label text is a blob object in the bucket and a download on every device before anything can be listed, which needs a pinning layer in the engine; with it, listing reads label texts from the local `data` table in one probe per distinct label, which costs a few milliseconds for 3,000 children (measured).

Syntax follows the owner's lean: `author` finds the labels carrying that text of either kind; `author@N` names one of them when the text is ambiguous; `*@N` a label node by id alone; `<member>` a system label. Semantic labels are created with `label new author`, used by name once they exist, and adopted edge by edge with `rn`.

## 1. The requirements as they now read

| Req | Reads now |
|---|---|
| 1 | every label node is an ordinary node: plain ones too (R2); they can carry edges and data of their own |
| 2 | same text, same plain label node: true by construction within one writer (import, one device); concurrent creation gives duplicates merged by hand, and the join of a merged local graph translates them by text (section 2.4) |
| 3 | typing a text: it denotes the label nodes carrying it; in a construction none → a new plain label node, one → it, several → refused as ambiguous with `author@N` lines; plain duplicates count as one |
| 4 | concurrent same-text creation: random ids, merge by hand (R1); plain duplicates are invisible until merged (they match by text), semantic ones refuse constructions |
| 5 | multilingual: section 9 |
| 6 | inline data: a generic compact form for any small data (R5), evaluated in 7.1 |
| 7 | renaming a semantic label (its name node's data) renames every use; `rn` of an edge moves one edge, for either kind |
| 8 | the special labels are system labels with a program table: `<member>` (what `tag` and the lists write instead of `""`), `<name>`, `<description>`, `<favorites>`, `<worse>`; the date tree stays plain (its own batch later); tag names are plain label nodes |
| 9 | migration: section 8; `favorites`, `worse`, `description` move onto their system labels, `""` edges stay (R4) |
| 10 | every label text on every device: inline data travels in the operations with the structure |
| 11 | two tiers: plain by default, semantic explicit; a semantic label is used by its bare name once it exists and is the only label of that text (R6) |

## 2. The model

### 2.1 Edges and label nodes

A graph is a set of nodes and a set of edges `(source, label, sink)`, all three NIDs. Any node may be a label (`mk x/*@N/y` labels an edge with any existing node `N`). A node exists if it is the origin, has a live node tag, is an endpoint of a live edge, **is the label of a live edge**, or has data.

How a label is displayed, found and renamed depends on what the graph says about the node:

| kind | how it is recognized | display text | found by typing | its text changes |
|---|---|---|---|---|
| system label | its id is in the program's table | the table (localized in the app; canonical in `ge`) | `<canonical>` | never |
| plain label node | `plain-labels -<member>-> P` | its data | `text` | never: an edge is renamed by moving it to another plain label node |
| semantic label node | `labels -<member>-> L` | its names (`L -<name>-> N`, `N`'s data), code-point-first when several | `text` (any of its names), `text@L` | by setting a name node's data; every use follows |
| other node used as a label | none of the above | its name if it has one, else its id | `*@N` | n/a |

The display text is always computed from local data (inline), never from a blob that may be elsewhere (7.1).

### 2.2 Plain label nodes

**Creation.** When a command needs an edge with the typed text `t` (NFC, no U+0000, at most T bytes) and no label node carries `t`, it creates, in its own operation: add-node `P` (random id), add-edge `(plain-labels, <member>, P)`, set-data `P` inline `t`; then the edge `(s, P, o)`. Four actions the first time a text is used, one after that. `t` longer than T is refused (`label-too-long`), so that every plain label's text is inline and present everywhere.

**Finding by text.** The nodes carrying `t`: those with data `t` (the `data_inline` index) that have the membership edge from `plain-labels` (one probe each through `edge_ols`), plus the semantic labels named `t` (2.3), plus a system label whose canonical name is `t` only when written `<t>`. Measured: 2–5 µs.

**Comparison.** Two plain label nodes with the same text are **the same label for every purpose but storage**: a query step `author` matches edges labelled by either; a construction uses the one with the smaller id (code point order, the same on every device); `ls` shows both as `author`. They arise only from concurrent creation on two devices (or from importing the same node files twice and joining, 2.4) and are merged by hand with `mg author@P1 author@P2` or by `labels dedup` (4.6), which moves the uses of the later id onto the earlier and leaves nothing to see. This is what keeps plain labels behaving as today under concurrency: today two devices writing `author` write one label; now they may write two nodes, but nothing a user types or sees distinguishes them.

**Immutability.** Writers refuse to set the data of a node under `plain-labels` (`plain-label-immutable`): renaming a plain label node would rename every edge using it, which is the semantic behaviour. (A set-data arriving from a bad writer is applied as any data; schema validation is eventual.)

**`plain-labels` grows with the number of distinct texts ever used**: in the owner's graph that is dominated by the date tree (one time-of-day text per created node), `file-hashes` and `import-urls`. It is an index node like `file-hashes` today and joins `excludedLargeSystemNodes`; `ls @plain-labels` is possible but large.

### 2.3 Semantic label nodes

**Creation**: `label new author` (4.6) writes add-node `L`, add-edge `(labels, <member>, L)`, add-node `N`, add-edge `(L, <name>, N)`, set-data `N` inline `author`, and prints `author@L`. It is refused when a *semantic* label of that name exists (open question 3 allows deliberate homonyms); a plain label of that text may exist, and from then on the text is ambiguous until the plain uses are moved (2.6).

**Identity**: the node. Names are how people find and read it; the id is what edges carry and what programs that know the label store in their tables. Two semantic labels may carry one name with different meanings; their label nodes carry descriptions (`at author@L desc …`) that say which is which, and `ls author@L` shows them.

**Finding by name**: the name nodes with data `t` (`data_inline`), their labels through `edge_ols` (`o = N, l = <name>`), kept when under `labels`.

**Renaming**: `label rename author@L writer` sets `N`'s data (a set-data, inline). Concurrent renames conflict on `N` as any data does (batch 2) and the label is shown with the conflict until it is resolved on `N`; typing either version finds it.

**Names are a general mechanism**: any node may get a name node (`<name>` edge); only nodes under `labels` are semantic labels, so naming a note does not make it a label, and a later "node titles" feature needs nothing new.

### 2.4 Concurrency

- **Two devices type a new text at once** (plain): two plain label nodes; invisible in use (2.2); merged by hand or by `labels dedup`. **The join of a local graph** (`ge sync join --merge`, setup answer 3) translates before re-adding: an edge `(s, P_local, o)` whose label is a plain label node is re-added as `(s, P_remote, o)` when the remote has a plain label node with the same text, and `P_local` is re-added only if the remote has none. So importing the same node files on two Macs and joining gives one plain label node per text and no doubled listing lines. The alternative is deterministic ids (open question 1).
- **Two devices run `label new author`**: two semantic labels named `author`; queries match both, constructions refuse with both `author@N` forms, `mg author@L1 author@L2` merges (it moves the uses, 2.5).
- **Rename against concurrent use**: the use shows the new name when the rename arrives.
- **Concurrent renames**: a data conflict on the name node (batch 2).
- **Delete against concurrent use**: the use survives (add-wins), the label node exists by it, nameless if its name edge went: shown `*@N`.

### 2.5 Merging and deleting label nodes

**`mg`** moves the label role with the other two: every `(s, other, o)` becomes `(s, survivor, o)` (removed and added only where it differs), besides incident edges, names and data as today. Merging heavily used labels is a large change (atomic groups). A system label survives any merge; a plain label node merged into a semantic one makes its uses semantic (that is a bulk promotion, open question 6).

**`rmnf`** of a node that labels live edges is **refused** (`label-in-use`), saying how many edges use it and offering `rmnf --and-uses` (which removes them). A plain label node is shared by the whole graph, so cascading by default would be a far larger blast radius than deleting a node with children; refusal is the safe default (open question 4). A nameless or unused label node deletes as any node.

### 2.6 Adopting semantic labels

With `rn`, as the owner asked: `rn x/author author@L` moves one edge from the plain label to the semantic one; `at %targets(…) rn author author@L` does it at several nodes. While both the plain node and the semantic one carry `author`, the bare text is ambiguous in constructions and `ls` shows `author@P` and `author@L` where both occur in one listing (4.4); once no edge uses the plain node, `rmnf author@P` removes it and `author` means the semantic label alone, so `mk y/author` then creates a semantic edge, which is R6's "matched by their name in ordinary use". A bulk form (`label promote`, one command for every use in the graph) is optional (open question 6).

## 3. System nodes and the hierarchy

System nodes are ordinary nodes with ids the programs know (a table in each implementation; the format is agnostic). The proposed hierarchy, **where every system node hangs from its parent by an edge labelled by the system node itself**, so that `ls` reads it without name nodes and the edges are idempotent on every device (fixed ids on both ends and on the label):

```
system-nodes (0daCJjMrQel8)
  -<origin>->          origin        000000000000
  -<tags>->            tags          pbYxBO6fzBQV
  -<labels>->          labels        vdCeRyZxE38Z   the semantic labels; the system labels hang here too
      -<member>->        member      aHyU8WXtyr9j   "is in": tag → tagged node, list node → child, index → entry
      -<name>->          name        SpRJpsZC8tob   node → its name node
      -<description>->   description 5BBKvhsw7C8X   node → its description node (what desc writes)
      -<favorites>->     favorites   ruwxDXnbxLpR   node → its favorites list node
      -<worse>->         worse       hiOaSYYeZlO1   node → its worse list node
      -<member>->        L …                        the user's semantic labels (2.3)
  -<plain-labels>->    plain-labels  OSqdVWB9ZnVE   -<member>-> every plain label node
  -<import-dates>->    import-dates  S00KkOYoVpFu
  -<file-hashes>->     file-hashes   AhQufiPzgyRf
  -<import-urls>->     import-urls   a0fVkm0kR7KE
  -<mime-types>->      mime-types    927u9Xyky2pC
  -<file-extensions>-> file-extensions zsBuPkn5mh8F
  -<historical-special-nodes>-> historical-special-nodes 3JJvxFUHGAA1
      -<sequence-ids>->  sequence-ids VEfLhuTgZ88Z
```

Seven new fixed ids (generated at random for this draft; the implementers may replace them). Every system node is a potential label; the five under `labels` are the ones programs write on edges, and the table gives each system node a canonical name (what `ge` shows and reads inside `<…>`) and, in the app, a localized string. `ls @system-nodes` reads `origin @000000000000`, `tags @pbYxBO6fzBQV`, `labels @vdCeRyZxE38Z`, …; `ls @labels` reads `member @aHyU8WXtyr9j`, `name @SpRJpsZC8tob`, …, then `member @L` for each user label (shown with its name, 4.4). Today's flat list becomes this tree by replacing the plain-text system edges with self-labelled ones at migration (8); the two implementations' hand-copied edge lists (`Graph.SystemNodes.Init.systemEdges`, `SQLiteGraphRepository.systemEdges`) should become one shared table.

Why the node is its own label on the hierarchy edge: the alternative, `system-nodes -<member>-> tags` with the table naming the sink, makes `ls @system-nodes` a list of `member @…` lines that only a table-aware renderer can read; a name node per system node would be program-written data with random ids, created on every device that opens the graph first, which is the duplicate problem again. Self-labelling needs no extra ids and no data (open question 8 keeps the alternative).

`<member>` is one system label for every "contains" relation: tag node → tagged node (what `tag` writes instead of `""`), list node → child (what the app's favorites and worse write), `plain-labels` → plain label node, `labels` → semantic label node. Readers of tags and lists keep counting any label (the decided behaviour), so the unmigrated `""` edges and new `<member>` edges read alike.

## 4. The CLI

### 4.1 Syntax

| form | meaning |
|---|---|
| `author`, `"a b"`, `""` | the label nodes carrying this text: the plain label node with that data (duplicates as one) and every semantic label named so |
| `author@N` | the label node `N`, which must carry the text `author` (its data if plain, one of its names if semantic); `LabelNameMismatch` otherwise, naming what `N` carries |
| `*@N` | the label node `N`, whatever it carries (also a nameless one, or any node) |
| `<member>`, `<name>`, `<favorites>`, … | a system label by its canonical name; `<…>` is free in today's grammar |
| `*`, `regex:"…"` | any label; a regex is tried against the display text (a plain text, each name of a semantic label, a system label's canonical name); a nameless label matches no regex |
| `#t` | `@tags/t`, unchanged; the members of a tag are `#t/<member>` (new tags) and `#t/""` (tags written before migration), `#t/*` for both |
| `@tags`, `@labels`, `@plain-labels`, `@system-nodes`, … | a system node by its canonical name (`@` followed by anything but twelve base62 characters is a parse error today, so nothing changes meaning); optional sugar, open question 9 |

`author@N` and `*@N` are steps like any label (`x/author@N/y`, `~author@N`, inside `(…)`, `&`, unions); `@N` after a `/` keeps meaning a node test. Completion offers texts as today, adds `@N` only where the text is ambiguous, and offers `<` names after `<`.

### 4.2 Resolution

A text step is resolved before the path is checked and run (it reads the graph, like `%targets`), to the set of label nodes carrying the text:

- in a **query** (`ls`, `cd`, `rm`, `rmnf`, `mv`, `cp`, `at`, `mg`, `%targets`, `rn`'s source, `tag`'s target): the step matches an edge labelled by any of them, as if written as a `|` union of `*@N` steps; none → it matches nothing;
- in a **construction** (`mk`, `tag`'s first path, the last step of an `rn`/`cl` destination, `text`'s label, `dd`'s new labels): exactly one → it; none → a new plain label node is created in the command's operation and used; several → the command is refused before it changes anything (`AmbiguousLabel`), listing each with `author@N`, what it is (plain, semantic with its description's first line, system) and how many edges use it, with `use:` lines.

Plain duplicates count as one node (the smallest id). `author@N` and `*@N` resolve to `N` and require it to exist (`MissingNodes` otherwise, as for `@N`). `<x>` resolves through the table; an unknown canonical name is a parse error. A literal that is not NFC is normalized before lookup (decision 1.2).

### 4.3 Commands

- **`mk`**: a step resolved to one label node behaves as a literal step does today, label identity being the node (rules 1–8 of commands.md 4.1 unchanged). A created plain label node counts in `created N new nodes` and its membership edge in the edges (4.5 has the example).
- **`tag #t p`**: constructs `@tags/t` (plain `t`) and links with `<member>` instead of `""`.
- **`rn`, `cl`**: the source selects one edge; the destination's last step resolves as a construction. `rn x/author z` moves one edge to plain `z` (created if new), as today; `rn x/author author@L` to the semantic label; `rn x/author@L z` back to plain.
- **`mv`, `cp`, `rm`**: keep the edge's label node.
- **`rmnf`**: 2.5.
- **`mg`**: 2.5; `mg author@P1 author@P2`, `mg author@L1 author@L2`.
- **`dd l`**: renames duplicate `l` edges to plain `l1`, `l2`, …; `dd author@L` likewise (the renamed edges become plain).
- **`text l s`**: plain `l` (or `l@N`); **`desc s`** writes `cur -<description>-> new(data s)`.
- **`name p text`**: not a separate command; `label rename` covers labels, and naming other nodes is later work.
- **`label` commands** (4.6).
- **`resolve`** shows label nodes (`e0 author@N`) in its routes.

### 4.4 Output

`ls`, the `+`/`-` lines, `--dry-run` and errors write a label as a path writes it, so it can be typed back:

- a plain label: its text (`author`, `"a b"`), as today;
- a semantic label: its code-point-first name (`author`);
- a system label: `<member>`;
- a nameless label node: `*@N`;
- **when two labels in the same listing (or the same change) have the same display text and are not the same plain text**, each is written `author@N`. So a listing with only plain `author` edges looks exactly as today, and one that mixes the plain and a semantic `author` shows `author@P` and `author@L`. (Listing-local, so it costs nothing beyond the listing; a path copied from one listing can still be ambiguous elsewhere, where the construction's error lists the choices. Open question 7 has the graph-global alternative.)
- a semantic label whose name is in conflict: shown with the conflict marker that the conflict-syntax batch will define, using its code-point-first version meanwhile.

`ls` sorts by display text, then by label id, then by node. `ls @labels` shows the user's semantic labels as `member @L` lines; `label list` shows them by name.

### 4.5 Examples

Proposed output. `P`, `L`, `N` stand for created nodes' ids, written in full in real output.

```ge
graph: 0
$ mk x/author
created 4 new nodes and 4 new edges
+ 0 -x-> O8OhMSVtjevt
+ O8OhMSVtjevt -author-> DQ1KCJgauHiV
+ plain-labels -<member>-> Pqf7kGOdKJIr
+ plain-labels -<member>-> sYumkceKpoAh
$ mk x/author ; mk b/author ; ls */author
b/author @w4P7BSd8jU2v
x/author @DQ1KCJgauHiV
```

The first command creates the plain label nodes for `x` and `author` (two of the four nodes, `Pqf7kGOdKJIr` and `sYumkceKpoAh`) and their membership edges (two of the four edges), besides the two nodes the path reaches; the data of the label nodes is set in the same operation and is not an edge, so no line shows it. The second command's `mk b/author` creates a plain label node for `b` and reuses the one for `author`.

```ge
graph: 0 -x-> 1, 1 -author@5-> 2    (5 is the plain label node whose text is author)
$ label new author
created the semantic label author@O8OhMSVtjevt
+ labels -<member>-> O8OhMSVtjevt
+ O8OhMSVtjevt -<name>-> Pqf7kGOdKJIr
$ label new author ; mk x/author/w
The label author is carried by 2 nodes, so mk cannot choose; nothing was changed.
    Write the one to use, or move the uses of one to the other with rn and
    remove it.
  1. author@000000000005: plain, used by 1 edge
    use: mk x/author@000000000005/w
  2. author@O8OhMSVtjevt: semantic (no description), used by 0 edges
    use: mk x/author@O8OhMSVtjevt/w
```

To adopt the new label, the user types the id the first command printed: `rn x/author author@O8OhMSVtjevt` moves the one edge; `ls x/*` then shows `author @2` again, now semantic; `rmnf author@000000000005` removes the unused plain node; and from then on `mk x/author/w` creates a semantic edge.

```ge
graph: 0 -x-> 1, 1 -author@5-> 2, 1 -author@6-> 3    (5 plain, 6 semantic, both carrying "author")
$ ls x/*
x/author@000000000005 @2
x/author@000000000006 @3
$ rm x/author
- 1 -author@000000000005-> 2
- 1 -author@000000000006-> 3
$ rn x/author z
rn needs its first path to select one edge, but it selects 2, one for each way
    the path matched; nothing was changed. Write @N after a step for the node
    it should go to, or author@N for the label it should take, so that the path
    matches one way. (SeveralSourceEdges)
$ tag #todo x/author@6 ; ls #todo/<member>
todo/<member> @3
+ O8OhMSVtjevt -<member>-> 3
+ tags -todo-> O8OhMSVtjevt
+ plain-labels -<member>-> Pqf7kGOdKJIr
$ rmnf author@5
rmnf cannot delete author@000000000005: 1 edge uses it as its label; nothing
    was changed. Move or remove those edges first, or rmnf --and-uses to delete
    them with it. (label-in-use)
```

### 4.6 The `label` command

| command | does |
|---|---|
| `label new <text>` | creates a semantic label named `text` (2.3) and prints `text@L`; refused when a semantic label has the name (open question 3) |
| `label rename <text@L or *@L> <new>` | sets the name node's data; refused for a system label and for a plain label node (`plain-label-immutable`); when the label has several names, `--name <old>` says which |
| `label list [regex]` | semantic labels: `text@L`, description's first line, uses; `--plain` lists plain label nodes instead |
| `label uses <label step>` | the edges using the label (through the `(l, o, s)` index) |
| `labels dedup` | merges plain label nodes that carry one text (the smaller id survives), moving uses; what the join does automatically (2.4) |
| `label promote <text>` (optional, open question 6) | moves every use of the plain label onto the semantic label of that name |

### 4.7 Node-file graphs

Node files store labels as text. Recommendation (open question 10): the node-file backend keeps text labels, and in it a text label *is* a plain label; semantic labels, system labels and `*@N` are refused there (`needs-sqlite-graph`), and `tag` keeps writing `""`. The owner expects the node-file format to need an overhaul anyway (R1); until then it holds the old model and imports into the new.

## 5. The app

- **Model.** `GraphEdge.label` becomes a NID; `Node.outgoing`/`incoming` are keyed by label NID; `NodeTransition` carries the label node and a display text. `EdgeLabel`'s exact text comparison moves to the display cache.
- **Display text** comes from a label cache (section 7): a map label NID → display text and kind, filled from the local database (plain: the node's inline data; semantic: its names; system: the table, localized), with `*@N` shortened for nameless ones. Grouping is by display text, then label id (two labels with one text are two groups, next to each other, with the id shown); the four sort orders use the display text and keep a total order through the id.
- **Tags**: `computeNodeWithTags` maps a tag node to the text of the plain label on `tags -P-> T` through the cache; same-text tag nodes stay one tag. Membership is read under any label (decided), so `""` and `<member>` members both count; `addTag` writes `T -<member>-> x`.
- **Favorites, worse**: `ChildList.label` becomes the system label id; `set(_:of:in:)` finds list nodes by `parent -<favorites>-> list` (a lookup by id, no text compare) and writes `list -<member>-> child`; reading counts any label from a list node, as decided.
- **Timestamps**: the date tree stays plain; `computeNodeWithTimestamp` parses the display texts of the incoming edges' labels from the cache instead of the edge text. The time-of-day label is distinct per child, so listing a day's children costs one cache fill per child (7.2).
- **Descriptions**: `<description>` edges can be shown as the node's description without matching the text `description`.
- **Renames of semantic labels** change a name node's data; the repository knows which label each name node names (the cache keeps name node → label) and republishes the watched nodes that show that label. An external change refreshes everything, as today.
- **Creating edges, label picker, label screen**: not built today; when built, typed text follows 4.2 (plain unless the text names exactly one semantic label), and a label's screen is the node's screen (names, description, uses).
- **System node tables** (`SystemNodes.swift`, `SQLiteGraphRepository.systemEdges`) gain the seven ids and the self-labelled edges; see 11.3.

## 6. Operation format and local schema

### 6.1 Operations

| Kind | Action | Fields |
|---|---|---|
| 1 | add edge | 1: source (text NID), 2: **label node (text NID)**, 3: sink (text NID) |
| 2 | remove edge | 1, 2, 3 as kind 1, 4: removed tags |
| 3, 4 | add node, remove node | unchanged |
| 5 | set data | 1: node; then exactly one of: 2 `null` (no data); 2 blob hash (bytes(32)) with 3 size; **4 inline content (bytes, at most T)**; plus batch 2's "replaces" list |

Key 2 of kinds 1 and 2 is a NID like every node field ("every node field in an operation must be a NID" now covers it; the "Text is compared exactly" paragraph moves to data texts and names). Set-data with key 4: the content is the value; readers compute its BLAKE3 hash and size locally so that equality of values, `data_hash` and "never set data to the value it has" stay as they are. **One form per content**: content of at most T bytes is always inline, longer content always a blob; an operation that breaks this, or has key 4 with key 2, is invalid. Nothing in the format says which nodes are system nodes, plain labels or semantic labels (R6).

Readers that do not know a feature: both changes are version 1 (the format is not frozen); a later new kind of label would be a new key or kind handled by the spec's unknown-key rule.

Writers: label texts (plain data, names) are UTF-8, NFC, without U+0000 and at most T bytes; readers do not refuse other data (schema validation is eventual) and display it with replacement characters, never matching typed text.

### 6.2 Local schema (version 2)

```sql
CREATE TABLE edge (                 -- unchanged shape; l is now a label node's NID
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  s TEXT NOT NULL, l TEXT NOT NULL, o TEXT NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX edge_slo ON edge (s, l, o);   -- a node's outgoing edges; (plain-labels, <member>, P)
CREATE INDEX edge_los ON edge (l, o, s);   -- the uses of a label node; edges with a label to a sink
CREATE INDEX edge_ols ON edge (o, l, s);   -- a node's incoming edges; name node -> label; membership of P

CREATE TABLE data (
  n TEXT PRIMARY KEY, hash BLOB, size INTEGER,
  inline BLOB,                      -- the content when it is at most T bytes, else NULL
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
  device BLOB NOT NULL, idx INTEGER NOT NULL) STRICT, WITHOUT ROWID;
CREATE INDEX data_hash ON data (hash);
CREATE INDEX data_inline ON data (inline);   -- texts -> nodes: plain labels, names
```

(`data` also takes whatever batch 2's multi-value register adds; inline is a property of each version.) Node existence adds `OR EXISTS (SELECT 1 FROM edge WHERE l = ?1)`; `allNodes` and `nodesWithPrefix` add `UNION SELECT l FROM edge`. `blob_want` never holds an inline value. Reading data returns `inline` when present, else the blob. Seed operations re-emit inline values inline. Taking a new identity is unchanged (tags, not labels).

A version-1 database migrates in place (section 8); the schema shape barely changes, the meaning of `edge.l` does.

### 6.3 Shared vectors and fixtures

Vectors: edge actions whose key 2 is a NID (and invalid when it is not); set-data inline, inline above T (invalid), a blob of at most T bytes (invalid), key 4 with key 2 (invalid); a segment with them; the `nfc-nfd-labels` vector becomes two name nodes whose texts are canonically equivalent but different. Fixtures: a graph with plain label nodes, a semantic label with a name, a system-labelled edge, and an unmigrated `""` plain label beside a `<member>` edge; `sync-e2e.sh` adds concurrent creation of one plain text on two devices and `labels dedup`, and `label new` on two devices followed by `mg`.

## 7. Caching, indexing and costs

### 7.1 Is inline data needed?

Without it, every label text is a blob: one encrypted, padded object per distinct text in the bucket (the owner's graph has at least one per created node through the date tree, plus one per imported file and URL), a HEAD and an upload each; and blobs are partially replicated, so a device cannot list anything until it has downloaded the texts of every label it shows: the engine would need a rule to want every blob reachable through `plain-labels` and `<name>` edges ahead of use, which is the pinning layer the owner wants to avoid, and each text read would be a file instead of a column. With inline data the text arrives in the operation with the edge, lives in the `data` row, and is one indexed probe away. The cost is one field in set-data, one column and one index, the "one form per content" rule, and the T limit on label texts. The owner's R5 bar ("avoiding a large caching layer is reason enough") is met: **inline data is needed.** T = 4,096 bytes is recommended (open question 5): labels, names, URLs and short notes fit; a 4 MiB operation holds a thousand of the largest.

### 7.2 Reading

The edge rows of a listing are read as today. The display text of each distinct label is one probe into `data` by primary key (plain) or two (semantic: `edge_slo` for the name node, `data`); kind is one probe into `edge_ols` (membership) or none when the cache already knows the node. Measured on this Mac (Python `sqlite3`, 20 runs, warm; first draft's benchmark, same shapes):

| shape | edge rows of `ls` | texts of the distinct labels |
|---|---|---|
| 3,000 children, 10 distinct labels | 0.75 ms | 10 probes: 0.1 ms |
| 3,000 children, 3,000 distinct labels (a day of the date tree) | 0.74 ms | 3,000 probes: about 5 ms (1.5 ms as one join) |
| 100,000 children, 50 distinct labels | 29 ms | 50 probes: 4 ms |

A text → label lookup (`data_inline` range plus a membership probe) is about 5 µs. For context, `ge -e 'cd n; ls'` on a 3,000-child local SQLite graph took 1.05 s here, 0.33 ms per child, spent in the per-child timestamp and tag augmentation (four reverse hops through the date tree per child), not in edge rows; with label nodes those hops also read label texts, one cached text per hop, so the augmentation gains at most the same few milliseconds per thousand children. Nothing here makes listing, path resolution or completion slower in a way that matters.

### 7.3 Caches

- `ge`: a per-run map label NID → (kind, display text), filled on first use within a command's transaction, dropped when `PRAGMA data_version` moves between commands (another process wrote). Within one command it is consistent with the transaction. No derived table in the database.
- The app: one map per repository, label NID → (kind, text), plus name node → label; an entry is dropped when a change touches the label node or its name node (`GraphChange.nodes` lists touched nodes; the store adds the label node of every edge it writes), the whole map on an external change. System labels come from the table and are never looked up.
- A derived `label_text (l, text)` table could be added later as materialized state without a format change; at the measured costs it is not needed.

### 7.4 Storage

- Per distinct plain text: a node tag row, a membership edge row with three index entries, a data row with two index entries: about 250 bytes locally, about 120 bytes of operation. Per edge the label is 12 bytes instead of the text (shorter for URLs and hashes, longer for one-word labels). The date tree adds one plain label node per created node (its time-of-day text), which is the main growth and the reason the owner wants its own batch.
- Plain label nodes **are** interning: one node per distinct text, every use a 12-byte id. The owner's musing is answered by the design itself; content-addressed blobs play no part (texts of at most T bytes are never blobs).
- `data_inline` indexes every inline value, not only labels; a few hundred bytes per note of a few hundred bytes. A partial index on membership is not possible across tables, and the full index is what the text lookup needs.

## 8. Migration

- **Node files → SQLite** (`--import-node-files`, one writer): one plain label node per distinct text (NFC), random ids, with membership edges and inline data; edges rewritten to them. Texts `favorites`, `worse` and `description` are not made plain labels: their edges go onto `<favorites>`, `<worse>`, `<description>` (R4). `""` edges become uses of the plain label node with the empty text (not migrated to `<member>`, R4). The system edges become the self-labelled hierarchy of section 3; the old plain-text system edges are not created. A label text longer than T is kept as a blob-backed plain label node (shown `*@N` with a note until its blob is read; expected not to occur).
- **SQLite schema 1 → 2**, in place under `maintenance = 'migrating'`, by whichever binary opens first: add `data.inline` and `data_inline`; create plain label nodes for the distinct texts of `edge.l` and rewrite `l`; move the three special texts and the system edges as above; fill `inline` for existing data of at most T bytes whose blob is present (a blob not downloaded stays a blob row until it arrives). Local graphs keep their tags. **Synced graphs**: operations already in a bucket carry text labels, which the new readers do not understand; since every operation so far is test data, the recommendation is the one made for encryption: migrate each database as a local graph, discard the development buckets, switch one device to synced again and let the others join. A synced graph that must keep its history would need a re-seed under a new graph id.
- **Nothing is promoted** at migration; semantic labels start empty (R1: same-text merging is a plain-label matter now, and holds within one import).
- **Joins** translate plain label nodes by text (2.4) from the first version, since `join --merge` of two imports of one node-file graph is the realistic way to get duplicates.

## 9. Multilingual names: a sketch

A semantic label has one name node per language: `L -<name>-> N_en`, `L -<name>-> N_de`, each saying its language with `N -<language>-> lang`, where `<language>` is one more system label and `lang` a node under a system node `languages` (fixed ids per BCP 47 tag, or plain label texts). A name node without a language is neutral. Display picks the first name in the user's languages, then a neutral name, then code-point order (the version 1 rule, so version 1 readers show something sensible); typing finds a label by any of its names; `label rename --lang de` renames one name; adding a translation adds a name node. Plain labels have no translations (they are text). Nothing in the format changes; version 1 already allows several name nodes per label and shows a deterministic one, and the owner's R3 (names are not plain label nodes) is what makes this possible: a name node can carry its language, a plain label node cannot without coupling languages to texts shared with other uses.

## 10. Open questions

1. **Ids of plain label nodes**: random with by-hand/`labels dedup` merging and join-time translation (the owner's lean; the design) or **derived from the NFC text** (BLAKE3 of the text, 12 base62 characters). Derived ids make concurrent creation, two imports of one graph and joins converge by construction, with no dedup and no translation rule, and need no `data_inline` lookup for plain labels (the id is computed); the objection that killed derived ids for semantic labels (renaming leaves the id behind) does not apply, since plain texts never change. Against: the random-id rule and the owner's dislike; a bad writer could create a node of that id with another text (shown as a damaged plain label).
2. **Bare text in constructions when exactly one semantic label carries it and no plain node does**: use the semantic label (the design; R6's ordinary use) or always create a plain label unless `text@L` is written (each spelling one tier; the price is typing the id for every semantic edge).
3. **Deliberate homonyms**: `label new author` refused when a semantic `author` exists (recommended: homonyms then arise only concurrently, and are repaired by merging) or allowed (the owner's "several semantic labels may share a name"), in which case `author` is ambiguous forever in constructions and `author@L` is the ordinary spelling for those labels.
4. **Deleting a label node in use**: refuse with `--and-uses` (recommended), cascade silently (consistent with `rmnf`'s children but graph-wide for a plain label), or leave the uses nameless.
5. **T**: 4,096 bytes (recommended), 256 (opus; names only would fit, URLs may not), or larger; and whether writers must refuse label texts above T (recommended) or may create blob-backed labels.
6. **Bulk adoption**: `rn` only (the owner's words; `at` reaches several nodes) or also `label promote text` (one command for every use in the graph; also what `mg plain@P semantic@L` would do).
7. **Disambiguation in output**: listing-local `author@N` (recommended) or graph-global (every ambiguous text everywhere shows ids; stable spellings, one lookup per distinct label per listing).
8. **Hierarchy edges**: self-labelled (recommended) or `<member>`-labelled with table-named sinks.
9. **`@<system-node-name>` sugar**: adopt (recommended) or require ids.
10. **Node-file graphs**: text labels are plain labels, semantic and system forms refused (recommended), or an overhaul of the node-file format now.
11. **Tags**: `#t/<member>` for new members while old ones stay under `""`: accept (the owner's R4) or migrate `""` edges from tag nodes only (sinks of `@tags/*`), which are unambiguous.
12. **`<member>` for every "contains" relation** (one label; `ls` of an index node reads `member @…`) or distinct labels per relation (`<tagged>`, `<child>`, `<plain-label>`, `<semantic-label>`; more ids, more readable listings).
13. **Equal concurrent data versions**: two devices setting one node's data to the same content (two plain label nodes are avoided by ids, but two name nodes or notes may do it) should not show as a conflict under batch 2; the register should collapse versions with equal hash. Not label-specific, surfaced because inline label texts make it likelier.

## 11. Problems found in the existing spec and code

1. **The spec lags the decision log**: labels "never normalized" (decision 1.2 says NFC), data "last-writer-wins" (batch 2 says multi-value), "no client-side encryption yet" (decided for version 1). This design relies on all three.
2. **Node existence, deletion, merging, listing** in both implementations know two incidences (`nodeExists`, `allNodes`, `nodesWithPrefix`, `deleteNode`, `mergeNode`, GraphKit's `Materialization`); the label role is a third, and the editing effect needs a read for "edges labelled by N".
3. **System node tables disagree and are duplicated**: `Nodal/Model/SystemNodes.swift` lacks `mime-types` and `file-extensions` and spells `system-node`; `SQLiteGraphRepository.systemEdges` copies `Graph.SystemNodes.Init.systemEdges` by hand. Seven ids and the hierarchy edges must land in all of them; a shared vector would stop the drift.
4. **`transitionsVia` picks the first edge with a text** (date tree, imports) and `tag` the first tag node; with plain duplicates counting as one these stay correct, but the rule "smallest id" must be the same in both implementations.
5. **Text-matching readers**: `Models.Augmentation.Timestamps` (regex steps over the date tree), `Models.Augmentation.Tags`, the app's `computeNodeWithTimestamp`/`computeNodeWithTags`, `excludedLargeSystemNodes`: all read edge texts and must read display texts through the cache; `plain-labels` joins the excluded large nodes.
6. **`stepEdges`** finds a literal by range in a `Set (Connect Text)`; with NID labels a literal resolves to a set of nodes first (4.2), and display order is computed from texts afterwards.
7. **App dictionaries keyed by `EdgeLabel` text** (`Node.outgoing`, `ChildList.label`, `TagsAugmentation`), `GraphRepository.insertEdge(via: String)`, GraphKit's `GraphEdge.label: String` and `isValidLabel`.
8. **The join procedure** (spec, "Re-seeding a lost remote", step 3) re-adds "every edge the device had that the new state lacks" by exact triple; it needs the plain-label translation of 2.4, or two imports of one graph join into doubled listings.
9. **`label-with-nul` and the U+0000 rule** move from the edge label to the data of label nodes (writer rule) and to the operation's label field, which is now a NID check.
10. **Decision 3.1** needs a clause: concurrent `rn` of plain edges still leaves two edges; concurrent renames of a semantic label are a data conflict on its name node.
11. **The 64 MiB example** in sqlite-graphs.md ("labels that are megabytes long") no longer applies; texts are bounded by T.
12. **`#t/""` in documentation and tests** means old members only once `tag` writes `<member>`; path-language.md 2.6 and commands.md 4.6 change.
13. **`ls` time** is per-child augmentation (0.33 ms per child measured), which this design touches only through cached text reads; the lever remains decision 4.4.

## 12. What changed from the first draft, and why

- **Plain labels are nodes now**, not texts in the edge (the owner: both kinds represented through edges, a `plain-labels` node pointing to nodes whose data is the text). The format therefore has one edge kind with a NID label instead of text-or-node and the two extra action kinds; the `lk` column is gone; node existence and the three incidences apply to every edge.
- **Names are name nodes with inline data**, not plain naming edges from `@labels` (the owner's R3: names must not be plain label nodes, for multilingual names and to avoid coupling). The first draft's reasoning for naming edges (nothing new in the format, one probe) is recorded in the decision log; it loses to R3 because a naming edge's text would be a plain label node shared with every other use of that text, so a translation or a description attached to the name would attach to the plain label instead.
- **Inline data returns** as a generic compact form for small data (R5), because every label text is now data and must be on every device (7.1).
- **System labels exist again** (`<member>`, `<name>`, `<description>`, `<favorites>`, `<worse>`), written in angle brackets so they never collide with user texts, with a program table; the first draft had none because plain text needed no ids. `tag` writes `<member>`; `desc` writes `<description>`; old `""` edges are left (R4).
- **Semantic labels are used by bare name** once unambiguous (R6) instead of a `[author]` marker; `author@N` disambiguates (the owner's suggestion), `*@N` names a label by id; `[…]` is gone.
- **A system node hierarchy** with self-labelled edges replaces the flat list (item 5); `labels` and `plain-labels` are new system nodes; the first draft's `labels` node held naming edges, now it holds memberships.
- **Adoption with `rn`** replaces `promote` as the primitive (item 8); `promote` stays optional.
- **Deleting a used label node is refused** by default (the first draft cascaded): a plain label node is shared by the whole graph, so the blast radius argument now outweighs consistency with incident edges.
- **A semantic label's identity is its node, and homonyms are expected** (item 3): the first draft treated a shared name as a duplicate to merge; now the ambiguity rules serve both duplicates and deliberate homonyms, and `label new` prints the id.
- **Join-time translation of plain label nodes by text** is new, because random ids plus `join --merge` of two imports would otherwise double listings.
- Kept: merge rules, add-wins, random ids, the measurements and their conclusion (no derived name table), node files refuse the new forms, the date tree stays as it is.
