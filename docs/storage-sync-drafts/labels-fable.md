# Edges labelled by nodes: design (fable)

Status: a design to be merged into `docs/storage-sync.md`, `docs/storage-sync-decisions.md`, `cli/docs/path-language.md` and `cli/docs/commands.md`. Nothing here is built. Examples are proposed output, written in the conventions of the CLI's documents, and were not run.

## 0. Summary

An edge's label is one of two things: a **plain label**, which is text and behaves exactly as every label does today, or a **semantic label**, which is a node. Plain labels are the default: every command that writes a label from text writes a plain one, so tags, favorites, worse, the empty label, the date tree, `description`, the import trees and every existing graph are unchanged. A semantic label is created on purpose, with the path syntax `[author]`, and is shared by every edge that uses it: renaming it renames them all, and it can be described, linked and navigated to like any node.

A semantic label node is **named the way a tag node is named**: it hangs under a new system node `labels` by a plain edge whose text is its name, `@labels -author-> L`. That reuses everything the graph already has (plain edges, `mk`, `rn`, `mg`, `rmnf`, the indexes, the system-node mechanism) and adds to the format only one thing: an edge may carry a node instead of a text as its label (two new action kinds). No name nodes, no node data, no inline-data form, no label-text cache and no table of system labels are needed; the owner's sketch with name nodes holding the text is kept as the alternative (open question 1) with its costs.

Measured on this machine: `ls` of a node with 3,000 children takes 1.05 s today; reading its 3,000 edge rows takes 0.75 ms of that, and the names of the semantic labels among them would add 0.1 ms (10 distinct labels) to 5 ms (3,000 distinct labels). The second is spent on the per-child timestamp and tag lookups, which this design does not touch.

## 1. The requirements as they now read

The owner's three messages are reconciled here; where they conflict, the later wins. "Req N" refers to the numbered list in the brief.

| Req | Earlier words | How it reads now |
|---|---|---|
| 1 | a label node is an ordinary node | unchanged: a semantic label node is an ordinary node under `@labels`; it has edges and data, is navigated to with `cd @labels/author`, and is linked to like any node |
| 2 | at the first migration, edges with the same text get the same label node | superseded by "by default operations create non-semantic edges": migration creates only plain labels and no label nodes; a later `promote` (4.3) turns the plain edges of one text into uses of one semantic label, which is where same-text edges meet |
| 3 | typing a label text: none → create, one → use, several → refuse | applies to a semantic step `[text]`; a bare text (`author`) writes a plain label without any lookup, as today |
| 4 | concurrently created same-name label nodes: merge by hand | by hand: `mg @labels/author` merges them and moves every use; see 2.5 for tags today and the recommendation |
| 5 | multilingual later; sketch it | section 8 |
| 6 | a lighter inline form for label text | not needed: a semantic label's text is the plain label of its naming edge, and a plain label's text is in the edge; the inline form is needed only under alternative A (open question 1) |
| 7 | renaming a label node renames every edge that uses it | holds for semantic labels (`at @labels rn author writer`); `rn` of an edge stays per edge, for both tiers |
| 8 | favorites, worse, the empty label and the date tree special; tag names ordinary named edges; a display table | with plain labels these are plain and already behave as today; no fixed ids and no table are needed (open question 7 keeps the table as an option, with what it costs) |
| 9 | migration: propose | section 7: node files import unchanged; schema version 1 databases get one `ALTER TABLE`; operations already written stay valid |
| 10 | every label's text on every device | true by construction: plain text is in the edge, a semantic name is an edge of `@labels`; both replicate with the structure |
| interning | plain labels might be interned; blobs might give it for free | not designed for; what plain labels cost is in 6.3; blobs give nothing, since plain labels never touch blobs |

## 2. The model

### 2.1 Two tiers of labels

A graph is a set of nodes and a set of edges `(source, label, sink)`, where a label is either

- **plain**: a Unicode text (NFC on write, compared exactly, no U+0000), as today; or
- **semantic**: a node, written `[@N]` in paths. Two edges with the same source and sink and the same label node are one edge; an edge with a semantic label is never equal to an edge with a plain label, whatever the texts.

Everything that holds of labels today holds of plain labels: `mk a/b` creates plain `a` and `b`; `rn a z` renames one edge's text; `tag #t x` writes `tags -t-> T -""-> x` with plain `t` and plain `""`; the app writes plain `favorites`, `worse` and `""`; the date tree, `description`, `file-hashes` and `import-urls` are plain. Nothing a program writes on its own (a label the user did not type) is ever semantic, so no device creates a semantic label without being asked, and concurrent devices never create duplicate semantic labels by themselves. This is why the special labels of req 8 need no fixed ids: they are plain.

A semantic label is a node that edges use as their label. It is created when the user writes `[author]` in a construction and no semantic label is named `author` yet (4.3), or promotes a plain label (4.3). Any node may be used as a label (`mk x/[@N]` for any existing `N`), including a node that is also a source or sink of other edges; nothing distinguishes a "label node" except that edges use it and that, when it is named, it hangs under `@labels`.

### 2.2 Names of semantic labels

`labels` is a new system node (fixed NID, proposed `S2fUVPcDcIWJ`, with the system edge `system-nodes -labels-> labels`, created on open like the others). A semantic label node `L` is **named `author`** when the plain edge `labels -author-> L` exists. So:

- the names of `L` are the plain labels of the edges from `@labels` to `L` (zero, one or several);
- the semantic labels named `author` are the targets of `@labels/author` (zero, one or several);
- naming, renaming and unnaming are the existing commands at `@labels`: `at @labels mk author/@N`, `at @labels rn author writer`, `at @labels rm author/@N`;
- `ls @labels` lists every named semantic label, which is the discovery command for free.

This is exactly the shape of tags (`#t` is `@tags/t`), so the rules the owner already made for tags carry over: reading treats same-named nodes as one name, and the user merges them by hand. A label with several names has aliases (and, later, translations, section 8). A label with no name (its naming edge was removed, or it was created by `mk x/[@N]` from an arbitrary node) is still a label; it is shown as `[@N]`.

The identity of a semantic label is its node. Renaming it (changing the text of its naming edge) changes what every edge that uses it displays, on every device, including edges added concurrently elsewhere: that is the property that distinguishes it from a plain label.

### 2.3 Node existence, deletion, merging

A node exists if it is the origin, has a live node tag, is an endpoint of a live edge, **is the label of a live edge**, or has data. The third incidence is new and is what keeps `[@N]` meaningful while an edge uses it, including after the node is deleted elsewhere (a concurrent `rmnf` of the label node and `mk x/[@N]` on another device leaves `x -[@N]-> y` with `N` existing by that edge, nameless; the user can name it again with `at @labels mk author/@N`).

**Deleting a label node** (`rmnf @labels/author`, or the app's force delete) removes, besides its own edges, node tags and data, **the edges that use it as their label**, as it removes incident edges today; `rmnf --dry-run` lists them (`would delete edge @1 -[author]-> @2`). This is the consistent reading of "delete a node with all its edges"; the alternatives are in open question 3. System nodes, `labels` among them, are never deleted.

**Merging** (`mg`) moves the label role with the others: an edge `s -[@other]-> o` becomes `s -[@survivor]-> o` (removed and added, only when it differs), and the naming edges of `other` move to the survivor like its other incoming edges, so the survivor may end up with two names of the same text; that is harmless (names are a set of texts, shown deduplicated) and `at @labels rm author/@N` cleans it. `mg @labels/author` is the one-command repair for concurrently created same-named labels (2.5). `cl`/`alias` of a node clones its edges, not its uses as a label.

### 2.4 System labels and the display table

With plain labels there is no system label node. The labels that programs write (`favorites`, `worse`, `""`, `description`, `name`-like conventions, the date tree, the system edges' labels, the import trees' keys) are plain text, as today, and keep their concurrency properties (two devices writing `favorites` write the same label). The owner's clarified req 8, a table from fixed system nodes to localized display strings, becomes an app concern that needs no format support: the app may display the plain texts it knows (`favorites`, `worse`, …) localized. Under the one-tier model that table was necessary; under two tiers it is optional, and it cannot cover the date tree's unbounded labels anyway (open question 7 records the option and its costs).

### 2.5 Concurrency

- **Two devices create `[author]` at once.** Each creates a label node and a naming edge: `@labels` has two `author` edges to `L1` and `L2`. Reading a path with `[author]` matches edges of either (4.2). Constructing with `[author]` is refused as ambiguous until merged (req 3). Repair: `mg @labels/author` (keeps the first, moves the uses of the other). **Tags today**: the same shape arises for `tag #foo` on two devices (two `foo` edges from `@tags`); the app reads them as one tag, and writers (the CLI's `tag`, the app's add tag) use the first in code point order, so the duplicate persists silently and the user merges with `mg #foo`. **Recommendation**: by hand, as the owner leans, with the refusal naming the repair; automatic merging would need a "merged into" forwarding record (decision 3.3, deferred) and a rule for concurrent merges, which is a new concept for a rare event, and the deterministic-id alternative (section 11) breaks under rename. Tags keep their current behaviour (plain), which is an inconsistency worth deciding (open question 5).
- **Two devices rename one semantic label differently.** Each renames the naming edge (remove + add); add-wins leaves both names, so the label has two aliases and shows the code-point-first one; `at @labels rm writer/@L` removes one. Nothing is lost and no version mechanism is needed; this is decision 3.1's "both exist; the user removes one" applied to a naming edge.
- **A device renames a label while another adds an edge with it.** The new edge shows the new name as soon as the rename arrives; that is the point of semantic labels.
- **A device deletes a label node while another adds an edge with it.** The edge survives (add-wins), the node exists by it, nameless (`[@N]`).
- **Promotion while another device adds a plain edge of that text.** The late plain edge stays plain; `promote` again converts it. Promotion is a bulk relabel, so it changes only what changes and never undoes concurrent edits to edges it does not touch.

### 2.6 Why not the owner's sketch as written (name nodes with data)

The owner's sketch names a label by `L -name-> N` with `N`'s data holding the text. Under two tiers the naming edge `labels -author-> L` carries the text itself, so `N` and its data are not needed. What the sketch costs if chosen instead (open question 1): a text must reach every device with the structure (req 10), which with data means either an inline-data action kind (`set inline data`, content in the operation, a `data.inline` column; it also has to carry batch 2's `replaces` list) or a rule making the engine pin every name blob; reading a label's text is two or three index probes (label → name edge → data) instead of one, which wants a `label_name` cache table kept in step with edges and data in both implementations; and renaming becomes a set-data, so concurrent renames are a data conflict shown through batch 2's conflict machinery rather than two aliases. What it buys: names that are nodes can themselves be described and typed (a language edge on `N`), which section 8 gets instead with per-language naming nodes.

## 3. Operation format and local schema

### 3.1 Operations

Two new action kinds, following the spec's rule that a change to what an action does is a new kind rather than a new field (kinds 1 and 2 keep their meaning and their vectors):

| Kind | Action | Fields |
|---|---|---|
| 6 | add node-labelled edge | 1: source (text NID), 2: label node (text NID), 3: sink (text NID) |
| 7 | remove node-labelled edge | 1, 2, 3 as kind 6, 4: removed tags |

Validity: every node field, including key 2, must be a NID, or the operation is invalid (applied as empty, as the spec says). A kind-6 add creates a tag like a kind-1 add; a kind-7 removal lists the tags it observed, and "a removal kills each listed tag wherever it is" already covers it. Add-wins, tombstones, explicit adds, "commands change only what changes", seed operations (which re-add node-labelled edges with kind 6), rebuilding, joining and compaction need no new wording beyond "edge" meaning both kinds. Node existence gains the label incidence (2.3), which matters for the node-existence rule and for `deleteNode`'s actions: deleting a label node writes a kind-7 removal for each edge it labels.

A reader that does not know kinds 6 and 7 keeps the operation partially decoded and applies it again after an upgrade, per the spec; since nothing real is written yet, no such reader exists. Size: a kind-6 action is about 45 bytes (three 12-character NIDs), a plain add with a 10-byte label about 42; neutral.

The naming of a semantic label writes nothing new: `labels -author-> L` is a kind-1 add; creating `L` is a kind-3 add-node. `mk x/[author]` on a graph with no such label is one operation of four actions: add-node `L`, add-edge (`labels`, `author`, `L`), add-node `y`, kind-6 (`x`, `L`, `y`) (plus add-node `x` if new).

Nothing here depends on the pending format work: not on batch 2 (no data is involved), not on atomic groups, not on encryption (labels are structure, encrypted with everything else), not on 4.4's creation times.

### 3.2 Local schema (version 2)

```sql
CREATE TABLE edge (
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  s TEXT NOT NULL,
  lk INTEGER NOT NULL,              -- 0: l is a plain label text; 1: l is the label node's NID
  l TEXT NOT NULL, o TEXT NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX edge_slo ON edge (s, l, o);
CREATE INDEX edge_los ON edge (l, o, s);
CREATE INDEX edge_ols ON edge (o, l, s);
```

The three indexes are unchanged: a lookup adds `AND lk = ?` after the indexed columns, which filters inside the index range (a plain label and a NID of the same text in one range is possible but vanishingly rare, so the filter costs nothing measurable; 6.1). The set of triples is `SELECT DISTINCT s, lk, l, o FROM edge`. New queries:

- the edges labelled by node `N`: `… WHERE l = ?1 AND lk = 1` through `edge_los` (deletion, merging, "uses of this label");
- node existence: `… OR EXISTS (SELECT 1 FROM edge WHERE l = ?1 AND lk = 1)`;
- the names of `N`: `SELECT l FROM edge WHERE o = ?1 AND lk = 0 AND s = '<labels>'` through `edge_ols`;
- the labels named `t`: `SELECT DISTINCT o FROM edge WHERE s = '<labels>' AND l = ?1 AND lk = 0` through `edge_slo`.

Migration of a version-1 database: `ALTER TABLE edge ADD COLUMN lk INTEGER NOT NULL DEFAULT 0; PRAGMA user_version = 2`, under `maintenance = 'migrating'`; it is one statement, needs no rebuild of indexes and is the same in both implementations (open question 11). `node`, `tombstone`, `data` and the rest are unchanged. Taking a new identity rewrites tags, not labels, so it is unchanged; a renumbered kind-6 add keeps its node fields.

No cache table. Names are read from `edge` (one probe per distinct semantic label of a listing), the CLI caches them per command as it caches nodes, and the app keeps the `@labels` node's edges in memory (section 5).

### 3.3 Shared vectors and fixtures

`vectors.json` gains operations with kinds 6 and 7 (encoded and decoded, including a removal listing a kind-6 tag), invalid operations (kind 6 with a non-NID label node, a kind 6 with a text label of 11 characters) and a segment holding them; the existing vectors keep their bytes. Both fixture sets gain a graph with a named semantic label and an edge using it, a nameless label, and a label merged by `mg`. `sync-e2e.sh` gains a concurrent `mk x/[author]` on two devices followed by `mg @labels/author`.

## 4. The CLI

### 4.1 Syntax

Three forms that look alike mean three things; `#t` is unchanged:

| form | meaning |
|---|---|
| `author`, `"a b"` | a step along a plain edge with this text; in a query also along a semantic edge whose label is named so (4.2, open question 2) |
| `[author]`, `["a b"]` | a step along an edge whose label is a semantic label named `author` |
| `[@N]` | a step along an edge whose label is the node `N` |
| `#author` | the tag node: `@tags/author`, as today |
| `@labels/author` | the semantic label node(s) named `author` |

`[…]` holds a label as 1.1 of path-language.md writes one (a plain word or a quoted string) or `@` and a NID; whitespace inside is allowed. `~[author]` reverses the step like `~a`. `*` and `regex:` steps match semantic edges by any of their names and nameless ones never. `[…]` binds like a label: `x/[author]/y`, `(a & [b])/@`, `[a] | b`.

`@` followed by the name of a system node (`@labels`, `@tags`, `@origin`, `@system-nodes`, `@import-dates`, …) is the system node, so that `@labels/author` can be typed without its NID; today `@` followed by anything but twelve base62 characters is a parse error, so no path changes meaning. It is sugar of the same kind as `#t`.

In output, a semantic edge is written as it is typed: `ls` shows `x/[author] @2`; `+`/`-` lines show `+ 1 -[author]-> 2`; `resolve` shows `e1 [author]` with the node; a label with several names shows the first in code point order (open question 9); a nameless label shows `[@N]` in full. `ls` sorts by the shown text (brackets ignored), plain before semantic on equal text, then by node, so a semantic `author` lists next to a plain `author`. Completion offers `[name]` for the semantic edges after the prefix alongside plain labels, and after `[@` completes node ids; a `[` that is not closed is completed and closed like a quote.

### 4.2 Resolution

A `[text]` step is expanded before the path is checked and run, like `%targets(p)` (it reads the graph: the targets of `@labels/text`):

- in a **query** (`ls`, `cd`, `rm`, `rmnf`, `mv`, `cp`, `at`, `mg`, `%targets`, the target of `tag`, `rn`'s source): to the union of the label nodes named `text`, so that it matches an edge labelled by any of them (`x/[author]` with `L1` and `L2` named `author` is `x/([@L1] | [@L2])`); none → it matches nothing, like `%never` (a note says so if the command then fails);
- in a **construction** (`mk`, the path `tag` builds, the destination of `rn`/`cl`): exactly one → `[@N]`; none → a new label node is created and named, in the command's operation, and the step is `[@new]`; several → the command is refused (`AmbiguousLabel`), before it changes anything, naming the nodes, the `use:` forms with `[@N]`, and the merge.

A bare literal `author` in a query matches plain `author` edges and semantic edges whose label is named `author` (expanded the same way: `("author" | [@L1] | …)`); in a construction it is plain `author` and looks nothing up. This keeps paths working after a label is promoted and keeps the default write plain; open question 2 has the plain-only alternative. `*` and regex steps see every edge with the label's text (plain text or any name) and only a literal `[@N]` sees a nameless label.

`[@N]` requires `N` to exist, as `@N` does (`MissingNodes` otherwise); `N` need not be under `@labels`.

### 4.3 Commands

- **`mk`**: `[author]` is expanded as above; a semantic step then behaves like any literal step in 4.1 of commands.md (rules 1–8 unchanged, label identity being the node). A created label node counts in `created N new nodes`. `mk x/[author]` with no label named `author` creates the label node, its naming edge, the edge and the target: `created 3 new nodes and 3 new edges`.
- **`tag`**: unchanged (`#t` is plain). `tag [author] x` constructs a semantic edge from the current node first, like `tag a x`.
- **`rn`, `cl`**: the destination's last step may be `[author]` or `[@N]` (same expansion and refusals as `mk`); the source selects one edge of either tier. `rn x/[author] writer` makes that one edge plain `writer`; `rn x/author [writer]` makes it semantic; `rn x/[author] [writer]` moves it to the `writer` label. The label node is never touched: "renaming a label" is `at @labels rn author writer` (or `rn @labels/author @labels/writer`), which existing `rn` does; it changes one naming edge, and every edge using the label shows `[writer]` at once.
- **`mv`, `cp`, `rm`**: keep the edge's label, whichever tier; `rm x/[author]` removes the edge, never the label node.
- **`rmnf`**: of a label node, as 2.3; `rmnf --dry-run` lists the uses.
- **`mg`**: as 2.3. `mg @labels/author` merges every label named `author` into the first.
- **`dd l`**: takes a plain label and renames duplicates to plain `l1`, `l2`, …, as today; `dd [author]` renames duplicate semantic-`author` edges to plain `author1`, … (they lose the semantic label, which `dd`'s message says).
- **`text`, `desc`, `:i`**: plain, as today.
- **`promote [--all] l`** (new, open question 6): at the current node (or, with `--all`, in the whole graph) relabels every plain edge with text `l` to the semantic label named `l`, creating it if there is none and refusing if there are several; `promote --all` over many edges is one change (atomic groups cut it as they cut any large change). It is the only command that converts tiers in bulk, and the place where req 2's "same text, same node" happens, when the user asks.
- **`name`**: not added. Naming is `mk`/`rn`/`rm` at `@labels`.
- **`resolve`** shows label nodes in matched hops and lists the nodes a `[text]` expanded to.

### 4.4 Examples

Proposed output; `L` stands for a created label node's NID written in full in real output.

```ge
graph: 0 -a-> 1
$ mk x/[author]/y
created 3 new nodes and 3 new edges
+ 0 -x-> O8OhMSVtjevt
+ O8OhMSVtjevt -[author]-> DQ1KCJgauHiV
+ labels -author-> Pqf7kGOdKJIr
$ mk x/[author]/y ; ls x/*
x/[author] @DQ1KCJgauHiV
$ mk x/[author]/y ; ls @labels
author @Pqf7kGOdKJIr
$ mk x/[author]/y ; at @labels rn author writer ; ls x/*
x/[writer] @DQ1KCJgauHiV
+ labels -writer-> Pqf7kGOdKJIr
- labels -author-> Pqf7kGOdKJIr
$ mk x/[author]/y ; mk x/author/z ; ls x/author
x/[author] @DQ1KCJgauHiV
x/author @sYumkceKpoAh
$ mk x/[author]/y ; mk x/author/z ; ls x/[author]
x/[author] @DQ1KCJgauHiV
```

The fifth command shows a bare literal matching both tiers in a query (open question 2), each line showing the label as the edge has it; the sixth the bracket form matching only the semantic edge. In the `mg` example the `+`/`-` lines show the moved edge under the name the label has; `+ 1 -[author]-> 3` is the survivor's node 5 and `- 1 -[author]-> 3` the merged node 6.

```ge
graph: labels -author-> 5, labels -author-> 6, 0 -x-> 1, 1 -[@5]-> 2, 1 -[@6]-> 3
$ ls x/[author]
x/[author] @2
x/[author] @3
$ mk x/[author]/w
The semantic label [author] names 2 nodes, so mk cannot choose which one to label
    the edge with; nothing was changed. Write the node: [@5] or [@6]; or merge
    the labels: mg @labels/author. (AmbiguousLabel)
  1. use: mk x/[@5]/w
  2. use: mk x/[@6]/w
$ mg @labels/author ; ls x/*
x/[author] @2
x/[author] @3
+ 1 -[author]-> 3
- 1 -[author]-> 3
- labels -author-> 6
$ rmnf --dry-run @5
would delete node @5
would delete edge @labels -"author"-> @5
would delete edge @1 -[author]-> @2
```

```ge
graph: 0 -author-> 1, 0 -author-> 2, 0 -b-> 3
$ promote author
+ 0 -[author]-> 1
+ 0 -[author]-> 2
+ labels -author-> O8OhMSVtjevt
- 0 -author-> 1
- 0 -author-> 2
$ ls [@7]
This path needs @7, which does not exist …(MissingNodes)
```

### 4.5 Node-file graphs

The node-file format has no place for a node label (`ConnectDTO` holds a text). A command that would create a semantic edge on a node-file graph is refused (`semantic labels need a SQLite graph`); `ls @labels` works there as on any node (the node exists, with no edges). Importing node files never produces semantic edges. The alternative, extending the DTO, is open question 8.

## 5. The app

- **Model**: `GraphEdge.label` becomes a `Label` (`.plain(String)` or `.node(NID)`); `Node.outgoing`/`incoming` are keyed by `Label` (compared exactly: text by UTF-8, nodes by id), not by `EdgeLabel` text; `NodeTransition.transition` carries the label and a display text.
- **Display text**: a plain label shows its text; a semantic label shows its code-point-first name, or `[@N]` shortened when nameless, with a visual marker (brackets or a small glyph) so the tiers are told apart. Grouping and the four sort orders use the display text and keep the exact-comparison helpers; two labels with one display text (a plain `author` and a semantic `author`) are two groups, plain first.
- **Names**: the repository reads the `@labels` node once and watches it like any node (it changes only when a label is created, renamed or merged); its outgoing edges are the map node → names. A node's transitions are displayed from the map, so a rename refreshes views without re-reading nodes: the repository publishes a change for every watched node that uses a renamed label (it knows which labels each watch shows). The `labels` node's edges are as many as there are named semantic labels; thousands are a few hundred kilobytes in memory.
- **Tags, favorites, worse**: unchanged: plain `""`, `favorites`, `worse`, and the tag names under `@tags`. `addTag` and `set(_:of:in:)` write plain labels as before; the debug assertion and the "any label counts" reading stay.
- **Date tree and timestamps**: unchanged.
- **Localization** of known plain labels (`favorites`, `worse`, system edge names) is possible in the app without any format support, if wanted (open question 7).
- **Creating semantic edges** needs no UI now (the app has no edge creation); rename and remove of transitions are unimplemented today and would take a `Label` when built.
- **Systems nodes**: `SystemNodes.swift` and `SQLiteGraphRepository.systemEdges` gain `labels`; see 10.3 for the discrepancies already there.

## 6. Caching, indexing and costs

### 6.1 Reading

Measured with Python's `sqlite3` on this Mac, on tables with the version-2 schema (indexes as in 3.2), warm, mean of 20 runs:

| shape | rows of `ls` (`SELECT DISTINCT lk, l, o … WHERE s = ?`) | names of the distinct semantic labels | one joined query |
|---|---|---|---|
| 3,000 children, 10 labels | 0.75 ms | 10 lookups: 0.12 ms | 1.4 ms |
| 3,000 children, 3,000 distinct labels | 0.74 ms | 3,000 lookups: 5.2 ms | 1.5 ms |
| 100,000 children, 50 labels | 29 ms | 50 lookups: 3.6 ms | 75 ms |

Plain and semantic rows read at the same speed (the `lk` filter is in the index range). A text-to-label lookup (`@labels/author`) is 2 µs. So a listing pays one probe per distinct semantic label, and the CLI should fetch names per distinct label, not per row (the joined query is slower at 100,000 rows). The CLI resolves and caches names within a command as it caches nodes (`cachingReadingInState`); the app keeps the `@labels` node (section 5).

For context, `ge -e 'cd n; ls'` on a local SQLite graph with 3,000 children (10 plain labels, each child with a date-tree entry) took 1.05 s on this machine, and 0.13 s for 300 children through `ls label-3`: about 0.33 ms per listed child, spent on the per-child timestamp (a four-hop reverse walk through the date tree) and tag lookups, not on edge rows. This design adds at most a few milliseconds to that; the owner's worry that listing needs aggressive caching of label text does not materialize with names as edges. (The lever for `ls` itself is decision 4.4's typed creation times.)

Path resolution: a literal step costs one more probe (the `@labels/text` lookup) once per command; completion the same per candidate list. `*` and regex steps need the names of the semantic labels among a node's edges: the same per-distinct-label probes.

### 6.2 Writing and storage

- A semantic edge row is 12 bytes of label plus 1 byte of `lk`; a plain row is its text plus 1 byte. The `lk` column adds one byte per row (about 0.5% of a row with its three index entries).
- Creating a semantic label: one node tag, one naming edge (about 60 bytes of row and index entries, and about 70 bytes of operation).
- `promote` of `n` edges: `2n` actions, `n` tombstones; one 4 MiB operation holds about 50,000 such pairs.
- No new table and no derived state to keep consistent; rebuilding and snapshots are unchanged.

### 6.3 What plain labels cost, and interning

A plain label's text is stored once in its add action (in the bucket, encrypted, forever) and four times locally: in the `edge` row and in each of the three indexes. For an average label of 12 bytes over a million edges that is about 48 MB of a database that spends roughly 150–200 bytes per edge on rows and index entries anyway, so interning (an integer id per distinct text, a `label_text` table, a join on every read) would save on the order of a fifth of local edge storage and nothing in the bucket, at the price of a join in every edge query and an id allocation in every write path of both implementations. Content-addressed blobs give none of this for free: plain labels are never blobs, and under alternative A only the names of semantic labels would be blobs, one per label, which are not duplicated in the first place. Recommendation: no interning; revisit when a measured database shows label text dominating.

## 7. Migration

- **Node files → SQLite** (`--import-node-files`): unchanged; every label is plain. Req 2's same-text merging does not happen at import. The import time stays the creation time of imported facts (4.4's open point is untouched).
- **SQLite schema version 1 → 2**: one `ALTER TABLE` (3.2), by whichever binary opens the database first (both implement it; the spec's rule that only the migrating binary changes the schema holds), under `maintenance = 'migrating'`, taking milliseconds. Operations already in a bucket are valid version-1 encodings and stay so, since kinds 1 and 2 are unchanged; no re-seed, no new graph id. Synced test graphs therefore survive the change; if the owner prefers, version 1 can instead be refused with "re-import from node files" (open question 11).
- **Promotion**: no label is promoted by migration. The owner can promote by hand (`promote --all author`), and a one-off script can promote every label used more than `N` times or every tag name, if that turns out to be wanted (open question 6 lists it).
- **The app** reads version 2 after the same migration; a version-1 reader refuses a version-2 database as today.

## 8. Multilingual names: a sketch

Names are naming edges from an index node, so a second language is a second index: a system node `label-names` with a child per language, `label-names -de-> (names in German)`, and `@label-names/de -Autor-> L` names `L` "Autor" in German. (`@labels` stays the default names; a language index must not live directly under `@labels`, where `de` would collide with a label named `de`.) Display picks the first name from the user's languages in order, then a default name, then code-point order; `[Autor]` resolves through every index (or the user's and the default). Naming and renaming in a language are `mk`/`rn` at `@label-names/de`, `promote` names in the default index, and the app shows the translated name wherever it shows labels. Nothing in the operation format or the local schema changes; the language children are plain program-written edges and so need no fixed ids. Under alternative A the same room exists as a language edge on the name node.

## 9. Open questions

Each with the trade-off it decides and a recommendation.

1. **How a semantic label is named.** (B, this design) a plain naming edge `labels -author-> L`: nothing new in the format, one probe per name, renaming is `rn`, concurrent renames give aliases; names cannot carry attributes themselves (languages need index nodes, section 8). (A, the owner's sketch) `L -name-> N` with `N`'s text as data: names are nodes (describable, a language edge on `N`), but it needs an inline-data action kind or blob pinning for req 10, a `label_name` cache or 2–3 probes per name, a `name` command, and it ties renaming to batch 2's conflict handling. Recommendation: B.
2. **A bare literal in a query matches both tiers** (recommended: paths keep working across promotion; costs one lookup per literal step and a union per ambiguous name) **or plain only** (each syntax names one tier; `ls author` misses `[author]` edges, which `ls` without a path still shows).
3. **Deleting a label node that edges use**: cascade, removing those edges too (recommended: `rmnf` already deletes incident edges, and `--dry-run` lists them) / refuse while uses exist (safer for a label with thousands of uses; a new refusal) / delete the node's own edges and leave the uses nameless as `[@N]` (nothing lost, but a half-deleted node).
4. **Concurrently created same-named labels**: by hand with `mg @labels/author` (recommended), or pick the first in code point order as `tag` does today (silent duplicates), or automatic merging through a forwarding record (deferred decision 3.3's machinery).
5. **Consistency with tags**: `tag #t` keeps picking the first of several same-named tag nodes (recommended: plain behaviour unchanged) or refuses as `[t]` does.
6. **`promote` in the first version**: yes, at the current node with `--all` for the whole graph (recommended: it is the only way to apply req 2's merging and to adopt the feature on an existing graph), or later.
7. **System labels**: plain text (recommended; nothing special anywhere) or system label nodes with fixed ids and a display table in both implementations (the clarified req 8 under the one-tier model): the table gives localized display, which the app can also do for known plain texts; fixed ids would be needed for every program-written label, and the date tree's per-instant labels cannot be a fixed table at all.
8. **Node-file graphs**: refuse semantic edges there (recommended; the backend is being superseded) or extend `ConnectDTO` (`{"t": …}` or `{"ln": …}`) in both readers.
9. **A label with several names** is shown by its code-point-first name (recommended) or by all names (`[author,writer]`, not typable); `resolve` shows all either way.
10. **`[p]` for any node path** inside brackets (`x/[%targets(#foo)]`): defer; `[text]` and `[@N]` cover the design.
11. **Version-1 databases**: migrate in place with one `ALTER TABLE` (recommended) or refuse and re-import from node files.
12. **`@<system-node-name>` sugar** (recommended) or a `%labels` directive for the one node that must be typed often.
13. **New action kinds 6 and 7** (recommended; the spec's own rule) or an alternative key on kinds 1 and 2 (one field, but it changes what kinds 1 and 2 mean and the existing vectors).
14. **Indexes**: keep the three as they are with `lk` filtered inside the range (recommended; measured equal) or add `lk` after the first column (rebuilds the indexes at migration).

## 10. Problems found in the existing spec and code

1. **Normalization.** `storage-sync.md` ("Text is compared exactly … never normalized", and the `café` example) contradicts decision 1.2 (NFC on write, exact comparison after). The spec should say both; this design relies on 1.2 for names (`[café]` typed decomposed must find the precomposed name).
2. **Node existence and the third incidence.** The existence rule, `deleteNode`, `mergeNode`, `nodesWithPrefix`, `allNodes`, `nodeExists` (CLI `DAL.SQLite.Store`, GraphKit `Materialization`) and the in-memory `Models.Graph` all know two incidences; the label role is a third in every one of them, and `GraphMetadataEditing` needs a read for it (`edges labelled by N`) with interpreters for memory, node files (always empty) and SQLite.
3. **System node lists disagree.** `Nodal/Model/SystemNodes.swift` lacks `mime-types` and `file-extensions` and spells `system-node` where the CLI says `system-nodes`; `SQLiteGraphRepository.systemEdges` duplicates `Graph.SystemNodes.Init.systemEdges` by hand. `labels` must be added in all three places; a shared list (a vector in `docs/storage-sync-vectors/`) would stop the drift.
4. **Pick-first versus refuse.** The CLI's `tag`, `transitionsVia` (date tree, import trees) and the app's `addTag`/`set` resolve a duplicated program-written name by taking the first; req 3 refuses for user-typed semantic names. Both are reasonable, but the decision log should state the rule for each (open question 5).
5. **Decision 3.1** ("renaming is remove plus add … both new edges exist") needs a clause for semantic labels: concurrent renames of one label leave one edge with two names, not two edges.
6. **Where `ls` spends its time** is the per-child timestamp and tag augmentation (0.33 ms per child measured), not edge rows; the brief's 1.1 s is reproduced here as 1.05 s with the date tree alone. The decision log attributes slowness to label lookups in req 10's worry; the measurement says otherwise.
7. **`Models.PathPattern.Match.stepEdges`** finds a literal by range in a `Set (Connect Text)` ordered by text; with a `Label` sum type the `Ord` instance must order by constructor first so the range lookup still works, and display order (by name) must be computed separately, since a node's name is not in the edge.
8. **`EdgeLabel`-keyed dictionaries in the app** (`Node.outgoing`, `ChildList.label`, `TagsAugmentation`) assume text keys; they need a `Label` key with the same exact-comparison care, and the app's sort helpers take `String`s.
9. **Path syntax**: the parser's `@` token takes exactly twelve base62 characters; `@labels` sugar (open question 12) and the documented unhelpful error for a longer `@…` live in the same place and should be designed together.
10. **`GraphEdge.isValidLabel`** (GraphKit) and `label` decoding (CLI `Operation.hs`) check for U+0000 in text; kinds 6 and 7 need the NID check instead, and the shared vectors should pin a label node that is not a NID as invalid.
11. **The golden tests** run every test once more on an imported SQLite graph; semantic-label tests can run only on SQLite graphs (4.5), so they need their own golden group.
12. **`mergeNode`** reads both nodes whole (`getNodeSem`), which for a label used by many edges is fine (uses are not in the node) but the relabelling of uses must be done through the new read in chunks that respect the operation size limit (or atomic groups).

## 11. Alternatives considered

- **Every label a node** (the one-tier model, the brief's starting point): every program-written label (favorites, `""`, the date tree's per-instant labels, file hashes, URLs, system edges) would need a fixed or derived id to avoid concurrent duplicates, the date tree would need a label node per created node, and migration would create a label node, name node, naming edge and data per distinct text. The two-tier requirement removes all of it.
- **Deterministic label ids** (`N = hash(name)`), so that concurrent creation converges without merging: breaks on rename (the id slot of the old name stays taken by a node now named otherwise), and violates the random-id rule. Rejected.
- **Semantic labels as a layer over plain text** (`labels -author-> L` describing the text `author`, edges staying text): renaming would rewrite every edge, and a concurrent add with the old text would miss it; the owner's goal is identity through rename. Rejected.
- **Name nodes with data** (the owner's sketch): open question 1, section 2.6.
- **A `label_name` cache table**: unnecessary at the measured costs; a view or per-label probes suffice.
