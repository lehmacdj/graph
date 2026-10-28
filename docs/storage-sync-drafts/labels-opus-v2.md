# Labels as nodes, both kinds: design v2

Designer: opus. Status: revised proposal for the owner, after the feedback of 2026-10-27 and the answers of 2026-10-28 (decision log, "Labels as nodes"). Nothing is built. Examples are proposed output in the conventions of the CLI's documents and were not run; NIDs are shortened as there (`@2`), and names like `@P1` stand for created nodes.

Where the owner's new words conflict with earlier requirements, the new ones win. Choices that remain are open questions (section 12), not settled here.

Contents: 0 summary, 1 data model, 2 plain label nodes (creating, finding by text, comparing), 3 semantic labels, 4 system nodes and their hierarchy, 5 operation format, 6 local schema, 7 CLI, 8 app, 9 caching, indexes and costs (measured), 10 migration, 11 multilingual sketch, 12 open questions, 13 problems in the spec and code, 14 what changed from the first draft and why.

## 0. Summary

**Every edge's label is a node.** The format has one kind of edge, `(source, label, sink)`, all three NIDs. What kind of label a node is, is graph data, not format:

- A **plain label** is a node tagged by the system node `plain-labels` (`@plain-labels -[tagged]-> P`) whose data is the label's text. Edges labelled by plain label nodes with the same text **behave as one label**, exactly as labels do today: renaming one edge renames only it, and two plain label nodes with one text (created on two devices at once) are told apart by nothing a user sees.
- A **semantic label** is any other node used as a label. It is its node id: several semantic labels may share a name and mean different things. Its names are name nodes (`S -[name]-> N`, `N`'s data the text), which are not plain label nodes. Its meaning is given by the clients that know its id or by a description on it.
- **System labels** are semantic labels with fixed ids that programs know (`tagged`, `favorites`, `worse`, `name`, `description`); their display text comes from a table in the program, localizable, and they have no name nodes.

Data of at most T bytes travels **inline** in the operation (a new field of set-data), for any node; label texts and names are always that small. In ordinary use a label is shown and matched by its text or name; `author@N` picks out one label node where a name is ambiguous. Adopting a semantic label is `rn` of an edge, like any other edit. The system nodes are arranged in a hierarchy under `system-nodes` (section 4).

Measured: listing 3,000 children with the label texts resolved costs 1–10 ms more than reading the edges alone, against today's 1.05–1.1 s `ls`; looking up a text or a name is under 10 µs. No derived label table is needed; per-command and per-process memo maps suffice because texts are inline.

## 1. Data model

### 1.1 Edges and labels

A graph is a set of nodes and a set of edges `(source, label, sink)`, where source, label and sink are NIDs. Edges are plain set members (decision 1.1), an add-wins observed-remove set as now. A node may have one data value (a multi-value register per batch 2), stored inline or as a blob (5.3).

Every node can be used as a label; how an edge with label `L` behaves depends on what `L` is, read from the graph:

| `L` is | when | its text | edges labelled by it behave |
|---|---|---|---|
| a **system label** | its NID is in the program's table of system labels | from the table (canonical name in `ge`, localized in the app) | as one label, by identity |
| a **plain label** | `@plain-labels -[tagged]-> L` is live | `L`'s data (UTF-8, NFC) | as the label with that text: every plain label node with one text is the same label (2.3) |
| a **semantic label** | otherwise | its names: the data of `N` for each live `L -[name]-> N` | as one label, by identity; shown and matched by name |

A node that is both tagged plain and named counts as plain (a writer never makes one; it would come from a bad writer or a concurrent edit, and `ge` reports it, open question 12.13). A semantic label with no name is shown by its id (`*@L`, 7.1).

### 1.2 Label nodes are ordinary nodes

Plain label nodes, semantic label nodes and system labels are ordinary nodes (R2): they can have edges and data of their own, be navigated to (`cd @P`) and linked to. A plain label could carry a disambiguation (`@P -[see-also]-> @S1, @S2`, pointing at semantic labels it might mean); a semantic label carries its description (`S -[description]-> D`).

**Node existence** gains one case: a node exists if it is the origin, has a live node tag, is an endpoint of a live edge, **is the label of a live edge**, or has data. Plain label nodes and name nodes exist anyway (they are endpoints of their membership or name edge and have data); the new case keeps a semantic label existing while edges use it, even after its own edges were removed (a concurrent delete).

### 1.3 Renaming

- **Renaming an edge** (`rn`) moves one edge to another label: remove `(s, L, o)`, add `(s, L', o)`. For plain labels that is today's `rn` (the plain label node of the new text is found or created, 2.2). Moving an edge from a plain to a semantic label is how a semantic label is adopted (R8, 7.4).
- **Renaming a semantic label** sets the data of its name node: every edge using it shows the new name and none is rewritten. Concurrent renames are a data conflict on the name node, shown with both versions (batch 2).
- **A plain label node's text is not edited.** Editing it would rename every edge using that node and not the edges using another plain label node of the same text, splitting what reads as one label. `ge` and the app refuse to set the data of a plain label node (open question 12.7 has the alternatives); one edited elsewhere is applied like any data change, and its edges simply show the new text.

### 1.4 Deleting and merging label nodes

- **Deleting** (`rmnf`) a node removes its incident edges, node tags and data, as now. Edges it labels are not incident. Recommendation (open question 12.8): `rmnf` of a node that labels live edges is refused, naming how many; `rmnf --and-uses` removes them too. A use added concurrently on another device survives (add-wins) and keeps the node existing; a semantic label whose name edge was removed shows by id, and a plain label node whose membership edge was removed becomes a nameless semantic label: readers must handle both.
- **Merging** (`mg`) moves everything the merged-away node takes part in onto the survivor: incident edges, as now, and **the edges it labels** (`(s, L2, o)` becomes `(s, L1, o)`, only where the survivor's form is missing). For two plain label nodes of one text this changes nothing anyone sees; it only tidies storage (2.4). For two semantic labels it declares them one label. An edge added concurrently with the merged-away label stays on it; decision 3.3's forwarding would fix that (open question 12.10).
- System nodes are never deleted or merged away (as now).

## 2. Plain label nodes

### 2.1 What makes a node a plain label

`plain-labels` is a system node (4.1). A plain label node `P` is linked from it with the system label `tagged` (the label `tag` writes, 4.2): `@plain-labels -[tagged]-> P`, and `P`'s data is the text: UTF-8, NFC, no U+0000, at most T bytes (5.3), so it is always inline. So "plain label" is a tag, in the graph's own terms, and `ls @plain-labels/*` lists every plain label.

Why an explicit membership edge rather than a rule such as "a node with data and no name": a rule would turn any small data node used as a label into a plain label by accident, and it could not tell a plain label from a semantic label whose description happened to be its data.

### 2.2 Creating one, and finding one by text

A writer that needs the plain label for a text `t` (a typed step in `mk`, the new label of `rn`, `tag`'s tag name, the date tree, an import tree, the app's new edge):

1. normalizes `t` to NFC and refuses U+0000 (`label-with-nul`) and texts over T bytes (`label-too-long`);
2. looks up the plain label nodes with text `t` (an index on inline data, then the membership edge: 9.1);
3. **none**: creates a node `P` with a random id and writes, in the same operation, the membership edge `@plain-labels -[tagged]-> P` and set-data `P := t` inline (two actions; `P` exists as an endpoint, so it needs no node tag);
4. **one or several**: uses the first in code point order of NID. Since they are one label (2.3), it does not matter which, and choosing deterministically keeps one device from scattering its edges over several.

Node ids are random (R1): no command creates a node whose id is derived from text. The membership edge and the data are "ensure" writes, not explicit adds: they are written only when the node is new.

### 2.3 Comparing plain labels

**Plain labels are compared by text.** Two plain label nodes with one text are the same label for everything a reader does:

- a step with that text matches edges labelled by either;
- `ls` shows `(s, P1, o)` and `(s, P2, o)` as one way of walking (the label is the same), and the app shows one row;
- `rm`, `mv`, `rn` of such an edge act on every edge backing it (removing `(s, P1, o)` and `(s, P2, o)`), so the edge is gone as the user sees it, not half gone;
- an explicit re-add (`mk` of an edge that is there) adds a fresh tag under the label node a writer would choose (2.2), so add-wins still covers what the user added.

In storage `(s, P1, o)` and `(s, P2, o)` are two edges with their own tags; the equality is a reading rule over the graph, and convergence is unaffected (every device's state is still a function of the operations; each device reads equal texts as one label).

This is the rule that makes "plain labels behave as they do today" hold through concurrency: today two devices typing a new text `author` write the same label, and they still do as far as anyone can see.

### 2.4 Duplicates: when they arise and how they go away

Plain label nodes with one text arise when two devices first use a text before syncing, when the CLI repairs system parts on two devices at once, and, in bulk, when **`ge sync join --merge`** merges a local graph into a synced one (setup decision 3): two graphs imported from the same node files have the same node ids but plain label nodes with different random ids, so every text is duplicated.

The owner leans towards merging by hand (R1). With text comparison the duplicates are invisible, so merging is tidiness, not correctness. Recommendation (open question 12.1):

- **`join --merge` maps plain labels by text**: when it re-adds the joining graph's edges (join step 3), an edge whose label is a plain label node is re-added with the remote's plain label node of the same text where there is one (the first in code point order), and the joining graph's own plain label node otherwise. This avoids the bulk case at its source, in the one procedure that knows two graphs are being merged.
- **`label dedupe`** (by hand, whenever wanted) merges every set of plain label nodes with one text into the first in code point order, as `mg` does (moving their uses and their other edges). It writes one remove and one add per moved use; nothing a user sees changes.

The alternative, ids derived from text, is disliked by the owner and breaks the random-id rule; it would also make a plain label node's other edges (a disambiguation) shared between graphs that never agreed on them.

## 3. Semantic labels

### 3.1 Identity and names

A semantic label is its node id (R3/R6). Several may share a name; nothing refuses that. Its names are name nodes: `S -[name]-> N`, with `N`'s data the text (UTF-8, NFC, inline). Names are not plain label nodes (R3): a name may later carry a language (section 11), and a plain label node may carry edges that have nothing to do with naming.

- One name is normal; several (from a merge, or a translation later) are all valid: each matches when typed, and the first in code point order is shown (until languages choose, section 11).
- A name whose data is in conflict (concurrent renames) matches by each version and is shown with the conflict marker of batch 2's syntax batch.
- A name node with data that is not valid UTF-8 or not NFC (a bad writer) shows with replacement characters and never matches typed text.

### 3.2 Creating a semantic label

Explicitly (requirement 11: plain is the default): `label new author` creates `S` with a random id and its name node (three actions: the name edge, the name's inline data, and `S`'s node tag, since nothing else keeps a label without uses), and prints `author@S`. `label new author --desc "the person who wrote the work"` also adds the description. In the app, "New label…" in the label picker.

### 3.3 Concurrent creation

Two devices creating a semantic label `author` at once create two labels. Since a semantic label is its id and homonyms are allowed, this is not an error: the user merges them (`mg`) if they meant one thing. (Tags today, for comparison: the app reads tag nodes of one name as one tag and writers use the first in code point order; tag names stay plain labels in this design, so that is unchanged, 4.3.)

## 4. System nodes and their hierarchy

### 4.1 The hierarchy

The format is agnostic to system nodes (R6): they are ordinary nodes whose ids programs know from a table, and the hierarchy is ordinary graph data that `ge` (and the app, for a graph it creates) ensures exists when opening a graph, as `createSystemNodes` does now. Proposed shape, every edge labelled by a plain label with the child's name (as the system edges are today), so `ls` and `cd` read it without anything new:

```
system-nodes                         0daCJjMrQel8 (existing)
├── origin                           000000000000 (existing)
├── tags                             pbYxBO6fzBQV (existing)
├── labels                           new
│   ├── plain-labels                 new: tags every plain label node (2.1)
│   └── system-labels                new: links to each system label
│       ├── tagged                   new: the label tag writes (was "")
│       ├── favorites                new (was the text favorites)
│       ├── worse                    new (was the text worse)
│       ├── name                     new: a semantic label's name edge
│       └── description              new: desc's edge (was the text description)
├── imports
│   ├── import-dates                 S00KkOYoVpFu (existing, the date tree)
│   ├── import-urls                  a0fVkm0kR7KE (existing)
│   └── file-hashes                  AhQufiPzgyRf (existing)
├── file-types
│   ├── mime-types                   927u9Xyky2pC (existing)
│   └── file-extensions              zsBuPkn5mh8F (existing)
└── historical                       3JJvxFUHGAA1 (existing, historical-special-nodes)
    └── sequence-ids                 VEfLhuTgZ88Z (existing)
```

- New system nodes get fixed NIDs generated once (random-looking, like the existing ones) and listed in both implementations' tables; `labels`, `imports` and `file-types` are grouping nodes with no other meaning.
- Opening a graph moves today's flat edges into this shape: it adds the hierarchy's edges and removes the old `system-nodes -import-dates-> …` and the like, changing only what changes. Older programs that re-add the flat edges when they open the graph would fight this; since nothing real is synced yet, all programs change together (open question 12.12).
- The table of system nodes should be one shared list (a file in `docs/storage-sync-vectors/` that both implementations' tests check), since the two lists already disagree (13.6).

### 4.2 System labels

| system label | canonical name (`ge`) | replaces | written by |
|---|---|---|---|
| `tagged` | `tagged` (open question 12.5) | `""` from `tag` | `tag`, the app's tag action, the membership of plain labels; and recommended for list nodes' links (12.5) |
| `favorites` | `favorites` | plain `favorites` | the app: parent → favorites list node |
| `worse` | `worse` | plain `worse` | the app: parent → worse list node |
| `name` | `name` | (new) | names of semantic labels |
| `description` | `description` | plain `description` | `desc` |

Display text: the program's table, localized in the app (`Favoriten`), the canonical name in `ge`. A system label has no name node; writers refuse to give it one, or to give another node a name equal to a canonical name (so typing a canonical name never finds a user's semantic label by accident). The date tree stays plain for now (its redesign is a later batch).

### 4.3 What stays plain

The date tree's labels, the import trees' keys (`file-hashes`, `import-urls`), `mime-types` and `file-extensions` entries, the hierarchy's own edge labels, tag names (`@tags -todo-> T`), and every label a user types. Existing `""` edges stay plain `""` (R4/R7); new tags use `tagged`.

## 5. Operation format

### 5.1 Edges

| Kind | Action | Fields |
|---|---|---|
| 1 | add edge | 1: source, 2: label, 3: sink (all NIDs, as text) |
| 2 | remove edge | 1: source, 2: label, 3: sink, 4: removed tags |

The only change is that key 2 is a NID, so the spec's rule "every node field must be a NID; an operation with other text there is invalid" covers it. There is no label kind in the format: plain, semantic and system are graph data. Merge rules are unchanged.

### 5.2 Nodes

Unchanged.

### 5.3 Set data: inline values (R5)

| Kind | Action | Fields |
|---|---|---|
| 5 | set data | 1: node, 2: blob hash (bytes(32)) or `null`, 3: size (with a hash), **4: inline content (bytes)**, plus batch 2's "replaces" list |

- Exactly one of: key 2 `null` (no data); key 2 a hash with key 3 (a blob); key 4 without key 2 (inline). Anything else is invalid.
- Content of at most T bytes is inline and longer content is a blob, for any node (R5): one form per content, so both implementations encode identically and data equality never depends on the form. Proposed T: 4 KiB (open question 12.9); label texts and names over T are refused by writers.
- Locally an inline value is a `data` row with the content and no blob file.

**Is it needed at all?** Yes, and not only to save bytes. Every plain label is now a node whose text is its data. Without inline data, each distinct text would be a blob: one encrypted, padded object in the bucket, a request to upload it and one per device to download it, and a file to open (and hash, to verify) to show a label. Blobs are partially replicated, so every label blob would have to be pinned on every device to meet requirement 10, and every listing would need a cache of label texts outside the database to avoid opening files. The date tree alone adds one distinct time-of-day text per created node, so that is one blob object per node created. Inline values avoid the cache layer and the objects; they cost one field and one column, and help any small data (a short note) the same way.

### 5.4 Readers that do not know a feature

All of this is in version 1, before the freeze, so every reader knows it. The design adds no feature an old reader would have to skip later: what labels mean is graph data, so a new kind of label (a language, a new system label) is new nodes and edges, which old readers apply and show (by id or by the text they can read).

### 5.5 Shared vectors

Re-generated with the other version-1 changes: an edge whose label is a NID; an edge whose label is not a NID (invalid); set-data inline; inline over T (invalid); a blob of at most T bytes (invalid); keys 2 and 4 together (invalid); a seed run with plain label nodes, their membership edges and inline texts. The fixtures gain a graph with duplicate plain label nodes of one text, a semantic label with two names, a nameless one, and a label merged by `mg`.

## 6. Local schema (version 2)

```sql
CREATE TABLE edge (                 -- unchanged columns; l is now a NID
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  s TEXT NOT NULL, l TEXT NOT NULL, o TEXT NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
-- edge_slo (s, l, o), edge_los (l, o, s), edge_ols (o, l, s): unchanged

CREATE TABLE data (...,             -- per version, as batch 2 makes it
  inline BLOB,                      -- the content when inline; NULL for a blob or no data
  ...);
CREATE INDEX data_inline ON data (inline);  -- finds nodes by text
```

- `edge_los` with `l = L` lists the uses of a label node (existence, `rmnf`, `mg`, `label uses`).
- Node existence adds `OR EXISTS (SELECT 1 FROM edge WHERE l = ?1)`; listing every node adds `UNION SELECT l FROM edge`.
- `data_inline` finds nodes by text: plain label nodes (then the membership edge, through `edge_ols`) and name nodes (then the name edge, through `edge_ols`). The queries must start from `data` (`CROSS JOIN`), or SQLite may scan every membership edge instead (found in the first draft).
- No derived label table (9.2).

## 7. CLI

### 7.1 Spellings

| form | meaning |
|---|---|
| `author`, `"a b"` | a step along an edge whose label has this text or name: a plain label with that text, a semantic label with that name, or the system label with that canonical name |
| `author@N`, `"a b"@N` | a step along an edge whose label is the node `N`, which must have that text or name (a check against typos: otherwise the command fails, naming `N`'s text or names) |
| `*@N` | a step along an edge whose label is the node `N`, whatever its text (also nameless labels) |
| `*`, `regex:"…"` | any label; a regex matches a label's text or any of its names (a nameless label matches no regex) |
| `#t` | the tag node `@tags/t`, as now (the tag name is a plain label) |

`label@N` is free syntax: `@` cannot follow a plain word or a quote today, and two paths side by side are a parse error. The `@N` binds to the label it follows: `a/author@N/b`; `~author@N` reverses it. `a/@N` (a node test) is unchanged. `""` is a text like any: it matches old plain `""` edges, not `tagged` (unless the canonical name of `tagged` is chosen to be `""`, 12.5).

A bare text matches labels of every kind by name (R6), so a path keeps working when an edge is moved from a plain label to a semantic one, and `ls description` finds both migrated and late plain `description` edges.

### 7.2 Queries

```ge
graph: 0 -author-> 1, 0 -author@S1-> 2, 0 -author@S2-> 3, 0 -editor@S3-> 4
       (S1 and S2 are semantic labels named author, S3 one named editor)
$ ls author
author @1
author@S1 @2
author@S2 @3
$ ls author@S2
author@S2 @3
$ ls editor
editor @4
$ ls *
author @1
author@S1 @2
author@S2 @3
editor @4
```

**Display rule:** a label is written by its text or name. Where one listing (or one `+`/`-` block) shows two different labels with one text, every semantic or system one among them is written with its id (`author@S1`); plain labels are written bare, since plain labels of one text are one label. A nameless label is written `*@L`. So output can be typed back: a bare text in it matches what it showed, or more (12.3).

### 7.3 Construction: `mk`, `tag`, `text`, `desc`

- A bare text in `mk` follows existing edges whose label has that text or name (any kind), and where it must create an edge, creates it with the **plain** label of that text (2.2). So `mk book/author/@alice` holds if `book` has an `author@S1` edge to `alice`, and otherwise adds a plain `author` edge.
- `author@N` or `*@N` creates edges with that label node, which must exist (a written id is never created, as for `@N`).
- `tag #t p` writes `@tags -t-> T` (plain `t`) and `T -[tagged]-> target`; `desc` writes `-[description]->`.

### 7.4 `rn`, `cl`, `mv`, `cp`, `rm`

- `rn x/author writer` moves one edge to the plain label `writer`, as today.
- **Adopting a semantic label (R8)**: `rn x/author author@S` moves the edge from plain `author` to `S`; many edges with `at`: `at %targets(books/*) rn author author@S`. `rn x/author@S author` moves it back to plain.
- `mv`, `cp` keep the edge's label node. `rm x/author` removes every edge backing the match (2.3).
- A plain label's edges with several plain label nodes behind one text are acted on together (2.3).

### 7.5 The `label` command

| command | does |
|---|---|
| `label new <name> [--desc <text>]` | creates a semantic label (3.2), prints `name@S` |
| `label rename <label@S> <new>` | sets the name node's data; refused for a plain label (move its edges with `rn`, or see 12.7), a system label, a label with several names (name the name node instead), a canonical name of a system label, and texts over T |
| `label uses <label>` | lists the edges using the label (a bare text lists those of every label with that text) |
| `label show <label>` | kind, text or names, description, number of uses |
| `label dedupe` | merges plain label nodes with one text (2.4) |

`label rename` is sugar: it is setting the name node's data, which ordinary commands can do too (`cd @S`, `ls`, then edit the name node's data). Navigating to a label node is navigating to a node: `cd @S`, `ls @S/*`, `ls @plain-labels/*`.

### 7.6 `mg`, `rmnf`, `dd`

- `mg author@S1 author@S2` merges two semantic labels (1.4); `mg` takes node paths, so a label node is written as a node (`@S1`), or with `%label(author)`, a directive that expands to the label nodes with that text or name (`+` of `@N`), for typing convenience.
- `rmnf @S`: 1.4.
- `dd l` (renames duplicate edges with one label to `l1`, `l2`, …) works on the label's text, all kinds.

### 7.7 Node-file graphs

Node files store labels as text (`{"t": …}`). Under this model a node-file graph can only be read as a graph of plain labels whose label nodes do not exist. The owner expects a kept node-file format to need an overhaul anyway (R1). Recommendation (open question 12.11): node-file graphs become import sources only (`--import-node-files`), and editing them is dropped when this lands; the alternative is to keep them editable with plain labels only and refuse `label@N`, `label new` and system labels there, which keeps two label models in the CLI.

## 8. App

- **Model.** `GraphEdge.label` becomes a NID. The repository resolves each distinct label of a node to a `LabelInfo` (kind, text or names, or the system label's localized string) through a cache (9.3), and groups and sorts by it.
- **Display.** A plain label shows its text; a semantic label its name; a system label its localized string; a nameless one a short id. Where one node's rows show two different labels with one text, the semantic ones get a disambiguator: the first line of their description, or a short id.
- **Grouping.** Plain labels group by text (all plain label nodes of one text are one group); semantic and system labels group by id. Two groups with one display text sit together, plain first.
- **Sorting.** By display text in code point order (the localized string for system labels), then plain before semantic, then by id: a total order, as `isSufficientForCompleteSort` needs.
- **Creating an edge.** Typed text makes a plain label; a picker offers existing semantic labels (marked, with descriptions) and "New label…".
- **Tags.** The tag name is the plain label of `@tags -?-> T`, read through the cache; `addTag` writes `T -[tagged]-> node`. Reading a node's tags counts a link from a tag node under any label (old `""` edges included), as now.
- **Favorites and worse.** `ChildList` maps to the system labels; `set(_:of:in:)` writes `parent -[favorites]-> list node`, and the list node's link to the child uses `tagged` if 12.5 says so (reading accepts any label, as decided). Reading accepts the plain `favorites`/`worse` edges a not-yet-upgraded program might still write.
- **Timestamps.** The date tree stays plain; `computeNodeWithTimestamp` parses label texts, now through the cache.
- **A label's screen.** Tapping a semantic label opens its node (names, description, uses); a plain label's screen shows its text, its uses and whatever edges it carries.

## 9. Caching, indexes and costs

### 9.1 Lookups

- **label → info**: is `L` in the system table (no read); else is `(plain-labels, tagged, L)` live (`edge_slo` probe) and what is `L`'s inline data (`data` primary key); else the sinks of `(L, name, *)` (`edge_slo`) and their data.
- **text → plain label nodes**: `data_inline` probe, then `edge_ols (o = P, l = tagged, s = plain-labels)` for each hit.
- **name → semantic labels**: `data_inline` probe, then `edge_ols (o = N, l = name)`.
- **system labels by canonical name**: the program's table.

### 9.2 Measured

Python `sqlite3` on this Mac (Python adds roughly 10 µs per query, so per-query loops are slower than they will be from Haskell or Swift with prepared statements); a database with 100,000 plain label nodes, 2,000 semantic labels with names, and 300,000 other edges; a node with 3,000 children whose labels are half plain, half semantic; mean of 20 warm runs. Script: `exp/bench2.py`.

| query | 10 distinct labels | 3,000 distinct labels |
|---|---|---|
| the children's edge rows only (today's query shape) | 0.9 ms | 0.9 ms |
| the same with each label's kind and text resolved, one query | 3.8 ms | 10.4 ms |
| rows, then one lookup per distinct label | 1.2 ms | 40 ms (Python's per-query cost; a few ms with prepared statements) |
| text → plain label nodes | 8 µs | |
| name → semantic labels | 7 µs | |

Today's `ls` of 3,000 children takes 1.05–1.1 s, spent on per-child timestamps and tags (measured by the other draft), so resolving labels adds about 1% at worst. Path resolution adds one text lookup per distinct literal step per command; `*` and regex steps need the texts of the distinct labels among a node's edges, the same lookups as a listing. The timestamp augmentation walks reversed edges and needs each child's date-tree label text: one lookup per child (the time-of-day labels are distinct), a few ms for 3,000 children; the date-tree redesign is the lever there.

### 9.3 Caches (requirement 10)

Inline texts make every lookup a few index probes, so no derived table and no cache outside the process are needed:

- `ge`: one memo map per command, label NID → info, inside the command's transaction (like its node cache).
- The app: one map per repository, label NID → info, filled on first display, with name node → label and plain label node → itself for invalidation. A change invalidates the entries of the nodes it touched: the label node (membership edge, its data), a name node (its data), `plain-labels` (membership changes); `GraphChange.nodes` must include the label of each edge a commit touched. An external change drops the map, as it refreshes every watch today. System labels are never looked up.

A derived table `label_info (l PRIMARY KEY, kind, text)` would make a listing one join (about 2 ms at 3,000 labels in the first draft's measurement) but needs maintenance in both implementations on every apply touching membership edges, name edges or their data; it is materialized state, so it can be added later without a format change if a measurement asks for it.

### 9.4 Storage

- Each distinct plain text costs one membership edge (a row and three index entries, about 250 bytes locally; about 45 bytes in the operation) and one inline data value (the text plus about 30 bytes; about 20 bytes plus the text in the operation). Distinct texts: the labels people type (hundreds), and in bulk the date tree's time-of-day labels and the import trees' keys (one per created node or imported file): roughly +300 bytes locally and +70 bytes of operation per created node, which the date-tree redesign can remove.
- Each edge's label is a 12-character NID in the row, the three indexes and the operation, instead of its text: about the same for typical labels, smaller for long ones (URLs, times). So plain labels are interned as a side effect (each text is stored once); it was not designed for.
- Content-addressed blobs play no part: label texts are inline.

## 10. Migration

### 10.1 Node files → SQLite (`--import-node-files`)

One writer, one transaction (or atomic group): for each distinct label text (NFC), create one plain label node with its membership edge and inline text; write every edge with its plain label node; then move `favorites`, `worse` and `description` edges onto their system labels (R4; in the owner's data these probably mean nothing else; open question 12.6 asks whether to check, e.g. that a `description` edge leads to a node with data). `""` edges stay plain `""`. The system node hierarchy is created as for a new graph. Labels longer than T are reported and the import refuses them (12.9).

### 10.2 Current SQLite graphs (schema 1)

The edge table's `l` changes meaning (text → NID), and every operation's key 2 with it, so this is a format change like encryption's: development buckets are discarded. A local database migrates in place, under `maintenance = 'migrating'`, as an import does (10.1): plain label nodes for the distinct texts, edges rewritten, `data.inline` added, system labels and hierarchy. A synced database: migrate one device to a local graph, switch it to synced, and have the others join; or migrate each and `join --merge` them, which maps plain labels by text (2.4) so that independent migrations do not leave every text duplicated.

### 10.3 Later

`label dedupe` after any merge; adopting semantic labels with `rn` whenever the user wants them.

## 11. Multilingual sketch (not built in version 1)

- A semantic label has one name node per language: `S -[name]-> N_en` ("author"), `S -[name]-> N_de` ("Autor"); each says its language with `N -[language]-> X`, where `language` is a new system label and `X` a node for the language (named, say, by its BCP 47 tag as a plain label from a `languages` system node). A name without a language is neutral.
- Display picks the name in the first of the user's preferred languages, then a neutral one, then the first in code point order (the version 1 rule, so a version 1 reader shows something sensible).
- Typing matches any name in any language; homonyms across languages are like any homonyms (`author@S`).
- System labels already have localized display from the program's table; nothing changes for them.
- Plain labels have no languages: they are texts.
- What version 1 must already do, and does: several names per label, a deterministic one shown, a label found by any name, names that are nodes and can carry edges. Nothing in the format changes.

## 12. Open questions

1. **Duplicate plain label nodes of one text.** Recommended: read them as one label (2.3), choose the first in code point order when writing, map by text in `join --merge`, and offer `label dedupe` by hand. Alternative: compare plain labels by node, as semantic ones, so duplicates show as two labels until merged by hand; simpler reading rule, but concurrent first use of a text and every `join --merge` then leave visible duplicates, contrary to "plain labels behave as today".
2. **A bare text matches every kind by name** (R6, recommended: paths survive adoption) — confirm; and whether a plain-only spelling is wanted for exact work (e.g. `author@plain`).
3. **Display disambiguation**: within one listing (recommended: no graph-wide lookups) or graph-wide (output always exact, a name lookup per shown label).
4. **Syntax**: `name@NID` and `*@NID` (recommended), or `[name]`/`[@N]` from the first drafts; and whether a construction may create a semantic label inline (e.g. `mk x/author@new`) or only `label new` does (recommended: only `label new`; creation stays explicit and gives the id to reuse).
5. **The tag label**: canonical name `tagged` (recommended) or `""` (then `#t/""` lists old and new members alike, but `""` in a path no longer means only the text); and whether list nodes' links to children (written `""` today) use `tagged` too (recommended: lists are tag-like; reading accepts any label either way).
6. **Which edges migrate onto system labels**: every `favorites`, `worse`, `description` edge (R4), or only those of the shape the program writes (to a list node; to a node with data).
7. **A plain label node's data**: refused by writers (recommended); or allowed, renaming every edge using that node (but not its same-text duplicates); or turned into "convert in place": a command that makes a plain label node semantic, converting all its uses at once without rewriting edges (cheap, but it merges every unrelated use of the text into one meaning, which R3 warns against).
8. **Deleting a label node that edges use**: refuse unless `--and-uses` (recommended), cascade, or leave the uses (shown by id).
9. **T**: 4 KiB (recommended; label texts, names and small notes inline) or smaller; and what migration does with a label longer than T (refuse the import, or store it as a blob that is always pinned).
10. **Merge forwarding (decision 3.3)**: still deferred, or designed now that merging semantic labels and `label dedupe` rewrite many edges.
11. **Node-file graphs**: import-only (recommended) or editable with plain labels only.
12. **The hierarchy**: the shape in 4.1, whether the old flat edges from `system-nodes` are removed (recommended) or kept beside it, and the names of the grouping nodes.
13. **A node both plain and named** (only from a bad writer or concurrent edits): plain wins and `ge` reports it (recommended), or named wins.
14. **Unused plain label nodes** (a typo whose edge was renamed) stay; collect them later with blob garbage collection, or never.
15. **Derived label table**: not now (recommended), or now to make every listing one join.

## 13. Problems found in the existing spec and code

1. **The spec lags the decision log**: `docs/storage-sync.md` still says labels are never normalized (decision 1.2: NFC on write), that data is last-writer-wins (batch 2: multi-value register with "replaces"), and that there is no client-side encryption (decided for version 1). This design relies on NFC (typed text against label texts and names), on the multi-value register (concurrent renames) and on encryption (label texts are data in operations).
2. **Node existence, deletion and merging know two incidences** (`DAL.SQLite.Store`, GraphKit `Materialization`, `Models.Graph`, `mergeNode`, `deleteNode`, `nodesWithPrefix`, `allNodes`); the label role is a third in each, and `GraphMetadataEditing` needs a read for "edges labelled by N".
3. **Label validity moves from the format to the graph**: the U+0000 check (`label-with-nul`, GraphKit `isValidLabel`, `Operation.hs` decoding) becomes a writer check on plain texts and names, and the NID check applies to key 2.
4. **Readers that match labels by text** need the label lookup: `Models.Augmentation.Timestamps` (reversed regex steps through the date tree), `Models.Augmentation.Tags`, the app's `computeNodeWithTimestamp`, `computeNodeWithTags`, and `ChildList.label`.
5. **The CLI's types already parameterize the label** (`Edge t`, `Node t`, `GraphMetadataEditing' t`, instantiated at `Text`): the store can be instantiated at `NID`, with label resolution as a layer for the path language, whose `Transition` and `GetNodeEdges`-by-label take `Text`. `Models.PathPattern.Match.stepEdges` finds a literal by a range in a `Set (Connect Text)`; with labels as NIDs a literal becomes a set of label nodes, looked up per command.
6. **The system node lists disagree** (found by the other draft): `Nodal/Model/SystemNodes.swift` lacks `mime-types` and `file-extensions` and spells `system-node`, and `SQLiteGraphRepository.systemEdges` duplicates `Graph.SystemNodes.Init.systemEdges` by hand. The hierarchy and the system labels make the lists longer; one shared list should replace them.
7. **"Explicit adds always add" and "ensure" writes** need a clause for plain label creation: the membership edge and text are ensure writes (2.2); the edge the user asked for is the explicit add.
8. **Decision 3.1** ("concurrent renames of one label give two edges") holds for `rn` of an edge; renaming a semantic label is a data conflict on its name node instead.
9. **The date tree** gains a plain label node per created node (9.4); its redesign batch should take this cost into account.
10. **The golden tests** run each test again on an imported SQLite graph; if node-file graphs become import-only, the golden tests move to SQLite graphs.

## 14. What changed from the first draft, and why

| first draft | this draft | why |
|---|---|---|
| a label is a text or a node (two kinds in the format, key 2 or key 5) | every label is a node; one edge kind; plain, semantic and system are graph data | owner: labels of both kinds are represented through edges; the format stays agnostic |
| plain labels were texts, equal by text | plain labels are nodes tagged by `plain-labels` with their text as data, read as equal by text | owner's `<plain labels>` idea; plain label nodes are ordinary nodes (R2) |
| a semantic label typed `[author]` was found by name; several of one name were a refusal | a semantic label is its id; names may be shared; shown and matched by name, `author@N` where ambiguous | owner: identity is the id, not the name (R3/R6) |
| construction of `[author]` created the label when none had the name | semantic labels are created only by `label new`; a bare text creates a plain label | identity by id means a name cannot pick out one to reuse or create; plain remains the default |
| `label promote`/`demote` converted edges in bulk | adoption is `rn` of an edge (with `at` for many) | owner: adoption works with `rn` (R8) |
| system labels: `name`, `favorites`, `worse`; `""` stayed plain | `tagged` (new tags), `favorites`, `worse`, `name`, `description`; old `""` edges stay | owner's list (R4, R6) |
| system nodes were a flat list | a hierarchy under `system-nodes` | owner: human-interpretable hierarchy |
| inline data for any data of at most T bytes, 256 B | kept, T proposed 4 KiB, with the case for it argued | owner asked to evaluate; every plain label's text is now data, which makes inline data necessary (5.3) |
| a bare text meant only plain labels | a bare text matches every kind by name | owner: semantic labels matched by name in ordinary use |
| node-file graphs refused semantic labels | node-file graphs recommended import-only | the label model of node files no longer matches; the owner expects their format to need an overhaul |
| no concern for `join --merge` | plain labels mapped by text at `join --merge`, `label dedupe` by hand | random plain label ids make every text a duplicate when two imports of one graph are merged |
| measured with a `kind` column and name nodes | re-measured with labels as nodes, membership edges and inline texts (`exp/bench2.py`) | the model changed |

Borrowed from the other draft: the observation that `ls` time goes to timestamps and tags, not labels; the system-node list discrepancies; `GraphChange` needing the labels of touched edges; and the case for keeping labels' meaning out of the format.
