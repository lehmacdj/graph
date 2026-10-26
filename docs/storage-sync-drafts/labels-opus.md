# Semantic labels: edges labelled by nodes, beside plain labels

Designer: opus. Status: proposal for the owner. It replaces the text-only label of `docs/storage-sync.md` and must be settled before the operation format is frozen.

This design takes the owner's later words over the earlier ones where they conflict:

- **Two tiers** (the latest requirement): a label is either a **plain label**, a text that behaves exactly as labels do today, or a **semantic label**, a node shared by every edge that uses it and renamed once for all of them. Commands create plain labels unless semantic ones are asked for explicitly.
- **System labels** (requirement 8 as clarified): some labels' display text comes from the program (a table, localizable), not from a name node with data.
- Interning plain labels is not a requirement; its cost is noted briefly in "Costs".

Contents: 1 model, 2 format, 3 local schema, 4 CLI, 5 app, 6 caching and indexes (with measurements), 7 migration, 8 multilingual sketch, 9 how each requirement now reads, 10 open questions, 11 problems found in the spec and code.

## 1. Data model

### 1.1 Edges

A graph is a set of nodes and a set of edges `(source, label, sink)`. Source and sink are NIDs. **A label is one of two kinds:**

- a **plain label**: a text (Unicode, NFC on write, no U+0000), compared exactly, as today; `""` is a plain label;
- a **semantic label**: a NID, the **label node**.

Two labels are equal when they are of the same kind and equal as text or as NID. A plain `author` and a semantic label named `author` are different labels, so `(s, "author", o)` and `(s, @L, o)` are two edges. Edges stay plain set members (decision 1.1) and keep add-wins observed-remove semantics; nothing about tags, tombstones or removals changes except what a label is.

Written in examples as `@1 -author-> @3` (plain) and `@1 -[@2]-> @3` or `@1 -[author]-> @3` (semantic, label node `@2` named `author`).

### 1.2 Label nodes are ordinary nodes

A label node is any node used as a semantic label (requirement 1). It can have edges and data, be navigated to and linked to, and be the source, sink or label of other edges. Nothing marks a node as a label node except that edges use it or that it has a name.

**Node existence** gains one case: a node exists if it is the origin, has a live node tag, is an endpoint of a live edge, **is the label of a live edge**, or has data. So a label node whose own edges were all removed still exists while edges use it.

Writers keep the rule they follow for endpoints: inserting an edge with a semantic label that does not exist yet (only possible with a label node just created in the same operation) writes an add-node action for it, so it stays when its last use is removed.

### 1.3 Names

A node's **names** are the texts of its name nodes: `L -[<name>]-> N`, where `<name>` is a system label (1.5) and `N`'s data is the text (UTF-8, NFC, no U+0000, not empty). A name node is an ordinary node; its data is an ordinary data value, stored inline in the operation when it is short (2.3), so the graph behaves as though `N` has node data whatever the stored form (requirement 6).

- A label node normally has one name. Several names are allowed and all of them count: when typing, each name finds the node; when displaying, the first in code point order is shown (until multilingual names choose by language, 8). Version 1 commands never add a second name; one appears only from another device or from merging two label nodes (1.6).
- A node with no name (its name edge removed, or a merge or delete on another device that left uses behind) is displayed by its id, `[@L]`.
- Any node can have a name, not only label nodes; a named node is a candidate when a semantic label is typed by name (4.2). Version 1 gives names only to label nodes, so this only matters if the user names other nodes with `<name>` on purpose.
- Name data that is not valid UTF-8, not NFC, empty or contains U+0000 comes only from a bad writer. Readers do not refuse it (schema validation is eventual): it is displayed with replacement characters and never matches typed text, which is NFC.
- A name whose data is a conflict of several versions (two devices renamed concurrently, under the multi-value register of batch 2) counts as all of its versions: each finds the label when typed, and the label is displayed with the conflict marker that batch 2's syntax batch will define. Resolving the conflict on `N` is resolving the name.

Why a separate name node rather than the label node's own data: the label node's data stays free for a description (requirement 1), and several names fit as several name nodes (requirement 5).

### 1.4 Renaming

- **Renaming an edge** (`rn`) changes one edge's label, as today: remove the edge, add one with the new label. With a plain label that is all it can do (requirement 7 for plain labels: "renaming doesn't rename all copies").
- **Renaming a semantic label** sets the data of its name node. Every edge using the label shows the new name at once and no edge is rewritten (requirement 7 for semantic labels). Concurrent renames are a data conflict on the name node, shown with both versions (batch 2), instead of the two new edges that concurrent `rn` of a plain label leaves (decision 3.1).

### 1.5 System labels

A **system label** is a label node with a fixed NID, like the system nodes, whose name comes from the program: a table maps the NID to a canonical name (used when typing in `ge`, never localized) and to localized display strings (the app). It has no name node and needs no data. Writers refuse to give an ordinary node a name that is a system label's canonical name, and to give a system label a name node; one that arrives from elsewhere is a homonym and is shown by id (4.4).

System labels in version 1:

| NID (to choose) | canonical name | used by |
|---|---|---|
| `<name>` | `name` | the edge from a node to its name node; it grounds the recursion, since its own name comes from the table |
| `<favorites>` | `favorites` | the app's favorites list (recommended, open question 10.4) |
| `<worse>` | `worse` | the app's worse list (same) |

A system label is semantic: written `[favorites]` in a path. Its uses are listed and renamed nowhere (renaming one is refused).

**What stays plain**, with the reasons; each is open question 10.4:

- **The empty label** `""`, which links tag nodes and list nodes to their members. It is written everywhere (`#t/""`), the app already reads list membership under any label, and nothing about it needs localizing (the app shows tag members, not the label). Making it a system label would make `#t/""` read `#t/[""]` for no gain.
- **The date tree's labels** (`2026`, `10`, `26`, `12:34:56.123456789012`). They are values, unbounded in number (one time-of-day label per creation instant), so they cannot be a fixed table; as semantic labels they would cost a label node and a name node per created node. As plain labels they stay exactly as they are; the app may still format them for display, as it already parses them.
- **Labels used as keys**: `file-hashes` (the SHA-256 of a file), `import-urls` (the URL), `sequence-ids`, `file-extensions`, `mime-types`. Each is a value looked up by text, used once or a few times; plain is the right tier.
- **The labels of the system edges** (`origin`, `tags`, `import-dates`, …). They can stay plain; the program reaches those nodes by NID, not by label.
- **Tag names**: see 1.7.

### 1.6 Merging and deleting label nodes

**Merging** (`mg`) moves everything the merged-away node takes part in onto the survivor: edges where it is source or sink, as today, and **edges where it is the label**: each `(s, L2, o)` becomes `(s, L1, o)` (a remove and an add, only for edges the survivor's form lacks, by "commands change only what changes"). The merged-away node's name edges move like any of its edges, so the survivor may end with two name nodes of the same text; that is harmless (both find it, one is shown). The cost is one remove and one add per use: merging two heavily used labels is a large change (an atomic group, decision 6.4). An edge another device adds with `L2` concurrently survives on `L2` (add-wins); since `L2`'s name edge moved, it is shown as `[@L2]` until merged again. A "merged into" forwarding action (decision 3.3, deferred) would remove this; semantic labels make it more valuable, open question 10.6.

**Deleting** a node (`rmnf`) removes its incident edges, node tags and data, as today. Edges that use it as a label are not incident and are not removed by the deletion rule itself. Recommendation (open question 10.5): `rmnf` of a node that labels live edges is refused, saying how many edges use it and offering `label demote` (every use becomes a plain edge with the label's name, 4.6) or `rmnf --and-uses` (removes those edges too). Whatever is chosen, a use another device adds concurrently survives, and the label node then exists with no name and is shown as `[@L]`; so readers must always handle nameless labels.

### 1.7 Tags

Today a tag is `@tags -todo-> T -""-> x`: the tag's name is the plain label of the edge from the tags node. The clarification of requirement 8 said "tag names become ordinary label nodes with names"; the later two-tier requirement says commands create plain labels by default. The design supports either and recommends keeping **tag names plain** in version 1 (open question 10.3):

- a tag edge is one edge, so a semantic tag name renames nothing that renaming the edge would not, and adds no meaning a plain label lacks today;
- concurrent tagging already makes two tag nodes `T1`, `T2` under one name, which the app reads as one tag and writers resolve to the first in code point order (the CLI's `tag` takes the first match; `SQLiteGraphRepository.addTag` takes the first sink); a semantic tag name would add a second level of duplicates (`L1`, `L2` named `todo`) on top.

A user who wants a tag name with meaning (a description, later translations) can make it semantic explicitly (`label promote todo`, 4.6); `#todo` would then need to find both forms (open question 10.3).

### 1.8 Concurrent creation of one semantic label (requirement 4)

Two devices that each create a semantic label named `author` before syncing get two label nodes `L1`, `L2` with one name. Node ids stay random: deriving a label's id from its name would merge them, but the id would no longer match the name after a rename, and a later label of the old name would then collide with the renamed node; it would also break the rule that no command creates a node whose id the user wrote.

**Tags today**, for comparison: two tag nodes of one name are read as one tag by the app (`computeNodeWithTags` maps tag nodes to their label text), and writers use the first in code point order.

**Recommendation: merge by hand, and make the duplicate visible.** Since semantic labels are now created only explicitly, concurrent creation is rare.

- Queries match both: `[author]` is a step along an edge labelled by any node named `author` (4.2), so nothing disappears from listings.
- Commands that must choose one label (`mk`, the destination of `rn` and `cl`, `label rename`) refuse, list both with `[@L1]`/`[@L2]` spellings, and suggest `mg %label(author)`.
- `ls` shows each by id while the name is shared (4.4), and the app shows a duplicate badge with a merge action.

The alternative, picking the first in code point order as tags do, never stops a command, but a user who never merges accumulates uses on both and the eventual merge is larger. Open question 10.7.

## 2. Operation format

The format is not frozen; these changes go in version 1 itself, not as an extension, together with the other decided changes (NFC, creation times, multi-value data, groups, encryption). The shared vectors and the cross-implementation fixtures are regenerated once for all of them.

### 2.1 Edge actions

| Kind | Action | Fields |
|---|---|---|
| 1 | add edge | 1: source (text), 2: plain label (text) **or** 5: label node (text), 3: sink (text) |
| 2 | remove edge | 1: source, 2 or 5 as in add edge, 3: sink, 4: removed tags |

Exactly one of keys 2 and 5 is present; an action with both or neither is invalid. Key 5 must be a NID, like every node field (the spec's rule that node fields are NIDs extends to it); key 2 is any text without U+0000. A plain label written by a version 1 writer is NFC; readers do not check that (a non-NFC label from a bad writer is just a label that typing never finds).

A removal names the edge it removes by both endpoints and the label in the same kind, and kills tags as today; the kind is part of the edge's identity, so a removal of `(s, "author", o)` never kills a tag of `(s, @L, o)`.

Readers that do not know a feature: both keys are part of version 1, so every version 1 reader knows them. If the design changes after the freeze, a new label kind would be a new key on the same action, which the spec's rule for unknown keys handles (the operation is kept, partially decoded, and the action skipped until an upgrade); it is not a field a reader could ignore, so it could not be added any other way.

### 2.2 Add node, remove node

Unchanged.

### 2.3 Set data: inline values

Set data gains one field so that short data (names, but any short data) travels in the operation instead of as a blob:

| Kind | Action | Fields |
|---|---|---|
| 5 | set data | 1: node, 2: blob hash (bytes(32)) or `null` to remove the data, 3: size (uint, with a hash), **4: inline content (bytes)**, plus the "replaces" list of batch 2 |

- Exactly one representation: key 2 `null` (no data), key 2 a hash with key 3 (a blob), or key 4 without key 2 (inline). Anything else is invalid.
- **One form per content:** content of at most T bytes is always inline and longer content is always a blob; an operation that breaks this is invalid. So a value has one encoding, equality of data never depends on how it was stored, and both implementations produce identical bytes. T is open (10.8); 256 bytes covers names with room to spare.
- A name longer than T would be a blob, which a device may not have downloaded (blobs are partially replicated), and requirement 10 wants every label's text on every device. So writers refuse names longer than T; a name node with blob data from a bad writer counts as a name whose text is not available, displayed by id.
- With encryption every operation is encrypted, so inline names are protected exactly as blob contents are (the side effect the owner wanted holds for plain labels too, since operations are encrypted whole).

Inline data is not label-specific: it is the simplest way to have every name everywhere, it applies to any short data (a short note's text), and it removes an object and a request per tiny blob.

### 2.4 Merge rules

Unchanged: add-wins for edges (whatever the label kind), removals kill only observed tags, explicit adds always add, commands change only what changes, data is a multi-value register (batch 2). Every rule in this design is a writer rule (what `mg`, `label rename`, `label promote` write) or a reader rule (how names are looked up and displayed), so convergence is unaffected: the state is still a function of the set of operations.

### 2.5 Shared vectors to add

Add and remove edge with key 5; both keys 2 and 5 (invalid); neither (invalid); key 5 not a NID (invalid); set data inline; inline over T (invalid); blob of at most T bytes (invalid); key 4 together with key 2 (invalid); a seed run re-adding semantic edges; a removal of a plain edge that does not kill a semantic edge's tag with the same text and endpoints.

## 3. Local schema (version 2)

```sql
CREATE TABLE edge (
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  s TEXT NOT NULL,
  lk INTEGER NOT NULL,            -- 0: l is a plain label, 1: l is a label node
  l TEXT NOT NULL,
  o TEXT NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX edge_slo ON edge (s, lk, l, o);   -- outgoing edges of a node
CREATE INDEX edge_los ON edge (lk, l, o, s);   -- edges with a label (tags/foo, uses of L)
CREATE INDEX edge_ols ON edge (o, lk, l, s);   -- incoming edges; names -> labels

-- data: one more column; a version's value is inline or a blob
--   inline BLOB    -- the content when it is at most T bytes, else NULL
-- (hash is kept for every value, computed locally for inline ones, so that
-- equality, data_hash and "never set data to the value it has" stay as they are)
CREATE INDEX data_inline ON data (inline);
```

- The edge set is `SELECT DISTINCT s, lk, l, o FROM edge`. `edge_los` with `lk = 1` lists the uses of a label node, which existence (1.2), `rmnf`'s refusal, `mg` and `label uses` need.
- Node existence adds `OR EXISTS (SELECT 1 FROM edge WHERE lk = 1 AND l = ?1)`; listing nodes adds `UNION SELECT l FROM edge WHERE lk = 1`.
- `data_inline` indexes names by text (6). Its rows are as many as nodes with inline data. A partial index (`WHERE inline IS NOT NULL`) would be smaller, but SQLite then needs the planner to prove the condition from the query; a full index is simpler and the NULLs cost a few bytes each.
- A storage-class trick (plain labels as TEXT, label nodes as BLOB in one column) would save the `lk` column, but it is invisible in the schema and easy to break with a binding mistake; the explicit column costs about one byte per row and index entry.
- No derived name table is needed (measured in 6). One can be added later without a format change, since it is materialized state.

## 4. CLI

### 4.1 Spellings

| form | meaning |
|---|---|
| `author`, `"a b"`, `""` | a step along an edge with this **plain** label, as today |
| `[author]`, `["a b"]` | a step along an edge whose **semantic** label has the name `author` (any node with that name, system labels by their canonical name) |
| `[@N]` | a step along an edge whose semantic label is the node `N` |
| `*`, `regex:"…"` | any edge, of either kind; a regex is matched against a plain label's text and against each name of a semantic label (a nameless one matches no regex) |
| `%label(author)` | directive: the nodes named `author`, as a `+` union of `@N` (`%never` if none), like `%targets` |

`[` is not used elsewhere in the language (only inside regex strings). Inside the brackets the quoting is the label quoting of 1.1 of path-language.md. `~[author]` reverses as any step does. Completion after `[` offers the names of semantic labels (from the name index); after a bare word it offers plain labels and, marked, nothing else.

**Why plain text never means a semantic label** (open question 10.1): with this rule each spelling means one thing whatever else is in the graph. The alternative, "text finds the semantic label of that name if there is one, else it is plain", makes `mk a/author` do different things depending on whether some other device has made `author` semantic, and a `label promote` on another device would silently change what a command line means. It also matches "by default operations create non-semantic edges".

### 4.2 Queries

`[author]` is a step that may take any edge whose label is a node named `author`. Where two label nodes share the name (1.8), it takes edges of both, as `ls c` takes both `c` edges today:

```ge
graph: 0 -author-> 1, 0 -[@L1 author]-> 2, 0 -[@L2 author]-> 3, 0 -[@L3 editor]-> 4
$ ls author
author @1
$ ls [author]
[@L1] @2
[@L2] @3
warning: two semantic labels are named author (@L1, @L2); merge them with mg %label(author)
$ ls [@L3]
[editor] @4
$ ls *
author @1
[@L1] @2
[@L2] @3
[editor] @4
```

(Graph notation for this document only: `[@L1 author]` is the label node `L1` named `author`. Output is illustrative; nothing has been built.)

### 4.3 Construction: `mk`, `tag`, `rn`, `cl`

A plain step creates plain edges, as today. A `[name]` step in a path that `mk` constructs (and in `tag`'s first path, and as the last step of an `rn`/`cl` destination) needs one label node, chosen by requirement 3:

- **no node has the name**: `mk` creates a label node with a new random id and its name node, as part of the same operation, and uses it (four actions: the label's add-node, the name edge, the name node's inline data, and the edge itself);
- **exactly one**: it is used;
- **several**: the command refuses and lists them, like an ambiguous `mk`:

```ge
graph: 0 -[@L1 author]-> 1, 0 -[@L2 author]-> 2
$ mk x/[author]
The label [author] names 2 nodes; nothing was changed. Write the one to use,
    or merge them with mg %label(author).
  use: mk x/[@L1]
  use: mk x/[@L2]
```

`[@N]` must name an existing node (a written id is never created, as for `@N`); a `[@N]` that names a node without a name is allowed (it is a label by id).

The choice is made per name before the walk, not per walk: the label a name denotes does not depend on where the step is. So `mk` has no new kind of ambiguity in its walk list; a name is either resolved or the command refuses.

`rn a [z]` turns one plain edge into a semantic one (and `rn [z] a` back); `rn a z` keeps renaming one plain edge. `dd l` and `text l …` take a label: both accept `[name]` and `[@N]` as well.

### 4.4 Output

`ls` and the edge lists (`+`/`-` lines, `--dry-run`) write a label as a path writes it, so that it can be typed back:

- plain: as today (`author`, `"a b"`);
- semantic with a name that no other node has: `[author]`;
- semantic whose name another node shares, or with no name, or whose name is a conflict: `[@L]` (the name, when there is one, follows in the warning);
- system label: `[favorites]`.

The edge lines of a change write `-[author]->` for a semantic label, so `+ 0 -[author]-> 1` and `+ 0 -author-> 1` are told apart.

### 4.5 Navigating to label nodes

A label node is an ordinary node: `cd %label(author)`, `ls %label(author)/*` (its own edges, including `[name]` to its name node), `at %label(author) desc …` to describe it. `nid` at a label node prints its id. From an edge to its label: `ls` shows `[@L]` on request (`ls --label-ids`), and `resolve` shows label ids in its debug output.

### 4.6 The `label` command

| command | does |
|---|---|
| `label new <name>` | creates a semantic label with that name; refused if a node has the name, or it is a system label's name |
| `label rename <[name] or [@N]> <new>` | sets the name node's data to `new` (NFC); refused when another node has `new` (merge instead), when `new` is a system label's name, when the label is a system label, when it has several names (say which: `label rename [@N]` of the name node, open question 10.2), and when longer than T |
| `label promote <plain>` | every plain edge with that label becomes an edge with the semantic label of that name (created if none; refused if several); writes one remove and one add per edge |
| `label demote <[name] or [@N]>` | every edge using the label becomes a plain edge labelled with its name (refused for a nameless or conflicted label); the label node stays |
| `label uses <[name] or [@N]>` | lists the edges that use the label |
| `label list [regex]` | lists semantic labels: id, names, number of uses |

Promote and demote are whole-graph rearrangements: they write only the edges that end up different, and a large one is an atomic group (decision 6.4). An edge another device adds with the old form concurrently survives, and shows next to the converted ones (`author` beside `[author]`); running the command again converts it.

Merging is `mg` (1.6): `mg %label(author)` merges the duplicates and rewrites the uses. The survivor rule is `mg`'s (the first node of the first argument, or `--keep`). A system label survives any merge.

### 4.7 Node-file graphs

Node files store labels as text (`{"t": …, "n": …}`), so they have only plain labels. Recommendation (open question 10.9): on a node-file graph `[…]` matches nothing in a query and is refused in a construction (`semantic-labels-need-sqlite`), and the `label` command is refused. The alternative, an encoding of semantic labels in node files, keeps both backends equal but adds a node-file format change and damage cases for a backend that is being replaced.

## 5. App

- **Model.** `EdgeLabel` becomes an enum: `.plain(text)` or `.node(NID)`, equal and hashed by kind and value (plain text by UTF-8 bytes, as today). `GraphRepository.insertEdge`/`deleteEdge` take an `EdgeLabel` instead of a `String`. GraphKit's `GraphEdge` gets the label kind; `GraphStore` reads and writes it.
- **Display.** A plain label shows its text, as today. A semantic label shows its name, resolved through a label-name cache (6); a system label shows its localized string from the program's table; a nameless label shows a short id; a label with several names shows the first by code point order; a duplicate name shows a badge whose action merges. Semantic labels are visually marked (a small glyph or tint) so that `author` and `[author]` are not confused.
- **Grouping.** Children are grouped by label identity, not by display text: a plain `author` group and a semantic `[author]` group are two groups, next to each other.
- **Sorting.** By display text in code point order (localized text for system labels), then plain before semantic, then by label id; that gives a total order, which `isSufficientForCompleteSort` needs. A rename re-sorts, since the order is by the name.
- **Creating edges.** Typed text creates a plain label. Choosing an existing semantic label (from a list filtered by the typed text, marked as semantic) uses it. A "make semantic" action on a label promotes it (`label promote`).
- **A label's screen.** Tapping a semantic label opens the label node like any node (name, description, edges), with its uses as a list and rename and merge actions.
- **Favorites and worse.** If they become system labels (recommended, 10.4), `ChildList.label` becomes the system label (`.node(<favorites>)`), and `SQLiteGraphRepository.set` writes `parent -[<favorites>]-> list node`. Reading counts plain `favorites`/`worse` edges too until migration has converted them (7), or always if old devices may still write them. The list node's links to children stay plain `""` (any label counts, as decided).
- **Tags.** Unchanged while tag names stay plain (`computeNodeWithTags` reads the label of `@tags -?-> T`). If they become semantic (10.3), the tag's name is the label's name, and the reader treats a plain and a semantic label of one name as one tag, as it already treats two tag nodes of one name.
- **Timestamps.** The date tree stays plain, so `computeNodeWithTimestamp` is unchanged.

## 6. Caching and indexes

Plain labels cost nothing new: they are read from the edge rows as today, so listing, path resolution and completion over plain labels keep their current cost (the 1.1 s `ls` of 3,000 children is not label lookup today and is not made worse).

Semantic labels need two lookups, both through existing indexes plus `data_inline`:

- **label → names**: `edge_slo (s = L, lk = 1, l = <name>)` gives the name nodes, `data` (primary key) their inline text;
- **name → label nodes**: `data_inline (inline = text)` gives the nodes with that text, `edge_ols (o = N, lk = 1, l = <name>)` the nodes they name. The join must start from `data` (SQLite chose the other order without `ANALYZE` and scanned every name edge; write it with `CROSS JOIN` or run `ANALYZE`).

**Measured** (Python's `sqlite3` on this Mac, a database of 20,000 semantic labels with names and 200,000 other edges, a node with 3,000 children, times per query including Python's per-row overhead; script in `exp/bench.py`):

| query | 50 distinct labels among the children | 3,000 distinct labels |
|---|---|---|
| children with label ids only (today's query) | 1.1 ms | 0.9 ms |
| children joined with their labels' names in one query | 3.2 ms | 4.7 ms |
| children, then one name lookup per distinct label | 1.5 ms | 23 ms |
| children joined with a derived `(node, name)` table | 1.9 ms | 1.8 ms |
| name → label nodes, through `data_inline` and `edge_ols`, data first | 0.009 ms | |

So resolving names in the listing query costs a few milliseconds even with every child under a different label, and a name lookup when typing is microseconds. No derived name table is needed; it would save about 3 ms in the worst case, at the price of maintenance code in both implementations (every apply that touches a `<name>` edge or a name node's data). It stays an option that needs no format change.

**Caches (requirement 10).** Semantic labels are few, created explicitly, so the caches are small:

- `ge`: one in-memory map per run, label NID → names (and name node → label), filled on first use; dropped when `PRAGMA data_version` moves between commands. Within a command the map is consistent with its transaction.
- The app: one map per repository, label NID → names, filled when a label is first displayed. An entry is dropped when a change touches the label node or one of its name nodes: `GraphChange.nodes` already lists touched nodes; the store adds the label node of every edge it touches, and the map keeps name node → label so that a set-data on a name node finds its entry. An external change drops the map (as it refreshes every watch today). Completion and the label picker read `label list` from the database.
- System labels' names come from the table and are never looked up.

**Index costs.** `edge` and its three indexes gain the `lk` column (about one byte per row and entry). `data_inline` adds one entry per node with data (the inline bytes and the node id for inline values, a NULL for blobs). Plain labels are stored as today: in each of the four copies of an edge row. Measured with 200,000 edges (`exp/intern.py`): short shared labels cost 248 bytes per edge as text and 219 interned as integers (12% less); unique 21-byte labels 298 against 262. Interning locally is possible later as materialized state, but the saving is small and it is not part of this design.

**Interning and blobs**, briefly, since the owner wondered: content-addressed blobs do not intern labels. Labels are not blobs; plain labels are in the operations (each add-edge action carries its label text; an action with the label `author` is about 39 bytes, 7 of them the label), in the edge rows and indexes, and in every segment of the history kept forever in the bucket. Making a label a blob would replace the text with a 32-byte hash plus a size (more than most labels), add an encrypted, padded object per distinct label, and make labels subject to partial replication. A semantic label is interned by construction: its uses carry a 12-character NID and the text is stored once, in the name node. Compressing segments before encryption would intern repeated text in the bucket without a format change to actions; that is the compaction question already open (a codec dependency).

## 7. Migration

Nothing real has been written in the operation format, so migration concerns graphs, not operations.

- **Node-file graphs → SQLite** (`ge --import-node-files`): every label is imported as a plain label (normalized to NFC, as already decided). Same text, same label: plain labels are equal by text, so requirement 2's "same text gets the same label node" now holds for free in the plain tier.
- **Current SQLite graphs** (schema 1 → 2): `ge` and GraphKit migrate in place with `maintenance = 'migrating'`: add `lk = 0` to every edge row, rebuild the three indexes, add `data.inline` (filling it for data of at most T bytes, whose blobs are read; one not downloaded stays a blob row locally until it is downloaded or re-seeded), add `data_inline`. Local graphs keep their tags.
- **Synced graphs**: the format changes, so the old operations are not readable by new programs. Since every operation so far is test data, the recommendation is the same as for encryption: discard development buckets, migrate each database as a local graph, and switch one device to synced again (others join). A graph that must keep its history would need a re-seed under a new graph id.
- **Favorites and worse** (if they become system labels, 10.4): the migration rewrites every plain `favorites`/`worse` edge to the system label. The question is whether those texts are used only by the app's lists in the owner's graph; if not, convert only edges whose sink is a list node (a node whose outgoing edges are all `""`).
- **Promoting at migration** (open question 10.10): requirement 2 can still be honoured for chosen labels, by running `label promote` for a list of texts after the import (`--promote author,editor`). The design recommends promoting nothing by default.

## 8. Multilingual sketch (requirement 5, not built in version 1)

- A label node has one name node per language: `L -[name]-> N_en` ("author"), `L -[name]-> N_de` ("Autor"). Each name node says its language with an edge `N -[<language>]-> X`, where `<language>` would be a new system label and `X` a node for the language (named by its BCP 47 tag, `de`); a name node without a language is language-neutral.
- Display picks the name whose language comes first in the user's preferred languages, then a neutral name, then the first in code point order (the version 1 rule, so version 1 readers show something sensible for a multilingual label).
- Typing finds a label by any of its names in any language; a name that two labels have in different languages is ambiguous for construction as in version 1. Restricting lookup to the user's languages is a possible refinement.
- `label rename` renames the name in the current language (in `ge`, a `--lang` option); adding a translation is adding a name node.
- What version 1 must already do for this to work, and does: allow several names per node (1.3), display a deterministic one, find a node by any name, and treat names as ordinary nodes that can have edges. Nothing in the format changes: languages are ordinary edges with a new system label, which an old reader shows by id.

## 9. How each requirement now reads

1. **A label node is an ordinary node**: holds for semantic labels (1.2).
2. **Same label shared; migration gives same-text labels one label node**: plain labels with one text are one label by definition; semantic labels are shared by construction. Migration creates no label nodes unless the owner lists labels to promote (10.10).
3. **Typing a label text**: applies to the semantic spelling `[name]`: none → created, one → used, several → refused (4.3). Plain text typed creates or finds a plain label, as today (4.1, 10.1).
4. **Concurrent creation**: rare now; queries see both, constructions refuse, merge by hand with `mg` (1.8, 10.7).
5. **Multilingual**: room checked (8).
6. **Inline name text**: a generic inline form for short data (2.3); the name node behaves as having data.
7. **Renaming renames every use**: for semantic labels (`label rename`); `rn` of a plain label renames one edge, as today (1.4).
8. **Special labels**: system labels with program-defined, localizable display (`<name>`, and recommended `favorites`, `worse`); the empty label and the date tree stay plain (1.5, 10.4). Tag names: plain recommended, against the earlier clarification (1.7, 10.3).
9. **Migration**: 7, with choices in 10.9 and 10.10.
10. **Every label text everywhere**: plain labels are in operations; names are inline and writers keep them inline (2.3); caches in 6.

## 10. Open questions for the owner

1. **Does plain text ever mean a semantic label?** (a) Never: `author` is always plain, `[author]` always semantic (recommended: each spelling has one meaning, independent of the rest of the graph and of other devices). (b) Text means the semantic label of that name when exactly one exists, else plain: shorter to type once a label is semantic, but `mk a/author` then changes meaning when any device promotes `author`, and plain and semantic edges of one text mix silently.
2. **Deliberate homonyms.** Should two semantic labels be allowed the same name on purpose (`bank` the institution, `bank` of a river)? Recommended: no (`label new` and `label rename` refuse a used name); homonyms arise only concurrently and are shown as duplicates to merge. Allowing them means a disambiguation shown with the name (a description), and typing `[bank]` always refusing in constructions.
3. **Tag names: plain or semantic?** Plain (recommended: no gain for a one-edge name, avoids a second level of concurrent duplicates) or semantic (the clarification's words; the tag's name gains a description and translations). If semantic, does `#todo` look up a semantic label named `todo` from the tags node, and do plain tag names still count?
4. **Which labels are system labels?** Recommended: `<name>`, `favorites`, `worse`. `""` and the date tree stay plain (1.5 has the reasons: `""` would read `[""]` everywhere; the date tree's labels are unbounded values). Alternatively `favorites`/`worse` stay plain too, and the app only localizes the display of those texts through its table, which needs no migration; the cost is that a user's own plain `favorites` edge is taken for the list. Also: should the date tree, as decision 4.4 anticipates, eventually leave the stored graph for a typed creation-time table, in which case its labels stop mattering here?
5. **Deleting a label node that edges use**: refuse with `label demote` / `rmnf --and-uses` offered (recommended), delete the uses silently with the node, or leave the uses (shown by id).
6. **Merge forwarding (decision 3.3)** becomes more valuable: merging two label nodes rewrites every use, and a use added concurrently on the merged-away label is left behind. Keep it deferred, or design it with this change?
7. **Concurrent duplicates**: refuse in constructions until merged (recommended, the owner's lean), or use the first in code point order as tags do.
8. **T, the inline threshold**: 256 bytes (recommended) or another value; and whether inline data applies to all short data (recommended, one rule) or only to name nodes.
9. **Node-file graphs**: plain labels only, with semantic forms refused (recommended), or a node-file encoding of semantic labels; and, behind that, whether node-file graphs stay editable at all once SQLite graphs exist.
10. **Promote at migration**: none (recommended), or a list given at import.
11. **The `lk` column versus a storage-class encoding** in the local schema: an implementation choice, raised only because it is visible in the spec.

## 11. Problems found in the existing spec and code that this design depends on

- **The spec lags the decision log.** `docs/storage-sync.md` still says labels are never normalized (decision 1.2 normalizes them to NFC), that node data is last-writer-wins (batch 2: multi-value register with a "replaces" list), and that there is no client-side encryption (decided for version 1). This design relies on NFC (names and typed text compare exactly after NFC), on the multi-value register (concurrent renames as a data conflict) and on encryption (names in operations are protected); the spec should take those decisions before this one is written in.
- **"Every node field in an operation must be a NID"**: the label field was text; it is now text or a NID by key. The spec's data-model paragraph and its rule on node fields need rewording.
- **Node existence and deletion** in the spec name only endpoints; both need the label case (1.2, 1.6), and "deleting a node is one operation with a remove-edge action for every live incident edge" needs to say whether uses count.
- **`mg` moves only incident edges** in both implementations (`mergeNode`); it must also move uses, or merging label nodes leaves the uses on the merged-away node.
- **The CLI's types already allow this**: `Edge t`, `Node t` and `GraphMetadataEditing' t` take the label type as a parameter (instantiated at `Text`), so a `Label = Plain Text | Semantic NID` type can be threaded through; the path language's `Transition` and `GetNodeEdges`-by-label take `Text` and need the new step forms. Node files stay at `Text`.
- **Date-tree and tag readers match labels by text**: `Models.Augmentation.Timestamps` walks `~regex:"…"` steps and `Models.Augmentation.Tags` reads the label of `@tags -*-> T`; the app's `computeNodeWithTimestamp` and `computeNodeWithTags` do the same. They keep working only because the date tree and tag names stay plain; if either becomes semantic, these readers need the name lookup.
- **App APIs are text-only**: `GraphRepository.insertEdge(from:to:via: String)`, `EdgeLabel` (a text wrapper used as dictionary key in `Node.outgoing`), `ChildList.label`, and GraphKit's `GraphEdge.label: String`.
- **Partial index pitfall**: SQLite chose to scan all name edges for the name → label lookup unless the join starts from `data` (6); both implementations need the query written with the order fixed or `ANALYZE` run.
- **The system edges' labels and the CLI's `systemEdges`/`SQLiteGraphRepository.systemEdges`** are plain and stay plain; if any becomes a system label, both copies of that list change together (they are already duplicated across the two implementations).
