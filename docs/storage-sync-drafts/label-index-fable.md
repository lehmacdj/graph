# A label index: plain labels redesigned (fable draft)

Status: design draft for the owner, 2026-10-30, of the proposal made the same day ("a node that acts as an index when trying to look up a label by text … semantic labels can be in it … a separate plain-labels node with a plain membership edge"). Nothing is built. It builds on the decided labels design as the decision log records it (every label is a node; plain labels have their text as data, immutable, matched by hash; semantic labels are any other node used as a label, named by name nodes; system labels have fixed ids and are named through the system node hierarchy; `mg` leaves a `merged-into` stub). Where this draft changes a recorded decision, section 4 says which and gives the new answer. Examples are proposed output and were not run. `I` stands for the index node and `PL` for `plain-labels` throughout; `P` is a plain label node, `L` a semantic label node, `N` a name node, `S` a system label.

## 0. Summary

- **One index node, `label-index` (`I`), holds every label that a typed text can find**, each as an edge labelled by the label itself and pointing at it: `I -P-> P` for a plain label, `I -L-> L` for an indexed semantic label, `I -S-> S` for each system label the program knows. A typed text `t` names exactly the labels `X` with a live entry `(I, X, X)` whose text or name is `t`: a plain label by its data, a semantic label by the data of its name nodes, a system label by its hierarchy name. The path `@label-index/t` is that lookup, and `ls @label-index` lists everything that typing can reach.
- **`plain-labels` (`PL`) only marks kind**: `PL -.-> P` (the member label, an ordinary membership edge) says that `P` is a plain label, so its data is its text and never changes, it gets no name node, `mg` drops the marker rather than moving it, and plain labels with one hash count as one label. The decided self-labelled membership edge `PL -P-> P` moves to the index.
- **A semantic label is found by its name only while it is indexed.** Indexing is an ordinary edit, `mk @label-index/*@L/@L`, and un-indexing `rm @label-index/*@L`; nothing indexes a semantic label on its own. Until it is indexed a semantic label is used by id (`author@L`, `*@L`), matched by `*` and regexes, and written `author@L` in every listing, so that output still reads back to what it showed. Renaming a semantic label (editing its name node) changes nothing in the index.
- **Writes:** a new plain text costs 4 actions instead of 3 (one more edge, about 45 bytes of operation and 250 bytes locally per distinct text; about 5 MB of operations and 25 to 30 MB locally more on the owner's `pictures` graph, until the date tree is redesigned). Indexing a semantic label is one edge, once. Lookup stays a hash and 3 to 6 index probes.
- **What it buys:** typing finds only what was deliberately made findable. Under the decided design the moment any node named `author` is used as a label, `mk x/author` everywhere means that node (answer 3); names are a general mechanism, so naming a note and linking through it once would hijack a plain text graph-wide. With the index that switch is an explicit step, homonyms can coexist with one of them "the" typeable one, and the plain marker becomes an ordinary membership instead of a self-labelled edge with a special rule.
- **What it costs:** one more edge per plain label that every writer must keep beside the marker, a damaged state to report (plain, not indexed), one more step before a semantic label is typeable, and `ls @plain-labels` turning into a list of `.` lines.
- Recommendation: adopt it in the form of section 1 (every plain label indexed), with the alternative of section 8.1 (plain labels found through `plain-labels` alone, the index only for semantic and system labels) as the fallback if the per-label cost or a short catalogue listing matters more.

## 1. The model

### 1.1 Nodes

Two system nodes, both with fixed ids and hierarchy edges from `system-nodes` labelled by fixed-id plain labels as every system node is (answer 8):

| node | holds | who writes into it |
|---|---|---|
| `label-index` (`I`) | one self-entry `(I, X, X)` per label that typed text may find: every plain label, the indexed semantic labels, the system labels the program knows | writers creating a plain label; the user indexing a semantic label; programs ensuring system labels |
| `plain-labels` (`PL`) | one membership edge `(PL, member, P)` per plain label | writers creating a plain label only |

The member label (`.`) is the decided system label for "is in"; nothing new is needed for it.

### 1.2 Edges and what each means

| edge | meaning | written by |
|---|---|---|
| `(PL, ., P)` | `P` is a plain label: its data is its text and is never set again; it gets no name node; plain labels with one data hash are one label; `mg` drops this edge rather than moving it | the writer that creates `P` (ensure write) |
| `(I, P, P)` | `P` is findable by typing its text | the same writer, in the same operation |
| `(I, L, L)` | `L` is findable by typing any of its names | the user (`mk @label-index/*@L/@L`), explicitly |
| `(I, S, S)` | the system label `S` is findable by its hierarchy name | every program, when it ensures the system nodes (ensure write, fixed ids on both ends) |
| `(L, name, N)`, `N`'s data | a name of `L`; unchanged from the decided design | the user, by hand |
| `(system-nodes, H_x, X)` | the hierarchy; unchanged | programs |

An entry whose label and sink differ, `(I, X, Y)` with `X ≠ Y`, means nothing and is reported as damage (section 5.9); writes under `@label-index` by path are refused unless they have the self shape (section 5.2). An index entry and a plain marker are not uses of the label: a plain label nobody uses labels only its own entry, and listings of a label's uses leave entries out (`edge_los` with `l = X`, minus the row with `s = I`).

A node's label kind is still decided at each read: a member of `PL` is plain; a node in the program's table is system; anything else used as a label is semantic. Being indexed is a second, independent property that any node may have, so a nameless node may be indexed (it is found by nothing until named) and a node nothing uses as a label may be indexed (it exists as the entry's endpoint, and the next `mk x/author` uses it).

### 1.3 The lookup

For a typed text `t` (NFC, hash `h = BLAKE3(t)`), **`Lookup(t)` is the set of nodes `X` with a live entry `(I, X, X)` such that `t` is one of `X`'s texts**, where the texts of a plain label are its data, the texts of a system label are its hierarchy names, and the texts of any other node are the data of its name nodes (its own data is not a name). Plain labels in the result with one hash count as one label, as decided. Mechanism, with no new table:

1. `SELECT n FROM data WHERE hash = h` (the existing `data_hash` index): the nodes whose data is `t`: plain label nodes, name nodes, and the fixed-id hierarchy labels.
2. For each such `n`: if `(I, n, n)` is live (one point probe on `edge_slo`) and `n` is a plain label (`(PL, ., n)` on `edge_ols`), it is a plain result. The labels `n` names are `SELECT s FROM edge WHERE o = n AND l = name` (`edge_ols`); each with a live `(I, L, L)` is a semantic result. If `n` is a hierarchy label, the system node its hierarchy edge points to is a system result when `(I, S, S)` is live (or always, open question 2).
3. The missing-text cases are as in v3: a label whose text or name has not arrived has no row with hash `h` and is found by nothing; one whose long text is a blob not downloaded still has its hash and is found.

Cost: one hash, one `data_hash` probe, then 2 to 3 point probes per candidate; 10 to 30 µs for a word with one candidate, against the 5 to 8 µs measured for the decided two-probe lookup. A node with 100,000 entries in `I` is never scanned: `excludedLargeSystemNodes` gains `I` and `PL`, so the tag and timestamp augmentations' reversed `~*` steps do not walk into them from a label node.

Equivalently, `Lookup(t)` is what the path `@label-index/t` reaches, and the definitions agree: the step `t` from `I` follows the entries whose label is in `Lookup(t)`, which are exactly `(I, X, X)` for `X` in it.

## 2. Queries, constructions, display

### 2.1 Queries

A literal step `t` matches an edge whose label is in `Lookup(t)`. An edge labelled by an un-indexed semantic label is matched by `*`, by `*@L`, by `t@L` (where `t` must be one of `L`'s names; this is a typo check, not an index check), and by a regex over its display texts (open question 3), but not by its bare name. System labels: typing `description` finds the system label (indexed by the program) and any plain label with that text, as the decided design does; the preference for the non-plain one in constructions (label-types question 6) stands.

Regex and `*` steps test the edges present at a node and the display texts of their labels (a plain text, every name of a semantic label, the hierarchy names of a system label), whether or not the label is indexed. So `ls regex:"^author$"` finds an un-indexed `author@L` edge that `ls author` does not. The alternative, a regex that tests only indexed names, is open question 3.

### 2.2 Constructions

A literal step `t` that must create an edge (the walk did not follow an existing one) chooses from `Lookup(t)`: exactly one non-plain label (semantic or system) is used; several non-plain labels are refused as ambiguous, listing each as `t@N` with its description's first line, its number of uses, and the note that `rm @label-index/*@N` makes the bare text stop meaning it; none gives the plain label with that hash, created if there is none. This is answer 3 with "indexed" added. `t@N` and `*@N` use `N` whatever the index says.

Making a semantic label that a bare text finds is therefore three ordinary edits: make the node, give it a name node, index it; each can be done on its own and in any order. Until the last one, `mk x/author` keeps creating plain `author` edges and the label is used as `author@L`, so adopting a label never changes the meaning of existing scripts by surprise.

### 2.3 Display

A listing writes each label by the shortest spelling that reads back to exactly that label in that listing:

| label | written |
|---|---|
| the member label | `.` |
| a plain label | its text (quoted when needed); plain labels of one hash are one label |
| an indexed semantic or system label | its code-point-first name or hierarchy name; `t@N` when another label in the listing shares the text and is not the same plain text (the decided homonym rule) |
| **an un-indexed semantic label** | **always `t@N`**, since `t` alone would not find it |
| a label whose text is missing or that has no name | `*@N` (`ge`); the full id in grey in the app (answer 19) |

So output is always typeable back, which the decided design promises and which the index would otherwise break. Completion offers the labels of the node's edges the same way: an un-indexed label as `t@N`. `ls @label-index` lists `author @P`, `author@L @L`, `member @M`, …, one line per findable label; `ls @plain-labels` lists `. @P` lines, which nothing reads by eye (the readable listing moved to the index).

### 2.4 Examples

```ge
graph: 0
$ mk x/author
created 4 new nodes and 6 new edges
+ 0 -x-> O8OhMSVtjevt
+ O8OhMSVtjevt -author-> DQ1KCJgauHiV
+ label-index -author-> sYumkceKpoAh
+ label-index -x-> Pqf7kGOdKJIr
+ plain-labels -.-> Pqf7kGOdKJIr
+ plain-labels -.-> sYumkceKpoAh
```

Two of the four nodes are the plain labels for `x` and `author`; each costs a marker and an entry (the data is not an edge and shows no line). The bookkeeping lines are twice as many as in the decided design; hiding them behind a flag is a listing concern.

```ge
graph: 0 -x-> 1, 1 -author@5-> 2        (5 is the plain label "author")
(L is a node with a name node N whose data is "author", made by hand; nothing uses it yet)
$ mk x/author/w; ls x/*
author @2
author @7
$ rn x/author/@7 x/author@L; ls x/*
author @2
author@L @7
$ mk @label-index/*@L/@L
+ label-index -author-> L
$ ls x/*
author@000000000005 @2
author@L @7
$ mk x/author/z; ls x/author
author@000000000005 @2
author@L @7
author@L @9
```

Before the index entry, `author@L` is spelled with its id in every listing and `mk x/author` creates plain edges; after it, `author` means `L` in constructions (one non-plain label with the name), and the listing with both labels shows both ids, as the decided homonym rule does.

## 3. What is written when

### 3.1 Per command

| command | actions, when the labels exist | when a plain text is new |
|---|---|---|
| `mk x/author` (edge only) | add-node for the new sink, add-edge | plus add-node `P`, add-edge `(PL, ., P)`, add-edge `(I, P, P)`, set-data `P` (inline up to 1 KiB): 4 instead of 3 |
| `rn x/author writer` | remove, add | plus 4 for a new plain `writer` |
| `tag #t p` | as `mk`; `t` is plain; the member edge | plus 4 for a new tag name |
| `mk @label-index/*@L/@L` (index) | add-edge `(I, L, L)`, an explicit add (a fresh tag even if an entry exists, decided rule) | — |
| `rm @label-index/*@L` (un-index) | remove-edge listing the observed tags | — |
| renaming `L` (editing `N`'s data) | set-data `N` with its replaces list | nothing in the index |
| `mg L2 L1` | the decided copy plus the stub; `(I, L2, L2)` is rewritten to `(I, L1, L1)` as every edge touching `L2` is (added only if missing); `(PL, ., P2)` of a plain `P2` is dropped, not moved, and so is `P2`'s text data (extension of the decided rule: a plain label merged into anything else loses marker, entry and text; its uses move) | — |
| `rmnf L` | removes `L`'s incident edges (marker, entry, name edges) and the edges it labels (answer 4) | — |
| `rmnf` of a name node `N` | `L` loses that name; the entry stays; with no name left `L` is indexed and found by nothing, shown `*@L` | — |
| opening a graph | ensure writes: the two nodes, their hierarchy edges, and `(I, S, S)` for each system label the program knows (quiet when present) | — |
| import of node files | per distinct text: the 4 actions; `favorites`, `worse`, `description` edges go onto system labels (R4); `""` becomes the plain empty text, indexed | — |

Deleting a label by hand in the app: not built; the same rules.

### 3.2 Concurrent edits from several devices

Everything is edges and data, so the decided merge rules (add-wins edges, the multi-value register) settle every case; the table is what a user sees afterwards.

| device A | device B, concurrently | result after sync |
|---|---|---|
| creates plain `author` (`P1`) | creates plain `author` (`P2`) | two indexed plain labels with one hash: one label everywhere; `mg` folds them by hand (decided) |
| indexes `L1` named `author` | indexes `L2` named `author` | both findable; constructions refuse `author` as ambiguous until one is un-indexed or they are merged. Same as the decided homonym case, but now with a remedy short of merging |
| indexes `L` | un-indexes `L` (removing the tags it saw) | indexed, if A's add was not among the tags B saw (add-wins); B un-indexes again |
| indexes `L` | renames `L` (`N`'s data) | indexed under the new name; the entry carries no text |
| renames `L` to `writer` | renames `L` to `editor` | a data conflict on `N` (batch 2); `L` is found by either version while it lasts (every live version's hash counts, as decided for conflicted texts) |
| `rmnf L` | adds `x -L-> y` | `L` survives as the label of that edge, nameless and un-indexed, shown `*@L` (as decided) |
| `rmnf L` | indexes `L` | `L` survives as the endpoint of the entry: indexed, nameless, found by nothing; `rm @label-index/*@L` finishes the delete |
| `mg L2 L1` | indexes `L2` | the entry `(I, L2, L2)` lands on the stub `L2`, which then "has reappeared" (decided 3.3) and is reported with an offer to finish the merge, which moves the entry to `L1` |
| `mg P2 P1` (plain, one text) | adds `x -P2-> y` | the use survives on the stub `P2` (reported, as decided); nothing about the index changes |
| creates `L` with name and entry in one operation | uses `L` on another device, whose operation arrives first on C | on C `L` is nameless and un-indexed until A's operation arrives (the v3 gap); typed `author` meanwhile creates a plain `author`, and once `L` arrives `author` means `L` in constructions (one non-plain label) while existing plain edges still match it in queries |

No case needs a rule beyond the decided ones. The one new surface is that an index entry of a merged-away label lands on its stub, which the stub rule already covers.

## 4. Decisions this changes

1. **"A plain label node is a member of `plain-labels` through an edge labelled by itself" (owner, 2026-10-30).** New answer: membership is the ordinary `PL -.-> P`; the self-labelled edge is the index entry `I -P-> P`. `ls @plain-labels` no longer lists plain labels by text (`ls @label-index` does), and `@plain-labels/foo` is no longer the lookup (`@label-index/foo` is, and it also returns the indexed semantic labels of that name, which is the right answer to "what does `foo` name"). The three rules of that bullet move: "an edge `PL -P-> R` with `R ≠ P` makes nothing plain" becomes "an entry `(I, X, Y)` with `X ≠ Y` finds nothing"; "`mg` drops a merged plain label's membership edge rather than moving it" stands for the marker and extends to the text data, while the index entry moves like any edge; "the membership edge is not a use" holds for both edges.
2. **Answer 3 (2026-10-29): a bare text matches every label with that text or name, of every kind, and a construction uses the one semantic label it names.** New answer: every *indexed* label; plain labels are always indexed, semantic labels when the user indexed them, system labels when the program did. Constructions choose among indexed non-plain labels; the ambiguity message gains the un-index hint.
3. **Answer 2 (homonyms allowed; finding and reusing matters more than making).** Unchanged in substance; the index is the finding mechanism, and it adds a third way out of a homonym besides merging and typing ids: index only the one meant for typing.
4. **Follow-up "what makes a node a semantic label: being used as one".** Unchanged; "indexed" is a separate property. A semantic label may now be used and un-indexed, which the decided design had no notion of; its spelling in output is `t@N`.
5. **Answer 8 (keep today's hierarchy, plain fixed-id labels on its edges).** One more system node (`label-index`) with a hierarchy edge and a fixed-id plain label for its name; the system labels get entries in the index, written by programs. Answer 16's naming of an unknown system label by its hierarchy edge is unaffected; its entry arrives with the newer program's other ensure writes and makes it findable on older devices by that name.
6. **The output rule "`ls` shows the id only where one listing has two labels with one text".** Gains: an un-indexed semantic label is always shown with its id.
7. **Completion (owner, 2026-10-29: scan the node's edges).** Unchanged mechanism; un-indexed labels are offered as `t@N`.
8. **3.3 (`mg` leaves a stub).** Unchanged; one more thing that can land on a stub (an entry), covered by the "stub with anything besides its `merged-into` edge" rule. `mg` of a plain label into a non-plain one should also drop the plain label's text data, not give it to the survivor as today's data rule would (the survivor takes the one data value among the merged nodes); this is a gap in the decided design that the index does not create but makes more visible, since `mg P L` is the bulk adoption path.
9. **Path language law 4.5 ("`*` is the `|` of all labels").** Still true with each label written so that it names it: for an un-indexed label the side is `*@L`, not its bare name. The text of the law needs that clause.
10. **Spec: "writes that only ensure a fact exists stay quiet".** The marker and entry of a new plain label and the system labels' entries are ensure writes; the user's index command is an explicit add. No change to the rule, one more instance of each.
11. **The label-types draft**: section 5.4 below. Nothing in the operation format or the schema changes.

Decisions checked and unchanged: 1.3 node existence (an entry's endpoints exist; "is the label of a live edge" stays), 1.4 add-wins, batch 2 (names are data), question 1 (duplicates counted as one by hash), question 9 (unused plain labels kept; they now keep two edges), answers 5, 13, 15, 17 and 19 (inline limit, fetching, waiting, `mk` next to unknown labels, the app's display), R3 (names are name nodes, not plain labels: the index entry carries no text, so nothing couples a name to a plain label, and multilingual names work by adding name nodes), the stub rule, trimming.

## 5. Effects by area

### 5.1 Path language

- Syntax: nothing new. `@label-index/t` and `*@L` are existing forms.
- Meaning: a literal step denotes `Lookup(t)` (section 1.3) instead of "every label with that text or name". `*`, regexes, `t@N`, `*@N`, `.` are unchanged. Law 4.5 gets the clause of item 9 above. The documentation of 2.6 (`#t`, `tag` writes `""`) was already due to change for `.`.
- Writes under `@label-index` by path: allowed only in the self shape, `mk @label-index/*@X/@X` (the step by id, the sink tested to be the same node), and `rm @label-index/*@X`. Any other construction under it (`mk @label-index/foo`, which would make `(I, P_foo, new)`) is refused: "an index entry is a label pointing at itself; to make `foo` findable, index the label node: `mk @label-index/*@N/@N`". Writes under `@plain-labels` by path stay refused.

### 5.2 `ge` commands

- `mk`, `tag`, `text`, `dd`, `rn`/`cl` destinations: literal resolution as in 2.2; one more action per new plain text; two bookkeeping `+` lines per new text instead of one.
- `rn x/author author@L` (adopt one edge) and `at … rn author author@L` (several): unchanged, and now the normal way to use a semantic label before indexing it.
- Indexing and un-indexing: the two path forms above. No `label` command; a short alias is open question 5.
- `mg`: moves entries, drops markers and plain text data (3.1). `mg P L` becomes "adopt every use of plain `author` as `L` and make `L` findable", which answers open question 6 (bulk adoption) without a `promote`.
- `rmnf`: unchanged (answer 4).
- `ls @label-index/*`, `cd @label-index/author`: navigate to a label's node, which is where its description and names are (`cd` refuses when a text names several labels; `@label-index/author@L` picks one).
- Errors and notes: the ambiguity message's un-index hint; a `label-not-indexed` note when a user types `author` and the only label with that name is an un-indexed semantic one ("`author` is the name of `author@L`, which is not indexed; `mk` would create a plain label. Use `author@L`, or index it with `mk @label-index/*@L/@L`"). The note costs one more lookup without the index filter, only on the construction path, and only when `Lookup(t)` has no non-plain label.
- Hidden from `ls` by default like other large system nodes: `label-index` and `plain-labels` join `excludedLargeSystemNodes`.

### 5.3 The app

- The label cache entry gains `indexed: Bool` (one point probe per distinct label, cached and invalidated when a change touches `I`'s entry for that label, which `GraphChange.nodes` covers since the entry's endpoints are the label).
- Display: an un-indexed semantic label shows its name with a small mark (the id on tap), mirroring `t@N`; grouping and sorting by display text then id are unchanged.
- The label screen (a node screen) gets an "Findable by name" toggle that writes or removes the entry.
- A future label picker reads the index: with `I` holding every plain label the picker filters to non-plain entries (one SQL query joining out `PL`, a few ms at 100,000 entries) and searches plain ones by exact text through the hash. Under alternative 8.1 the index is that short list itself.
- Writers (`addTag`, favorites, worse) are unchanged: tag names are plain and written through the plain-label step, which now writes marker and entry.
- `SystemNodes.swift` and `SQLiteGraphRepository.systemEdges` gain the two nodes, their hierarchy edges and the system labels' entries; the drift between the three tables (found by both v2 drafts) grows by that much unless the shared list is made now.

### 5.4 The label data types draft

- `LabelInfo`: `SemanticLabel {names :: Set LabelText, indexed :: Bool}`; `PlainLabel LabelText` (indexed by invariant; a damaged un-indexed one is `PlainLabel` with a flag or reported separately); `SystemLabel (Set LabelText)` with `indexed` if open question 2 makes it optional.
- `LabelReading.LabelsNamed :: Text -> Set NID` is `Lookup(t)`; the SQLite interpreter adds the entry probe; the generic interpreter scans `@label-index` instead of `@plain-labels`. `LabelInfos` fills `indexed`.
- `plainLabelFor` writes the four actions. `renderLabels` applies the rule of 2.3. `PatchLabel`'s choice (`Existing` versus `NewPlain`) is over indexed non-plain labels. The node-file adapter's virtual labels are plain and indexed; nothing else changes there.
- `GetLabelledEdges` (the uses of a label) leaves out the entry `(I, X, X)` and, for a plain label, nothing else (the marker's label is `.`, not `P`).

### 5.5 SQLite schema and indexes

No change to the tables. The probes used: `data_hash` (text to nodes), `edge_slo` point lookups for `(I, X, X)` and `(PL, ., P)`, `edge_ols` for name edges into `N` and the marker on `P`, `edge_los` for a label's uses. Node existence and `allNodes` already count the label position. A derived `label_info` table remains unnecessary at these probe counts; it could be added later as materialized state.

### 5.6 Import from node files

Per distinct text (NFC) one plain label with marker, entry and inline data (a blob above 1 KiB; none in `pictures`), edges rewritten to it, the three special texts onto system labels, `""` kept plain, the system nodes and their entries. On `pictures` (111,480 texts, 180,445 edges, 25,464 data files): about 446,000 label actions plus 180,000 edge actions, roughly 30 MB of seed operations against about 25 MB without the entries, cut into 4 MiB groups; at the measured 1 s per 2 to 4 MiB about 2 s more to apply.

### 5.7 Joins (`ge sync join --merge`) and seeds

The join matches plain labels by hash and rewrites the local id to the remote's in every position (source, label, sink) before re-adding what the new state lacks; after the rewrite the remote's marker and entry exist, so neither is re-added, and the local plain label's data is not re-added (it is no longer a node of the saved state). A local semantic label keeps its id and its entry is re-added as any edge; two devices that each made and indexed an `author` label end with two indexed homonyms, which the user merges or un-indexes. Seeds and re-seeds re-add entries and markers like every edge. Rebuilds and snapshots carry nothing new.

### 5.8 The node-file adapter

Node files hold text labels; the adapter presents every text as a plain, indexed virtual label, and `LabelsNamed t` is `{virtualLabel t}` plus the mapped system labels. `*@L` for a real node, indexing and un-indexing are refused there (no-semantic-labels-in-node-files), as the draft already refuses semantic labels. Nothing in the node-file format changes.

### 5.9 Eventual schema checks

Reported, never refused when they arrive from another device: a plain label without an entry (found by nothing; its edges show its text but no bare text reaches them; the report suggests `mk @label-index/*@P/@P`), an entry whose label and sink differ, a node both plain and named (plain wins, names ignored for lookup), a plain label whose data changed (shown as its current text; the report says which edges changed meaning).

## 6. Costs

| | decided design | with the index |
|---|---|---|
| actions per new plain text | 3 (add-node, membership, set-data) | 4 (+ the entry) |
| operation bytes per new plain text | about 110 + text | about 155 + text (+45) |
| local bytes per plain label | about 450 (node tag, membership edge with 3 index entries, data row with `data_hash`) | about 700 (+ one edge row and its 3 index entries) |
| per indexed semantic label | — | one edge: 45 bytes of operation, about 250 locally, once |
| per system label | — | one edge per graph, ensure write |
| `pictures` import | about 25 MB of seed operations; about 50 MB of label rows | about 30 MB; about 78 MB |
| lookup of a typed text | hash + 2 to 3 probes, 5 to 8 µs measured | hash + 3 to 6 probes, estimated 10 to 30 µs |
| rendering a listing | one kind probe and one text read per distinct label | plus one entry probe per distinct non-plain label |
| `mk x/author` output | 2 bookkeeping lines per new text | 4 |

The distinct-text count is dominated by the date tree (one time-of-day text per created node), which the date-tree redesign removes; after it, the per-text cost falls on the few thousand texts people type.

## 7. What it enables, and what it makes worse

Enables:

- **Deliberate findability.** Names are a general mechanism (any node may have a name node, for titles later). Under the decided design every named node that is ever used as a label captures its bare text in constructions graph-wide (answer 3). With the index that capture is an explicit edit, visible in `ls @label-index`, and reversible without deleting anything.
- **Homonyms that do not fight.** Two `author` labels can exist with one of them typeable; the other is `author@L2`. The decided design leaves `author` ambiguous in constructions as long as both exist.
- **Staged adoption.** Make, name, try by id, then index. Scripts that write `author` keep meaning plain `author` until the index entry is written.
- **Labels a program reserves for itself.** A future client-known label need not be indexed, so a user's typed text never lands on it by accident, while the user can still reach it by id. System labels are indexed by the programs that want them typeable.
- **An ordinary plain marker.** The decided self-labelled membership had two special rules (a non-self edge means nothing; `mg` must not move it). The marker is now a normal `.` membership (the second rule stays), and the self shape lives in one place, the index, where it is the natural key.
- **One catalogue.** `ls @label-index` and `@label-index/t` are the complete answer to "what can I type".

Makes worse:

- One more edge per plain label (the numbers above) and one more action in every command that coins a text; twice the bookkeeping lines in `mk` output.
- Two edges per plain label that every writer (`ge`, the app, the import, the join's rewrite, `mg`) must keep consistent, and a damaged state when they are not.
- A semantic label is second-class until indexed: spelled with its id everywhere, one more step before it behaves as the decided design's semantic label does.
- A literal and a regex of the same text can match different edges (2.1), which needs a sentence in the documentation.
- `ls @plain-labels` is unreadable, and `ls @label-index` is as large as `plain-labels` was; both are hidden by default and filtered in the app.
- One more system node in three tables, and one more fixed-id hierarchy label.

## 8. Alternatives compared

### 8.1 Plain labels not in the index

Keep the decided `PL -P-> P` as both marker and the way a plain text is found; add `label-index` holding only `(I, L, L)` and `(I, S, S)`. `Lookup(t)` is then "plain labels with hash `t` (via the marker) plus indexed non-plain labels named `t`", read from two nodes. Costs 3 actions per plain text as decided, and `ls @label-index` is short: the curated list of semantic and system labels, which is what a picker wants. Loses: the single node the owner asked for, the readable `@label-index/t` for plain texts (`@plain-labels/t | @label-index/t` says it), and keeps the self-labelled membership with its special rule. Recommendation: the fallback if the per-text cost or the short catalogue matters more than one place to look; the two differ by one edge per plain label and one rule, and either can be changed into the other by a migration that adds or removes entries.

### 8.2 An index keyed by plain labels (`I -P_t-> L`)

Entries labelled by the plain label of the text and pointing at the label: lookup needs no name nodes (hash, marker, `edge_slo (I, P_t, *)`), and `@label-index/author` reads the same. But the entry then carries a text, so it is a second name store beside the name nodes: a rename must rewrite entries or the index goes stale, two sources can disagree under concurrent edits, every name needs a plain label node to exist for it (reviving the coupling R3 rejected), and a language cannot be attached to an entry (edges have no attributes). This is Fable's first-draft (B) with name nodes added back, and it inherits R3's objection. Not recommended.

### 8.3 Indexing on first use or on naming

Write the entry automatically when a node gains a name node, or when it is first used as a label. Both bring back the capture problem the index exists to avoid (naming a note, or linking through it once, would make its text typeable graph-wide). Not recommended; indexing stays an explicit edit.

### 8.4 No plain marker (kind from the index alone)

Self-entries for both kinds with kind inferred (data and no name means plain). A note with data used as a label and indexed would read as plain and its text would become typeable and immutable. The owner's separate marker is right.

## 9. Open questions for the owner

1. **Plain labels in the index (section 1) or only semantic and system labels (8.1).** Trade: one node to look in and one rule, against one edge per distinct text (about 45 bytes of operation and 250 locally; 5 MB and 28 MB on `pictures` until the date tree goes) and a long `ls @label-index`. Recommendation: in the index, as proposed; revisit if the date-tree redesign is far off.
2. **System labels: entries written by programs, or always findable without one.** Entries keep one rule for every kind, let a newer program's label be found by name on older devices, and let a program keep a label un-typeable on purpose; they cost a handful of ensure writes per graph. Recommendation: entries.
3. **Regex and `*` on un-indexed labels: test every display text (recommended), or only indexed names.** A scan of what is there is what regex means today, and the "skipped N labels" note machinery already distinguishes untestable labels; restricting it would make `regex:"^author$"` miss an edge whose listing line says `author@L`.
4. **Output of an un-indexed semantic label: always `t@N` (recommended), or bare with a marker.** `t@N` keeps every listing typeable back; a marker would be shorter but a copied path would not match.
5. **Spelling of indexing: the path forms only (recommended), or also a short alias (`index author@L` / `unindex`).** The path forms need no new command and read as what they do; the alias is sugar that can come later.
6. **`mg` and the entry: move it to the survivor (recommended), or drop it as the plain marker is dropped.** Moving makes "merge an indexed label into an un-indexed one" leave something findable, which matches what a merge means; dropping would need the user to re-index.
7. **A plain label without an entry (only from a bad writer): found by nothing and reported (recommended), or matched by hash anyway.** Matching anyway would make the entry redundant for plain labels and bring back a second lookup rule; the state is damage.
8. **May a plain label be un-indexed on purpose** (to keep, say, date-tree texts out of typing and the catalogue)? Recommendation: no; every plain label is indexed, by invariant, and the date tree's cost is the date-tree batch's problem.
9. **Should `mk x/author`, when `author` names only an un-indexed semantic label, create a plain label with a note (recommended) or refuse until the user chooses?** Creating keeps the decided default (plain unless something non-plain is findable) and the note says how to index; refusing would make an un-indexed label block the text it is named after, which is the capture problem again.
10. **The name of the node.** `label-index` says what it does; `labels` is shorter and reads well in `@labels/author`. Hierarchy names are "syntax" (answer 8); recommendation `labels`, since every entry is a label and the word is free now that no membership node for semantic labels exists.
11. **Hidden bookkeeping lines.** Should `mk` and `tag` output leave out the marker and entry lines of a new plain label (showing `created 2 plain labels` instead)? Recommendation: yes, with `--verbose` showing them; four lines per new text is noise, and nothing in them is typeable back usefully.
