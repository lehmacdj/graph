# A label index node: design draft

Designer: opus. Status: draft for the owner, 2026-10-30, of the owner's proposal of the same day ("a node that acts as an index when trying to look up a label by text … semantic labels … we wouldn't look up semantic labels by name unless they are indexed in that node … a plain labels node, which would have just a plain membership edge"). Nothing is built and no file in the repository was changed. It builds on the decision log as of 2026-10-30, including today's answers (3.3 `merged-into` stubs; plain labels as self-labelled members of `plain-labels`), and on the label data types draft ([label-types.md](label-types.md)). Node ids are shortened as in the other drafts (`@S`, `@K`); `.` is the member system label (answer 7). The numbers in section 7 come from a scratch SQLite model (Python `sqlite3`, schema as in the spec), not from `ge`.

## 0. Summary

- Two system nodes. **`plain-labels`** marks plain labels with an ordinary member edge: `plain-labels -.-> P`. **`label-index`** (name open, Q11) is the index by text: an edge `label-index -K-> L` says "typing the text of `K` finds the label `L`". `K` (the key) is always a plain label; `L` is any label.
- A plain label is indexed under itself (`label-index -P-> P`), as the owner proposes. A semantic or system label is found by text only if it has an entry; its names (name nodes, unchanged) are for display. Being named and being typeable become separate facts.
- Lookup of a typed text: hash it, find the plain labels with that hash, follow their index edges. Three index probes, the same work as today's decided lookup.
- **The format does not change.** Everything is graph data and reading rules, so the design can be judged on behaviour and cost alone.
- What it buys: a named node used as a label no longer captures typing by accident (answer 3 makes a bare text in a construction prefer a semantic label); homonyms can be resolved by un-indexing one instead of renaming; aliases and other-language keys; one lookup rule for semantic and system labels, which also names system labels from newer programs (label-types question 4 goes away).
- What it costs: a semantic label is typeable only after an extra write, and its key text can drift from its name; new rules for `mg`, `rmnf` and writes under the index; and, as literally proposed, one more edge per distinct plain text: +111,480 edges and about +29 MB locally on the owner's `pictures` graph (+32 %). I recommend dropping the self entries of plain labels (Q1), which removes that cost and changes no behaviour.
- Decisions it changes: today's self-labelled membership of plain labels, answer 3's "a bare text matches every label with that name", answer 7's typing of system labels by hierarchy name, answer 16, two bullets of 3.3, the display rule of the drafts, and parts of label-types (section 5).

## 1. What the proposal fixes, and what it leaves to choose

Fixed by the owner: an index node for lookup by text; semantic labels may be in it; a semantic label is not found by name unless it is in it; a separate `plain-labels` node with ordinary member edges says which nodes are plain labels.

Left to choose, each compared in section 9 and asked in section 10:

1. Do plain labels need index entries at all (they are found by their own text anyway)? The body follows the proposal (they have self entries); Q1 recommends dropping them.
2. Is an index key the same thing as a name? The body keeps name nodes for display and makes keys a separate lookup fact, which is what "not found by name unless indexed" says; Q2 compares making the keys the names.
3. How a user writes an entry (Q4), and how `mg` and `rmnf` treat keys (Q6, Q7).

## 2. The data

### 2.1 Nodes and edges

| fact | edges and data | written by |
| --- | --- | --- |
| `P` is a plain label with text `t` | `plain-labels -.-> P`; `P`'s data is `t` (immutable, NFC, inline up to 1 KiB) | whoever first needs the plain label for `t` |
| `P` is found by `t` | `label-index -P-> P` (self entry) | the same write, always together with the member edge |
| `S` is found by the text `t` | `label-index -K-> S`, `K` a plain label with text `t` | indexing (3.3) |
| `S` is shown as `t` | `S -name-> N`, `N`'s data `t` (unchanged) | naming |
| a system label `Y` is found by `t` | `label-index -H-> Y`, `H` the hard-coded hierarchy plain label for `t` (answer 8) | every program, with the system edges |

`label-index` and `plain-labels` are system nodes with fixed ids, linked from `system-nodes` by hierarchy edges like the others, and both join `excludedLargeSystemNodes`.

### 2.2 Reading rules

- A node is a plain label exactly when `(plain-labels, ., P)` is live. Today's rules for a self-labelled edge whose sink differs from its label go away: there is nothing to misread in a member edge.
- An index entry `(label-index, K, L)` counts only when `K` is a plain label (live member edge) with known data. `K`'s text, matched by hash, is the entry's key. Entries with any other label are ignored by readers and refused by writers (`index-key-not-plain`); they can only come from a bad writer or a concurrent `rmnf` (3.7).
- An entry whose sink is a plain label counts only when the sink has the key's hash (its self entry, or one keyed by another plain label of the same text). Writers refuse a plain sink under another text (`index-plain-alias`); plain aliases are left for later (Q8).
- Plain labels with one hash count as one label, as decided. So `(label-index, K1, S)` and `(label-index, K2, S)` with `K1`, `K2` both `author` are one entry as far as a user can tell.
- The edges out of `label-index`, like the member edges, are not uses of their label: a plain label used only as a key is an unused plain label, and listings of a label's uses leave them out.
- An entry's sink that is a `merged-into` stub (3.3) resolves to the stub's survivor with a note, as every stored id of a stub does.
- Node existence is unchanged: index keys and indexed labels are endpoints or labels of live edges.

## 3. What is written when

### 3.1 The plain label for a text

A writer that needs the plain label for `t` (a construction that falls through to plain, `rn`'s new label, `tag`'s tag name, the date tree, an import key, or a key for indexing): hash `t`, take the first plain label in code point order with that hash; if there is none, create `P` with a random id and write, in one operation, `plain-labels -.-> P`, `label-index -P-> P` and `P := t`. That is three actions where today's decided design writes two. All three are "ensure" writes: written only when `P` is new.

### 3.2 A semantic label

Making one is unchanged and done by hand: `mk` a node, give it a name node. It is **not typeable yet**. It can be used by id (`author@S`, `*@S`), and it shows by its name.

### 3.3 Indexing and un-indexing

- Index `S` under `t`: one add-edge `label-index -K-> S`, `K` the plain label for `t` (3.1, so up to three more actions if `t` is new). This is an explicit add (fresh tag even if present).
- Un-index `S` from `t`: remove every live entry from `label-index` to `S` whose key has `t`'s hash (one remove-edge per key node, listing the observed tags).
- Any node may be indexed. A node that is indexed but not yet used as a label becomes a semantic label the first time a construction uses it, which is how a new semantic label is adopted: `mk @S`, name it, index it, and from then on `mk x/author/y` uses `S` (answer 3).
- The ge spelling is in 6.2 (Q4).

### 3.4 Renaming a semantic label

There is no rename command (answer 18): renaming is editing the name node's data. With keys separate from names, that leaves the old key in place: `S` now shows as `writer` and is still typed `author`. Rules proposed:

- `ge` does not couple the two. The display rule (4.4) writes `writer@S`, which types back, so nothing is wrong, only surprising. `ls @S` shows the keys under `~` (`~author @label-index`), so the user sees what to change.
- The app's rename action (the app has a UI for it) writes, in one operation, the name's set-data and, where the old name was a key, the re-key (remove the old entry, add the new). Q3 asks whether `ge` should do the same when a name node is edited.

### 3.5 Merging (`mg a b`, decision 3.3)

`mg` rewrites every edge touching `a`, as decided. For the index:

- `a` semantic, `b` any non-plain node: `a`'s entries (incoming edges of `a`) move to `b`, so `b` becomes typeable by `a`'s keys. This is right: merging says they are one label.
- `a` plain, `b` plain with the same text: entries keyed by `a` move to be keyed by `b`; `a`'s self entry and member edge are dropped, since `b` has its own (or, if not, are rewritten to `b`'s, which is the same fact).
- `a` plain, `b` not plain, or plain with another text: moving would make `b` a key, which is invalid (a non-plain key) or re-keys entries to another text. So `a`'s member edge and self entry are dropped (as decided today for the member edge), and entries keyed by `a` are re-keyed to another plain label with `a`'s text, created if there is none (Q6). `b` is not indexed under `a`'s text automatically: decision 3.3 says typed text reaches the survivor only through its own entries. `ge` prints a hint (`mk @label-index/author/@b` to keep typing it as author).

### 3.6 Deleting (`rmnf`, answer 4)

- `rmnf S` removes its incoming edges, so its entries go with it.
- `rmnf K` of a plain label removes the edges it labels (answer 4), and that includes every entry keyed by `K`. Since plain labels of one text are one label, the user cannot see which node keys which entry. Proposed: as answer 4 says, remove them, and list them in the output and in `--dry-run` ("would un-index @S from author"); where another plain label has `K`'s text, re-key to it instead (Q7).

### 3.7 Several devices at once

| A does | B does, concurrently | result after both arrive |
| --- | --- | --- |
| creates plain `author` (`P1`) | creates plain `author` (`P2`) | two plain labels, two member edges, two self entries; one label for every reader, as today |
| indexes `S` under `author` with key `P1` | indexes `S` under `author` with key `P2` | two edges, one entry as users see it |
| indexes `S` under `author` | un-indexes `S` from `author` | add wins: indexed |
| re-keys `S` from `author` to `writer` | re-keys `S` from `author` to `scribe` | both new keys live, the old one gone: two aliases, as 3.1 decides for edges |
| indexes `S1` under `author` | indexes `S2` under `author` | homonyms: a construction typing `author` is refused as ambiguous, listing `author@S1` and `author@S2`; fixed by un-indexing one or by `mg` |
| indexes `S` | `rmnf S` | `S` survives as the entry's sink (1.4): typeable, perhaps nameless and unused; shown `*@S` |
| indexes `S` | `mg S T` | the entry lands on the stub `S`; lookup resolves it to `T` with a note; the stub "reappeared" (3.3) and finishing the merge moves the entry to `T` |
| indexes `S` with key `K` | `rmnf K` | `K` loses its member edge and data, so A's entry has a non-plain key and is ignored; `S` is not typeable by `author` until re-indexed. Rare; `ge`'s checks report entries with dead keys |
| indexes `S` using key `K` that device C created | (none) | on a device where C's operation has not arrived, `K` has no text, so the entry is ignored and `S` is not found by text yet. This is v3's gap (it degrades to use by id) and timestamp-ordered applying (answer 14) makes it rare |

Nothing here needs a new action kind, and every row converges because each is ordinary add-wins edges plus reading rules over the current state.

## 4. Lookup and display

### 4.1 By typed text

`LabelsNamed t` (label-types' name): NFC, hash; the nodes with that data hash (`data_hash`); of those, the plain labels (member edge probe through `edge_ols`); their entries (`edge_slo` range on `s = label-index, l = K`). The answer is the set of entry sinks, with stubs resolved. In SQL it is one query of three index searches (plan checked in the scratch model: covering index searches on `data_hash`, `edge_ols`, `edge_slo`).

What the answer contains for `author`: every plain label with that text (through their self entries), every semantic label indexed under `author`, every system label indexed under it. Not: a semantic label merely named `author`, a name node with text `author`, any other node whose data is `author`.

### 4.2 Queries

A literal step matches edges whose label is in `LabelsNamed t`, of every kind (answer 3, narrowed to indexed labels). `*` and regex steps do not use the index: they match every edge, and a regex tests a label's texts, which for a semantic label are its names and its keys (Q9). So an un-indexed semantic label is reachable by `*`, regex, and by id, never by a literal.

`ls @label-index/author` is an ordinary path and lists exactly what typing `author` finds, with the kind of each: a debugging aid for free. `ls @label-index` lists every entry; with self entries it is as large as the number of distinct plain texts (111,480 on `pictures`), so it is excluded from upward searches like the date tree.

### 4.3 Constructions

Unchanged in shape from answer 3 and label-types 2.3, with `LabelsNamed` as above: exactly one non-plain label in the answer is used; several are refused as ambiguous; none gives the plain label for `t` (3.1), created only once the residual is chosen. System labels are non-plain, so label-types question 6 (does a bare text prefer a system label?) is answered by the same rule, and only for system labels a program chose to index.

`text@N` and `*@N` are unchanged. `text@N` is checked against `N`'s texts: a plain label's text; a semantic label's names and keys; a system label's table name, keys and hierarchy names.

### 4.4 Display

- Plain: its text. System: the program's table (localized in the app); for one the program does not know, its first key, then its hierarchy name.
- Semantic: its first name (code point order), else its first key, else `*@S`.
- In `ge`, a semantic or system label is written bare only when its shown text is one of its keys and no other label in the same listing shows that text; otherwise `text@S`. This extends the drafts' rule (which added `@S` only for homonyms in one listing) so that output always types back: an un-indexed label named `author` is always written `author@S`.
- The app shows names and does not need to type back. Its label screen adds a "typed as" row (the keys) and a switch "find by name" that writes or removes the entry under the current name.
- Missing texts (answer 19): unchanged. A key whose text is a missing blob still matches by hash; only display needs the text.

## 5. Decisions this changes

| decision | today | with the index |
| --- | --- | --- |
| Plain labels in `plain-labels` (2026-10-30) | `plain-labels -P-> P`, self-labelled; plain exactly when that edge is live; special rule for `R ≠ P`; `@plain-labels/foo` finds plain labels | `plain-labels -.-> P`; plain exactly when the member edge is live; no `R ≠ P` rule; the self-labelled edge moves to `label-index` (or goes, Q1); lookup is `@label-index/foo` |
| Same entry: path writes under `@plain-labels` refused; `mg` drops a merged plain label's member edge; the member edge is not a use | | all kept, and extended to `label-index` (writes only through the rule of 6.2; self entry dropped by `mg`; entries are not uses) |
| Answer 3 (2026-10-29): in queries a bare text matches every label with that text or name, of every kind; in constructions it uses the semantic label it names | by name | by index entry. A semantic label with that name and no entry is not matched by a literal, and not used by a construction |
| Follow-up: several semantic labels with one name refuse a construction | by name | several indexed under the text; the fix can now be un-indexing |
| R6 (2026-10-28): semantic labels shown and matched by name | both by name | shown by name, matched by key |
| Answer 7: system labels referred to by their hierarchy names | hierarchy names are how a label step finds a system label | as label steps, system labels are found through index entries that programs write with the hierarchy's plain labels as keys; hierarchy names stay for browsing system nodes and as a display fallback |
| Answer 16 (unknown system labels named by their hierarchy edge) | | named by their index key, which is ordinary data an old program reads; hierarchy edge as fallback |
| 3.3 bullet: a merged-away plain label loses its member edge and text; typed text reaches the survivor through its own names | | through its own entries; entries keyed by the merged-away label are re-keyed (3.5) |
| Answer 4: `rmnf` of a label node removes the edges it labels | | also un-indexes every label keyed by it (3.6) |
| Answer 18: renaming is editing a name node | | still, but the key does not follow (3.4, Q3) |
| Requirement 3 (2026-10-26): none with the text, create; one, use; several, refuse | counted by text or name | counted over `LabelsNamed`; unchanged in form |
| v2/v3 agreement: lookups "name → semantic labels" through `data_hash` and the name edge | | replaced by the index; name nodes are no longer read for lookup |
| v2 display rule (`@S` only for homonyms in a listing) | | also for any label not indexed under its shown text (4.4) |

Unchanged: one kind of edge (three ids), counting plain labels with one hash as one, homonyms allowed (answer 2), no `label new`/`promote` (answers 2, 6), system node table and hierarchy shape (answer 8), `.` and `*@N` syntax, inline limit and fetching on use (answers 5, 13, 15), node existence, joins by hash.

## 6. Effects

### 6.1 Path language

No new syntax. `@label-index/t` is ordinary. One construction rule is new (6.2). The display rule changes (4.4). `LabelById` and `Matcher` are unchanged.

### 6.2 `ge` commands

- Indexing by path: `mk @label-index/author/@S` and `rm @label-index/author/@S`. `rm` needs nothing new (it removes every entry whose label `author` finds, which can only be plain keys). `mk` does: by answer 3 a bare `author` would resolve to `S` itself once `S` is indexed, and an entry must be keyed by a plain label. So a construction step **out of `label-index`** resolves a bare text to the plain label for it only. Other writes under `label-index` (any other label, a plain sink under another text) are refused. The alternative is a command (`label index author @S`); Q4.
- `mg`, `rmnf`: as 3.5 and 3.6, with the extra output.
- `ls`: the display rule (4.4); `ls @S` shows its keys as incoming `label-index` edges.
- `tag`, `desc`, favorites and the date tree: unchanged; they write plain labels through 3.1 (one more action each time a text is new) or system labels by id.
- Opening a graph ensures the system labels' entries with the system edges, so a user cannot un-index a system label for long (Q5).
- A check (fsck-like, or in `ge sync status`) can report entries with dead keys and stubs as sinks.

### 6.3 App (Nodal, GraphKit)

- `LabelInfo` gains the keys; the label lookup used by the picker and by typed new edges goes through the index; the cache of label info is invalidated by changes to `label-index`'s edges (`GraphChange.nodes` must include it when an entry changes) as well as by name and member edges.
- Creating a semantic label in the app ("New label…") writes the node, its name node and its entry under that name in one operation, so app-made labels are typeable unless the user turns it off.
- The Swift table of system nodes gains `label-index`; the system labels' entries are ensured with the system edges, as in `ge`.
- Display is by name and unaffected, apart from the "typed as" row.

### 6.4 The label data types draft

- `LabelInfo`'s `SemanticLabel (Set LabelText)` becomes `SemanticLabel {names, keys :: Set LabelText}`; `SystemLabel`'s texts come from its keys first, then the hierarchy.
- `LabelsNamed`: the index query of 4.1 in the SQLite interpreter; the generic interpreter follows `label-index` edges by path. Its comment ("semantic labels with a name of its hash, system labels with a hierarchy name of its hash") changes accordingly.
- `plainLabelFor` writes the member edge with `.` and the self entry.
- `renderLabels` takes keys into account (4.4).
- Question 4 (which labels are system labels, including a newer program's) mostly dissolves: a label the program does not know is shown and typed by its keys, and its kind only matters for display and construction, where system and semantic labels behave alike. Question 6 is answered by the one rule of 4.3.
- `GetLabelledEdges` already gives the entries keyed by a plain label (for 3.6).
- The node-file adapter: `LabelsNamed t` stays `{virtualLabel t}` plus the mapped system labels; `label-index` there has no edges, and writes under it are refused like other semantic writes ("node-file graphs have only plain labels"). No virtual index is presented. One more refusal, about five lines.

### 6.5 SQLite schema and indexes

- No new table or column. The lookup uses `data_hash`, `edge_ols` (member probe) and `edge_slo` (entries of a key).
- The keys of a label (display, `text@N`) are `edge_ols` on `o = S`, filtered to `s = label-index`; that scans `S`'s incoming edges, which is cheap for labels (4.7 µs in the model) but grows with the in-degree of a node used as a label. A partial index `ON edge (o, l) WHERE s = '<label-index id>'` would fix it if ever measured slow; not now (Q10).
- No derived label table, as before.

### 6.6 Import from node files

One plain label per distinct text, now with member edge, self entry and inline data; system labels and their entries with the system edges; `favorites`, `worse` and `description` edges onto system labels (R4). Node files have no semantic labels, so nothing else is indexed. On `pictures` this writes 111,480 more edges than the decided design (section 7).

### 6.7 Joins, seeds, snapshots

Nothing new: entries are edges. `join --merge` maps plain labels by hash (decided); an entry of the joining graph is re-added with the remote's plain label for its key text, so identical imports on two devices end with one entry per (text, label), and semantic labels keep their ids and entries.

## 7. Costs

Per write (operation bytes before encryption, estimated from the CBOR layout: an add-edge of three 12-character ids is about 42 bytes; local bytes measured below):

| write | decided design | with the index |
| --- | --- | --- |
| a new plain text | 1 edge + 1 set-data | 2 edges + 1 set-data (+42 B in the operation, +264 B locally); with Q1's recommendation, as today |
| index a semantic label under a known text | (none: names are lookups) | 1 add-edge |
| un-index | (none) | 1 remove-edge per key node (about 70 B) |
| rename a semantic label | 1 set-data | 1 set-data, plus a remove and an add if the key follows |
| `mg` of a semantic label | its edges | its edges, entries included (no extra) |

Measured in a scratch model shaped like `pictures` (111,480 distinct plain texts, 180,445 other edges, 2,000 named and indexed semantic labels with 5 uses each; WITHOUT ROWID tables and the spec's three edge indexes; after VACUUM):

| | edges | database |
| --- | --- | --- |
| self entries (as proposed) | 417,405 | 122.6 MB |
| no self entries (Q1) | 305,925 | 93.1 MB |

So the self entries cost 264 bytes per distinct text locally (+32 % on this graph) and about 4.7 MB of operations, kept forever in the history. Most distinct texts are date-tree times, file hashes and import URLs, which no one looks up by typing a self entry for.

Lookup (Python, warm, including Python's per-query overhead of roughly 10 µs): `LabelsNamed` 14 to 15 µs, the same with or without self entries; the keys of one label 4.7 µs. Today's decided lookup (hash, then member or name edge) is the same three searches, so typing costs the same. A listing pays one key probe per distinct semantic label shown, for the display rule.

## 8. What it enables, and what it makes worse

Enables:

- **Typing is opt-in for semantic labels.** Under answer 3, any node with a name edge that is ever used as a label captures that text in every later construction. A person node `@alice` used once as a label would turn every `mk x/alice/…` into an edge labelled by her. With the index this happens only when someone indexes it.
- **Homonyms without renaming.** Two labels both named `author`: un-index one; both keep their names and display.
- **Aliases and other languages** as keys (`auteur`, `au`) without being display names; names stay nodes, so the multilingual sketch (a language per name node) still works for display.
- **One lookup rule** for semantic and system labels; system labels from a newer program are typeable and readable through ordinary data.
- **Labels clients use by id** (an app's own semantic labels) can carry human names without colliding with what users type.
- `ls @label-index/t` shows what a text resolves to.

Makes worse:

- **An extra step** before a hand-made semantic label is typeable, and a new way for things to look wrong (the label shows as `author` but typing `author` doesn't find it; mitigated by `author@S` in output).
- **Two texts per semantic label** that can drift apart on rename (3.4).
- **More rules**: valid keys, the construction rule out of `label-index`, three cases in `mg`, `rmnf` un-indexing, ensured entries for system labels. Each is small; together they are the most special-cased system node so far.
- **Storage** as proposed: one more edge per distinct plain text (section 7).
- A new rare failure: an entry whose key was deleted concurrently is silently dead (3.7).

## 9. Alternatives compared

### 9.1 Plain labels in the index

| | self entries (as proposed) | no self entries (index holds only non-plain labels) | today's self-labelled `plain-labels` plus an index of non-plain labels |
| --- | --- | --- | --- |
| lookup rule | entries only | plain labels by hash and member edge, plus entries | same as middle |
| cost per distinct text | 2 edges + data | 1 edge + data | 1 edge + data |
| `ls @label-index` | everything typeable, 100,000s of lines | the typeable non-plain labels, a short catalog | same as middle |
| browsing plain labels by text | `ls @label-index` | `ls @plain-labels` shows `.` lines with previews | `ls @plain-labels`, as decided today |
| meets "plain membership edge" | yes | yes | no |
| new failure | a plain label without its self entry is not typeable but still counts as one with its twins: the two rules disagree | none | none |

The self entry carries no information that the member edge and data don't already give, as long as writers always write them together; its only extra power is un-indexing a plain label, which breaks "plain labels of one text are one label". The lookup costs the same either way (measured).

### 9.2 Keys and names

- **Separate (body).** Names display, keys find. Matches the owner's wording, keeps name nodes (R3: names as nodes for languages, decided), and allows aliases and opt-in. Cost: drift on rename.
- **Keys are the names** (Fable's first draft, its option B): drop name nodes; a label's names are its keys; renaming is re-keying; concurrent renames give aliases instead of a data conflict. Fewer concepts (no `name` system label, no name nodes), no drift. But an un-indexed semantic label has no name at all, which defeats the point of being able to name a label without making it typeable, and it reverses R3, the v2 agreement and answer 18.
- **Index the name nodes** (`label-index -.-> N` for a name node `N`): rename then needs no re-key. But `ls @label-index` reads as `.` lines, the entry is no longer "a label labelled by itself", and plain labels would need a second kind of entry. Not recommended.

### 9.3 How users write entries

A construction rule out of `label-index` (6.2), a dedicated command, or `author@K` typed by hand (finding `K` first). The first keeps "ordinary commands" (owner's preference in answers 2 and 6) at the price of one special case in construction; the command makes the special case explicit but adds a command the owner has avoided; the last needs nothing but is unusable.

## 10. Open questions for the owner

1. **Self entries for plain labels.** Keep them as proposed (one rule: lookup is the index alone; `ls @label-index` lists everything) or drop them (the index holds semantic and system labels; plain labels are found by their own text). Trade-offs in 9.1: dropping saves one edge per distinct text (+32 % locally on `pictures`, 4.7 MB of permanent history), costs nothing in lookup time, and removes the one case where the two rules could disagree; keeping makes `ls @label-index` complete and the lookup rule one sentence. **Recommend dropping them.**
2. **Keys versus names.** Separate (body) or keys as the names (9.2). **Recommend separate**: it is what makes "named but not typeable" possible, and it keeps the decided name nodes.
3. **Should editing a name node move a key that equals the old name?** Yes in `ge` and the app (no drift in the common case, but editing data then writes edges, a hidden coupling in `vi`), only in the app's rename action (body), or never. **Recommend only in the app's rename action**, with `ge` showing `name@S` so drift is visible.
4. **How entries are written in `ge`.** Construction out of `label-index` takes plain labels only (body), a `label index`/`label unindex` command, or by id only. **Recommend the construction rule**; it is a few lines and keeps `mk`/`rm`.
5. **System labels' entries.** Ensured every time a program opens the graph (users cannot un-index them; body), or written once at creation and migration (users may un-index `description`, at the cost of a program not being able to tell a removed entry from a missing one). **Recommend ensured on open.**
6. **`mg` of a plain label into a non-plain node.** Re-key the merged label's entries to another plain label with its text, created if needed (body); drop them; or refuse such merges (Opus's v2 recommendation). And whether to index the survivor under the merged text automatically (contrary to 3.3's "only through its own entries"). **Recommend re-keying, and not indexing the survivor automatically**, with a hint.
7. **`rmnf` of a plain label that keys entries.** Remove them, listing them (answer 4's rule), and re-key to a same-text twin where there is one (body); or always remove. **Recommend the body.**
8. **Plain aliases** (`label-index -colour-> P_color`). Refused now (body): a construction typing `colour` would still create plain `colour`, so queries and constructions would disagree. **Recommend refusing**, revisit with multilingual work.
9. **Regex and completion over keys.** A regex tests a semantic label's names and keys (body), or names only. **Recommend names and keys**, so a regex finds at least what a literal finds.
10. **A reverse index for keys** (`edge (o, l) WHERE s = label-index`). **Recommend not now**; measured cost is small for labels, and it can be added locally later.
11. **The index node's name.** `label-index`, or `labels` (short: `@labels/author`; label-types question 4 had proposed `labels` as the parent of system labels, which this design no longer needs). **Recommend `labels`**, if the hierarchy reorganization (answer 8) doesn't want it for a grouping node.
12. **Timing.** The format doesn't change, but every writer must follow the reading rules and a later switch would migrate data (re-labelling every member edge). **Recommend deciding before the labels work is built**, together with the other label decisions, rather than before the freeze specifically.
