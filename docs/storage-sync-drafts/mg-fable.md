# Merging nodes under sync: the design space, four candidates, a recommendation (fable)

Status: design exploration for the owner, 2026-10-30. Nothing is built and no repository file was changed. It takes the decision log as of today as given (add-wins edges, the multi-value data register with `replaces` lists, labels as nodes with plain labels as self-labelled members of `plain-labels`, atomic groups cut at 4 MiB, compaction copying bytes, snapshots as materialized state plus a version vector) and re-examines decision 3.3 (`mg a b` copies and leaves a `merged-into` stub) against the whole space of merge designs, including the owner's `merge {node, into, seen}` idea. Section 4 reports an executable model (`model4c.py`, `classify.py` beside this file; Python, no dependencies, a few seconds each) that checks the convergence claims about that idea. Byte sizes are estimates from the CBOR layout: an add-edge of three NIDs is about 45 bytes (55 with the decided creation-time field), a remove-edge with one tag about 70, a set-data with hash, size and one replaced tag about 90, a tag about 23, a version-vector entry about 22.

Terms: **survivor** is the node that keeps its id (`b` in `mg a b`); **merged-away node** is `a`; **stub** is `a` after a copying merge, existing only as the source of `a -merged-into-> b`; **covered** (section 3.4) means a tag the merging device had applied; **fan-out** is one node merged concurrently into two different nodes; **reappearance** is a stub that holds anything besides its `merged-into` edge.

## 0. Summary

- **Keep 3.3 (copy plus stub), with the amendments of section 5.** No case breaks it. Its costs are one-time and rare (a 100,000-use label merge is about 12.5 MB of operations, a four-part group, 3 to 6 seconds to apply on each device, 100,000 tombstones that compaction prunes) or visible (a concurrent edit makes the stub reappear and is reported). It is the only candidate that adds nothing to the format and nothing permanent to local state, and the only one that can be replaced later without a migration: a merge action kind added later leaves every copying merge in the history valid and every stub meaningful.
- **Candidate 4 (the `seen` merge) should not be adopted as stated: it does not converge.** Two concurrent merges that both cover one edge (`mg a b` on one device and `mg a c` on another; or `mg b c` and `mg d a` when an edge `b -l-> d` exists) leave the edge in different places depending on which merge a device applies first. The model reproduces it (section 4): 298 of 1,711 random histories with concurrent merges diverge, 0 of 789 without. Every repair I found needs per-row raw ids or placement history and a reclaim pass, or turns fan-out into "the two survivors are one node", which is forwarding. With the repair, candidate 4 carries more lasting machinery than forwarding and still has stubs; without it, it is not a CRDT.
- **Forwarding (candidate 1) is the one alternative worth keeping on the table.** It gets every concurrent case right, costs 40 bytes per merge, and both batch-3 drafts specified it fully. Its price is the one the owner named: a second layer of node identity in the format forever, classes computed in both implementations, fan-out fusing the two survivors, and no undo. Whether to pay it turns on one principle, stated as open question 1: should a merge move only what its writer saw (3.3), or everything that is ever written to the merged-away node (forwarding)?
- **Candidate 3 (`merged-ids`) is dominated by candidate 2:** the same operations plus a plain label node per merge, and weaker detection of reappearance, because the merged-away node carries no mark of its own.
- Amendments to 3.3 that the analysis asks for: copied edges carry the removed edge's creation time; the default survivor between two plain labels of one text is the smaller id (the one writers already pick); finishing a reappeared stub is `mg` again, which must not move the stub's own `merged-into` edges; stubs are followed for a bounded number of hops because a concurrent chain leaves `a -> b -> c` as two edges; reappearance is marked in `ls` like a data conflict; and the spec should say that a concurrent removal of a merged-away node's edge is undone by the copy, which is the one concurrent case 3.3 gets wrong without telling anyone.

## 1. What a merge must do, and the cases to judge against

`mg a b` is used for: duplicate notes the user made; duplicate plain label nodes with one text (created concurrently on two devices); adopting a plain label into a semantic one (every use moves); and keeping an old id meaningful (`@a` in a note, a script, the app's navigation stack). Under labels as nodes, the edges `a` labels move too, so a label used 100,000 times is a 100,000-edge merge.

Every design is judged on the same list. "Concurrent" means on another device that had not applied the merge.

| # | case |
|---|---|
| 1 | an edge is added to, from or labelled by `a` concurrently (including a stale device still using a folded plain label) |
| 2 | one of `a`'s edges is removed concurrently |
| 3 | one of `a`'s edges is renamed or moved concurrently |
| 4 | `a`'s data is edited concurrently |
| 5 | `a` is deleted concurrently (`rmnf a`) |
| 6 | `b` is deleted concurrently |
| 7 | chain in sequence: `mg a b`, later `mg b c` |
| 8 | chain concurrent: `mg a b` on A, `mg b c` on B |
| 9 | opposite merges: `mg --keep b a` on A, `mg --keep a b` on B |
| 10 | fan-out: `mg a b` on A, `mg a c` on B |
| 11 | the same merge on two devices |
| 12 | merges into system nodes, and fan-out into two system nodes |
| 13 | label merges: folding duplicate plain labels, plain into semantic, the merged-away label's creating operation arriving late (the labels v3 gap) |
| 14 | late arrival: an operation written before the merge reaches a device after it |
| 15 | seeds, joins of a re-seeded remote, rebuilds, snapshots, compaction, taking a new identity |
| 16 | readers without the feature (format evolution) |

Convergence (every device ends in the same state whatever the order of arrival) is a requirement, not a criterion: the spec's "every action's effect is idempotent and independent of the order" is what rebuilds, re-application after upgrades and compaction rely on.

## 2. The design space

Four independent choices make up a merge design. Listing them shows where the candidates sit and what else exists.

**(A) How the merge is represented in operations.**
- A1 Ordinary actions only: removals of the observed tags and adds with fresh tags (copying). The history does not know a merge happened unless a marker fact is written.
- A2 A dedicated action meaning an equality: "these ids are one node" (forwarding).
- A3 A dedicated action meaning a directed move with a coverage rule: "the facts of `a` that the writer had seen are `b`'s" (the `seen` merge, or an explicit tag list).
- A4 A per-edge move that keeps the tag: "tag `t` now reads `(s', l', o')`" (retag).

**(B) Where the effect lives locally.**
- B1 Rows rewritten in place (the moved row gets the survivor's id in the column; its tag is unchanged or fresh).
- B2 Rows kept under a representative id, renamed on union (forwarding's tables).
- B3 Raw rows kept as written plus a derived view every query reads through.
- B4 Nothing materialized; readers resolve at query time.

**(C) The marker that keeps the old id meaningful.**
- C1 None (today's `mg`).
- C2 An edge from the merged-away node under a system label (`a -merged-into-> b`): the stub.
- C3 A system node keyed by the old id as plain-label text (`merged-ids -"a"-> b`).
- C4 The derived identity itself (forwarding's alias table).

**(D) What happens to writes to `a` the merging device had not seen.**
- D1 They stay on `a`, which reappears and is reported.
- D2 They land on `b` (absorbed).
- D3 Some of each, by a rule (coverage by tag age, by causality).

The candidates: **1 forwarding** = A2, B2, C4, D2. **2 copy plus stub** = A1, B1 (fresh tags), C2, D1. **3 merged-ids** = A1, B1, C3, D1. **4 the `seen` merge** = A3, B1 (tags kept), C2, D3 by causality. Other points in the space that are worth a look (section 3.5): **directed forwarding** (A2 with one destination per node, B3), **virtual merge** (the `merged-into` edge is the whole merge and readers union through it: A1, B4 or B3, C2, D2), **retag** (A4, B1, C2, D1), and **today's `mg`** (A1, B1, C1, D1), which is 3.3 without the stub and is strictly worse than it.

## 3. The candidates

### 3.1 Candidate 2: copy plus stub (decided 3.3)

**Operations.** One change (a group when over 4 MiB): for each edge touching `a` in any position that `b` lacks after renaming, an add-edge with a fresh tag and the creation-time field set from the removed row (amendment 1); for each edge touching `a`, a remove-edge listing every live tag of it; a remove-node for `a`'s node tags; if `a` has data and `b` none, a set-data on `b` with `a`'s hash (by hash, no blob read) and a set-data `null` on `a` replacing `a`'s versions; with `--keep b`, the resolving set-data on `b` (its own hash, replacing its versions and `a`'s) and the `null` on `a`; for a plain label, nothing for its membership edge beyond removal (it is dropped, as decided) and its text is deleted; one add-edge `a -merged-into-> b`. `merged-into` is a fixed-id system label. Nothing new in the format; the `replaces` list of a set-data naming another node's version is already how both conflict drafts work ("a tag is a tag wherever it lives").

**Local state.** Nothing new. The stub is a node with one outgoing edge.

**Readers.** A typed or stored id is checked once against `edge_slo (id, merged-into, *)`; if it is a stub, the command uses the sink and prints one note; chains are followed up to a small bound (amendment 4). `ls`, the path engine, the app's rows and queries change nothing. A stub with anything besides `merged-into` edges is a reappearance: `ls` marks it, `cd` warns, the app badges it (amendment 5). Listings of all nodes and the survivor's backlinks hide stubs unless asked.

**Writers.** `mg` as above; `mg` with a stub as the merged-away node moves everything but the stub's own `merged-into` edges (finishing); every other writer resolves typed ids as readers do.

**Sizes.** Ordinary node merge (10 edges, data on one side): 10 × (70 + 55) + about 200 = about 1.5 KB; applies in milliseconds. 100,000-use label merge: 100,000 × 125 = about 12.5 MB, a group of four parts; the writer reads 100,000 rows and the apply on every device deletes and inserts 100,000 rows and inserts 100,000 tombstones, 3 to 6 seconds (Opus measured 3.1 s for the delete-and-insert alone), announced as a long transaction. Locally: 100,000 tombstone rows (about 5 MB), prunable by compaction's rule as soon as the local version vector covers the removed adds, which for old edges is at once. In the history: 12.5 MB, forever, encrypted. On R2 that is cents.

**Cases.**

| # | outcome | right? |
|---|---|---|
| 1 | the edge stays on `a` (add-wins); `a` reappears with it; reported; `mg a b` again finishes. A stale device's use of a folded plain label `P2` shows as `*@P2` until finished, since `P2` has lost its text (see amendment 6) | visible, needs a hand |
| 2 | the removal kills the old tag; the copy on `b` has a fresh tag the remover never saw, so the edge is back on `b` | wrong, silent; the add-wins side; the user removes it again |
| 3 | the old edge is removed on `a` (by both) and the copy exists on `b`; the renamed edge is on `a`: reappearance; both edges exist | visible |
| 4 | the edit is a version on `a` beside the merge's `null`: a conflict on the stub; reported as reappearance | visible |
| 5 | both remove `a`'s observed tags and data; the copies on `b` stand; `a` exists only as the stub | right (the user who deleted `a` lost nothing of `b`) |
| 6 | `b`'s own facts are gone; the copies (fresh tags) survive, so `b` exists holding `a`'s former edges, like decision 1.4 | as decided elsewhere |
| 7 | the second merge rewrites `a -merged-into-> b` to `c` like every edge touching `b` | right |
| 8 | B copies `b`'s original edges to `c`; A's copies of `a`'s edges land on `b` after B's removals: `b` reappears full, pointing at `c`; `a` points at `b`. Two hops; finish `mg b c` again | visible |
| 9 | the two resolutions conflict on each node (as decided); the edges are swapped wholesale: each node holds copies of the other's edges and a `merged-into` edge to the other | visible, messy; `mg` again fixes it |
| 10 | `a`'s edges are copied to both `b` and `c`; the stub has two `merged-into` edges; reported | visible; duplicates to prune |
| 11 | two tags per copied edge, two tags on the stub edge | right |
| 12 | merging into a system node is an ordinary merge; a system node is never merged away by a conforming writer; fan-out into two system nodes duplicates the edges in both and nothing is fused | right |
| 13 | folding duplicates is an ordinary merge (small: the duplicate holds the uses made while apart); plain into semantic moves every use and drops the plain marker and text; the late creating operation of a merged-away label lands on the stub (membership edge and text): reappearance, reported, harmless | visible |
| 14 | a late add to `a` is case 1; a late removal kills tags wherever they are | as 1 and 2 |
| 15 | nothing special anywhere: stubs are edges; seeds re-add them; joins match plain labels by hash and a stub has no text; snapshots and compaction carry nothing new; a new identity rewrites tags only | right |
| 16 | every reader already applies adds and removals; a reader without the stub rule sees a node with one odd edge | right |

**What the user sees.** `mg` prints the `+`/`-` lines as today plus `@a now redirects to @b`. `cd @a` says `@a was merged into @b` and goes to `b`. A reappeared stub shows as `!merged` on its line in `ls` (one probe per listed target, like the conflict marker) and as a badge in the app, with the finishing command named.

**Later without a format change.** A merge action kind (forwarding or any other) can be added later: old copying merges stay valid history, stubs stay meaningful, and the new kind can keep writing the stub edge for visibility. A compact "kill these tags" removal kind would halve the removal bytes (section 3.5). Unmerge is `split` by hand, as decided.

**Lasting complexity.** Concepts: one system label; "a stub redirects typed ids"; "a stub with content has reappeared". Exceptions: finishing must skip the stub's own `merged-into` edges; `rmnf` and `mg` on a typed stub id (open question 5). Maintenance: `mergeNode` gains the label position, the creation-time field and the stub; one lookup in each program. Implementation effort: small; most of it exists.

### 3.2 Candidate 1: forwarding

As specified in `batch3-fable.md` and `batch3-opus.md`; summarized for comparison.

**Operations.** Action kind 6, `merge {node, into}`, about 40 bytes, plus at most one resolving set-data for `--keep`. No edge actions ever.

**Local state.** Two tables (`merge` pairs, grow-only; `alias` id → representative) in both implementations and in snapshots; rows of the edge, node and data tables always hold representatives; applying a merge unions two classes and renames the rows of the old representatives; applying an add maps its ids first.

**Readers and writers.** Every typed or stored id goes through one probe; nothing else changes, since rows are canonical. Seeds and joins re-emit the pairs as recorded.

**Sizes.** 40 bytes for any merge. Apply: rename the merged-away node's rows (5.5 s measured for 100,000 in Python's sqlite3; delete-and-insert of the same rows 3.1 s). Locally about 100 bytes per merge ever made, forever; no tombstones; creation times kept for free.

**Cases.** 1 to 4 and 14: the edit lands on the survivor, a removal stays removed, a rename moves the edge on the survivor, a data edit is a version of the survivor (a conflict against a `--keep` resolution). 5: `a`'s observed facts are removed from the class; a `null` version joins the register. 6: `b`'s own facts go, `a`'s stay under `b`. 7, 8, 11: one class, the expected representative. 9: one node, the smaller id, two resolutions in conflict. 10: `b` and `c` become one node (a data conflict if both had data), undone by `split`. 12: fan-out into two system nodes fuses them, which the drafts call cosmetic but is not: `ls @tags` would then list the other system node's children; writers can refuse merging into a system node, or the programs report such a class. 13: stale uses of a folded plain label read as the survivor's text; the late creating operation folds in. 15: seeds, joins, snapshots and `takeNewIdentity` must carry or honour the pairs; compaction is untouched. 16: a reader without kind 6 keeps the operation and shows the nodes unmerged until it upgrades.

**What the user sees.** Everything simply lands on `b`; `@a` works forever with a note; `resolve @a` shows the alias. Nothing to finish.

**Later.** An unmerge kind (classes shrink; rows would need raw ids again, which a rebuild restores). Nothing can remove classes from history.

**Lasting complexity.** Concepts: a second notion of node identity (class, representative, alias) in the format and in every snapshot; the representative rule, which both drafts call permanent. Exceptions: fan-out fusion; system nodes in classes; the alias table in local mode; `GraphChange` reporting both old representatives. Maintenance: a union routine and canonicalizing inserts in two implementations; everything that lists node ids must list representatives. Effort: moderate (the drafts estimate it as confined).

### 3.3 Candidate 3: `merged-ids`

`mg a b` writes the copying operations of candidate 2 without the stub edge and instead `merged-ids -"a"-> b`, where `"a"` is a plain label whose text is the old id (so: add-node, membership edge, inline set-data, and the index entry if the label index is adopted: about 150 to 200 bytes of operation and 450 to 700 bytes locally per merge). `a` itself has no facts left and stops existing.

Readers resolve a typed id by hashing its text, probing `data_hash`, checking the plain-label membership and probing `edge_slo (merged-ids, P, *)`: four probes instead of one. Chains rewrite as in candidate 2 (the entry's sink is an edge touching `b`). Deleting `b` removes the entry and the old id resolves to nothing, as with the stub.

Cases 1 to 14 are those of candidate 2 with one difference: a reappeared `a` is an ordinary node with no mark. Detecting reappearance means asking `merged-ids` about every node id shown, or never detecting it until the user types `@a`. The id-as-label-text also lands in `@plain-labels` and in the label index, where `ls @plain-labels` lists ids among words. Nothing is better than candidate 2 except that the survivor's backlinks show nothing (the entry is under a hidden system node). The decision log's "the same behaviour with more special logic" is right; I would add "and weaker detection".

### 3.4 Candidate 4: the `seen` merge

**As proposed.** Action `merge {node: a, into: b, seen: version vector}`; its tag is the tag of the `merged-into` edge. Receivers move every row touching `a` whose tag is covered (`seen[device] ≥ seq`) to `b`, keeping the tag; uncovered rows stay, so the stub reappears for concurrent adds exactly as in candidate 2; covered adds that arrive after the merge are redirected, so receivers keep merges.

**What the rule needs to be precise.** Working it through turned up five rules the one sentence does not state:

1. **Chains need a chase on every placement.** `mg a b` (seen₁) then `mg b c` (seen₂): a device that applies the second merge first, then the first, moves the row to `b` and must then check the merges of `b`. So placing a row (by an add or by a merge) always re-checks the merges of its new node. This is forwarding's "map on insert" with a per-tag test.
2. **Merges cannot expire.** After a device's version vector covers `seen₂`, a merge into `b` that the second writer never saw (a concurrent chain) can still arrive and place covered rows under `b`; the device needs merge₂ to chase them. So the table is permanent, as forwarding's is, unless the coverage rule also requires the placing merge to be covered (rule 3).
3. **Observed-only coverage.** A row placed under `b` by merge₁ should move with merge₂ only if merge₂'s writer saw merge₁ (`merge₁ ≤ seen₂`). Without this, a merge moves rows its writer never saw as `b`'s, and sequential re-merges of one node (`mg b d`, later `mg b c` by a user who chose differently than the finish suggested) diverge by arrival order. With it, rows carry a `placed_by` tag column, and chases terminate (each step needs the previous merge to be covered, which is a causal chain).
4. **Causal delivery.** Even with rule 3, a merge applied before the operations its writer had seen moves the wrong rows (the model's first run: 254 of 794 histories without fan-out diverged). The merge must wait in `deferred` until the local version vector covers `seen`, with its device's later operations behind it. With that and rule 3, merges need no table at all after they apply.
5. **The stub edge must not move by source.** Finishing a stub (`mg a b` again) would otherwise turn `a -merged-into-> b` into a loop and lose the redirect.

**The hole.** With rules 1, 3, 4 and 5, the model (`classify.py`) finds no divergence in 789 random histories without concurrent merges and divergence in 298 of 1,711 with them. The diverging shape is two merges, written without seeing each other, that both cover one row: `mg a b` and `mg a c` (fan-out), or `mg b c` and `mg d a` when `b -l-> d` exists. Whichever merge a device applies first moves the row; the second finds the row gone and does nothing. Fan-out is case 10 of the list; the second shape needs no fan-out at all.

Repairs, each tried on paper:
- Tie-break by merge tag and let the loser's rows be reclaimed when the winner arrives late. Reclaiming needs to find the rows the loser moved, including rows later chased further by a third merge, so every row needs its raw triple (three more columns, and three more indexes if the reclaim is to be anything but a table scan) or its full placement history. With raw columns kept and merges permanent, the chase can be recomputed from scratch for the node, which works, and is then the heaviest design here.
- Rows covered by two concurrent merges stay on the stub. Same reclaim problem: the device that applied one merge first must bring the rows back.
- Treat the two survivors as one node. That is forwarding's union, with the class concept back.
- Make writers avoid it. They cannot; the merges are concurrent.

So candidate 4 is either not convergent or, repaired, a superset of forwarding (permanent merge records, canonicalizing placement, a chase) plus raw ids on every row plus the stub machinery of candidate 2, in exchange for observed-only semantics and no fusion on fan-out.

**Sizes, for the record.** Operation about 40 bytes plus 22 per device in `seen` (restricting `seen` to devices whose tags occur among `a`'s rows is exact and keeps it small): about 100 to 150 bytes for any merge. Apply: rewrite the moved rows in place, 3 to 6 seconds for 100,000, plus a `placed_by` write per moved row (about 23 bytes each, NULL elsewhere). Locally, with the repair: raw columns on every edge row (about 40 bytes on a row of about 100) and a permanent merge table.

**Cases, as proposed with rules 1 to 5 and the raw-column repair.** 1: concurrent adds stay on the stub (as candidate 2). 2: a concurrent removal kills the moved tag on `b`: right, where candidate 2 is wrong. 3: the old edge is removed on `b`, the renamed one reappears on `a`. 4: a concurrent data version stays on the stub; conflict with the merge's deletion, as candidate 2. 7: right. 8: rows that `a`'s merge placed under `b` are not covered by the concurrent `mg b c` (rule 3): `b` reappears holding them, as candidate 2, but without duplication. 9: swapped stubs, as candidate 2. 10: deterministic by tie-break after the reclaim; the stub shows two edges; nothing fused. 12: no fusion. 13: a stale use of a folded plain label stays on the stub (`*@P2`). 15: seeds need nothing (tags restart; the mi edge is a row); snapshots carry the permanent table; a join re-adds rows at their current locations. 16: a reader without the kind applies the `--keep` set-data and sees nothing moved until it upgrades.

**What the user sees.** As candidate 2, with fewer duplicates and honoured removals; the same reports and finishes.

**Lasting complexity.** The largest of the four: a new kind with a version vector in it; causal deferral of one kind; coverage, `placed_by`, the chase, the tie-break and the reclaim; raw columns on every row; a permanent table in snapshots; and still the stub, reappearance and finishing. The effort to build and to test is also the largest, since the convergence argument is the subtle kind the model was needed for.

### 3.5 Other points in the space

**Directed forwarding** (A2 with one destination per node, chosen by the earliest timestamp; B3). Fixes forwarding's fusion: `a` goes to one survivor and the other gets nothing. But a merge arriving out of timestamp order displaces the one applied before it, so rows must keep raw ids and the view is recomputed for the node; cycles need the same timestamp rule. More machinery than union forwarding for one case (fan-out), which candidate 2 handles by duplication and a report. Not recommended.

**Virtual merge** (the `merged-into` edge is the whole merge; readers union a node's facts with those of every node merged into it; D2 through the graph). Format untouched, 45 bytes per merge, no apply work, and removing the edge is a working unmerge. But every primitive query in both implementations becomes "resolve the class, then union the probes" (B4), or the store keeps raw rows plus a derived alias table recomputed when `merged-into` edges come and go (B3); node existence, `allNodes`, label lookup by hash and the app's dependency tracking all take part. It is forwarding's semantics with removable merges and the read side paying for it; concurrent `merged-into` edges in both directions and fan-out still need the class rule. Worth knowing it exists; not recommended now.

**Retag** (A4: an action "tag `t` now reads `(s', l', o')`", about 55 bytes, with a last-writer-wins timestamp per tag for concurrent retags of one tag). Keeps tags, so concurrent removals are honoured and no tombstones arise; concurrent adds stay on the stub. 100,000 uses are 5.5 MB instead of 12.5, still a group, and the tie rule is last-writer-wins, which the owner rejected for data. Not worth a kind.

**A "kill tags" removal kind** (an array of tags with no triple; the spec already kills a tag wherever it is). It would cut candidate 2's removals from 70 to about 25 bytes per edge, 8 MB instead of 12.5 for the big case. Only worth it if large merges turn out common; it can be added later.

**Today's `mg`** (no stub): every cost of candidate 2 and no redirect; a stale `@a` names nothing. Strictly worse.

## 4. The model

`model4c.py` simulates candidate 4 with rules 1, 3, 4 and 5 of section 3.4: three devices write random adds, removals of observed tags and merges with `seen` equal to their version vector, after syncing random prefixes of each other's operations; each history is then applied to fresh replicas in six random arrival orders (per-device seq order kept; a merge waits until its `seen` is covered) and the visible triples compared. `classify.py` splits the histories by whether any two merges were written without seeing each other. Results: no concurrent merges, 789 histories, 0 diverged; concurrent merges, 1,711 histories, 298 diverged; a diverging history is printed by `model4c.py` and has the `mg b c` / `mg d a` shape above. The first version without causal delivery (`model4.py`) diverges in a third of histories either way, which is what fixed rule 4. What the model does not cover: data versions, node tags, groups, the raw-column repair (not implemented; argued on paper), and performance. Forwarding's and the register's convergence were modelled by the batch-3 and conflicts drafts and are not repeated.

## 5. Comparison

| | 2 copy + stub | 1 forwarding | 3 merged-ids | 4 `seen` merge (repaired) |
|---|---|---|---|---|
| format change | none | kind 6 | none | kind with a version vector; causal deferral |
| permanent local state | none | merge + alias tables, in snapshots | none | merge table in snapshots; raw ids on every row |
| op size, 10-edge node | about 1.5 KB | 40 B | about 1.7 KB | about 120 B |
| op size, 100,000-use label | about 12.5 MB, 4 parts | 40 B | about 12.5 MB | about 120 B |
| apply, 100,000 uses | 3 to 6 s; 100,000 tombstones (prunable) | 3 to 6 s | 3 to 6 s | 3 to 6 s plus `placed_by` |
| 1 concurrent add to `a` | reappears, reported | lands on `b` | reappears, undetected until typed | reappears, reported |
| 2 concurrent removal of `a`'s edge | undone, silent | honoured | undone, silent | honoured |
| 3 concurrent rename | both edges, reported | right | both edges | old gone, new reappears |
| 4 concurrent data edit | conflict on the stub | version of `b` | conflict on `a` | conflict on the stub |
| 8 concurrent chain | `b` reappears full (duplicates) | right | same as 2 | `b` reappears (no duplicates) |
| 9 opposite `--keep` merges | two conflicts; edges swapped | one node, conflict | as 2 | as 2 |
| 10 fan-out | duplicates on both, reported | `b` and `c` fused | as 2 | one survivor by tie-break, reported |
| 12 two system nodes | duplicates, no fusion | fused | as 2 | no fusion |
| 13 stale use of a folded label | `*@P2` until finished | reads as survivor | `*@P2` | `*@P2` until finished |
| 15 seeds, joins, snapshots | nothing | carry pairs | nothing | snapshots carry the table |
| 16 old readers | fine | unmerged until upgrade | fine | unmerged until upgrade |
| typed `@a` | one probe, note | one probe, note | four probes, note | one probe, note |
| undo | delete the stub, `split` | none (a later kind) | as 2 | as 2 |
| can be replaced later | yes, by any kind | no | yes | no |
| lasting concepts | stub, reappearance, finish | class, representative, alias | as 2, plus id-labels | all of 2 and most of 1, plus coverage and reclaim |
| effort | small | moderate | small | large |

## 6. Recommendation

**Keep decision 3.3**, for these reasons in order:

1. **It is the only reversible choice.** Candidates 1 and 4 put something in the format and in every snapshot that no later version can drop. Candidate 2 can be replaced by either of them later as a new action kind, with every existing merge still valid and every stub still working. If large label merges turn out to be common, the switch costs nothing now.
2. **Its wrong outcomes are rare and bounded; the one silent wrong outcome is add-wins.** Case 2 (a removal undone by the copy) is the only case nobody is told about, and it is the direction the whole system leans. Everything else is visible on the stub and fixed by running `mg` again.
3. **Its size cost is one-time.** 12.5 MB and a few seconds per device for a 100,000-use merge, once; the tombstones are pruned; the history grows by the size of one large photo. With the label index (either draft), semantic-label homonyms are resolved by un-indexing and adoption of a plain label is a deliberate `mg P L`, so such merges are rare and chosen.
4. **Candidate 4 does not deliver what it promises.** It is not convergent as stated, and repaired it is heavier than forwarding while keeping the stub machinery. The owner's goal behind it, small operations without identity in the format, is not reachable: the only designs with small operations put the merge in the format for good.

The one reason to choose forwarding instead is a principle, not a case: if the owner wants "everything ever written to `a` is `b`'s" rather than "only what I saw moves and the rest shows up", forwarding is the smaller design that says so, and the batch-3 drafts are ready. I recommend against it only because of point 1 and because the decided data register already shows the owner prefers visible conflicts to silent absorption.

**Amendments to 3.3** (policy unless marked):

1. The copied adds carry the creation-time field from the removed row (the decided optional field; the date-tree drafts already list `mg` among its writers). Without it every merged edge becomes new.
2. Folding two plain labels of one text defaults the survivor to the smaller id, the node writers already pick, so stale devices keep writing to the survivor. `mg` says so when the user names them the other way round.
3. Finishing is `mg a b` on a stub `a` whose `merged-into` edge points at `b`: it moves everything of `a` except its `merged-into` edges and prints no redirect note. A stub with two `merged-into` edges is finished by naming the target. The spec needs the exception, or finishing makes a loop.
4. Readers follow `merged-into` for a bounded number of hops (say eight) and stop with a note at a cycle, because the concurrent chain (case 8) and opposite merges (case 9) leave two edges that the decided "chains need no rule" does not cover.
5. Reappearance is marked where the stub is seen: `ls` marks a target that is a stub with other facts, as the conflict drafts mark `!data`; `cd` and the app say so and name the finishing command. One probe per listed target.
6. Optional, cheap: the label-reading layer (label-types' `LabelReading`, the app's label cache) resolves a label node that is a stub to its survivor's kind and text, so a stale device's use of a folded plain label reads as `author` instead of `*@P2` while it waits to be finished. It is one hop in the one place that already resolves every label node, and it changes no query. Open question 4 asks whether to do it.
7. The spec's merge-semantics text should state cases 2, 8, 9 and 10 plainly: a concurrent removal of a merged-away node's edge is undone by the copy; a concurrent chain, opposite merges and a fan-out leave reappeared stubs with duplicated edges, reported and finished by hand.
8. `copyRawData` is replaced by a set-data by hash (both conflict drafts found it reads the blob for nothing).

## 7. Open questions for the owner

1. **Observed-only or absorbing merges.** 3.3 moves what the writer saw and shows the rest; forwarding moves everything ever. Observed-only (recommended) keeps the format and local state free of identity and makes every surprise visible; absorbing gets cases 1 to 4, 8 and 13 right without a hand and costs 40 bytes, at the price of a permanent class layer and fan-out fusion. The answer decides between candidates 2 and 1; nothing else in this document depends on it.
2. **Candidate 4.** Drop it (recommended), given section 3.4. If the owner wants it pursued anyway, the next step is the raw-column repair modelled end to end; I would not spend that time.
3. **The default survivor when folding plain labels** is the smaller id (recommended) or the first argument as for other merges. The smaller id is what writers pick, so stale uses land on the survivor.
4. **Stub labels read as the survivor** (amendment 6): yes (recommended; one hop in the label-reading layer) or no (a stale use shows `*@P2`, which is honest about the state but reads as damage).
5. **Destructive commands on a typed stub id.** `rmnf @a` deleting `b` after a note (decided redirect, uniform) or refusing and asking for `@b` (recommended: the redirect is for finding things, and deleting the survivor by typing the old id is the one place a note arrives too late).
6. **A `kill tags` removal kind** to shrink large merges' removals by two thirds: not now (recommended); it is a new kind for a cost that compaction and encryption make small.
7. **Where reappearance is reported.** An `ls` marker plus `cd` and app badges (recommended), or only when the stub is typed (decision 2.4's minimum for data conflicts, but a stub is reached by edges, not typed, so the marker is what makes it findable).
8. **Warn before a large merge.** `mg` could state the number of edges and the operation size above, say, 10,000 edges and ask to proceed (recommended: it is the one command whose cost is proportional to a node's degree and runs for seconds on every device).

## 8. Problems found

1. The decided 3.3 text says chains need no rule; a concurrent chain leaves `a -> b -> c` as two edges and opposite merges leave a two-cycle, so readers need a hop bound and a cycle stop (amendment 4).
2. Finishing a stub with the plain `mergeNode` would turn the stub's `merged-into` edge into a loop on the survivor (`mergeNode` makes edges between the two nodes self loops) and lose the redirect (amendment 3).
3. `mergeNode` (`cli/src/Graph/Utils.hs`) does not yet move the edges a node labels, which labels as nodes requires; both labels drafts note it.
4. `mg` reads data with `copyRawData` (`cli/src/Graph/Command.hs`), which fetches the blob; on a SQLite graph the copy is a set-data by hash.
5. The decision log's 3.3 lists "`a`'s data and every other edge of `a` are removed" but not that the removal must list every live tag of each edge (an edge re-added twice has two); the spec's "removal by observed tags" covers it, and the implementation must read all tags, not one.
6. The `--keep` resolution relies on a set-data's `replaces` naming versions of another node; the conflict drafts allow it ("a tag is a tag wherever it lives") but the spec text should say so when it is rewritten.
7. The batch-3 drafts' statement that fusing two system nodes by fan-out is cosmetic is not right under forwarding: a fused `tags` lists the other node's children. If forwarding is ever adopted, writers should refuse merging into a system node or programs must report such a class.
8. The owner's description of candidate 4 omits causal delivery; without it the design diverges in ordinary chains, not only under concurrent merges (model4.py, 254 of 794 histories).
