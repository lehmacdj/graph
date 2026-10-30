# Merging nodes (`mg`) under sync: the design space (opus)

Status: draft for the owner, 2026-10-30. Nothing is built and no repository file was changed. It builds on the spec (`docs/storage-sync.md`), the decision log as of 2026-10-30 (3.3: `mg` leaves a `merged-into` stub), the batch 3 drafts (both proposed forwarding), the conflicts drafts, the labels decisions and the two label-index drafts. Concurrency claims in sections 3 and 5 were checked with a small executable model (section 8). Ids are shortened (`a`, `b`, `P1`); `MI` stands for the `merged-into` system label.

Terms:

- **tag**: the identity of one add action, `(device, seq, index)`, as in the spec. An edge exists while one of its tags is live.
- **merged-away node** (`a`) and **survivor** (`b`): `mg a b` folds `a` into `b`.
- **stub**: under the decided design, the merged-away node `a` kept alive by its one edge `a -MI-> b`.
- **reappeared stub**: a stub with anything besides its `MI` edge (an edge or data another device added without having seen the merge).
- **concurrent**: two operations where neither writer had seen the other.
- **version vector (VV)**: `device → highest seq` applied. It says exactly which tags a device had seen, because each device's operations are applied in seq order.
- **read-through**: a reading rule that shows one node's facts under another id without moving any row.

## 0. Summary and recommendation

**Keep the decided design (copying plus a stub, 3.3), amended in four places:**

1. **A label stub reads as its survivor (read-through for labels, design D5).** An edge labelled by a stub is shown and matched as labelled by the stub's survivor. Then `mg` of a label node no longer moves its uses at all. A label used 100,000 times merges in under 1 KB of operations, with no local rewrite. A concurrent use of the merged-away label is read as the survivor's use. Nothing else in the format changes. The reading machinery already exists: plain label twins already read as one label.
2. **Resolving a stub id follows chains, and stops at cycles and forks.** "Chains need no rule" holds only for merges made one after another. Concurrent merges leave chains (`a -MI-> b -MI-> c`). Merges in opposite directions leave cycles (`a -MI-> b`, `b -MI-> a`). The model shows both.
3. **Moved edges are explicit adds even when the survivor already has the edge.** Without this, a concurrent removal of the survivor's copy of an edge removes the connection from both nodes (case 3 in section 5).
4. **`mg` never copies the merged-away node's own `MI` edges.** "Finishing" a reappeared stub copies everything except its `MI` edge.

**Why not the others.** Forwarding (candidate 1) has the best concurrency behaviour. But it is permanent format, it makes merges irreversible, and it fuses the two targets of a fan-out (system nodes included, which is not cosmetic). The owner's merge-with-seen action (candidate 4) gives the same results as the stub design in every concurrent case but three, and in those three it is better. But it adds a new action kind with a version vector and a permanent routing rule. That rule needs a fan-out tie-break and a cycle rule: the model looped without one. It also needs a second local copy of every moved edge's original ids. Candidate 4's main gain is small operations for big merges. Read-through for labels (amendment 1) gets that gain for labels, the case that matters, without a format change. The `merged-ids` node (candidate 3) behaves like the stub but costs more and needs more special logic. Every rejected option stays possible later as a new action kind.

## 1. What `mg` must do, and the rules it works under

Uses:

- U1. Merge duplicate nodes the user made. These are usually small: tens of edges, maybe data on one side.
- U2. Fold duplicate plain label nodes with one text. They already read as one label by hash (decided 2026-10-29), so this is tidying. Duplicates come from concurrent creation or from the gap where a label's text has not arrived. A duplicate gets uses only until the devices sync, because writers then pick the first by code point order. So duplicates usually have few uses.
- U3. Adopt a plain label into a semantic one, or fold semantic homonyms. This is deliberate and rare. It is the case that can touch 100,000 uses: the label-index Fable draft makes `mg P L` the bulk adoption path.
- U4. Keep printed and stored ids meaningful: ids in notes, scripts, the app's navigation stack, and operations written before the merge arrived.

Rules from the spec that every design must keep:

- Every action is idempotent and independent of apply order. Delivery is per-device seq order, **not causal**: an operation can arrive before operations its writer had seen.
- Edges are an add-wins observed-remove set. A removal kills the tags it lists, wherever they are.
- Explicit adds always add. Commands change only what changes.
- Data is a multi-value register (decided). Concurrent versions are kept and shown.
- History is kept forever. Seeds re-add live facts under fresh tags.
- The owner's answer 14: an operation that cannot apply yet is skipped, not waited on. So a design must not depend on holding a merge back until everything its writer saw has arrived. Waiting would spread one device's stall to everyone.

## 2. The design space

A merge design answers four questions:

| axis | options |
|---|---|
| A. What the operation carries | (i) explicit per-fact actions (copies and removals); (ii) one compact action that receivers expand; (iii) graph data only (edges and data) |
| B. Which facts the merge covers | (i) what the writer saw; (ii) every fact naming `a`, ever (past, concurrent, future) |
| C. Identity | (i) an equivalence: `a` and `b` are one node, in both directions; (ii) a directed redirect from `a` to `b`, which needs rules for forks and cycles |
| D. Where ids are mapped | (i) when applying: rows hold mapped ids; (ii) when reading: rows keep raw ids and readers map; (iii) only for typed or stored ids |

The designs found (D1 to D4 are the four candidates):

- **D1, forwarding** (the batch 3 drafts): A(ii), B(ii), C(i), D(i). One `merge {node, into}` action. Classes form by union. Each class shows under a representative. Rows are stored under representatives.
- **D2, copying plus a stub** (decided 3.3): A(i) plus one edge, B(i), D(iii). The stub's `MI` edge redirects typed ids.
- **D3, a `merged-ids` node**: like D2, but the redirect is `merged-ids -"<a's id as text>"-> b` and `a` is not kept.
- **D4, a merge action with a seen VV** (the owner's idea): A(ii), B(i), C(ii), D(i). One action `merge {node a, into b, seen VV}`. Receivers move `a`'s seen tags to `b` and keep the tags. The action's own tag is the tag of the stub edge `a -MI-> b`.
- **D5, read-through for labels** (new; an add-on to D2 or D4): A(iii), D(ii) for the label position only. An edge labelled by a stub reads as labelled by the stub's survivor, so `mg` of a label leaves its uses where they are.
- **D6, read-through for every position**: forwarding expressed as graph data. Every reader unions a node with the stubs pointing to it. Removing the stub edge is an unmerge.
- **D7, directed forwarding** (an alternative named in both batch 3 drafts): one effective destination per node, chosen by time. A late-arriving earlier merge displaces a later one, so rows must keep raw ids, or every query must map them.
- **D8, a move action listing tags**: `move {a, b, tags}`. This is D4 with the exact moved tags instead of a VV. It costs about 26 bytes per moved fact instead of about 118. Moves of one tag form a tree, so no cycle rule is needed, but forks still need a tie-break.
- **D9, avoid big merges**: make U2 and U3 rare or unnecessary. Examples: ids derived from the text for plain labels, so duplicates never arise; or adoption through label-index entries without moving uses. This reduces how often big merges happen. It does not solve U1 or U4.

D6 is rejected below in one line. It restores the cost both batch 3 drafts avoided: every traversal in both implementations would have to union classes. D5 is D6 restricted to the one position where this union already happens (section 3.5). D7 is dominated by D1 and D4: it keeps D1's format cost and needs D4's raw ids. D8 is noted as a variant of D4. D9 is context, not a design.

## 3. The designs in detail

Size estimates use the spec's CBOR layout with 12-character NIDs. An add-edge is about 45 bytes. A remove-edge with one tag is about 73 bytes. So moving one fact by copying costs about 118 bytes. Encryption padding (Padmé) adds about 3%. "Ordinary merge" means a node with 10 incident edges and data on one side. "Big label merge" means a label used by 100,000 edges, plus about 3 incident edges (name, index entry, membership).

### 3.1 D1, forwarding

**Format.** Kind 6, `merge {node, into}`. The permanent rules: union classes, the representative rule (smallest id that was never merged away), "a class's data versions are the union of its members'", replaces lists may name other nodes' versions, and merges are never pruned.

**Local state.** A `merge` table and an `alias` table. Every add and set-data is mapped to the representative before insert. Applying a merge renames the old representative's rows.

**Readers and writers.** Every typed or stored id goes through one alias lookup. Queries are unchanged. `mg` writes one action, plus a resolving set-data for `--keep`. Seeds and snapshots must carry every merge as recorded. The join compares states through the classes.

**Sizes.** Ordinary merge: about 32 bytes, plus about 100 for `--keep`. Big label merge: about 32 bytes. Locally, 100,000 rows are renamed (3 to 5.5 s measured by the batch 3 Opus draft), with no tombstones.

**Behaviour.** Every edit of `a`, concurrent or late, lands on `b`. A concurrent removal of one of `a`'s edges stays removed. Chains, fan-in and opposite merges become one node. In a fan-out (`a→b` and `a→c` concurrently), `b` and `c` become one node. If `b` and `c` are system nodes, their contents fuse: `ls @tags` would list `import-urls`' children. The Fable draft calls this cosmetic. It is only cosmetic for lookups by fixed id, not for contents. There is no unmerge: rows lose their raw ids, and `a`'s id resolves to `b` forever, even after a manual split.

**What the user sees.** `a` disappears. Its id resolves with a note. Concurrent edits merge silently.

**Later additions without a format change:** none of the core. Unmerge would be a new kind, and it needs raw ids back (a rebuild).

**Lasting complexity:** high and permanent. One action kind, a class and representative rule, canonical rows, the alias lookup, register folding across nodes, and carrying merges in seeds, snapshots and joins. **Effort:** medium in both implementations.

### 3.2 D2, copying plus a stub (decided)

**Format:** none.

**Local state:** none new. The stub is an ordinary node and edge.

**Writers.** `mg a b` writes, in one change: an add for each of `a`'s incident and labelled edges with `a` replaced by `b` (today only for edges `b` lacks); removals of `a`'s live tags; its node tags removed; `a`'s data moved or dropped (`--keep` writes a resolving set-data on `b`); and the stub edge `a -MI-> b`.

**Readers.** Typed or stored ids of a stub resolve through its `MI` edge, with a note. A reappeared stub is detected and reported, with an offer to finish the merge. Listings may hide `MI` edges.

**Sizes.** Ordinary merge: about 1.5 KB (10 × 118, plus the stub edge, data and node-tag actions). Big label merge: about 11.8 MB, about 12.2 MB padded, as a 3-part atomic group. It stays in the history forever. It leaves 100,000 tombstones (about 4 MB locally) and takes 3 to 5 s to apply on every device.

**Behaviour.** See section 5. Concurrent adds to `a` stay on `a`, and the stub reappears. A concurrent removal of `a`'s edge is undone, because the copy has a fresh tag. A concurrent removal of `b`'s existing copy of an edge loses the connection entirely (case 3). Opposite merges swap the two nodes' edges and leave an `MI` cycle. Concurrent chains leave multi-hop `MI` chains. A fan-out copies `a`'s edges to both targets and leaves two `MI` edges. Nothing fuses, and system nodes stay apart.

**What the user sees.** The stub shows in `b`'s backlinks (hideable). Reappeared stubs come with an offer to finish the merge.

**Later additions without a format change:** read-through for labels (D5), the resolution rules, and explicit adds. D1 or D4 can come later as new kinds.

**Lasting complexity:** low. One system label, stub detection, and id resolution. **Effort:** low; it is mostly today's `mergeNode`.

**Unmerge by hand works and keeps the old id.** Move the edges back onto `a` and remove the stub edge. No other design restores `a`'s id.

### 3.3 D3, a `merged-ids` node keyed by the old id

**Format:** none. **Local:** none.

**Writers.** The same copying as D2, but `a` is deleted outright. They write `merged-ids -P-> b`, where `P` is the plain label whose text is `a`'s id. That means creating `P` if needed (an add-node, a membership edge, the inline text, and an index entry if the label index is adopted) plus the entry: about 180 to 225 bytes instead of D2's 45.

**Readers.** A typed id that names no node is hashed and looked up under `merged-ids`. A reappeared `a` is a plain node with no visible link to `b`. Detecting it needs that same lookup for every node shown.

**Sizes:** D2's plus about 200 bytes.

**Behaviour:** the same as D2 for edges. Chains are rewritten the same way, because the entry is an edge touching `b`.

**What the user sees.** No stub in backlinks; `merged-ids` is excluded like other large system nodes. That is its one advantage. D2 gets the same by hiding `MI` edges.

**Lasting complexity:** more than D2. Ids stored as label text, one plain label per merge (more entries in a set already 111k strong), and a lookup by text for ids. **Verdict:** dominated by D2. The decided rejection stands.

### 3.4 D4, a merge action with a seen VV (the owner's idea)

**Format.** A new kind: `merge {node a, into b, seen}`. `seen` is the writer's VV. It only needs the devices that have live facts touching `a`, usually 1 to 3 entries of about 22 bytes each. A tag `(d, s, i)` counts as seen when `s ≤ seen[d]`, plus earlier actions of the same operation. The action's tag is the tag of an implicit stub edge `a -MI-> b`. Data is written explicitly, as in D2. Moving data versions is possible, but adds a rule.

**The rule receivers apply (permanent).** Each position of each live tag that names `a` is routed. A merge `M` from node `n` covers tag `t` when `t` is seen by `M`, and when the route of `t` computed from only the merges `M` had seen ends at `n`. This is "the writer saw `t` on `n`." The model shows this recursion is required. Without it, two merges in opposite directions move `a`'s seen edges to `b` and back, and the result depends on arrival order. Two more rules are needed:

- **Fork**: several merges cover `t` at one node (one node merged into two). Pick one, for example the largest tag.
- **Cycle**: the route returns to a node it has visited. Stop at the smallest id on the cycle. The model found a 3-device history (forks and opposite chains) where the route loops forever without this rule.

With both rules, the result was a function of the set of operations in all 3,000 random histories tried (21,408 merges).

**Local state.** The merge records with their VVs, kept to redirect seen adds that arrive late. Every moved row's original ids, because a later-arriving merge can change routes that have already been applied: a concurrent merge outside some `seen`, or a fork with a larger tag. Operations are deleted after apply (the `op` table holds them only in transit), so the original ids must be stored, for example in a side table with one row per moved tag. A record can only be pruned once every device has seen it, because a concurrent merge that arrives later must be routed without it. That needs the device status objects, and a silent device blocks pruning. So in practice records are kept forever. Snapshots must carry them.

**Writers.** One action, plus explicit data actions. Writers resolve stub ids first, as in D2.

**Sizes.** Ordinary merge: about 32 + 22 × devices + about 200 for data, so about 300 bytes. Big label merge: about 100 bytes of operation. Locally, 100,000 rows are rewritten (3 to 5 s) and 100,000 original-id rows are stored (about 7 MB).

**Behaviour.** In the model it matches D2 in every case except three, and it is better in each of the three. A concurrent removal of a moved edge stays removed, because the tag is kept. A concurrent removal of `b`'s copy keeps `a`'s copy. Creation times are kept. Opposite merges, concurrent chains and adds into `a` give exactly D2's results: swapped edges, `MI` cycles and chains, and reappeared stubs. In a fan-out, `a`'s edges go to one target instead of copies to both. For labels, a concurrent use of the merged-away label stays on the stub, as in D2.

**What the user sees:** the same as D2.

**Later additions.** As a later new kind, old readers would keep the operation and show nothing of the merge (no move, no stub) until they upgrade.

**Lasting complexity:** the highest. It keeps D2's concepts (stubs, reappearance, resolution) and adds D1-like format concepts: a kind, a VV field, a recursive routing rule with fork and cycle rules, original ids stored locally, and records kept forever and carried in snapshots. **Effort:** high, and the routing rule must agree exactly in Haskell and Swift.

**Variant D8** (explicit tag lists instead of the VV). It removes the recursion and the cycle rule: the moves of one tag form a tree. But it costs about 26 bytes per moved fact (2.6 MB for the big label merge), still needs a fork rule, and still needs original ids stored.

### 3.5 D5, read-through for labels (new; amends D2)

**Rule (reading only).** The label of an edge is read through stubs. If the label node has one live `MI` edge, the edge is shown and matched as labelled by its target, followed transitively. Chains are followed. At a cycle or a fork the label is shown by id (`*@a` in `ge`, the full id in the app) with a note.

**Why this is cheap.** Under labels as nodes, every reader already maps each label node to its label information: kind, text or names. This happens once per distinct label (the `LabelReading` effect of the label-types draft) and is cached. Readers also already treat a set of label nodes as one label: plain twins match and list together by hash. Read-through adds one case to that mapping (a stub reads as its target). For matching, it adds one reverse probe: the stubs pointing at a label, through `edge_ols`.

**Writers.** `mg` of a node that is used as a label moves its incident edges as in D2 (names, description, index entries; it drops plain membership and text as decided). It leaves the uses where they are. Removing the uses of a label (`rm`, `rn`) lists the tags of every raw edge that reads as the edge, as already decided for plain twins. `rmnf L` (answer 4) also removes edges labelled by stubs into `L`, because they read as `L`.

**Sizes.** Big label merge: under 1 KB. No local rewrite and no tombstones. Reading costs one cached probe per distinct label.

**Behaviour.** A concurrent use of the merged-away label (or a late-arriving creation of it) reads as the survivor's use. This is forwarding, for the label position only. Removing the stub edge un-merges the label's uses, because rows keep their raw label. Combined with D2, the stub still "reappears" when it gains incident edges. It does not reappear for uses.

**What the user sees.** The merged label's uses show under the survivor's text or name. `ls @P2` (the stub) notes "merged into `@P1`".

**Lasting complexity.** One reading rule, an extension of the twin rule. Every label matcher must apply it, in both implementations. **Effort:** low to medium.

### 3.6 Frequency of big merges (D9 context)

With twins read as one by hash, U2 merges are tidying and small. With `join --merge` matching plain labels by hash, joins produce no twins. The 100,000-use case is U3, a deliberate bulk adoption or folding of semantic labels. It is rare, but it is exactly what the label-index drafts route through `mg`. Under D2 alone each one costs about 12 MB of history. D5 removes that cost. Ids derived from the text would remove U2 merges entirely. That stays the labels question already answered (random ids). Nothing here depends on it.

## 4. Comparison

| | D1 forwarding | D2 stub (decided) | D2 + D5 (recommended) | D3 merged-ids | D4 merge + seen VV |
|---|---|---|---|---|---|
| format change | kind 6, permanent rules | none | none | none | new kind with VV, permanent routing rule |
| local state | merge and alias tables, canonical rows | none | none | none | merge records with VVs, original ids of moved rows |
| ordinary merge, ops | ~32 B | ~1.5 KB | ~1.5 KB | ~1.7 KB | ~300 B |
| 100k-use label merge, ops | ~32 B | ~12 MB group | < 1 KB | ~12 MB group | ~100 B |
| 100k-use label merge, local | rename 100k rows | +100k rows and tombstones | nothing | as D2 | rename 100k rows, store 100k original-id rows |
| 100k-member node merge (endpoint), ops | ~32 B | ~12 MB | ~12 MB | ~12 MB | ~100 B |
| concurrent add to `a` | on `b` | stub reappears | stub reappears; a label use reads as `b` | `a` reappears, unlinked | stub reappears |
| concurrent removal of `a`'s edge | stays removed | undone (on `b`) | undone | undone | stays removed |
| concurrent removal of `b`'s copy | `a`'s copy kept | connection lost (fix: Q4) | kept with Q4 | lost | kept |
| concurrent data edit of `a` | lands on `b` | stub conflicted, `b` has the old copy | same | same | same |
| opposite merges | one node | edges swapped, `MI` cycle | same, resolution rule | same | same |
| concurrent chain | one node | `MI` chain, middle stub reappears | same, followed | same | same |
| fan-out `a→b`, `a→c` | `b`, `c` fused (system nodes too) | copies on both, two `MI` | same | same | one target by tag, two `MI` |
| system nodes | can fuse contents | never fuse | never fuse | never fuse | never fuse |
| late seen add | on `b` | tombstoned and copied | same | same | redirected by the record |
| seeds, joins, snapshots | carry merges | nothing | nothing | nothing | snapshots carry records |
| undo by hand | impossible; id stays merged | move back, remove stub; id restored | same, and label uses unmerge by removing the stub | lost id | move back; id restored |
| creation times kept | yes | needs the copy field | yes for label uses | needs the field | yes |
| lasting concepts | 6 permanent | 3 | 4 | 4 and text-keyed ids | 3 of D2 + 5 permanent |
| implementation effort | medium | low | low to medium | low to medium | high |

## 5. Concurrent cases, as the model computed them

Two devices start from the same graph. A runs `mg a b`; B runs the action in the left column without having seen the merge. The final visible edges are below. All three designs are deterministic, and both devices agree in every case.

| # | B does | D1 | D2 | D4 |
|---|---|---|---|---|
| 1 | adds `a -n-> z` | `b -n-> z` | `a -n-> z` on the stub | as D2 |
| 2 | removes `a -k-> w` | removed | `b -k-> w` (removal undone) | removed |
| 3 | removes `x -l-> b` (`a` had `x -l-> a`) | `x -l-> b` | no edge from `x` at all | `x -l-> b` |
| 4 | `mg b a` | one node `a` (the smaller id) | `x -l-> b`, `y -m-> a`, `a -MI-> b`, `b -MI-> a` (edges swapped) | as D2 |
| 5 | `mg b c` | all on `c` | `a -MI-> b -MI-> c`; `a`'s edges on `b` | as D2 |
| 6 | `mg a c` | all on `b` (`b`, `c` fused) | `a`'s edges on both `b` and `c`; two `MI` | `a`'s edges on `c` only (larger tag) |
| 7 | `mg q a` | `q`'s edges on `b` | `q`'s edges on `a`; `q -MI-> a -MI-> b` | as D2 |
| 8 | uses label `a`: `x -a-> y` | `x -b-> y` | `x -a-> y`, a nameless semantic label on a stub | as D2 |
| 9 | the same `mg a b` | one node | one stub, one `MI` edge | as D2 |

With D5, case 8 reads `x -b-> y` under D2 and under D4. Cases 4, 5 and 7 show why stub resolution needs chain and cycle rules. Case 3 is amendment 3. Case 2 is the remaining weakness of copying. It undoes a concurrent deletion, which is the keep-the-edge side the spec already prefers elsewhere.

Other cases, by reasoning:

- **`rmnf a` concurrent with `mg a b`.** D2: the delete is undone, because `a`'s edges are on `b` under fresh tags; `a`'s data is nulled twice. D1 and D4: `a`'s edges are gone from `b`.
- **`rmnf b` concurrent with `mg a b`.** In every design `b` survives holding what came from `a`.
- **A data edit of `a` concurrent with the merge.** D2 and D4 (data explicit): `a` holds `{null, edit}` (conflicted, reappeared) and `b` holds the old copy. D1: the edit lands on `b`.
- **Opposite merges with opposite `--keep`.** D2 and D4: each node shows a conflict between its value and the null (decided). Nothing is lost.
- **Late creating operation of a merged plain label (the gap).** D2 and D4: the stub regains membership and text, so it reappears as a plain twin. D5 reads its uses as the survivor's. D1: it folds into the survivor.
- **A merge into a system node, forked into two system nodes.** D2 and D4: no fusion. D1: fused contents.
- **Seeds, re-seeds, joins.** D2 and D5: the stub is an edge and travels like any edge. D4: records can be dropped at a re-seed, because no operation from before the re-seed arrives afterwards; a join's re-issued unuploaded add is unseen and stays on `a`. D1: merges must be re-emitted as recorded.
- **Snapshots and compaction.** Compaction copies bytes, so it is unaffected in every design. Snapshots carry D1's merges and D4's records; D2 needs nothing.

## 6. Findings about the decided 3.3 entry

The core of 3.3 stands. These parts should change or be stated:

1. **"Chains need no rule" is true only for merges made in sequence.** Cases 4, 5 and 7: concurrent merges leave `MI` chains and cycles that no later `mg` rewrites. Resolving an id must follow chains, and must stop at a cycle or a fork (Q3).
2. **Opposite concurrent merges swap the two nodes' edges.** Case 4: each stub holds the other's former edges and points at the other. Nothing is lost, and both are reported as reappeared. The report should say "merged into each other" and offer to finish into one of them.
3. **3.3 does not say what an edge labelled by a stub reads as.** It says "the stub redirects only uses by id (`*@a`, operations written before the merge arrived)". That could mean the edge reads as labelled by `b` (read-through) or that it reports a reappearance. Read literally under the semantic-label rule, a used stub is a nameless semantic label. Recommendation: read-through (D5), and stop moving uses (Q2).
4. **Moved edges that the survivor already has must still be added.** Case 3: today's `mergeNode` adds only the edges `b` lacks, so a concurrent removal of `b`'s copy leaves no edge at all. This is the same gap the batch 3 drafts found in `rn`/`mv` (their Q4 and question 1). The Fable draft exempted `mg` from that fix; case 3 shows it should not be exempt (Q4).
5. **`mg` and "finish the merge" must skip `MI` edges of the merged-away node.** If a writer did not resolve a stub id first, `mg a c` on a stub would copy `a -MI-> b` to `c` and turn `c` into a stub. Resolve first, and never copy `MI` out-edges.
6. **Costs not listed in 3.3.** Each later `mg b c` rewrites every stub pointing at `b`: 2 actions per earlier merge into `b`. A concurrent data edit of `a` leaves `b` with the old copy and `a` conflicted. Both are acceptable, but should be recorded.

## 7. Open questions for the owner

**Q1. Merge representation: keep the stub (D2), or forwarding (D1), or the merge-with-seen action (D4).**

- D2: no format change, reversible by hand, no fusing. Concurrent edits make the stub reappear, and big merges are big unless D5 is adopted.
- D1: everything lands on the survivor and merges are tiny. It is permanent and irreversible, and forks fuse nodes.
- D4: tiny operations and kept tags. It has D2's user-visible behaviour plus a permanent routing rule with fork and cycle rules, original ids stored locally, and records kept forever.
- **Recommend D2.** Either D1 or D4 can come later as a new kind, at the cost of a window where un-upgraded readers do not see the merge.

**Q2. Label read-through (D5): adopt it, and stop moving a label's uses in `mg`?**

- Yes: label merges are tiny, concurrent uses are handled, and label uses can be unmerged by removing the stub. It costs one reading rule in every label matcher, an extension of the twin rule.
- No: big label merges cost about 12 MB each, and a concurrent use shows as a nameless label on a reappeared stub.
- **Recommend yes.**

**Q3. Resolving a stub id.**

- Follow chains. At a cycle or a fork, `ge` refuses with the candidates listed (`@a was merged into @b and @c; name one`), and the app shows the stub with a banner.
- Alternative: pick by a fixed rule, such as the smallest id. That is silent, and it is a guess.
- **Recommend refusing with the list.**

**Q4. Moved edges as explicit adds, even when the survivor has the edge.**

- Yes: the connection survives a concurrent removal of the survivor's copy. It costs one extra tag per shared edge, and that concurrent removal is undone, which is the keep-the-edge side.
- No (today): the connection can vanish from both nodes.
- **Recommend yes.** Apply the same rule to `rn`/`mv` destinations (batch 3 Q4).

**Q5. Finishing a reappeared stub: offered (decided), or automatic?**

- Automatic finishing would run on every device that detects the stub, concurrently, writing duplicate copies. This is the same problem the conflicts drafts found with automatic splits.
- **Recommend offered only.**

**Q6. Reserve anything in the format now for a later D1 or D4?**

- Nothing is needed. Both are new action kinds, and unknown kinds are kept and re-applied after an upgrade.
- **Recommend no.**

**Q7. `rmnf a` concurrent with `mg a b` undoes the delete under D2.**

- Accept it: it is rare, keeps edges, and is visible on `b`.
- The alternative is D4's tag-keeping.
- **Recommend accept.**

**Q8. Stubs in listings.**

- Hide `MI` edges in `ls` and in the app's backlinks by default, and show them with an option or on the stub itself.
- **Recommend hiding.**

**Q9. If D4 is preferred anyway, its rules.**

- `seen` restricted to devices with live facts on `a`.
- Fork: the largest merge tag wins.
- Cycle: the smallest id on the cycle.
- Data written explicitly, not moved.
- Original ids of moved rows kept locally. Records kept forever and carried in snapshots.
- Consider D8 (explicit tag lists) instead: it drops the recursion and cycle rule for about 26 bytes per moved fact.

## 8. Evidence

`model.py` (in this draft's directory). It is Python with no dependencies, and runs in under a second. It implements:

- D1 from scratch: union-find and the representative rule over an OR-set;
- D2 as writer-side copying over the OR-set;
- D4 from scratch: the routing rule with "covered when the route under `M`'s seen set ends at `M`'s node", the largest-tag fork rule, and the smallest-id cycle rule.

It runs the nine scenarios of section 5 on two devices and asserts that both reach the same state. It also generates 3,000 random 3-device histories (adds, removals, merges, gossip; 21,408 merges in total) and evaluates D4 on each. It checked 400 of them in 3 random delivery orders, evaluating every prefix.

Findings:

- Without the cycle rule, D4's route loops on a 3-device history: forks combined with merges in opposite directions.
- With it, every history evaluates.

What it does not model: data registers, node tags and existence, label kinds, groups, and an incremental D4 applier. The final state is computed from scratch, so order independence holds by construction; an incremental applier must store original ids to match it. Sizes are estimates from the CBOR layout, not encoded bytes. Apply times are the batch 3 Opus draft's measurements.
