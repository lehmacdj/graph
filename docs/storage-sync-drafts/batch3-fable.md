# Batch 3: commands that rearrange facts (fable)

Status: design for the owner, not built. It takes the owner's answers of 2026-10-29 to labels-as-nodes question 1 as given: plain label nodes with one text count as one label everywhere (matched by hash, read together, written to one of them, never merged automatically), and duplicates are folded by hand with `mg`; `dd` keeps its long name `dedup` for edges. It covers `rn`, `cl`, `mv`, `cp`, `dd`, `mg` and the split of a conflicted node under the operation log and sync, and gives a full design for forwarding merged nodes (decision 3.3). What is permanent is marked where it is defined: the merge action (5.2), the representative rule (5.3) and that rows live under representatives (5.4); the local schema, the apply algorithm and the programs' handling of stale ids are policy. Section 9 lists the open questions with recommendations. The model of section 5.12 was run (`model.py` beside this file); nothing else here was executed. Examples use the conventions of `cli/docs/commands.md` and the labels drafts (`@N` a node, `author@P` a label node, `<member>` a system label) and were not run.

## 0. Summary

- **Renaming, moving and copying an edge are what they are today in the format: a removal of the observed tags and an add.** Concurrent edits of the same edge compose by add-wins, so the user can end with two edges (the renamed and the moved one, or two renames); every outcome keeps everything either device wrote and converges. The one choice to make is whether the destination edge of `rn`/`mv` is an explicit add (a fresh tag even when it exists), as `mk`, `cl` and `cp` write, or an ensure write as today; I recommend explicit (section 2.1, open question 1).
- **Merging becomes one action.** `mg O S` writes a **merge action** `merge(O, S)` ("O is S"), plus at most one set-data for the survivor's data, and no edge actions at all. Readers keep the set of merge pairs, compute each node's **representative** by a deterministic rule from that set, and keep every row of the materialized tables under representatives: an add that names a merged-away node is stored under its representative, and when a merge arrives the merged-away node's rows are renamed. This is forwarding: an edit made to O anywhere, before or after the merge, lands on S; a removal of one of O's edges removes it from S; O's data versions fold into S's register. Every query stays as it is, because rows already carry the right ids; only ids typed by the user or kept outside the graph (bookmarks, history, program tables) go through one lookup.
- **Chains, fan-in, concurrent merges in both directions and fan-out all converge** because merges are equalities: the pairs form components, and a component is one node whose id is the smallest member never merged away (else the smallest member). A system node is never merged away by a conforming writer, so it is always its own representative; even a bad writer's merge of a system node is cosmetic, since every program finds it through the same lookup.
- **Forwarding should be in version 1.** It makes `mg` (including folding duplicate plain label nodes) and merging big label nodes one action instead of two per edge, keeps the creation time of every moved edge, creates no tombstones, and is the only thing that makes the duplicates labels-as-nodes produces (two devices creating one label, the text gap) tidy up correctly: without it a stale device's edit resurrects the merged-away node. Added later it would still work (old readers keep the operation and apply it at upgrade), but until then they would not see the merge at all.
- **Splitting a conflicted node** is a new node with the other version and copies of the node's edges, and a resolution of the original to the version it keeps. Nothing new in the format.
- **Batch 2 needs two things stated that forwarding and these commands rely on**: version tombstones (a set-data may replace a version that has not arrived yet, exactly as a remove-edge may precede its add), and that concurrent versions with equal content are one version (both labels drafts ask for it; merging two plain label nodes with one text relies on it).

## 1. What the commands have in common

A command is one change: one transaction locally, one operation or atomic group remotely, applied whole everywhere (the groups design). Within it:

- **Removals kill observed tags.** Every removal a command writes lists the tags it saw; a tag added concurrently elsewhere survives, and with it the fact (add-wins). This is the whole concurrency story for edges, and none of the commands below changes it.
- **Facts have no identity across a rearrangement.** An edge is the triple; renaming or moving it is removing one fact and adding another. Two devices that rename and move the same edge end with two edges, because nothing says the two adds are "the same edge after two edits". The only model that composes those edits is one with edge identity (an edge that is itself a node, carrying source, label and sink as data that is edited); that is a different data model, far larger than this batch, and I do not propose it. Decisions 3.1 and 3.2 (accept both edges) stand, and section 2 says exactly what the user sees.
- **Ids typed or stored are resolved first.** With forwarding, a command maps every node id it takes from the user, from history or from a program table to its representative before resolving paths (section 5.9), and writes only representatives, so a conforming writer never writes a merge whose `from` is already merged away on its own device.
- **The time a fact was created** (decision 4.4: add actions carry an optional "originally created at", and rows record it): recommended that `rn`, `mv` and `dd` set it on the add from the removed edge's row, so a rename does not make an edge new; `cl` and `cp` leave it out (a copy is new). Forwarding keeps it for free, since moved rows are renamed, not re-added.

The analysis of each command below has the same shape: the actions it writes; what happens against a concurrent edit, rename, move, merge or delete of the same facts on another device; what a device that applies the operations late sees; whether the result converges and matches what the user meant. "Late device" means a device that applies the command's operation after having applied, or before applying, the concurrent operations; since every effect is order-independent (tags, tombstones, version tombstones, the alias rule), it sees the same end state, and the only question is what it sees in between, which is one atomic step per operation.

## 2. `rn` and `cl`

### 2.1 Actions

`rn p q` selects one edge `e = (s, L, o)` and computes the destination edges `{(s_i, L', o)}` (one per parent; several only with `--all-parents`). It writes: `remove-edge e [tags observed]` unless `e` is among the destination edges; and for each destination edge an `add-edge`. `cl` writes only the adds. Under labels as nodes the destination's last step resolves as a construction: an existing label node, or a new plain label node created in the same operation (`add-node P`, `add-edge (plain-labels, <member>, P)`, `set-data P := text`), as the labels drafts say.

**Explicit or ensure.** Today `rn` adds the destination only if it does not exist (`unlessM edgeExists`), while `cl`, `cp` and `mk` always add a fresh tag. The decided rule "commands change only what changes" lists renaming among the rearrangements and so supports today's `rn`; the decided rule "explicit adds always add" supports a fresh tag for a fact the user spelled out. They meet exactly here:

```
graph: 0 -a-> 1, 0 -z-> 1
device A: rn a z          device B: rm z
```

| | A writes | result after sync | reads as |
|---|---|---|---|
| ensure (today) | `- 0 -a-> 1` only | no edge from 0 to 1 | A's rename and B's removal both "took", and 1 is reachable by neither label |
| explicit (recommended) | `- 0 -a-> 1`, `+ 0 -z-> 1` (fresh tag) | `0 -z-> 1` | the edge A named exists, as it would after `mk z/@1` or `cl a z` |

Recommendation: the destination edges of `rn`, `cl`, `mv` and `cp` are explicit adds, because the user spelled them out and the add-wins bias ("when in doubt keep the edge") applies to a fact a user named; `mg` and `dd` move facts the command derived from the graph and stay ensure writes. A destination equal to the original (`rn a a`) changes nothing and writes nothing. Cost: one tag row where the edge already existed. This narrows the decided sentence to "a rearranging command never removes and re-adds a fact that stays", which is what it was for (open question 1).

### 2.2 Concurrency

`e = (0, a, 1)` with tag `t`; device A runs `rn a z`, writing `remove [t]` and `add (0, z, 1)` with tag `t'`. Concurrently on B:

| B does | B writes | result | converges | matches intent |
|---|---|---|---|---|
| `rm a` | `remove [t]` | `0 -z-> 1` | yes | add-wins: the renamed edge stays; B removes `z` if it wants it gone |
| `rn a y` | `remove [t]`, `add (0, y, 1)` | `0 -y-> 1` and `0 -z-> 1` | yes | decision 3.1: both; the user removes one |
| `mv a @5` | `remove [t]`, `add (5, a, 1)` | `0 -z-> 1` and `5 -a-> 1` | yes | decision 3.2: two edges; the composed edit `5 -z-> 1` is not expressible without edge identity (section 1) |
| `mk a/@1` (re-adds `e`) | `add (0, a, 1)` tag `u` | `0 -a-> 1` (by `u`) and `0 -z-> 1` | yes | add-wins; the user sees the old name is back and removes it |
| `rmnf @1` | removes `t`, 1's node tags, 1's data (a null version) | `0 -z-> 1`; node 1 exists, data as B left it | yes | decision 1.4: the node survives through the new edge, empty |
| `rmnf @0` | removes `t` and 0's other edges and tags | `0 -z-> 1`; node 0 survives as the edge's source | yes | same |
| `mg @1 @7` (1 merged away) | today: `remove [t]`, `add (0, a, 7)`, delete 1; with forwarding: `merge(1, 7)` | today: `0 -a-> 7` and `0 -z-> 1`: node 1 is back; with forwarding: `0 -z-> 7` | yes | only forwarding matches: the renamed edge lands on the survivor |
| `mg @0 @7` (0 merged away) | likewise | today: `7 -a-> 1` and `0 -z-> 1`; with forwarding `7 -z-> 1` | yes | same |
| `rn x/author author@L` where A ran `rn x/author writer` on the same edge | both remove `t`; two adds | `x -writer-> o` and `x -author@L-> o` | yes | 3.1 |
| deletes the label node `L` that A renamed to (`rmnf author@L`, allowed on B because nothing used it there) | removes L's edges, tags, data | `x -*@L-> o`: the edge exists, its label nameless | yes | add-wins keeps the use; the labels drafts' degraded display; the user renames or recreates the name |
| `mg z@P_z' z@P_z` folding the destination's plain label node `P_z` into `P_z'` | `merge(P_z, P_z')` | the new edge reads `z` through `P_z'` | yes | before the merge arrives the two nodes already count as one label by hash, so nothing changes for the user either way |

A late device sees `e` disappear and the destination appear in one step, in whatever order the operations arrive; a removal that arrives before its add leaves a tombstone, so the add is dead on arrival. Convergence holds in every row because each device's state is the set of live tags mapped through the alias rule.

`cl` has no removal, so it only ever adds; nothing concurrent can make it diverge, and the only outcome worth a word is that a copy made of an edge whose endpoint is concurrently merged away lands on the survivor under forwarding.

## 3. `mv` and `cp`

### 3.1 Actions

`mv p q` selects the last edge of every match and moves it to leave from (or, reversed, arrive at) `q`'s one node `d`: for the set of originals `O` and moved edges `M`, it writes `remove` for each edge in `O − M` (tags observed) and `add` for each in `M − O` (explicit by the recommendation of 2.1; today ensure). `cp` writes the adds only. A moved edge keeps its label node.

### 3.2 Concurrency

As for `rn`, with the destination node in place of the destination label. Two cases differ:

- **The destination is concurrently deleted** (`rmnf @d` on B): the moved edges add fresh tags B never saw, so `d` survives holding the moved edges and nothing else (decision 1.4). Intent is split; the user sees `d` with only the moved edges and decides.
- **The destination is concurrently merged away** (`mg @d @e`): today the moved edges sit on `d`, which is back as a separate node; with forwarding they are on `e`.

Everything else (concurrent `rm`, `rn`, `mv` elsewhere, re-add, delete of the source) behaves as in the `rn` table, with two edges where both devices made different new facts from one original.

## 4. `dd`

`dd l` at node `n` with targets `a_1 < a_2 < … < a_k` (by id) of the `l` edges, `k ≥ 2`, writes `remove (n, l, a_i) [tags]` for each and `add (n, l_i, a_i)` for each (today ensure; derived facts, so ensure stays). Under labels as nodes `l_i` are plain texts: new plain label nodes are created in the operation. With one target it writes nothing.

Concurrency: a concurrent `mk l/…` at `n` adds a target A never saw; it survives as `l` beside A's `l1`, `l2`; the user runs `dd` again. Concurrent `dd l` on two devices with the same targets write the same removals and the same adds (two tags per new edge, one fact): converges to exactly what either intended. With different target sets the numbering differs and the union is a mess (`a` may be `l1` on both but `b` is `l2` on one and `l3` on the other), which converges and which the user tidies; rare enough to accept. A late device sees the renumbering in one step.

A note outside sync: the numbering `l1`, `l2` collides with an existing `l1` edge to another node (the code checks only the exact new edge), which is today's behaviour. `dd` (`dedup`) stays the command that tells apart edges with one label; duplicate plain label *nodes* are not its business: they count as one label already and are folded with `mg` (5.5).

## 5. `mg` and forwarding

### 5.1 Today, and why copying is not enough

`mg O S` today copies O's incident edges onto S (ensure writes), deletes O (removals of its observed edge tags and node tags, a null data version), and moves O's data to S when S has none. Labels as nodes adds the edges O labels and O's name edges to the copy, so merging a label node used by 100,000 edges is 200,000 actions, an atomic group of about 8 MiB, applied for seconds on every device, leaving 100,000 tombstones and resetting the creation time of every edge. And every concurrent or stale edit of O (an edge added, a rename of one of its edges, data set, a tag applied, another node merged into O) survives on O by add-wins and brings O back as a separate node with that edit alone (decision 3.3, and the labels drafts' `mg` paragraphs). The owner's intent in a merge is "O is S from now on", which copying cannot say.

### 5.2 The merge action (permanent)

| Kind | Action | Fields |
|---|---|---|
| 6 | merge node | 1: node (text NID, the merged-away node), 2: into (text NID, the survivor) |

Validity: both fields NIDs, and different from each other; otherwise the operation is invalid. A merge creates no tag and nothing ever removes it: the set of merge pairs of a graph is grow-only, and its union across devices is the set. Meaning: *the two ids name one node.* Everything else in this section is the reader's rule for turning that set into a state; it is deterministic from the set, so every device computes the same, and it is stated here as part of the format because the materialized tables, snapshots and every program's output depend on it.

### 5.3 Components and representatives (permanent rule)

The merge pairs, read as undirected, partition the node ids that occur in them into **components**; a node in no pair is a component of its own. Every component is one node. Its **representative** is:

1. the smallest id (code point order of the 12 characters, the order plain label duplicates already use) among the component's members that are the `from` of no merge pair, if there are any such members;
2. otherwise the smallest id among all members.

Every other member is an **alias** of the representative. The common cases: a chain `O → S`, `S → T` has one member never merged away, `T`; fan-in `O → S`, `Q → S` gives `S`; concurrent merges in both directions `O → S`, `S → O` have no such member and give the smaller id; a fan-out `O → S`, `O → T` (two devices merged `O` into different nodes) makes `S` and `T` one node, represented by the smaller.

Why equalities rather than "one forward per node, the earliest wins": with one forward per node, a merge arriving out of timestamp order displaces the one applied before it, and the rows that were renamed under the displaced target cannot be told from the target's own rows, so rows could not be kept under representatives (section 5.4) and every query would have to map ids through the alias set instead. Equalities never displace: a new pair only joins components, and renaming a component's old representative to its new one is exact. The price is the fan-out case, where two users who merged one node into two different nodes have made the two one node; that is the logical reading of what they both said, and the merged node shows both contents (a data conflict if both had data), which the split of section 6 undoes by hand. The alternative (open question 3) keeps `S` and `T` apart by sending `O`'s later edits to the earlier merge's target only.

Why not a rule that needs timestamps ("the latest merge's survivor"): it picks a merged-away node in the chain `S → T` at time 1, `O → S` at time 2 (a device merging into `S` without knowing `S` was gone), and it needs the timestamp of every pair stored forever; "never merged away" is what a survivor is, and ids break the remaining ties.

**System nodes.** No conforming writer merges a system node away, so a system node is a never-merged-away member and, unless a fan-out puts two such members in one component, the representative; the fan-out `O → tags`, `O → T` makes `tags` and `T` one node with the smaller id, possibly `T`. That is cosmetic: every program finds `tags` by its fixed id through the same lookup (section 5.9), so `nodeExists(tags)`, "create missing system nodes" and "is this a system node" all keep working, and only the printed id differs. The rule stays free of the program's system-node table, so two programs with different tables agree on every id (the format stays agnostic to system nodes, as the owner asked). A bad writer that merges the origin into `X` makes `X`'s id show for the origin and breaks nothing else.

### 5.4 Applying: rows live under representatives (permanent for what it means, local for how)

The materialized tables keep every node id (edge `s`, `l`, `o`; node `n`; data `n`) as a representative; the invariant is maintained on every write:

- **Applying an add** (edge or node) or a set-data maps each node field through the alias set before inserting; the tag or version id is unchanged. A row inserted before the merge that would have mapped it is renamed when the merge arrives.
- **Applying a merge `(X, Y)`**: if the pair is present, nothing; otherwise insert it, take the current representatives `rx`, `ry` of `X` and `Y`; if `rx = ry` nothing more (the component already contained both); otherwise compute the union's representative `r` by the rule, record each member's alias, and rename every row of `rx` and of `ry` that is not `r` to `r` (edge rows in all three columns, node tag rows, data version rows). Since rows only ever live under representatives, renaming the two old representatives covers the component.
- **Removals and version tombstones** are by tag and version id and need no mapping.

The end state is a function of the set of operations: tags and tombstones decide which adds are live, the alias rule decides what id each live row shows, and both are independent of order (section 5.12 checks this by model). Re-applying a kept operation after an upgrade is idempotent as before: an add whose tag exists or is tombstoned does nothing; a merge whose pair exists does nothing.

Local schema (version 2, not format):

```sql
CREATE TABLE merge (                 -- the merge pairs as received; grow-only
  n TEXT NOT NULL, into_n TEXT NOT NULL,
  PRIMARY KEY (n, into_n)) STRICT, WITHOUT ROWID;
CREATE INDEX merge_into ON merge (into_n);
CREATE TABLE alias (                 -- derived: every merged-away id -> its representative
  n TEXT PRIMARY KEY, rep TEXT NOT NULL) STRICT, WITHOUT ROWID;
CREATE INDEX alias_rep ON alias (rep);
```

`rep(n)` is one primary-key probe (`alias`, else `n`). A union reads the members of two components (`alias_rep`), the `from`s among them (`merge` by primary key prefix), and renames rows through the existing `edge_slo`, `edge_los`, `edge_ols`, `node_n` and the data table's node index. Cost: proportional to the degree of the two old representatives that change, which in the common case is the merged-away node, whose rows a copying `mg` would have touched twice.

### 5.5 What `mg` writes

`mg O S` (after resolving both to representatives, and refusing as today when they are one node, when O is a system node, or when both have data of different content without `--keep`):

- `merge(O, S)`: one action;
- data, with `v(S)`, `v(O)` the versions each node's register holds on this device:
  - without `--keep`: nothing. If only O has data, it folds into S; if both have data with one content (two plain label nodes of one text, folded by hand with `mg author@P1 author@P2`), the register shows one version under the equal-content rule (section 8.1), and nothing is written for data; with different content, `mg` refuses as today and suggests `--keep`;
  - with `--keep S`: `set-data S := S's current value (its hash, or null when S has none) replacing v(S) ∪ v(O)`, when O has any version; nothing when it has none. This is a resolution of the merged register to S's value, and it is what "the others' data is discarded" means in a register: a version concurrent with the merge (an edit of O's data elsewhere) survives it and shows as a conflict against S's value, which is decision 2.1's rule for an edit against a discard. A `--keep` that keeps a conflicted S leaves S conflicted;
- **no edge, node or label actions.** O's incident edges, the edges O labels, O's name edges, O's membership under `plain-labels` or `labels`, O's node tags and O's data versions all fold into S by the rule; edges between the two become loops; a second membership or name edge is a second fact with the same meaning (S now carries two names, as the labels drafts expect after a merge).

`mg` prints `merged @O into @S` and, as today, the `+`/`−` lines of what changed locally (computed from O's rows before the merge). A merge of a node with many edges is one small action; the work is the rename on each device, inside the same transaction as the rest of the change.

**Why `--keep` writes a resolution version rather than a retraction of O's versions.** A retraction (a set-data that lists replaced versions and adds none) would be more precise against a concurrent edit of S's data (the edit would simply win, where the resolution version shows a conflict between S's unchanged value and the edit), but with two devices merging in opposite directions each keeping its own data, two retractions leave the merged node with no data at all, silently, where two resolution versions leave a conflict showing both. No silent loss wins, and the register keeps one concept fewer (open question 4 records the alternative).

### 5.6 Chains, fan-in, both directions, fan-out, with data

| merges in the set | component, representative | what every device ends with |
|---|---|---|
| `O → S` | `{O, S}`, `S` | S with everything of O; `@O` resolves to S |
| `O → S`, then `S → T` (any order of arrival) | `{O, S, T}`, `T` | T with everything; `@O` and `@S` resolve to T |
| `O → S`, `Q → S` | `{O, Q, S}`, `S` | S with everything |
| `O → S` on A and `S → O` on B, concurrently | `{O, S}`, `min(O, S)` | one node with everything of both; if both kept their own data with `--keep`, the register shows S's and O's values as a conflict (two resolution versions, each replacing the versions its device saw); if one had no data, the other's value |
| `O → S` on A and `O → T` on B, concurrently | `{O, S, T}`, `min(S, T)` | one node holding S, T and O; a data conflict between S's and T's values if both had data; the user splits it (section 6) or lives with it; see open question 3 |
| `X → O` on B while A runs `O → S` | `{X, O, S}`, `S` | S with everything of X and O (today: O comes back holding X's edges) |
| `O → S` on both A and B | `{O, S}`, `S` | the same as one merge; the two set-data resolutions, if `--keep` was used on both, have equal content and are one version (8.1) |

A late device that applies `S → T` before `O → S` renames S's rows to T, then on `O → S` finds `rep(S) = T` and renames O's rows to T: the same tables.

### 5.7 Against concurrent edits and deletes

With `mg O S` on A (writing `merge(O, S)` and, say, nothing for data because S had none), concurrently on B:

| B does | effect after sync | matches intent |
|---|---|---|
| `mk @O/x` (adds `(O, x, n)`) | `S -x-> n` | yes: the edit made to O is S's |
| `rm` one of O's edges (kills its tag) | the edge is gone from S | yes: today the copy on S would survive (add-wins between A's copy and B's removal); forwarding gets this right because the fact was never re-added |
| `rn` one of O's edges to `z` | S has the `z` edge and not the old one | yes (today: O back with the `z` edge) |
| `mv` an edge onto O | it arrives on S | yes |
| sets O's data (version `vB` replacing `vO`) | S's register holds `vB` (and S's own value, if it had one, as a conflict) | yes: an edit of the merged-away node becomes an edit of the survivor; against S's own data it is a conflict, which is the 2.1 rule for concurrent edits of one node |
| `rmnf @O` | O's edge tags and node tags are killed (they were O's facts, now gone from S); O's null version folds into S: if S has data, a conflict between S's value and "deleted" | yes for structure; the data conflict is the one spurious case: two concurrent decisions that O's data is gone, one as a null version, one as a merge; the user picks S's value. Rare (a delete and a merge of one node at once) |
| `rmnf @S` | S's own facts gone; O's facts, now under S, stay (B never saw them as S's) | S survives holding only what came from O; decision 1.4's shape, as today |
| `mg @S @T` | chain; everything under T | yes |
| `tag #t @O` | the tag edge `T -<member>-> O` lands on S | yes |
| a stale device (offline a week) keeps editing O | every edit lands on S when it syncs; its own rows are renamed when it applies the merge | yes; this is the case copying can never get right |
| `label rename` of a name node of O | the name node is unchanged; the rename shows on S's second name | yes |

A late device sees O's rows and S's rows become one node in one step when the merge applies, and every later edit of O land on S.

### 5.8 Seeds, joins, rebuilds, snapshots, identity, local mode

- **Seed writes** (switching to synced, re-seeding, the merge of a join) re-emit every merge pair as merge actions, besides every live edge, node and data value; a seed without them would leave stale ids dangling. The pairs can be emitted in any order, since the rule is order-free.
- **Join of a re-seeded remote, step 3**: besides edges, nodes and data, the device re-adds the merge pairs it has that the new state lacks.
- **`join --merge` of a local graph** keeps the labels drafts' translation of plain label nodes by hash (an edge is re-added under the remote's node of that text): the owner's answer says duplicates are never merged automatically, and a join that wrote `merge(P_local, P_remote)` for every matched text would be that. Noted only because it would be possible: it would be one rule fewer in the join and the same record a by-hand `mg` leaves.
- **Rebuild** replays every operation; the rule gives the same tables. **Snapshots** carry the merge pairs (an array of `[from, to]`); the loader recomputes aliases, so a snapshot built by one program and read by another agree. **Compaction** copies bytes and is untouched.
- **Taking a new identity** rewrites tags and data-version ids; merge actions name nodes and are left alone.
- **Local mode** keeps the `merge` and `alias` tables and renames rows directly, so a switch to synced has the pairs to emit and typed stale ids resolve in a local graph too.
- **Node-file graphs** have no merge pairs; `mg` there copies as today, and import creates none.

### 5.9 Programs: CLI, path language, app

**The lookup.** Every id that enters a command from outside the current state goes through `rep`: `@N` in a path, `--keep @N`, `fix @N`, the `at` location, the history and `back`, a node id read from a note, and the program's table of system node ids. Ids read from the tables are representatives already. This is one probe per typed id, done where the labels drafts resolve label texts (before the path is checked and run), and it is the only place the programs touch aliases; no query, listing, augmentation or completion changes.

**CLI.** `cd @O` moves to S and notes `@O was merged into @S`; `nid` prints S; `ls`, `+`/`−` lines, `resolve` and errors print representatives; `resolve @O` shows the alias (`@O -> @S`); `mg @O @S` refuses ("already one node"); `rmnf @O` deletes S (with the note); `%targets` and `@N` node tests compare representatives, so `a/@O` matches an `a` edge to S. `mk b/@O` is `mk b/@S`. Completion of ids offers representatives. A system node whose id is an alias is treated as the system node (the table is resolved on open, as the labels drafts resolve system labels). The memo map of label texts keys by representative. In the REPL, a merge that arrives while the user is at O (from another process) moves the location to S at the next command with the note.

**Path language.** Nothing in the grammar changes. A node id in a path denotes the node, which is now a component; `@N` is resolved before compilation like a label text. The one new observable: a path copied from an old listing (`x/@O`) still works after a merge, which is the point.

**App.** `NID` values held outside the store (navigation stack, deep links, watches, the selected node, bookmarks) are resolved by the repository when used; a merge that aliases a watched node republishes its watchers under the representative, and the screen shows "merged into …" once. Rows the repository reads already carry representatives, so cells, grouping and sorting are untouched. The repository's `GraphChange.nodes` includes both old representatives on a union so caches drop them (the labels drafts' label cache is keyed by label node; two label nodes becoming one is a drop of both entries).

### 5.10 Old readers

The format is not frozen, so in version 1 there are none: every reader knows kind 6. If forwarding were added later as a new kind, a reader without it would apply the rest of the operation (the `--keep` set-data), keep the operation, and apply the merge at upgrade (renaming rows then, with the same end state); until the upgrade it would show O and S as two nodes with nothing moved, since `mg` writes no edge actions. That is a merge not yet visible rather than half visible; acceptable, but a reason to include the kind now, so that no device ever shows a merged node unmerged.

### 5.11 Costs and what forwarding changes elsewhere

- Operation bytes: about 40 per merge instead of about 90 per incident or labelling edge. Apply: a rename of the merged-away node's rows (one index update per row per changed column) instead of an insert and a delete per edge, and no tombstones. Local tables: one row per merge ever made, twice (pair and alias): thousands at most.
- Creation times (decision 4.4) of moved edges survive a merge.
- The spec's merge-semantics section gains the alias rule and "rows live under representatives"; "a node exists if …" is asked of representatives; the join, seed and snapshot lists gain merge pairs; decision 3.3 is decided; the labels drafts' `mg` paragraphs ("moves the label role with the other two"; "if the merged-away node's creating operation arrives afterwards … reappears as a plain label with no uses") become consequences of the rule: late-arriving membership and text of a merged-away label node fold into the survivor (the membership edge is a second fact with the same meaning; the text is a second version, equal under 8.1 for a same-text duplicate, a visible conflict if the user merged labels of different texts without seeing one of them, which is the right outcome).
- Folding duplicate plain label nodes is one merge per duplicate (`mg author@P1 author@P2`, the smaller id first so that the survivor is the node writers already pick), and since they count as one label by hash before and after, the user sees nothing change but `ls @plain-labels`; merging two plain label nodes of different texts with `--keep` (`mg --keep author@P1 writer@P2`) renames every `writer` edge to `author` in one action, which is the bulk rename the labels drafts refuse to do by setting a plain label node's data; and `mg --keep author@L author@P` makes every use of the plain label semantic in one action, which is the bulk promotion of their open question 6. Both are theirs to allow or refuse (section 7).
- Merges are permanent. There is no "unmerge": the rows of a component cannot be attributed back to their original ids. A regretted merge is repaired by hand (a new node and `mv`), as a regretted delete is. The split of section 6 makes a new node and does not undo a merge.

### 5.12 Model check

`model.py` (beside this file, Python, no dependencies) applies random sets of adds, removals (some before their adds), set-data with `replaces` (some before the replaced version), and merges, in six random orders each, over 3,000 sets, with the incremental apply of 5.4, and compares the final tables (triples under representatives, live data versions under representatives, the alias set) with a from-scratch computation from the whole set. All agree. What it establishes: order independence of the incremental rule including renames on union, folding of data versions and tombstones before adds; what it does not: the performance of the renames, and the programs' handling of stale ids.

## 6. Splitting a conflicted node

Decision 2.4: a conflict on node `N` with versions `v_1 … v_k` is resolved by choosing one, and the user keeps several by splitting `N`. The syntax batch names the command; the change it writes is specified here:

- for each version `v_j` other than the one kept on `N`: `add-node N_j` (fresh random id), `set-data N_j := v_j` (a first version, replacing nothing), and an explicit add of a copy of every edge of `N` (incoming and outgoing, loops as loops) with `N_j` in `N`'s place;
- `set-data N := v_kept replacing {v_1 … v_k}`: the ordinary resolution.

Copies of the edges, because "keep both" means both versions belong where the node was (both under the day in a journal, both tagged alike); the user prunes. A bare split (data only, linked from `N` by one edge) is the alternative (open question 5).

Concurrency: a concurrent edit of `N` (version `v_B` replacing the same versions) shows on `N` as a conflict with `v_kept` (decision 2.1); the split nodes are unaffected. A concurrent resolution of `N` to another version gives the conflict `{v_kept, v_other}` again, with the split node holding its copy. Two concurrent splits give two new nodes per extra version, which the user merges (`mg`, one action each) or removes; equal resolutions on `N` are one version under 8.1. A concurrent `mg N M` folds `N`'s resolution into `M`'s register; the split nodes stand on their own. A late device sees the new nodes and the resolution in one step. Everything converges, and nothing a user kept is lost.

A split does not write merges: the new nodes are new, and stale edits of `N` keep landing on `N`. If a later batch represents a conflict as addressable virtual nodes (`N`'s versions as `N#1`, `N#2`), nothing here changes: the split makes them real.

## 7. Dependencies on labels-as-nodes questions still open

- **Duplicate plain label nodes (decided 2026-10-29: one label by hash, folded by hand with `mg`).** The design is written for this: the reading rule covers duplicates until the user merges them, `mg` of two such nodes writes one merge action and nothing for data (5.5), two devices folding the same pair converge to one merge, and folding in different orders on two devices is a fan-in or a both-directions merge of 5.6, which still ends as one node. Had the answer been "compare by node", merging would have been needed for correctness rather than tidiness and the join would have had to write merges; nothing else here would differ.
- **Ids derived from the text** (their question 1 revisited): with derived ids there are no plain duplicates to merge; forwarding then matters for semantic labels, ordinary nodes and the join of graphs that disagree in other ways.
- **Bulk promotion** (their 6) and **a plain label node's text never changes**: `mg --keep` between label nodes gives both in one action (5.11); the drafts may allow it, refuse `mg` between plain label nodes of different texts, or refuse merging a plain node into a semantic one.
- **Deleting a label in use** (their 4): unaffected; a label node deleted concurrently with a merge into it survives as the merged node.
- **The gap** (v3): a label whose text has not arrived can be merged by id; the text folds in later. A duplicate the gap produces counts as one label by hash once the text arrives, and stays until the user folds it with `mg`.
- **Equal-content versions are one** (their 12/13): this design relies on it for merging same-text plain label nodes without `--keep` (section 8.1).

## 8. Amendments needed elsewhere

### 8.1 Batch 2 (the data register)

- **Version tombstones.** A set-data's `replaces` list may name a version that has not arrived on this device (B replaced A's version; C gets B's operation first). Replaced version ids must be recorded like killed tags, and a version whose id is recorded is dead on arrival; otherwise the register diverges by arrival order. The model of 5.12 assumes this. (Versions are identified by `(device, seq, index)`, like tags; with the groups design's one timestamp per group, the timestamp is not unique per operation.)
- **Equal content is one version.** Two live versions with one hash are shown and counted as one, and a resolution replaces both. Both labels drafts ask for it; merging two plain label nodes of one text (5.5) and two devices resolving a conflict the same way (section 6) rely on it.
- **Folding.** When a node becomes an alias, its versions become the representative's (5.4); the register of a node is the register of its component.
- Not proposed: a retraction form (replace without a new version); see 5.5 and open question 4.

### 8.2 Atomic groups

Nothing structural; `mg` no longer produces large groups. A merge of two nodes is small whatever their degree; the long transaction is the rename on each device, which is announced like any long apply if it exceeds the threshold (a node with hundreds of thousands of edges).

### 8.3 Spec text

Merge semantics gains "Merged nodes" (5.2 to 5.4) and the resolution rule for ids; the seed, join (step 3) and snapshot lists gain merge pairs; decision 3.3 is decided and 3.1/3.2 gain the `mg` rows of the tables above; "Commands change only what changes" is narrowed per open question 1 and says that `mg` writes no edge actions; `commands.md` 2.5 (`mg`) is rewritten and gains the note on `@O` after a merge; `sqlite-graphs.md` gains the two tables.

## 9. Open questions

1. **Destination edges of `rn`, `cl`, `mv`, `cp`: explicit adds or ensure writes.** Explicit (recommended): the edge the user named exists afterwards whatever happened elsewhere, consistent with `mk`, `cl` and `cp` today; cost one tag row when it existed. Ensure (today's `rn`/`mv`): fewer tags, and a concurrent removal of the destination can leave the node reachable by neither label (2.1's example). `mg` and `dd` stay ensure either way.
2. **Forwarding in version 1.** Yes (recommended; 5.1, 5.10, 5.11): one action kind, two small tables, one lookup for typed ids, and merges that are cheap and right. No: `mg` stays a copy, merged nodes come back under stale edits, folding duplicate label nodes costs two actions per use, and adding the kind later leaves merges invisible on un-upgraded readers until they upgrade.
3. **Fan-out (one node merged into two different nodes concurrently): one node (recommended, 5.3) or kept apart.** One node: equalities, no displacement, rows always under representatives, every query untouched; the two targets become one and may show a data conflict, repaired by splitting. Apart (the earliest merge's target takes later edits; the other target gets nothing): closer to what two users meant when the targets are unrelated, but needs one effective forward per node chosen by timestamp, which an out-of-order arrival displaces, so rows could not be renamed and every query in both implementations would map ids through the alias set instead.
4. **`--keep`'s data as a resolution version (recommended) or a retraction.** Resolution: a concurrent edit of the survivor's data shows as a conflict with its unchanged value (spurious but safe). Retraction: that edit wins silently, but two opposite `--keep` merges leave the node with no data and no conflict, and the register gains a third form.
5. **A split copies the node's edges (recommended) or makes a bare node linked from the original.** Copies: both versions sit where the node was; more edges to prune when the user wanted one aside. Bare: one edge, the user places it.
6. **Representative tie-break: smallest id (recommended) or something else** (the earliest merge's target, which needs timestamps kept per pair and picks a merged-away node in some orders). Only fan-out and both-directions merges reach the tie-break.
7. **System nodes in the rule: table-free (recommended; a system node aliased by a fan-out is cosmetic) or "a system node is always the representative"** (needs the program's table in the rule; programs with different tables would disagree on the id of a component holding a system node one of them does not know).
8. **Creation times on rearranged edges** (decision 4.4's optional field set by `rn`, `mv`, `dd` from the removed edge): yes (recommended; a rename is not a new edge) or leave it to the command's time.

## 10. Problems found

1. `cl` and `cp` always write a fresh tag while `rn` and `mv` write the destination only if it is missing (`Graph/PathPattern/Execution.hs`, `relabelPath` and `relocateSelectedEdges`): two commands that differ only in keeping the original differ in whether the new edge survives a concurrent removal. Open question 1 settles it either way.
2. `dd l` renames every `l` edge when there are two or more, keeping none as `l`, and its `l1` may collide with an existing `l1` to another node (`Graph/Command.hs`, `Dedup`). Not a sync matter; noted because the command is in this batch.
3. The labels drafts' `mg` ("moves the label role with the other two") and their gap paragraph ("the node reappears as a plain label node with its text and no uses") describe the copying `mg`; under forwarding both are replaced by the rule (5.11).
4. Batch 2 as recorded does not say that a `replaces` list may precede the version it replaces, nor what identifies a version; 8.1 states what this design needs.
5. The spec's "Node existence" and the labels drafts' third incidence are asked of a node id; with aliases they are asked of representatives, and `allNodes`/`nodesWithPrefix` must not list aliases (every row already holds representatives, so they do not, but a program's own list of ids might).
6. `mergeNode` in `Graph/Utils.hs` reads whole nodes (`getNodeSem`) to compute the gained edges; with forwarding `mg` reads nothing of O but its data versions, so the 100,000-edge label case costs no read either.
