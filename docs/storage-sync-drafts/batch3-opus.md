# Batch 3: commands that rearrange facts (design, opus)

Status: proposal for the owner. Nothing is built. It covers `rn`/`cl`, `mv`/`cp`, `dd`, `mg` with and without forwarding, and splitting a node, under the operation log and sync. Examples use the CLI documents' conventions (NIDs shortened to `@1`, `a`, `b`) and were not run. Where the design depends on a question that labels as nodes (v2/v3 drafts) or the conflicts batch leaves open, it says how each answer changes it. Checked against a small executable model and one measurement (section 9); scripts are in `proto/` beside this file.

Terms used throughout:

- **tag**: the identity of one add action, `(device, seq, index)`, as in the spec.
- **removal by observed tags**: a remove action kills exactly the tags of a fact that its writer saw, so a concurrent add of the same fact survives (add-wins).
- **version**: one data value of a node in batch 2's multi-value register, identified like a tag by its set-data action; a set-data lists the versions it replaces.
- **change**: everything one command or app action changed: one operation, or an atomic group when larger (groups drafts).
- **merged id**: a NID that a merge has folded into another node (section 5). I avoid the word "alias", which is already the CLI's name for `cl`.

## 0. Summary

1. **Edge commands stay remove-plus-add.** `rn`, `mv`, `cl`, `cp` and `dd` write removals by observed tags and adds with fresh tags; they need no new action kind. Concurrent renames or moves of one edge leave both results (decisions 3.1 and 3.2 stand). One amendment is recommended: an edge a command moves to a destination is written as an explicit add even when that destination edge already exists, so that a concurrent removal of the destination cannot make the connection disappear altogether (section 1.2, open question Q4). Today's CLI skips that add.
2. **Merging becomes forwarding, in version 1.** A new action, *merge* `{node, into}`, declares that two NIDs name one node from now on, for every operation already written or written later, on every device. `mg` writes one merge action per merged-away node and moves no edges. Merged nodes form classes; each class is shown under one id, its *representative*, chosen by a fixed rule; every id in a class keeps resolving forever. Concurrent merges, in any direction, compose by union. This fixes 3.3 (edges added concurrently to the merged-away node), makes merging a label used by 100,000 edges a 40-byte operation instead of an 11 MB group, and keeps printed ids valid (section 5).
3. **Data under a merge is the union of the members' versions.** No data is moved. Where that union would show versions the user did not choose (both nodes had data, and `--keep`), `mg` also writes one resolving set-data on the survivor, which is exactly how the conflicts batch resolves any conflict. So two concurrent merges with opposite `--keep` show a conflict rather than silently discarding both values (section 5.4).
4. **Splitting** a conflicted node creates a node with a random id, copies the node's incident edges onto it with fresh tags, and gives it the chosen version; the original is resolved to the other version. These are ordinary actions (section 7). The syntax is the conflicts batch's.
5. **One command is one change** (3.4), now that groups exist. Forwarding keeps `mg` tiny, so only `mv`/`rm`/`rn --all-parents` over many matches and `split` of a heavily linked node become groups.

## 1. Ground rules shared by every rearranging command

### 1.1 What every command writes

A rearranging command reads the current state inside its transaction and writes, in one change:

- for every visible edge it takes away: a remove-edge action listing **every live tag of that edge** in the local state. Under labels as nodes that includes every edge that reads as the same edge (`(s, P1, o)` and `(s, P2, o)` for two plain label nodes of one text, labels v2 2.3), and under forwarding every raw edge in the class (section 5.3);
- for every edge it puts somewhere: an add-edge action with a fresh tag;
- data changes only as set-data actions with "replaces" lists naming the versions the writer saw;
- nothing for a fact that ends where it started (the spec's "Commands change only what changes").

Every one of these actions is idempotent and independent of order (the spec's merge semantics), so every device that applies the same set of changes reaches the same state, whatever order they arrive in. This is the convergence argument for every command below, and it is why no command needs an action kind of its own except the merge.

### 1.2 Destinations are explicit adds (recommended amendment)

Today `mv` and `rn` write the add only when the destination edge does not already exist (`unlessM (edgeExists e) (insertEdge e)` in `relocateSelectedEdges` and `relabelPath`), following the spec's "a command never removes and re-adds a fact that stays". The case it leaves open:

```
graph: x -a-> o, x -b-> o
device A: rn a b            writes: remove (x,a,o) [tA]          (b exists: no add)
device B, concurrently: rm b   writes: remove (x,b,o) [tB]
merged: x has no edge to o
```

A wanted the connection kept under `b`; B saw both edges and removed only `b`, so B wanted it kept under `a`. Both meant the connection to survive in some form, and it survives in neither. If A writes the add for `(x,b,o)` with a fresh tag, the merged state keeps `x -b-> o`: the keep-the-edge side the spec prefers. The price is that B's removal of `b` is undone, which is the same price add-wins charges everywhere else.

Recommendation (Q4): **an edge a command moves or copies to its destination is an explicit add, whether or not the destination exists; a fact whose source and destination coincide is untouched.** This amends "Commands change only what changes" to say what "a fact that stays" is: one that the command neither takes away nor puts anywhere. The rule then reads the same for `rn`, `mv`, `cl`, `cp`, `dd` and split. (Forwarding gives `mg` the same property without any add: the merged-away node's edge keeps its own tag, section 5.)

### 1.3 Late appliers

A device applies each change whole (one transaction, or a whole group), so a late device sees the state before the command or after it, never in between. Until then it shows the old facts and may edit them; its edits are ordinary concurrent edits, covered in each command's table.

## 2. `rn` and `cl`

### 2.1 Actions

`rn p q` on one selected edge `(s, l, o)` with destination `(s', l', o')`: one remove-edge of `(s, l, o)` with all its live tags, one add-edge of `(s', l', o')`. With `--all-parents`, one add per parent. `cl` writes only the adds. Under labels as nodes, `l'` is a label node: a typed text finds or creates its plain label node (labels v2 2.2), whose membership edge and text are "ensure" writes in the same change; `author@S` uses `S`.

### 2.2 Concurrency

Device A runs `rn x/a b` on `x -a-> o` (removes tag `t1`, adds `(x,b,o)` as `tA`). Device B, without having seen it:

| B does | merged result | what the users meant | verdict |
|---|---|---|---|
| `mk` re-adds `x -a-> o` explicitly (fresh tag `tB`) | `x -a-> o` and `x -b-> o` | B wanted `a`, A wanted it renamed | both kept; the user removes one |
| `rn x/a c` | `x -b-> o`, `x -c-> o` | two renames | decision 3.1: both kept |
| `mv x/a z` | `x -b-> o`, `z -a-> o` | the edge both renamed and moved | decision 3.2: both kept |
| `rm x/a` | `x -b-> o` | delete vs rename | add-wins keeps the renamed edge |
| `rm x/b` when `b` already existed | `x -b-> o` with Q4's rule; nothing without it | 1.2 | Q4 |
| `rmnf o` | `x -b-> o`; `o` exists through it, with no other edges and its data deleted (B's null version) | delete vs rename | decision 1.4: the edge survives, and with it the node |
| `mg o o2` (o merged into o2) | `x -b-> o2` with forwarding; without it `o` reappears as a separate node holding only `x -b-> o` | | forwarding (section 5) |
| `label rename` of the semantic label `a` | the name changes; the edge is `b` | independent | |
| edits of `x`'s or `o`'s data | independent | | |

`cl` (copy): B's removal of the source does not touch the clone; B's rename of the source gives the renamed source plus the clone. Two devices running the same `rn` both remove `t1` and both add `(x,b,o)`: one visible edge with two tags.

Renaming a semantic label (`label rename`, a set-data on its name node) is not `rn`: concurrent renames there are a data conflict on the name node (labels v2 1.3). Decision 3.1's text should say "renaming an edge".

### 2.3 Labels as nodes, dependencies

- Q1 of the labels drafts (duplicate plain label nodes read as one by hash, or compared by node): with read-as-one, the removal lists the tags of every same-text twin (1.1); compared by node, it lists only the edge the path named, and a twin remains visible. Either way the actions are the same kind.
- Q3 (a bare text that matches only a semantic label): decides which label node the destination text resolves to, nothing about sync.
- A destination label whose text has not arrived (labels v3 C): `rn x/a author` may create a second plain `author` node; nothing specific to `rn`.

## 3. `mv` and `cp`

### 3.1 Actions

`mv p q`: for each selected edge, remove it (all live tags) and add its relocated form (source replaced by `q`'s target, or sink for a reversed step) with a fresh tag; an edge whose relocated form is itself is left alone. `cp`: only the adds (already explicit adds in the code: `copySelectedEdges` calls `insertEdge` unconditionally, which matches Q4's rule).

### 3.2 Concurrency

The `rn` table applies with "moved" for "renamed". Two concurrent moves of one edge to different parents leave it under both (3.2). A concurrent move of the *destination node* by merge lands on the merged node (forwarding). A concurrent `rmnf q` (the destination) is the `rmnf o` row: the moved edge survives and keeps `q` existing, without its deleted data.

`mv` over many matches can exceed 4 MiB and becomes a group; every device applies it whole.

## 4. `dd` (`dedup`)

### 4.1 Actions

`dd l` at node `x` with targets `a1 … an` (n ≥ 2, in NID order, which is the order of `queryTargets`' set): remove every `(x, l, ai)` (all tags), add `(x, l1, a1) … (x, ln, an)`. Under Q4, every `(x, li, ai)` is an add, even if present. Under labels as nodes, each `li` is a plain label (ensure writes for new ones); v2 7.6 says `dd` works on the label's text, all kinds.

### 4.2 Concurrency

- A concurrent add of `(x, l, b)` elsewhere: it stays as `l`, unnumbered. Running `dd l` again numbers it as `l1` beside the existing `l1` (a known weakness of `dd`, independent of sync).
- Two concurrent `dd l` that saw the same targets write the same edges: converges to one numbering.
- Two that saw different target sets (one had an extra target `z` that sorts first) number differently: the result keeps every edge, but some `li` lead to two targets. Every edge is kept; the user runs `dd` on the ambiguous `li`. Making numbers stable per target (deriving `i` from the target) would avoid this but changes `dd`'s output for everyone; not recommended for a rarely used command.
- Naming: the labels drafts' `label dedupe` / `labels dedup` (merging duplicate plain label nodes) is unrelated to `dd`'s `dedup`. Recommend a name that cannot be read as `dd`, such as `label tidy`, or keeping it strictly under the `label` prefix.

## 5. Forwarding merged nodes

### 5.1 The problem with merging by copying

Today `mg a b` (survivor `b`) adds to `b` every edge of `a` it lacks and deletes `a` (`mergeNode`). Under sync:

- An edge another device adds to `a` concurrently survives on `a` (add-wins), so `a` reappears as a separate node holding only that edge (decision 3.3).
- Under labels as nodes, `mg` must also move every edge `a` labels. Merging a semantic label, or tidying a duplicate plain label node, rewrites every use: two actions per use, about 115 bytes each, so a label used by 100,000 edges is an 11 MB change (three group parts) stored in the history forever and decoded by every device. A concurrent use of the merged-away label stays on it; for a plain label the leftover is invisible (same text) but the node comes back, and for a semantic label a homonym comes back.
- A concurrent removal of one of `a`'s edges is undone: `mg`'s add for it on `b` is new to the remover.
- The id `a` stops existing: a NID printed earlier, in a script, in a note's text, in the app's navigation stack or in the CLI's history, now names nothing.

### 5.2 The format

One new action kind (permanent):

| Kind | Action | Fields |
|---|---|---|
| 6 | merge | 1: node (NID), 2: into (NID) |

- Both fields are NIDs (the spec's rule for node fields); `node` equal to `into` is invalid.
- A merge has an implicit identity like every action, `(device, seq, index)`, so a later "unmerge" kind can name it (5.11).
- It carries no data and no edges. What happens to the merged-away node's data is expressed by ordinary set-data actions (5.4).

### 5.3 Semantics

**Classes.** The merge actions of all operations define an equivalence relation on NIDs: two ids are in one class when a chain of merge actions (in either direction) connects them. A class is one node. Every fact naming any member, in any operation written before or after the merge, by any device, is a fact of the class:

- an edge `(s, l, o)` reads as `(rep(s), rep(l), rep(o))`;
- a node tag on a member is a node tag of the class;
- the data versions set on any member are versions of the class (5.4);
- a class exists if any member exists by rule 1.3 (or by labels v2 1.2's "is a label of a live edge").

Edges that become equal (both `a` and `b` had `-x-> o`) are one visible edge backed by the tags of both. Edges between members become loops, as today.

**Representative** (in the spec, so every device shows the same id): the smallest NID, in code point order, among the class's members that are not the `node` of any merge action in the class; if every member is one (a cycle), the smallest member. In the ordinary case (`mg a b` writes `merge {a, b}`) that is `b`, the survivor the user chose. The rule is a function of the set of merges, so every device agrees whatever order merges arrive in. Changing the rule later would change which id is displayed for a class, never any fact; it is still best fixed now.

**Removals** need nothing new: a remove-edge lists tags, and "a removal kills each listed tag wherever it is". A writer removing the visible edge `(b, x, o)` lists every live tag of every raw edge in the class that reads as it.

**Convergence.** The state is: the edge, node and data sets as today, plus the set of merges; what readers see is the image of the first under the classes of the second. Both are functions of the set of operations, so the result is independent of order. The executable model (9.1) checks exactly this for the incremental materialization of 5.6.

### 5.4 Data

**The class's versions are the live versions of all its members** (live meaning not replaced by any set-data), under whatever rules batch 2 settles for one register, applied to the union. Nothing is copied:

- `a` had data, `b` none: the class shows `a`'s version; `mg` writes no data action. (Today `copyRawData` copies it.)
- Only `b` had data: unchanged.
- Both had data (the CLI refuses without `--keep`; that refusal stays, as writer policy): with `--keep b`, `mg` writes **one set-data on `b` with `b`'s content, replacing every version of the class it saw**. That is a resolution, the same action the conflicts batch writes when a user chooses a version.
- A member whose only live version is a deletion (a null version left by an earlier `rm` of its data) would show as "deleted" beside the other member's data. `mg` resolves that the same way, if batch 2 keeps lone null versions (the conflicts batch decides; if a lone deletion leaves no version, nothing is needed).

This needs one thing from the conflicts batch: **a replaces list may name versions of any node**, not only of the node being set (after a merge, a set-data on `b` must be able to replace a version set on `a`). Version ids are global, so this is a rule to state, not a structure to add.

Why a resolving set-data rather than a "discarded versions" list inside the merge action: two concurrent merges in opposite directions with opposite `--keep` would each discard the other's value, and the class would end with no data, silently. With resolving set-datas they are two concurrent resolutions, and the class shows both values as a conflict, which is batch 2's rule. The cost: `mg --keep b` concurrent with an edit of `b`'s data elsewhere shows a conflict between the resolution and the edit, as any resolution concurrent with an edit does (Q5).

### 5.5 Concurrent merges

| case | merges | class | representative |
|---|---|---|---|
| chain, in sequence | `a→b`, later `b→c` | `{a,b,c}` | `c` |
| chain, concurrent | `a→b` on A, `b→c` on B | `{a,b,c}` | `c` |
| both directions | `a→b` on A, `b→a` on B | `{a,b}` | the smaller of `a`, `b` (both are merged-away nodes) |
| fan-in | `a→c`, `b→c` | `{a,b,c}` | `c` |
| fan-out | `a→b` on A, `a→c` on B | `{a,b,c}`: `b` and `c` become one node | the smaller of `b`, `c` |
| repeat | `a→b` on A and on B | `{a,b}` | `b` |

Fan-out is the case to look at. A said `a` is `b`; B said `a` is `c`; together they say `b` is `c`, and union semantics takes them at their word. The alternative, giving each node one destination and dropping all but one merge of `a` (Q2), keeps `b` and `c` apart but discards B's statement, and it makes classes non-monotone: an earlier merge arriving late can move `a`'s facts from `c` to `b`, which needs every row to remember its raw ids (5.6). Union keeps classes growing only, and that is what lets rows store canonical ids alone.

The one bad fan-out: one node merged concurrently into two different **system nodes** fuses them (say `tags` and `import-urls`). Writers never merge a system node away, but they may merge a node *into* one (`mg a @0` is documented today). The format stays agnostic to system nodes (R6). Recommendation (Q8): accept the risk and have `ge` and the app report a class containing two system nodes; the alternative is for writers to refuse merging into a system node at all.

### 5.6 Local storage and applying

Local schema, not format: it can change without touching operations.

```sql
CREATE TABLE merge (                -- every merge action applied
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL, into TEXT NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX merge_n ON merge (n);
CREATE INDEX merge_into ON merge (into);

CREATE TABLE merged (               -- every member that is not its class's representative
  n TEXT PRIMARY KEY, rep TEXT NOT NULL) STRICT, WITHOUT ROWID;
CREATE INDEX merged_rep ON merged (rep);
```

The `edge`, `node` and `data` rows store **representatives**, so every existing reader and index works unchanged, and the only new read is resolving an id a user or program wrote (`merged` by primary key; most ids have no row).

- **Applying an add-edge, add-node or set-data**: replace each NID by its representative before inserting.
- **Applying a merge `{n, into}`**: record it in `merge`; take the classes of `n` and `into` (their representatives `rn`, `ri` and the `merged` rows pointing at them); compute the representative of the union by the rule in 5.3; rewrite every `edge` (in `s`, `l` and `o`), `node` and `data` row naming an old representative to the new one, and point every member's `merged` row at it. This also runs when `n` and `into` are already in one class, since a merge can change which member is the representative (the both-directions case).
- **Removals, tombstones, tags**: unchanged.

Because classes only grow, the rows of an old representative are exactly the rows to rewrite; no row needs to remember which raw id it came in with. The model in 9.1 checks this against an evaluation from scratch.

Applying a merge rewrites as many rows as the old representative has edges and uses, the same local work as applying today's copying merge (9.2): a 1,000-use merge takes about 0.1 s, a 100,000-use label merge 3 to 5 s, a long transaction as the groups design announces it. The operation itself stays a few dozen bytes.

### 5.7 Seeds, joins, rebuilds, snapshots, compaction, identity

- **Merges are state, kept forever**: a later operation may name any member. They are never pruned.
- **Seed writes** (switching to synced, re-seeding, a join's merge) re-emit every recorded merge action as it is, besides the canonical facts. Re-emitting the raw merges, not "member → representative" pairs, matters: the representative rule looks at which members are merged-away nodes, and compressed pairs would change that set, so a later merge could pick a different representative on the re-seeded remote than on old devices.
- **Joining a re-seeded remote**: step 3 compares the old state with the new state after mapping both through the union of the old merges and the remote's; step 4 re-issues unuploaded merges like any action.
- **Rebuilds** replay everything: no change.
- **Snapshots** (compaction batch) carry the `merge` table, not just `merged`, for the reason given under seeds.
- **Taking a new identity** rewrites tags only: merges of re-numbered operations get the new device id like any action.
- **Encryption**: none; merges are inside encrypted operations.

### 5.8 Old readers

All of this is format version 1, before the freeze, so no reader lacks it. For the record, if it came later as a new kind: an old reader would keep the operation as partially decoded and apply its other actions, which for a forwarding `mg` are none (or only the resolving set-data). The merged nodes would stay visibly separate on old devices until they upgrade, and then re-applying the kept operation merges them correctly (the action is order-independent). Avoiding that window would mean writing both the merge and today's copying actions during a transition, which costs the operation size forwarding exists to save. That is the main argument for version 1.

### 5.9 The CLI and the path language

Rule, stated in terms of meaning (language-design): **a NID denotes the node it names now: itself, or the class it was merged into.** Consequences:

- `@a` in any path, after `a` was merged into `b`, is `@b`: `ls @a`, `cd @a`, `x/@a` (a node test compares classes), `mk x/l/@a`, `rmnf @a` (which deletes `b`: the user named that node), `mg @a @b` ("mg needs at least two distinct nodes … all resolved to @b", today's error). A typed id is never refused for being merged, which keeps scripts and notes working.
- `ge` prints a note on stderr once per command when a written id is a merged id: `@a was merged into @b`. It is not an error and changes no exit code. This tells a script author why output shows another id (Q7: note, or silent).
- Output never shows merged ids: listings, `nid`, `+`/`-` lines and `%targets(…)` show representatives. `resolve @a` adds a line saying `@a` is merged into `@b`.
- Prefix lookups (`nodesWithPrefix`) include merged ids, and their results are mapped to representatives and deduplicated.
- The history stack (`back`) stores NIDs and resolves them when used, so going back to `a` goes to `b`.
- `mg`'s `+`/`-` output stays as today, computed as the difference of the visible graph before and after, so the two backends print the same.
- Node-file graphs (if they stay editable, labels Q11): no forwarding; `mg` keeps copying there. If they become import-only, nothing to do.

### 5.10 The app

- `GraphEdge` endpoints and labels are representatives, read from canonical rows: no change to models.
- Navigating to an id (deep link, the navigation stack, a stored bookmark) resolves it through `merged`; a screen open on `a` when a merge arrives re-renders as `b` at the next refresh. A brief banner ("merged into …") is optional UI.
- A merge applied by the engine touches many nodes (every neighbor's edges now name `b`); the app treats it as an external change and drops its caches, as it already does for external changes.
- The label cache (labels v2 9.3) drops entries for every member of the class.

### 5.11 Undoing a merge (deferred)

Version 1 has no unmerge. A mistaken merge is undone by hand with `split`-like moves (section 7): create a node and move the edges back. The merged id stays merged. An unmerge kind can come later: it names a merge action by its identity and kills it, as a removal kills a tag. Classes could then shrink, so local rows would need their raw ids again, which a rebuild from the operations restores (they hold the raw ids). Nothing in version 1 has to anticipate it beyond the implicit action identity.

### 5.12 Should it be in version 1?

Recommendation: **yes.**

| | forwarding (v1) | copying `mg` (today, extended to labels) |
|---|---|---|
| lasting concepts | one action kind, classes and a representative rule, id resolution | none new |
| concurrent edit of the merged-away node (3.3) | lands on the survivor | the node reappears holding the edit |
| concurrent removal of one of its edges | stays removed | undone (re-added on the survivor) |
| merging a label with 100,000 uses | about 40 bytes; no group | about 11 MB, a 3-part group, in the history forever |
| tidying duplicate plain labels | one action per duplicate | two actions per use |
| a late creating operation of a merged-away label (labels v3 C.3) | lands on the survivor; nothing reappears | the node reappears as an unused plain label |
| ids printed before the merge | resolve forever | name nothing |
| old readers | none in v1; later only with a visible window | n/a |
| implementation, both sides | `merge`/`merged` tables, canonicalizing inserts, one rewrite routine, id resolution in path language and app, seeds and snapshots carry merges | `mergeNode` extended with the label role |

Its maintenance cost is real but confined: one routine where adds are applied, one where merges are applied, and one place where written ids are resolved. Every reader of the materialized tables is untouched because rows are canonical.

## 6. `mg` under forwarding

### 6.1 Actions

`mg` with survivor `b` and merged-away nodes `a1 … ak` writes:

- `merge {ai, b}` for each;
- at most one resolving set-data on `b` (5.4), only when the union of versions would show something other than what the user chose;
- label housekeeping only where 6.3 says so.

No edge or node action. The CLI's refusals stay as they are (a system node never merged away; data on several nodes needs `--keep`), as writer policy.

### 6.2 Concurrency

Device A runs `mg --keep b a` (a merged into b). Device B, without having seen it:

| B does | result |
|---|---|
| adds an edge to, from, or labelled by `a` | on `b` (3.3 solved) |
| removes an edge of `a` | removed; `b` does not gain it |
| renames or moves an edge of `a` | renamed or moved; an edge moved onto `a` lands on `b` |
| edits `a`'s data | a version of the class: if A wrote no resolution (only `a` had data), B's edit is the data; if A resolved (both had data), A's resolution and B's edit show as a conflict |
| edits `b`'s data | clean if A wrote no resolution; a conflict with A's resolution otherwise (Q5) |
| `rmnf a` | the edges B saw are removed; edges others add to `a` meanwhile land on `b`; if `a` had data, B's deletion becomes a version of the class: alone it means no data, beside `b`'s data it shows as a conflict (deletion against data), never a silent loss |
| `rmnf b` | `a`'s edges survive on `b`, so the node lives on as what `a` was; data as above, mirrored |
| `mg a c` | `a`, `b`, `c` are one node (5.5, fan-out) |
| `mg b a` | one node; representative the smaller id |
| `mg c a` | `c` joins the class |
| `label rename` of `a` (a semantic label) | `b` gains `a`'s name node; a label with two names is valid (labels v2 3.1) |
| split of `a` | the new node takes `a`'s edges as B saw them; the rest is the class |

A device that applies A's change late shows `a` and `b` separately until then, and one node from that commit on.

### 6.3 Labels as nodes

- **Two plain label nodes of one text** (`label tidy`/`dedupe`, or by hand): `merge {P2, P1}`. Their membership edges become one; their uses are `P1`'s. Their texts are two versions of equal content: if batch 2 does not count equal content as a conflict (labels Q12), nothing more is written; otherwise the tidy writes a resolving set-data on `P1` with the same hash. Writers refuse setting a plain label's data (v2 1.3); this is a resolution with unchanged content and must be allowed.
- **Two semantic labels**: `merge {S2, S1}`; `S1` gains `S2`'s names and description edges and every use, including uses added concurrently.
- **A plain label node into a semantic label** (bulk adoption, labels Q6): the merge alone would leave `@plain-labels -[tagged]-> S` (the class inherits the membership edge) and the plain text as a version of `S`'s data, so `S` would read as plain (v2 1.1). So `mg` must also remove that membership edge and resolve `S`'s data to its own versions. It converts every use of that one plain node, not its same-text twins. If labels Q6 is answered "`rn`/`at` only", `mg` refuses this combination and the housekeeping is unneeded.
- **A semantic label into a plain one** would demote it; `mg` should refuse unless the semantic label is the merged-away side of a `--keep` the user writes explicitly (open in Q6's answer).
- **Plain label nodes with different texts**: `mg` refuses (both have data) unless `--keep`, which moves every use of the merged-away node to the kept text; that is a bulk rename of one node's uses, which v2 1.3 otherwise avoids. Recommend refusing it for plain label nodes, as writer policy.
- **Labels Q1** (read same-text twins as one, or compare by node): with read-as-one, tidying is cosmetic and forwarding just makes it cheap; compared by node, merging is how users make twins one label, so forwarding's handling of concurrent uses matters more. With ids derived from the text, plain twins never arise and `mg` of labels is only for semantic labels.
- **join `--merge`** (v2 2.4) could map plain labels by writing merges (`merge {P_local, P_remote}`) instead of translating edges: simpler, and the local ids keep resolving. Optional.

## 7. Splitting a node

Decision 2.4: keeping both versions of conflicted data means splitting the node. The syntax for naming a version is the conflicts batch's; this section gives the actions and their behaviour under sync.

### 7.1 Actions

Splitting node `n`, whose versions include `v1` and `v2`, so that `n` keeps `v1` and a new node `n'` gets `v2`:

- `n'` gets a fresh random id (no command creates a node with a written id);
- every incident edge of `n` is added for `n'` with a fresh tag, with `n` replaced by `n'` (a loop on `n` becomes a loop on `n'`), so both versions are reachable from everywhere the node was; the user prunes afterwards. Edges `n` labels are not copied: that would double every use of a label, and a data conflict says nothing about which uses belong to which version;
- set-data `n' := v2` (a new version with `v2`'s hash; `n'` exists through its edges and data);
- the resolution of `n` to `v1`, exactly as the conflicts batch writes it (a set-data replacing the versions the user saw).

Recommendation (Q9): copy incident edges as above. The alternatives are a bare `n'` linked from `n` (cheaper, but `n'` is found only through `n`), or copying only the edges the user names.

For a semantic label's conflicted name node `N` (two concurrent renames), splitting `N` copies the name edge too, so the label ends up with two names, each matching: "keep both names", with no rule specific to labels.

### 7.2 Concurrency

| B does concurrently | result |
|---|---|
| adds an edge to `n` | on `n` only |
| removes an edge of `n` | removed from `n`; the copy on `n'` stays (it is a new tag) |
| edits `n`'s data | `n` shows A's resolution and B's edit as a conflict (resolution against edit); `n'` keeps `v2` |
| `rmnf n` | `n'` survives with everything; `n` shows A's resolution against B's deletion |
| also splits `n`, choosing the same | two new nodes with equal content and the same edges; the user merges them (`mg`) |
| splits `n` choosing the opposite | `n` conflicted again (two resolutions) and two new nodes; visible, resolved by hand |
| merges `n` into `m` | the resolution applies to the class `m`; `n'` is separate |

A split of a node with many edges may be a group; devices apply it whole. Splitting is also how a mistaken merge is undone by hand (5.11): the same actions, without a data resolution.

## 8. Command atomicity (3.4)

Keep: one command is one change, applied whole everywhere. Reword 3.4 to "one command is one change" (the groups drafts' wording), since a change may be a group. Commands that may become groups: `mv`, `rm`, `rn --all-parents` and `at … rn` over many matches, `dd` with many targets, `split`, and copying merges if forwarding is not adopted. With forwarding, `mg` and label tidying stay small. URL imports inside a command are unchanged by this batch.

## 9. Evidence

### 9.1 Executable model of forwarding

`proto/forwarding.py`: random sets of operations (adds, removals by tag, set-datas with replaces lists naming any version, merges in any direction, including fan-out and cycles), each applied in eight random orders to an incremental store that keeps canonical ids only and rewrites rows when a merge arrives (5.6), compared with an evaluation from scratch (classes by union-find, representative by the rule in 5.3, facts mapped). 48,000 orders over two seeds, all equal. What it establishes: union classes with canonical-only rows and this representative rule converge regardless of order, including a merge that changes the representative of an existing class. What it does not model: node tags and existence, labels' membership edges, groups, deletion versions' display, and the directed alternative (Q2), which it was not built to compare.

### 9.2 Measurement: applying a merge locally

`proto/bench_rewrite.py`, Python `sqlite3` on this Mac, the spec's `edge` table and three indexes, 300,000 edges, one label node used by K of them; mean of 3 runs on fresh copies, one transaction each:

| K uses | rewrite in place (forwarding) | delete and re-insert (applying a copying merge's actions) |
|---|---|---|
| 1,000 | 119 ms | 109 ms |
| 100,000 | 5.5 s | 3.1 s |

Local work is the same order either way (the rewrite can be implemented as delete and re-insert of the same tags if that stays faster). Forwarding's saving is in the operation: about 40 bytes instead of about 11 MB for K = 100,000 (115 bytes per moved use: a removal of about 70 and an add of about 45), which is uploaded once, kept forever and decoded by every device.

## 10. Permanent and local

**Permanent** (in operations, or what every device must compute alike):

- action kind 6, merge `{node, into}`, and its validity;
- union semantics: every fact naming a member is a fact of the class, forever;
- the representative rule (fixes displayed ids; changing it later changes no fact);
- a class's data versions are the union of its members' versions;
- replaces lists may name versions of any node (with the conflicts batch);
- merges are never pruned, and seeds and snapshots carry them as recorded.

**Local policy** (can change without migrating anything):

- `mg`'s refusals (system nodes, data on several nodes without `--keep`, label kind combinations);
- when `mg` writes a resolving set-data;
- the destination-add rule of Q4 (a writer choice; it changes which actions are written, not how they apply);
- `dd`'s numbering; which edges `split` copies;
- the `merge`/`merged` tables and canonical rows; how merges are applied;
- the stderr note for merged ids, and the app's presentation.

## 11. Open questions for the owner

Q1. **Forwarding in version 1.** Recommended: yes (5.12). It solves 3.3, makes label merges small and keeps ids valid; it costs one action kind and a confined materialization rule in both implementations. Alternative: copying `mg` extended to labels, with 3.3's reappearing nodes and large label merges; adding forwarding later means a window where old readers show nothing merged.

Q2. **Union or one destination.** When one node is merged concurrently into two different nodes: union (recommended) makes all three one node, takes both statements as true, and keeps classes growing only, so rows store canonical ids alone. One destination (for example the earliest merge wins) keeps the other two apart and drops one user's merge, needs rows to keep their raw ids, and needs a re-canonicalization when an earlier merge arrives late.

Q3. **Representative rule.** Recommended: the smallest NID among members that are no merge's merged-away node, else the smallest member. Alternative: the `into` of the earliest merge. Either is deterministic; the recommended one needs no timestamps and gives the survivor the user chose in every ordinary case.

Q4. **Destinations as explicit adds** (1.2). Recommended: an edge `rn`, `mv`, `cl`, `cp`, `dd` or `split` puts at its destination is always added with a fresh tag, so a concurrent removal of an identical destination cannot make the connection disappear; this undoes that removal instead, the keep-the-edge side. Alternative: today's "add only if missing", which matches the current wording of "change only what changes" and can lose the connection.

Q5. **`mg --keep` against concurrent data edits.** Recommended: a resolving set-data, so opposite concurrent merges show a conflict instead of losing both values; costs a conflict when `--keep b` races an edit of `b`. Alternative: a discarded-versions list in the merge action, which never conflicts with an edit of the survivor but lets opposite merges discard both values silently. Depends on the conflicts batch's resolution action.

Q6. **`mg` across label kinds** (depends on labels Q6). Plain into semantic: allow with the housekeeping of 6.3 (a bulk adoption of that one node's uses), or refuse and leave adoption to `rn`/`at`. Semantic into plain, and plain nodes of different texts: recommended refuse.

Q7. **Writing a merged id.** Recommended: accepted everywhere, with a one-line stderr note per command. Alternative: silent. (Refusing would break old scripts and notes, which forwarding exists to keep working.)

Q8. **Two system nodes fused by concurrent merges into each.** Recommended: accept the rare risk and report such a class; alternative: writers refuse to merge any node into a system node (changes `mg a @0`, documented today).

Q9. **What `split` copies.** Recommended: every incident edge, not the edges the node labels. Alternatives: a bare new node linked from the original, or only edges the user names. Also whether `split` is offered for nodes without a conflict (as the manual undo of a merge): recommended yes, it is the same actions.

Q10. **Unmerge.** Recommended: deferred, as a later action kind (5.11).

## 12. Problems found in the spec, code and drafts

1. **"Commands change only what changes"** (spec and decision log) does not say what a fact "that stays" is for a destination that already exists; `relocateSelectedEdges` and `relabelPath` skip the add, which can lose a connection under a concurrent removal (1.2).
2. **Decision 3.1** should say "renaming an edge": renaming a semantic label is a data conflict on its name node (also noted by labels v2 13.8).
3. **`mg` copies data with `copyRawData`** (Graph/Command.hs) as a set-data on the survivor; under batch 2 and forwarding no copy is needed, and a copy would be a new version that conflicts with a concurrent edit of the merged-away node's data.
4. **The conflicts batch must allow replaces lists to name versions of other nodes**, or merged data cannot be resolved (5.4).
5. **The spec's "Seed operations"** must say that merges are re-emitted as recorded (5.7), and the join's step 3 must compare states through the merged classes.
6. **The CLI's `alias` is `cl`** (Models/Command/Parse.hs); docs about forwarding should not call merged ids aliases.
7. **The labels drafts' `label dedupe`/`labels dedup`** collides with `dd`'s long name `dedup` (4.2).
8. **Labels v3 C.3** says a merged-away label whose creating operation arrives late reappears as an unused plain label; with forwarding it lands on the survivor instead.
9. **The date tree**: `mg` (today and with forwarding) gives the survivor the merged-away node's creation edges, so a merged node has two creation times; the date-tree redesign should say which counts (the earliest, presumably).
