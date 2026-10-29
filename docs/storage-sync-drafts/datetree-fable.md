# Creation times from the operation history: replacing the date tree (fable)

Designer: fable. This answers the date-tree batch requested 2026-10-27 (decision log, "Later batches"; 4.4 "Times stored in the graph"). It builds on the decided parts of batch 4 (the HLC; seed operations carry original creation times through an optional field on add actions; edge and node rows record the add's timestamp) and on the labels-as-nodes drafts v2/v3, where the date tree stays plain until this batch.

## 0. Summary

- **The record.** A fact's creation time is the timestamp of the add action that created it: the operation's HLC, or, when the add carries the optional `created` field (seed operations, re-seeds, joins, migrations), that field. Every `edge` and `node` row stores it locally, in local mode too. Nothing else is written: no date-tree nodes, no date-tree edges, no label per created instant.
- **The values.** `created(n)` is the earliest creation time among the node's live node tags (falling back to its live edges, then its data); `modified(n)` is the latest among its live node tags, live incident edges and data versions. Both are derived from the local rows, are the same on every device once the devices have the same operations, and are rebuilt from the history like every materialized table.
- **Display and queries.** `ls` shows `created(n)` exactly where it shows the date-tree time today, in the same format. The app reads `created(n)` with the node, so children sort as today, and nodes the app creates (which it never dated) now have times. A new directive `%created(<span>)` (`%created(2026-10-28)`, `%created(2026-10)`, `%created(2026-10-01..2026-10-28)`) expands to the nodes created in the span, so `ls %created(2026-10-28)`, `at %created(2026-10) tag #x` and friends replace browsing `@import-dates/2026/10/28/*`.
- **Backends.** SQLite graphs use the rows and never write the tree. Node-file graphs keep the date tree as they are (written and read as today, frozen code); the same CLI effects read it there. Importing node files translates the tree into row times and leaves the tree out; `import-dates` moves under `historical-special-nodes`.
- **Permanent:** the `created` field on add actions and its reader rule (two sentences in the spec). **Local policy:** the columns, the indexes, the definitions of `created(n)` and `modified(n)`, the snapshot rows, the directive syntax and `ls`'s format.
- Measured (section 7): on a 300,000-node graph the per-child SQL of today's four reverse hops takes 75–100 ms for 3,000 children; the column takes 23 ms batched. The 1.05 s that `ls` takes today for 3,000 children goes mostly to resolving a reversed four-step regex path per child, which the column skips entirely, and under labels as nodes it would also skip one label-text lookup per child.

## 1. How it works today

Both implementations and both backends were read; the facts below are what the design preserves or changes.

### 1.1 Writing (CLI only)

`cli/src/Graph/Time.hs`: `tagNodesWithTime nodes` reads the time once (`GetTime`) and, for each node, writes the path `@import-dates -YYYY-> y -MM-> m -DD-> d -HH:MM:SS.ffffffffffff-> node` in UTC (`MyPrelude.Time.timeToDateStrings`, twelve fractional digits), finding the year, month and day nodes with `transitionsVia` (the first edge with that text) or creating them, and adding a new time edge from the day node to the node (`transitionsViaManyTo`). `taggingFreshNodesWithTime action` intercepts `FreshNID` and dates every node `action` created, with one time read after it.

Who calls it (`cli/src/Graph/Command.hs`, `Graph/Import/*.hs`):

| command | what is dated |
|---|---|
| `mk p` | every node it created (`made.nodes`), one time |
| `tag p q` | the target **and** the nodes the prefix created, one time: tagging re-dates the target (commands.md 4.x: "The target and the nodes `p` created get the same timestamp") |
| `text l s`, `desc s` | the fresh data node |
| `:import` of a directory, URLs in paths | each file's node when its content is new (`importData`: data already in the graph keeps the time it was first imported), each directory node; one time per `importData` call, so files of one import get distinct, increasing times |
| `cp`, `mv`, `rn`, `mg`, `dd`, `rm`, `rmnf`, `vi`, `at` | nothing; `mg` moves the merged-away node's time edges onto the survivor with its other edges |

The app writes no dates: `SQLiteGraphRepository.createNewNode`, `insertEdge`, `addTag`, the favorites and worse list nodes, and `FilesystemGraphRepository.createNewNode` create nodes with no date-tree entry, so a node made in the app has no timestamp anywhere.

The same code runs on both backends through `GraphMetadataEditing`: on a SQLite graph the tree is ordinary rows (`spec_degree` in `DAL/Interpreters/SQLiteGraphEditingSpec.hs` pins that listing a day's children costs work linear in their number).

### 1.2 Reading

CLI, `cli/src/Models/Augmentation/Timestamps.hs`: `fetchTimestamps nid` resolves the reversed path `~regex:"<time>"/%{excludedLargeSystemNodes}/~regex:"[0-9]{2}"/…/~regex:"[0-9]{4}"/%{Absolute importDatesNID}` and parses each route's four labels into a `UTCTime`; the result is a **set** of instants. `ls` (`listingOf`, `Preview`) fetches it with the tags for every listed target and `Models/Augmentation/Preview.hs` prints the **maximum**, relative when recent (`now`, `5 mins ago`, `3 hours ago`, else `%Y-%m-%d %H:%M` in the local zone), with a badge `[+k]` when there are several instants and the latest is within the hour. Nothing sorts by time in `ge`; the path language has nothing date-specific beyond the owner typing `@S00KkOYoVpFu/2026/10/28/*` or regex steps.

App, `Nodal/Nodal/Repository/ComputeValueHelpers/NID+ComputeNodeWithTimestamp.swift` with `Model/GraphTimestampModels.swift`: for a node, walk incoming edges whose label parses as a time, then day, month, year, requiring the fourth node to be `NID.importDates`; fetch each intermediate node through the dependency manager (four node reads per candidate, which on node files are four files); the timestamp is the **maximum** of the complete dates, or nil. `GraphRepositoryNodeVM.computeNodeForVM` computes it for every child and backlink, sorts by `NodeSortOrder` (`transitionThenTimestamp` / `timestampThenTransition`, newer or older first; a missing timestamp sorts as `distantPast`), and throws `missingDependencies` until the timestamps needed for a stable order have loaded.

### 1.3 Storage

Node files record edges only (`<nid>.json`); the tree is the only time information. SQLite rows (`cli/src/DAL/SQLite/Database.hs`, `Nodal/GraphKit/Sources/GraphStore/Schema.swift`) record `(device, seq, idx)` per edge and node tag and no time; only `data` rows and `op` rows carry the HLC. Both implementations advance the HLC in local mode too (`recordAction`'s `nextHlc`, GraphKit's `localEvent`), so every tag's operation had a timestamp that was not kept.

`--import-node-files` (`cli/src/DAL/SQLite/Import.hs`) copies nodes, edges and data in one transaction; the tree comes along as content, and every row's tag belongs to the import.

### 1.4 What the tree costs

- Per created node: one edge row with three index entries, and the day/month/year nodes; under labels as nodes also one plain label node per created node (the time-of-day text is unique), about 300 bytes locally and 70 bytes of operation (labels-opus-v2 9.4, labels-fable-v2 7.4), seeded into the history forever at the switch.
- Per listed child: a reversed four-step regex resolution (`ls` of 3,000 children: 1.05 s, measured by both labels drafts), and in the app four dependency fetches per child.
- The weak typing the decision log names: a user edge `@import-dates/2027/…` or a label that happens to match the regex is a timestamp; the system node is excluded from nothing but the large-node filter.
- The app's gap: nodes the app creates have no time.

## 2. What the owner can do today, and keeps

| today | after this design |
|---|---|
| see when a node was created in `ls` and in the app | same column, same format, from `created(n)` |
| sort children and backlinks by time in the app | same, with app-created nodes now dated |
| see the `[+k]` badge after re-tagging or merging | gone; `modified(n)` carries the same information if shown (open question 1) |
| browse `@import-dates/2026/10/28/*`, `cd` into a day | `ls %created(2026-10-28)`; any command on that set through the directive |
| use a day node as a node (attach things to it) | not on SQLite graphs (open question 4); on node-file graphs unchanged |
| created-at of files imported one by one with distinct times | one time per command (the operation's); the order within the command is `(seq, idx)` |

## 3. The record: a creation time per fact

### 3.1 In operations (permanent)

Add-edge (kind 1) and add-node (kind 3) gain one optional field:

| Kind | Action | Fields |
|---|---|---|
| 1 | add edge | 1: source, 2: label, 3: sink, **5: created `[wall (uint), counter (uint)]`, optional** |
| 3 | add node | 1: node, **5: created `[wall, counter]`, optional** |

Key 5 avoids key 4, which the remove actions use for removed tags. A writer sets it only when it knows the fact is older than the operation: seed operations (switching to synced, re-seeding, a join's re-adds), the import of node files (3.5), and nothing else today. Ordinary adds leave it out, so ordinary operations do not grow.

**Reader rule.** The creation time of the tag an add action creates is its key 5 when present, and the operation's HLC otherwise; a key 5 larger than the operation's HLC counts as the operation's HLC. The field never changes which facts exist, so a reader that ignores it (an older one, if the field were added later) applies the action correctly and only shows a later time; this is within the spec's rule for new fields. Validity: key 5 must be an array of two uints below 2^63 and 2^32, or the operation is invalid, like any ill-typed field. Clamping rather than invalidating a time that is ahead of the operation keeps a harmless field from erasing a seed operation's effects on every device.

Encoding cost: 12 bytes per seeded add (key, array header, two uints), about 10% on a seed operation.

What is deliberately not carried: the original device (the row's device is the writer of the tag, so after a seed every fact looks created by the seeding device; the time is what the owner uses, and a device-per-fact display would need the device name machinery of 2.5 first) and anything about removals (a removal's time is the operation's; tombstones are pruned locally by both compaction drafts, so removal times belong to history browsing over the log, which is later work).

### 3.2 In the local rows (policy)

```sql
CREATE TABLE edge (
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  s TEXT NOT NULL, l TEXT NOT NULL, o TEXT NOT NULL,
  created_wall INTEGER NOT NULL, created_counter INTEGER NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE TABLE node (
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL,
  created_wall INTEGER NOT NULL, created_counter INTEGER NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX node_n ON node (n, created_wall, created_counter);
CREATE INDEX node_created ON node (created_wall, n);
```

Applying an add inserts the row with the creation time of 3.1. In local mode a write transaction's actions get the transaction's HLC (both implementations compute it already). The `edge_*` indexes are unchanged; `node_n` covers the per-node minimum so that `created(n)` is one index range; `node_created` serves `%created`. Snapshot tag rows carry the two integers already (compaction-combined.md, rows of kinds 1 and 2: `created wall, created counter`), so a device that starts from a snapshot keeps every time.

Why per edge and not only per node: decision 4.4 already records both; the edge's time is what `modified(n)` and later queries ("edges added this week") read, and it is the only record of when a relation was made. Cost: 16 bytes per edge row, no index.

### 3.3 Derived values (policy)

For a node `n` that exists:

- `created(n)`: the smallest `(created_wall, created_counter)` over `n`'s live node tags; if it has none (it exists only as an edge endpoint, after a delete that a concurrent add outlived), the smallest over its live incident edges; if none, the HLC of its earliest data version. The origin and the fixed system nodes of a graph that predates their tags may have none: then no time, as today.
- `modified(n)`: the largest over the same: live node tags, live edges in both directions, data versions. It sees adds and data changes, not removals.
- Both are read in one indexed query per node, or one batched query for a listing (`WHERE n IN (…) GROUP BY n`).

Properties:

- **Convergence.** Each tag's time is a function of its operation's bytes, and `created(n)` of the set of live tags, so two devices that have applied the same operations agree, in any order; a rebuild recomputes the same values; a snapshot carries them.
- **Re-adds.** An explicit re-add of an existing node (a fresh tag) does not move `created(n)`: the minimum stays. A delete that a concurrent add outlived leaves the add's tag, so `created(n)` moves to the surviving add; the history keeps the earlier one. This is the add-wins semantics applied to times, and it cannot be improved locally without keeping dead tags.
- **Seeds, joins, re-seeds, new identities.** Seed operations copy each row's time into key 5, so the switch to synced, a re-seed and a join's re-adds (steps 3 and 4 of the join; `join_saved_state` must carry the two columns) leave every `created(n)` as it was. Taking a new identity rewrites tags, not times.
- **Groups.** With one timestamp per group (groups-fable) or one per part (groups-opus), a fact's time is its operation's; a command's facts share one time, as `tagNodesWithTime` gives them today.
- **Clock quality.** The HLC wall is the writer's clock, pulled at most `maxDrift` (60 s) ahead by other devices, after which the device's times stay ahead until real time catches up; today's tree used the raw clock with no bound at all. Resolution is a millisecond; the tree's twelve digits never held more than the clock's microseconds, and within one command every fact had one time anyway.
- **`mg`.** The survivor keeps its node tags, so `created(survivor)` is unchanged; the merged-away node's time is gone from the state (today it reappears as the survivor's maximum with a badge). `modified(survivor)` becomes the merge time through the gained edges. Open question 5 has the alternative.

## 4. The CLI

### 4.1 Effects and backends

`GraphMetadataReading` gains `GetNodeTimes :: Set NID -> m (Map NID NodeTimes)` (`NodeTimes {created, modified :: Maybe UTCTime}`) and `NodesCreatedIn :: UTCTime -> UTCTime -> m (Set NID)`. The SQLite interpreter answers them from the rows (one query each). The node-file interpreter answers them from the date tree: `GetNodeTimes` by the reverse walk that `fetchTimestamps` does today, moved into the interpreter (`created` = the earliest instant, `modified` = the latest, so the badge's information survives there), and `NodesCreatedIn` by walking `@import-dates` down to the days of the span in UTC and filtering by instant. The node-file backend is frozen (its node files, damage checks and date tree stay as they are), so this is the last code written for it.

Writing: `Graph.Time.tagNodesWithTime` and `taggingFreshNodesWithTime` stay at the command level and write the tree only on a node-file graph (`getGraphStore`); on a SQLite graph they do nothing, since the rows record the time. `Models.Augmentation.Timestamps` becomes a `NodeTimes` augmentation fetched with `GetNodeTimes`, batched for a listing (today it is one resolution per target).

### 4.2 `ls`

Unchanged in shape: the time column shows `created(n)` in today's relative format and local zone. The `[+k]` badge goes (open question 1 says what may replace it). Listings on node-file graphs show the same values as today except that the column now shows the earliest instant rather than the latest, so a re-tagged node shows its creation rather than its last tagging; the latest stays available as `modified`.

### 4.3 `%created(<span>)`

A directive, expanded before resolution like `%targets(p)`, to a `+` union of `@N` for every node with `created(n)` in the span, `%never` when there are none (so a command that then fails says so, as for `%targets`). It composes with everything: `ls %created(2026-10-28)`, `ls %created(2026-10)/a` (what was created in October and has an `a` edge), `at %created(2026-10-28) tag #journal`, `rm %created(2026-10-28)/scratch`, `ls %created(2026-10-28) & #todo`.

The span is written as an ISO 8601 prefix, meaning the whole unit it names, or as two prefixes with `..`, meaning from the start of the first to the end of the second, with either end omitted for an open range: `%created(2026)`, `%created(2026-10)`, `%created(2026-10-28)`, `%created(2026-10-28T14)`, `%created(2026-10-28T14:30)`, `%created(2026-10-01..2026-10-28)`, `%created(2026-10-28..)`. Prefixes are read in the local time zone; a trailing `Z` makes a prefix UTC (`%created(2026-10-28Z)`, which is today's day node). Nothing else (no `today`, no durations): relative words are a shell's `$(date …)` away, and the directive should mean the same whenever it is read. Why a directive rather than a step or a root: a step would need a notion of "edge" where there is none, and a special root node (`@import-dates/2026/10/28/*` answered from the index) would make one node behave unlike every other; a directive is the existing mechanism for a set of nodes computed outside the graph, with the cost that `%targets` already has (a union of as many `@N` as the span holds, thousands for a busy day).

On node files `%created` resolves through the tree, so the owner can use the same command on both kinds of graph; `%modified(<span>)` is the same machinery over `modified(n)` and can come when something wants it.

### 4.4 Other commands

`mk`, `tag`, `text`, `desc`, `:import`, URL imports: no change in what they create apart from the tree; on a SQLite graph their operations shrink by the tree's edges and (under labels as nodes) the plain label nodes. `:import` of a directory gives every file the command's time (today each file's own microsecond). `tag` no longer re-dates the target. Golden tests: `sqlite-integration` compares graph dumps across the two backends; the SQLite dump will lack the tree, so the comparison strips the tree from the node-file dump (or the dump of a SQLite graph prints `created` per node and the node-file dump derives the same), an implementation choice.

## 5. The app

`SQLiteGraphRepository` reads `created(n)` (and `modified(n)`, when a sort order wants it) in the same transaction that reads a node, as part of `Node`'s metadata, so `computeNodeForVM` takes the timestamp from the child's node instead of `computeNodeWithTimestamp`'s four fetches; the sort orders and `Loading<Date?>` are unchanged, and `isSufficientForCompleteSort` becomes trivially true once the child is loaded. Invalidation falls out of the existing watch: `created(n)` changes only when a tag of `n` changes, which touches `n`. `FilesystemGraphRepository` keeps `computeNodeWithTimestamp` (frozen with the backend). `GraphTimestampModels.swift` stays for node files and for the import's translation if the app ever imports node files.

New in the app for free: nodes it creates have times; a device-per-fact display is possible later from the row's device once 2.5's names exist.

## 6. Migration

### 6.1 Node files to SQLite (`--import-node-files`)

The import translates the tree instead of copying it:

1. For every node, read its date-tree instants (the reverse walk, as `fetchTimestamps`); its node tag gets `created` = the earliest instant (key 5 of its add-node when the import writes operations, the row's columns in local mode). A node with no instant (made by the app, a system node, or older than the tree) gets the import's time, and the import says how many.
2. Edges get the import's time (open question 3 has the alternative).
3. The tree is not imported: time edges (a day node's edges whose label is a time) are left out, and then year, month and day nodes that have no other outgoing edges and no data, with the edges leading to them. A year, month or day node that has other edges or data is kept where it is, under `@import-dates/<year>/<month>/<day>`, with its tree edges, and the import says so; the owner can move it with `mv`.
4. `@import-dates` (`S00KkOYoVpFu`) keeps its id and moves in the hierarchy: `historical-special-nodes -import-dates-> @import-dates`, beside `sequence-ids`, created on every SQLite graph like the other historical node, so that remnants of step 3 stay reachable and the two system-node tables stay one list. Under labels-opus-v2's hierarchy it leaves `imports`; under labels-fable-v2's it keeps a self-labelled edge from `historical-special-nodes`.

Why translate at import and not keep the tree as content: kept, it would be seeded into the history forever at the switch (one edge and, under labels as nodes, one plain label node per node ever created), it would duplicate the columns, and it would stay a second, weakly typed source that readers must not consult. The one thing lost is the set of extra instants (re-taggings, merges) beyond the earliest; the badge that showed them goes anyway.

### 6.2 Existing SQLite graphs

Nothing real is synced yet, and development buckets are discarded with the other format changes, so no synced database migrates. A local SQLite database migrates in place in the same `maintenance = 'migrating'` pass that labels as nodes requires (labels-opus-v2 10): add the columns, fill node rows from the tree as in 6.1 (a node without an instant takes its `data` row's HLC if it has one, which bounds its creation from above, else the migration's time), fill edge rows with the migration's time, remove the tree as in 6.1, move `import-dates`. The translation is one function shared with the import. A local graph the owner still has as node files is better re-imported.

### 6.3 Node-file graphs

Unchanged: they keep writing and reading the tree, so a graph the owner edits with the node-file backend until the SQLite migration loses nothing, and the import translates whatever it finds at that time.

## 7. Costs, measured

Script: `measure.py` in this directory (Python's `sqlite3`, a synthetic local graph of 300,000 nodes created one per minute, each with its date-tree edge and an edge from a parent; 3,000 of them children of one node; two runs, warm):

| query, 3,000 children | time |
|---|---|
| today's four reverse hops per child, as plain SQL through `edge_ols` (no regex matching) | 75–104 ms |
| `created(n)`, one indexed query per child | 41–51 ms |
| `created(n)`, one batched query | 23 ms |
| `modified(n)`, one query per child (node tags, edges out, edges in) | 130 ms |
| nodes created on one day (1,440), `node_created` index | 2 ms |
| the same through the tree (`import-dates/2024/02/22/*`) | 0.7 ms |

So the SQL of the tree is not where `ls`'s second goes: the labels drafts measured 1.05 s for the same listing in `ge`, which is the reversed regex path resolved once per child through the path machinery, plus tag lookups. The column removes that resolution and its regex matching, and under labels as nodes the label-text lookup per time edge (every time-of-day label is distinct, so nothing caches). `modified(n)` is cheap enough for an app screen and should be read only when a sort order or flag asks for it.

Space: 16 bytes per edge and node row plus the `node_created` index (about 30 bytes per node tag), against the tree's edge row with three index entries per created node (about 250 bytes) and, under labels as nodes, a plain label node per created node (about 300 bytes locally, 70 of operation). Ordinary operations lose the tree's add actions and gain nothing.

## 8. Permanent and policy

Permanent (in operations): key 5 `created` on add-edge and add-node, its type, and the reader rule (field if present and not ahead of the operation's HLC, else the operation's HLC). Everything else is policy: the row columns and indexes, `created(n)` and `modified(n)`, snapshot rows, which writers set the field (only seeds and migrations today; a later `:import --mtime` could set it to a file's modification time without a format change), `%created`'s syntax and zone, `ls`'s format, and what the import does with the tree. The node-file backend's tree is a frozen backend's business.

Depends on open choices elsewhere: the groups decision (one timestamp per group or per part) only decides which operation's HLC a part's facts take; the labels hierarchy (open question 8 there) decides what edge leads to `import-dates` under `historical-special-nodes`; batch 2's multi-value data decides what "earliest data version" means in `created(n)`'s last fallback.

## 9. Open questions

1. **Modification time.** (a) Define `modified(n)` and expose it as an app sort order and an `ls` flag (`ls --times` showing `created` and, when later, `modified`), replacing the `[+k]` badge; (b) define it but build no UI now; (c) do not define it. It decides whether tagging a node is visible in its times, as today's re-dating made it. *Recommendation: (b)*: the columns and the definition cost nothing and keep today's information derivable; the UI can follow a real want.
2. **Node creation time at import.** The earliest date-tree instant (the node's creation) or the latest (what `ls` shows today, after re-tagging). *Recommendation: earliest*; the latest is a tagging time that `modified` is for.
3. **Edge creation time at import.** (a) The import's time; (b) the later of the two endpoints' creation times, the tightest lower bound the tree allows. It decides whether `modified(n)` means anything for imported nodes before they are edited. *Recommendation: (a)*: it records what is known; (b) records an estimate as fact, and `modified` is not built yet.
4. **The tree's nodes at import.** (a) Translate and drop, keeping only year, month and day nodes that carry other content (section 6.1); (b) keep the whole tree as content. It decides whether day nodes remain nodes the owner can attach things to on SQLite graphs. *Recommendation: (a)*; a journal under dates is better made on purpose (`mk journal/2026-10-28`) than on a system structure that nothing maintains any more.
5. **`mg` and times.** (a) The survivor keeps its creation time; (b) `mg` writes an add-node for the survivor with key 5 = the merged-away node's creation time when that is earlier, so the merged node is as old as its oldest part. *Recommendation: (a)*; (b) adds a writer of key 5 outside seeds for a case the owner has not asked about.
6. **The reader rule for a key 5 ahead of the operation.** Clamp to the operation's HLC (recommended) or make the operation invalid, as ill-typed fields do. Invalidating erases a whole seed operation's facts on every device for a time that is harmless.
7. **`%created`'s zone and forms.** Local time with `Z` for UTC (recommended; it matches what `ls` prints), or UTC only (what the tree's days are); and whether open ranges (`2026-10-28..`) are wanted now.
8. **`import-dates` after this.** Under `historical-special-nodes` (recommended), kept under `system-nodes` as an empty node, or removed from the system-node tables (then remnants of 6.1 would need another home, and old graphs' `system-nodes -import-dates->` edge would be removed on opening).
9. **Edge rows carry a time** (decided in 4.4, recommended to keep) or node rows only; it decides whether `modified(n)` and edge-age queries exist at all.

## 10. Problems noticed

- Decision 4.4 says "the HLC of a fact's earliest add" would need "a rebuild from the full history" if added later; with the column recorded from now on, seeds carrying it and snapshot rows holding it (compaction-combined.md), nothing ever needs a rebuild for times. The two earlier compaction drafts lacked the columns on snapshot rows; the combined proposal has them.
- `taggingFreshNodesWithTime` dates nodes after the action, so on node files a command interrupted between the two leaves undated nodes; the column cannot have this gap.
- `fetchTimestamps` and the app's walk accept any incoming edge whose label parses as a time from any node that reaches `@import-dates` through two-digit and four-digit labels; a user's edge `@import-dates/2030/01/01/00:00:00.000000000000` dates a node in the future. The column has no such input.
- The app never dated what it created; the labels drafts and the spec do not mention it. The column closes it without app code.
- `GraphRepositoryNodeVM.isSufficientForCompleteSort` waits for timestamps only under `transitionThenTimestamp`; under `timestampThenTransition` children may be sorted before their times load and jump. With the time read with the node, both orders are stable at once.
