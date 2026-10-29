# Redesigning the date tree

Designer: opus. Status: proposal for the owner; nothing is built. Examples of proposed `ge` output follow the conventions of `cli/docs/commands.md` and were not run (nothing exists to run them on); examples of today's behaviour were run with the installed `ge` (built 2026-10-22) on SQLite graphs in my scratch directory. Measurements were taken while the machine was heavily loaded (load average about 85), so absolute times are high; ratios are what matter.

Contents: 0 summary, 1 how it works today, 2 what the operation history already records, 3 the model, 4 operation format, 5 local schema and procedures, 6 CLI, 7 app, 8 migration, 9 costs, 10 permanent or local policy, 11 alternatives considered, 12 what the owner can still do, 13 open questions, 14 problems found.

## 0. Summary

**Today** a node's timestamps are edges `@import-dates -YYYY-> year -MM-> month -DD-> day -"HH:MM:SS.ffffff000000"-> node` (UTC). The CLI writes one when a node is created by `mk`, `tag`, `text`, `desc` or an import, and `tag` also writes one for the node it tags; `mg` unions them. Readers show the latest one (`ls` adds a `[+N]` count when it is recent; the app shows and sorts by it). The app never writes one, so nodes made in the app have no time.

**Proposed:** a node's timestamps are the creation times of its live node tags (its **stamps**). Every node already gets an add-node action when it is created, in every program, and every operation already carries a hybrid logical clock timestamp, so the creation stamp costs nothing new. A command that should touch a node (today only `tag`, for its target) writes an explicit add-node, which is a fresh node tag and so a fresh stamp. **Created** is the earliest stamp, **latest** the latest, and the `[+N]` badge counts stamps, exactly as today's readers do with date-tree entries. The SQLite backend stops writing the date tree; node files keep it as their representation of stamps for as long as they stay editable.

What this rests on is decided already (batch 4): edge and node rows record the timestamp of the add that created them, and an optional field on add actions carries an original time through seed operations. This design fixes that field's shape (`[wall, counter, device]`, or `null` for "unknown"), asks that seeds re-add every live tag rather than every distinct fact so that a node keeps all of its stamps, and uses the field in two more writers: the node-file import (each date-tree entry becomes one stamp, answering the open question of decision 4.4 with yes) and `mg` (as today, the survivor gains the merged node's stamps).

The path language gains `%created(R)` and `%touched(R)`, which expand like `%targets(p)` to the nodes created, or stamped, in a period such as `2026-10-28` or `2026-10-01..2026-10-15`, in local time. They replace walking the date tree by day.

Effects: listing a node's 3,000 children costs about 2 to 4 ms for the timestamps instead of roughly a quarter to a third of `ls` today; each created node saves an edge row (and, under labels as nodes, a plain label node per created node, the cost the label drafts flagged); the app no longer fetches day nodes, which hold an edge for every node created that day; the old tree's information survives import losslessly except below the millisecond.

## 1. How it works today

### 1.1 The structure

`import-dates` is the system node `S00KkOYoVpFu`, linked from `system-nodes` by `import-dates`. Below it, `Graph.Time.tagNodesWithTime` writes `transitionsViaManyTo importDatesNID (timeToDateStrings now) n`: it follows (or creates, with a fresh id) an edge labelled with the 4-digit year from `import-dates`, then the 2-digit month, then the 2-digit day, and adds an edge labelled with the time of day, formatted `%H:%M:%S.%q` (twelve fractional digits; the clock gives microseconds, so the last six are zeros), from the day node to `n`. The time is UTC: a node made at 23:07 in New York on 28 October is filed under 29 October. Year, month and day nodes are shared and get node tags like any created node; they are never stamped themselves. All the nodes stamped by one command share one time-of-day label (one instant per command).

Observed on a SQLite graph (`ls @S00KkOYoVpFu/*/*/*/*`, colours removed):

```
2026/10/29/"03:07:44.731750000000" @7dCFsnzOEu8D now         (mk a/b: b)
2026/10/29/"03:07:44.731750000000" @S7QkMtv0568t now [+2]    (mk a/b: a)
2026/10/29/"03:07:45.836602000000" @QoSiH3nJWFZi now         (tag #todo a: the tag node)
2026/10/29/"03:07:45.836602000000" @S7QkMtv0568t now [+2]    (tag #todo a: a again)
2026/10/29/"03:07:46.929685000000" @cjiUr5VS7kRA now         (tag #later a: the tag node)
2026/10/29/"03:07:46.929685000000" @S7QkMtv0568t now [+2]    (tag #later a: a again)
2026/10/29/"03:07:47.010159000000" @4F60Y7dXgVUE now         (text note hello)
```

### 1.2 Writers (CLI only)

| command | stamps | how |
|---|---|---|
| `mk p` | every node it created | `tagNodesWithTime made.nodes` |
| `tag p q` | the target of `q` and every node `p` created, with one instant | `tagNodesWithTime (insertSet target newNodes)`; documented in commands.md 4.6 ("The target and the nodes `p` created get the same timestamp"). It began as a side effect: until 2026-09 `tag` built a fresh node and merged the target into it, merging the stamps too; the rewrite kept it on purpose |
| `text`, `desc` | the new data node | `taggingFreshNodesWithTime` (intercepts `FreshNID`) |
| imports (`:import`, URLs) | each node created for new data (by hash, under `file-hashes`) and for directories | `taggingFreshNodesWithTime`; since 2026-10-16 data already in the graph keeps its first time |
| `mg a b` | the survivor gains the other's stamps | the other's incoming date-tree edges move like any edge |
| `rmnf n` | removes `n`'s stamps | they are incident edges; emptied day nodes stay |
| `mv`, `cp`, `rn`, `rm`, `vi`, `cl`, `dd` | nothing | |

The owner reads several stamps as modifications: the `[+N]` badge (2026-03, "Show badge indicating modification count when recently modified").

The app writes no stamps: nodes it creates (`createNewNode`, tag nodes from `addTag`, favorites and worse list nodes) have no timestamp. Nothing in GraphKit knows the date tree; the app's SQLite repository only lists `import-dates` among the system edges it creates.

### 1.3 Readers

- **`ge ls`** (`Graph.Command.listingOf`): for each listed node, `fetchTimestamps` resolves the path `~regex:"[0-9]{2}:[0-9]{2}:[0-9]{2}\.[0-9]{12}"/~regex:"[0-9]{2}"/~regex:"[0-9]{2}"/~regex:"[0-9]{4}"/@import-dates` backwards from it (excluding `file-hashes`, `import-urls` and `sequence-ids` at each hop) and parses the four labels. `docTimestamp` shows the maximum, relative when recent ("now", "5 mins ago") and as a date otherwise, in the local time zone, plus `[+N]` when there are N+1 stamps and the latest is under an hour old. `ShowableAugmentation` shows the maximum as `%Y-%m-%d %H:%M`. `writeTimestamps` is `error "unimplemented"`.
- **The app** (`NID+ComputeNodeWithTimestamp.swift`): from a node, fetches every source of an incoming edge whose label parses as a time, then from each such day node its parents whose label parses as a day, and so on up to `import-dates`, through the `DependencyManager`; the timestamp is the latest complete date. Each fetch loads the whole node, so a day node brings every edge to every node created that day. `GraphRepositoryNodeVM` computes it for every child and backlink of the viewed node and sorts by it (`NodeSortOrder`: label then timestamp, or timestamp then label, newer or older first; a node without a timestamp sorts as `distantPast`; a node that can't be read has none). `TimestampView` shows it relative within a day, else as `yyyy-MM-dd`.
- **The path language** has nothing for dates; a user navigates the tree as ordinary data: `ls @S00KkOYoVpFu/2026/10/28/*` lists what was stamped on a (UTC) day.

### 1.4 Backends

Node files and SQLite store the same edges; the code is the same, through `GraphMetadataEditing`. On SQLite each stamp is an `edge` row with three index entries and, in synced mode, an add-edge action (about 60 bytes with its 22-character label); each new year, month or day node is a node row and an edge row more. Labels as nodes (v2/v3) would add one plain label node per distinct time-of-day text, that is per stamping command: a node tag, a membership edge and inline data, about 250 bytes locally and 120 bytes of operation.

Measured (§9): a 3,000-child `ls` on SQLite took 2.77 s with every child stamped and 2.19 s without the date tree, under heavy load; on a quiet machine the label drafts measured 1.05 s for the stamped case. A vacuumed database with 3,000 stamped nodes was twice the size of the same graph without the date tree (1.99 MB against 0.98 MB): about 330 bytes per stamp.

## 2. What the operation history already records, and what it does not

Every operation carries `(wall, counter)` of the hybrid logical clock and its device; every tag `(device, seq, index)` names the operation that created a fact. So the moment a node was created is known exactly, in both implementations, for every node any program creates: the writer rules already put an add-node action on every new node (an endpoint of an inserted edge, a touched node, a node whose data is set), and a seeded node's original time travels in the decided optional field.

What the history does not give a device locally: operations are kept only in transit, so the history of removals and superseded facts is in object storage, not in the database. Anything shown in a listing must come from live rows. That is why this design keeps stamps as live rows (node tags) rather than deriving "last modified" from operations.

## 3. The model

### 3.1 Stamps

- A **stamp** of node `n` is the creation time of one of its live node tags: the operation's timestamp, or the add action's origin time when it has one (§4).
- A stamp may be **unknown** (origin `null`): only an import of data that never recorded a time writes it (§8). Unknown stamps keep a node existing and count for nothing else.
- **created(n)** is the earliest known stamp; **latest(n)** the latest; the **stamp count** the number of known stamps. A node with no known stamp has no time, as an unstamped node has today.

These three are reader definitions over live rows, not stored values: they can change later without migrating anything.

### 3.2 What writes a stamp

| event | stamp | written as |
|---|---|---|
| a node is created, by any program | its creation | the add-node that the writer rules already write; nothing new |
| `tag p q` (and the app's tag action) | a touch of the target | an explicit add-node of the target (fresh tag), unless the operation created the target |
| `mg a b` | the survivor gains `b`'s known stamps | one add-node of `a` per stamp of `b` that `a` lacks, carrying that stamp as its origin |
| node-file import | each date-tree entry | one add-node per entry, carrying it as origin (§8) |
| seeds (switch, re-seed, join) | every stamp kept | every live node tag re-added with its time (§5.3) |

This is today's set of writers, moved from the date tree to node tags, plus every node the app creates. Whether more commands should touch (editing data, for example) is open question 2; touching is writer policy, so it can be widened later for new edits.

A touch is an explicit add in the sense of "Explicit adds always add": it writes a fresh tag even though the node exists. The add-node that creates a node is an ensure write and stays one; it is also the creation stamp, so a created node has exactly one stamp, as today.

### 3.3 Convergence

A node tag's creation time is a function of the operation that created it (its timestamp or its origin field), so every device computes the same stamps from the same operations, whatever the order of application. Node tags are already an add-wins observed-remove set:

- Two devices tagging one node concurrently each add a stamp: two stamps, as two date-tree edges today.
- `rmnf` kills the node tags it saw. A concurrent touch elsewhere is a tag it did not see, so the node survives with that stamp; today the concurrent date-tree edge keeps it alive in the same way. A surviving node whose creation tag was killed has the later stamp as its created time.
- Clock: displayed times are HLC walls, at most `maxDrift` ahead of real time. A device whose clock is slow stamps no earlier than the operations it has applied, which the date tree (physical clock only) did not guarantee.

## 4. Operation format (permanent)

The decided optional field gets a shape and a precise meaning:

| Kind | Action | new key |
|---|---|---|
| 1 | add edge | **origin**: `[wall (uint), counter (uint), device (bytes16)]` or `null` |
| 3 | add node | **origin**, as above |
| 5 | set data | **origin**, as above, if batch 2 keeps a write time per data version (open question 9) |

The key number is assigned with the other version-1 changes; it must not collide with set-data's inline content (key 4 in the labels v3 drafts) or batch 2's list of replaced versions.

- **Meaning.** Absent: the tag was created at the operation's own `(wall, counter, device)`. An array: the fact's creation time is that triple. `null`: the creation time is unknown. It is information about the fact, not the operation's clock: the operation is ordered, deferred and cut by its own timestamp only, so consistent time cuts are unaffected (as decision 4.4 says).
- **Validity** (from the bytes alone): wall below 2^63, counter below 2^32, device 16 bytes, and `(wall, counter)` not greater than the operation's own `(wall, counter)`. A creation time later than the operation that adds the fact cannot be true, and the rule bounds the field by the operation's timestamp, which is checked against `maxDrift`; without it one bad writer could stamp nodes years ahead without being deferred. A seed always satisfies it: the seeding device applied the original add before writing, so its clock is past it (HLC receive rule). Importers clamp future times from old clocks to the operation's own time.
- **Who writes it**: seeds always (every add they write); the node-file import; `mg` for the stamps it copies. Ordinary adds leave it out.
- **The device** costs about 17 bytes per action, in seeds and imports only. It is there so that one triple means "a timestamp" everywhere, as it does for ordering, and so that a data version keeps the device whose name batch 2.5 shows beside it through a re-seed. Open question 8 has the smaller pair.

Nothing else changes in operations: no date-tree edges, no new action kind, no per-node "modified" field.

## 5. Local schema and procedures

### 5.1 Schema

```sql
-- edge and node gain the creation time of each tag (decision 4.4);
-- all three NULL when unknown
  c_wall INTEGER, c_counter INTEGER, c_device BLOB,
CREATE INDEX node_n ON node (n, c_wall, c_counter);   -- replaces node_n (n)
```

- Applying an add stores the origin if present (NULL for `null`), else the operation's timestamp and device. Local mode stamps from the local clock, which it already advances per transaction (`recordAction`).
- Reading a node's stamps: `SELECT min(c_wall), max(c_wall), count(c_wall) FROM node WHERE n = ?` (SQL's aggregates skip NULL, which is exactly "unknown counts for nothing"); a listing does it as one join from the edge rows. The wider `node_n` makes it a covering index read.
- Edge creation times are kept as decided; nothing in this design reads them. They are what a later "sort children by when they were linked" or "modified" view would read (§11 D), and adding them later would need a rebuild from the full history, which is why decision 4.4 added them now.
- No index on creation time alone: the directives of §6.3 scan `node` (§9).

### 5.2 Taking a new identity, rebuilding, deferral

- **New identity**: re-numbering own unuploaded operations rewrites tags, not creation times; rows created by those operations keep the times the operations carry. The `data` row rule (identified by its operation's timestamp) is unaffected.
- **Rebuild**: applying every operation reproduces every stamp.
- **Partly decoded operations, unknown versions**: the field is version 1, so every reader knows it.

### 5.3 Seeds and joins

Seeds today re-add `SELECT DISTINCT n FROM node` and `SELECT DISTINCT s, l, o FROM edge` (CLI `writeSeedOperations`, GraphKit `reseed`), which would collapse a node's several stamps into one. Proposed writer rule: **a seed re-adds every live tag, each with its creation time as origin** (unknown as `null`). It preserves every row exactly, whatever readers later derive from them. Duplicate tags of one fact are rare (explicit re-adds), so seeds grow by little. Open question 6 has the alternative (one add per distinct fact, carrying its earliest time).

Joining a re-seeded remote (step 3, re-adding what the new state lacks) compares stamps, not only nodes: it re-adds each stamp `(n, time)` whose time the new state's `n` lacks. `ge sync join --merge` of two imports of the same node files then adds nothing for stamps, since both imports wrote the same times (otherwise every imported node's count would double).

### 5.4 Snapshots (dependency on the compaction drafts)

A snapshot row stands for a tag whose operation the reader never sees, so node and edge rows in a snapshot must carry the creation triple (or null). Neither compaction draft has it; the snapshot format is permanent, so it must be added before the freeze.

## 6. CLI

### 6.1 One concept, two backends

`GraphMetadataReading` gains a read of a node's stamps and `GraphMetadataEditing` a "stamp these nodes" effect:

| | node files | SQLite |
|---|---|---|
| stamp nodes | the date-tree edges, as `tagNodesWithTime` writes them today | an explicit add-node of each node not created by this operation (with an origin for `mg`) |
| read stamps | the reversed date-tree walk of `fetchTimestamps` | the `node` query of 5.1 |

`taggingFreshNodesWithTime` goes: on SQLite a fresh node is stamped by its creation; on node files the interpreter stamps nodes created in the command. `Models.Augmentation.Timestamps` reads through the effect; `writeTimestamps` goes. On node files nothing changes for as long as they stay editable (labels open question 10); if they become import sources only, the date-tree writer and walker survive only in the importer.

### 6.2 Display

Unchanged: `ls` shows the latest stamp, relative or as a date, and `[+N]` for N+1 known stamps when the latest is under an hour old. The times are HLC walls rendered in the local time zone; below the minute, nothing shown changes.

### 6.3 Finding nodes by time: `%created(R)` and `%touched(R)`

Two directives that expand, like `%targets(p)`, to the `+` union of the nodes they find (`%never` when none, with the same note when a failing command used it):

- `%created(R)`: the nodes whose created time (earliest known stamp) lies in `R`;
- `%touched(R)`: the nodes with any known stamp in `R`. This is what walking the date tree by day finds today.

A period `R` is written:

| form | period |
|---|---|
| `2026`, `2026-10`, `2026-10-28`, `2026-10-28T14`, `2026-10-28T14:05` | that whole year, month, day, hour or minute, in the local time zone |
| `A..B` | from the start of `A` to the end of `B`; `A..` and `..B` are open |
| a `Z` after a form (`2026-10-28Z`) | the same period in UTC, which is how the old tree divided days |

```ge
(proposed; not run)
graph: 0 -inbox-> 1; 1 -a-> 2 (created 2026-10-03), 1 -b-> 3 (created 2026-10-20),
       3 tagged #todo on 2026-10-28
$ ls %created(2026-10-20)
@3 #todo 2026-10-28
$ ls %touched(2026-10-28)
@3 #todo 2026-10-28
$ ls %created(2026-10-01..2026-10-15)
@2 2026-10-03
$ ls inbox/*/%created(2026-10-15..)
b @3 #todo 2026-10-28
$ at %created(2026-10-20) ls
...
```

`ls` prints the latest stamp, as today, so `@3` shows 28 October although it was created on the 20th. The `inbox` example uses the union as the node test after a step, as `mk x/%targets(p)` does: "children of `inbox` created since 15 October".

Why directives rather than a virtual date tree that `ls @import-dates/2026/*` could still browse: a virtual tree would be nodes that are not in the graph, which every command would have to refuse to edit, link to or merge; a directive is one more expansion of an existing kind, with the same rules as `%targets`. What is lost is browsing level by level (`ls @import-dates/*` to see which years exist); `ls %created(2026)` answers the question it was used for. Why two directives: `%created` is the question people usually ask, and `%touched` is what the tree answers today, so dropping it would lose a capability (open question 10).

Laws: `%created(R) ⊆ %touched(R)`; for adjacent periods `%touched(A..B)` is `%touched(A..X) + %touched(Y..B)` where `Y` follows `X`, and the same for `%created`. A node with only unknown stamps is in neither. Relative periods (`today`, `-7d`) are left for later; they are pure syntax.

Cost: the expansion is a scan of `node` (§9) and then a union of possibly thousands of absolute nodes, as a large `%targets` is; a filter form that tests the node a walk reached (`!{created …}`) would avoid building the union, and can come later if a query needs it.

## 7. App

- **SQLite repository.** GraphKit's node record gains the node's stamps (created, latest, count, from the query of 5.1), read with the node's edges. `computeNodeWithTimestamp` becomes reading that field: no fetch of day, month and year nodes, so a child's timestamp is never "loading" behind four other nodes, and opening a node no longer loads every day node of its children with all their edges. A commit that adds or removes a node tag already names the node in `GraphChange`, so caches refresh as now.
- **Node-file repository.** Unchanged (the date-tree walk).
- **Writing.** `createNewNode`, tag nodes and list nodes are stamped by their creation, automatically. `addTag` writes an explicit add-node of the target in its operation, as `tag` does.
- **Display and sorting.** Unchanged: the latest stamp, the four `NodeSortOrder`s, nodes without a known stamp as `distantPast`. Adding "created" as a sort key is a small UI choice (open question 12).

## 8. Migration

### 8.1 Node files to SQLite (`--import-node-files`): the date tree becomes stamps

1. **Find stamps.** Walk the tree forward once: every chain `@import-dates -Y-> y -M-> m -D-> d -T-> n` whose labels have the shapes `fetchTimestamps` accepts and parse (`timeFromDateStrings`) is one stamp of `n`, its instant truncated to the millisecond.
2. **Write nodes.** Each node gets one add-node per distinct stamp, with that stamp as origin (`[ms, 0, importing device]`), clamped to the import operation's own time if later. A node with no stamp gets one add-node with origin `null`: its time is unknown, which keeps it out of "newest first" (with the import's own time, every node older than the date tree, and every node the app ever made, would sort as just created).
3. **Drop what was converted.** The `T` edges are not imported. A year, month or day node that has nothing but tree edges is not imported; one that has other edges or data is imported with them, and keeps its tree edges. Anything else under `import-dates` (a hand-made edge, a label that doesn't parse) is imported as ordinary content.
4. **Edges and data** get origin `null`: node files never recorded when an edge was made, and inventing a time (such as the later endpoint's creation) would be indistinguishable from a recorded one.
5. Under labels as nodes, the import runs this conversion before creating plain label nodes, so no time-of-day text becomes a label node.

The source graph stays as it was, so nothing is lost; within SQLite the conversion is lossless except below the millisecond (the tree has microseconds) and the grouping into UTC days, which `%touched(…Z)` recomputes.

### 8.2 Existing SQLite graphs

- **Local**: migrated in place under `maintenance = 'migrating'`, in the same schema migration as labels as nodes (one version bump): add the columns (NULL for existing tags, whose time local rows never recorded), convert the date tree as in 8.1 (new node rows with the stamps' times, under fresh tags from `next_seq`; converted edges and emptied tree nodes deleted). A node that had a node tag and a stamp then has an unknown tag and a known one; only the known one counts.
- **Synced**: development buckets are discarded with the other version-1 format changes. As the labels drafts propose: migrate one device locally, switch it to synced, and have the others join (or migrate each and `join --merge`, which matches stamps by time, 5.3).

### 8.3 What the existing date-tree nodes become

On SQLite they are gone after conversion (open question 5 keeps them as historical content instead). `import-dates` itself is no longer created on SQLite graphs; its id moves to the historical system nodes (under `historical-special-nodes`, or `historical` in the labels v2 hierarchy), so a leftover is recognized and `rmnf` still refuses it. On node files it stays a live system node while they are editable.

## 9. Costs (measured)

All on this Mac under heavy load from other agents (load average about 85); scripts and databases in my scratch directory (`exp/`).

| case | result |
|---|---|
| `ge -e 'at hub ls'`, 3,000 children, local SQLite, each child stamped (best of 5) | 2.77 s |
| the same without any date tree | 2.19 s (tags and path machinery; the label drafts measured 1.05 s for the stamped case on a quiet machine) |
| stamps of 3,000 children from `node (n, c_wall, c_counter)`, one probe each (Python `sqlite3`, about 10 µs of Python per query) | 4.3 ms |
| the same as one join from the hub's edges | 1.8 ms |
| `%created(day)` over 200,000 node tags, scan through `node_n` | 32 ms (101 hits) |
| `%touched(day)` over 200,000 node tags, table scan | 11 ms |
| vacuumed database, 3,000 children: stamped through the date tree / not | 1.99 MB / 0.98 MB |

So the timestamps of a large listing drop from a large share of the command to a few milliseconds, and the directives need no index. Per created node the design saves the stamp edge (row, three index entries, about 330 bytes locally and 60 bytes of operation) and, under labels as nodes, a plain label node (about 250 bytes locally and 120 of operation); it adds the creation columns to the node tag that is written anyway (a few bytes in the row and in `node_n`). A touch costs one node row and a 20-byte add-node instead of an edge.

## 10. Permanent or local policy

| part | where | permanent? |
|---|---|---|
| origin field on add-edge, add-node (and set-data): shape, `null` = unknown, validity rule, meaning | operations | **permanent** |
| node and edge rows' creation time in snapshots | snapshot format | **permanent** (with compaction) |
| which commands touch, and that a touch is an explicit add-node | writers | policy; but every touch written stays in the history forever |
| seeds re-adding every tag; joins comparing stamps by time | writers | policy (seeds are ordinary operations to their readers) |
| columns, `node_n`'s shape | local schema | local |
| created = earliest, latest = latest, the badge | readers | local |
| `%created`, `%touched`, period syntax, local time zone | CLI | local (language, not format) |
| converting the tree at import, dropping it, `null` for unknown | importer | policy; what it writes is then permanent history |

## 11. Alternatives considered

- **A. Keep the date tree, with indexed queries** (decision 4.4's interim). No format work, but every created node keeps costing an edge and, under labels as nodes, a plain label node; the times stay weakly typed text found by regex, in UTC days; the app keeps fetching day nodes; and the information repeats the operations'. Not recommended.
- **B. Read times from the operation log.** Devices keep operations only in transit, so a listing could not show them without downloading history. Not possible.
- **C. Created time only.** Drop touches and the badge: a node's time is when it was made. One concept fewer, but `tag` stops bumping a node and the owner's modification count goes. Open question 1.
- **D. "Modified" derived from all live facts**: the latest creation time among a node's incident edges, node tags and data versions. More automatic (adding a child or editing data counts), and possible later as reader policy, since edge creation times are kept. Against it now: removals leave no row, so they never count; hubs (`tags`, a busy inbox) jump to the top of every "newest first" sort; it needs two more indexes on `edge` (`(s, c_wall)`, `(o, c_wall)`); imported edges have no times, so every imported node's modified time would be unknown or invented; and it changes what the app's sort shows today.
- **E. A materialized `node_time (n, created, modified)` table updated on apply, including removals.** A second representation to maintain in both implementations, and its "modified" is a function of the whole history, so seeds and snapshots would have to carry it (more format) and a rebuild could recompute it only from full history.
- **F. A new "touch" action kind or a per-node modified field in operations.** A new concept for what a fresh node tag already says.

## 12. What the owner can still do

| today | after |
|---|---|
| see a node's latest time and `[+N]` in `ls` | the same |
| see and sort by time in the app | the same; nodes made in the app now have times |
| list what was made on a day: `ls @S00KkOYoVpFu/2026/10/28/*` | `ls %touched(2026-10-28Z)` (exactly), or `%created(2026-10-28)` (local day, creations only) |
| browse the tree level by level | gone; `%created(2026)` and the like instead |
| `tag` bumps a node's time | the same |
| `mg` keeps both nodes' times | the same |
| delete a node, and its times go | the same |
| remove one stamp, or backdate one, by editing the tree | gone on SQLite; the origin field leaves room for a command if wanted (open question 11) |
| node-file graphs | unchanged while they stay editable |

## 13. Open questions

1. **What a node's time means.** Recommended: keep today's meaning, stamps from creation and touches, shown as the latest with a count; the redesign changes representation, not behaviour. Alternatives: created only (C: simpler, loses `tag`'s bump and the badge), or modified derived from every live fact (D: more automatic, the costs listed there). Distinguishing example: `mk a; tag #t a` a week later. Today and recommended: `a` shows the tag's time with `[+1]` that hour. C: `a` shows its creation. D: as recommended, and also `a` jumps when a child is added under it.
2. **Which commands touch.** Recommended: exactly today's (`tag`'s target), and the app's tag action to match. Should editing data (`vi`, setting data) touch too? It fits the owner's "modification count", costs one add-node per edit, and can be added later for new edits.
3. **Migrate node-file timestamps at import** (decision 4.4's open question). Recommended: yes, each date-tree entry becomes one stamp. Without it every imported node shows the import's time (or none), and the app's sort by time is lost for all existing data.
4. **Unknown times.** Recommended: origin `null` for imported nodes without a stamp (and imported edges), shown with no time and sorted as today's untimestamped nodes. Alternative: the import's own time; one concept fewer (no null), but every old node then sorts as brand new.
5. **The converted tree.** Recommended: not imported (lossless apart from sub-millisecond digits; the node files remain). Alternative: keep it as historical content, which costs its rows and, under labels as nodes, one plain label node per stamp.
6. **Seeds.** Recommended: re-add every live tag with its time, preserving every row. Alternative: one add per distinct fact with its earliest time; smaller seeds, but a node's touches collapse to its creation at the switch to synced, which every graph goes through once.
7. **Origin later than its operation is invalid** (recommended: bounds the field by the drift check) — or readers clamp it.
8. **Origin's shape.** `[wall, counter, device]` (recommended: one notion of timestamp, keeps the device batch 2.5 shows for data versions) or `[wall, counter]` (about 17 bytes less per action in seeds and imports).
9. **The origin field on set-data.** Batch 2.5 labels each data version with its device and write time; after a switch to synced every version would show the switch unless set-data carries the field too. Recommended: yes, decided with batch 2.
10. **Directives.** `%created(R)` and `%touched(R)` (recommended), only one of them, or a filter form. Local time by default with `Z` for UTC (recommended), or UTC like the old tree.
11. **Editing times by hand** (removing a stamp, backdating). Recommended: not now; no use is known, and a later command can write an add-node with an origin.
12. **The app's sort** gains "created" beside today's "timestamp" (latest)? Recommended: not until wanted; one line each.
13. **`import-dates`**: moved to the historical system nodes on SQLite (recommended) or deleted from the tables; and node files keep writing the tree while editable (recommended; tied to the labels drafts' question 10).

## 14. Problems found in the spec, the drafts and the code

1. **Seeds collapse facts.** `writeSeedOperations` and GraphKit's `reseed` re-add distinct facts; decision 4.4 does not say which time a collapsed fact carries (its earliest tag's, presumably). With stamps as node tags it must be every tag (5.3).
2. **Data versions lose their write time and device through seeds**, which batch 2.5 displays: decision 4.4 gives the original-time field to add actions only (question 9).
3. **Snapshots** (both compaction drafts) have no creation time on node and edge rows; a device starting from a snapshot would give every fact the snapshot's time, or none (5.4).
4. **Joins and `join --merge`** compare nodes, not stamps; without a rule a merge doubles counts or loses a device's stamps (5.3).
5. **The app writes no timestamps**: tag nodes, list nodes and new nodes made in the app have none and sort last; this design fixes it without code for it.
6. **UTC days**: `ls @S00KkOYoVpFu/2026/10/29/*` holds evenings of 28 October in American time zones; nothing says so.
7. **The app loads every day node in full** to compute one child's timestamp; after a large import that is thousands of edges per day node, for every listing of a node with children from that day (node files and SQLite alike).
8. **`writeTimestamps` is `error "unimplemented"`** and the time-of-day format promises picoseconds the clock never has (`%q` with six trailing zeros); both go.
9. **commands.md 4.6** documents `tag`'s touch of its target; it should say the target gets a new stamp, now an explicit add-node.
