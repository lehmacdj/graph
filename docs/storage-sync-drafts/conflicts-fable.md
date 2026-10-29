# Conflicted data: the register, referring to versions, resolving and splitting (fable)

Status: design for the conflict-syntax batch (decision log 2.3, 2.4, "Later batches: Conflict syntax"), building on batch 2's decisions, the atomic-groups draft (groups-fable.md: one timestamp per group, so a version's identity must not be a timestamp) and the labels drafts (labels-fable-v2/v3 and opus-v3: set-data always carries hash and size, inline content as an optional field, name nodes whose data is a semantic label's name). Nothing here is built; the examples are proposed output and were not run. A small Python model of the register (`register_model.py` beside this file) was run to check that the live set converges under every delivery order and that the hand cases in section 7 come out as described: 400 random trials over 3 devices, every interleaving of up to 2,000 per trial, no divergence.

## 0. Summary

- **The register.** A set-data action carries the node, the value (hash and size, or `null` for no data, plus the labels drafts' optional inline content) and **key 5, `replaces`: the tags of the set-data actions whose versions it supersedes** (Automerge's `pred`). A **version is a set-data action, identified by its tag** `(device, seq, index)`, exactly as an edge is identified by its add action's tag. A node's **live versions** are the applied set-data actions on it that no applied set-data action replaces. Replacing is killing a tag: the same mechanism as removing an edge, with the same tombstones, so a replaces list that arrives before the version it replaces works as a removal before its add does. Nothing is ordered by time; the clock only labels versions.
- **A conflict** is a node whose live versions hold **more than one distinct value**, `null` being a value: two concurrent edits to the same content are one value and no conflict (open question 12 of the labels round, answered here), a delete against a concurrent delete is no conflict, a delete against a concurrent edit is one (decision 2.1). This is a reading rule, not stored.
- **Resolving is an ordinary set-data** that replaces every live version: `keep` writes the chosen value (the same hash, no new blob) or `null`; **`split`** gives each other version a new node with copies of the node's edges and keeps one on the node. No new action kind, no new object; old and new readers agree by construction. A conflict is **not** represented as several nodes with derived ids (section 3 says why).
- **Referring to a version in `ge`:** a version is written after the node as `p:v`, where `v` is a prefix of the version's content hash (`@N:3f9a2c`, `a/b:3f9a`, `:3f9a2c` for the current node) or `none` for the deletion. It is an argument form of the data commands (`cat`, `si`, `vi`, `keep`, `split`), not a step of the path language: a version is data, and paths denote nodes. Commands that read or change the data of a conflicted node fail with the list of versions, each with its hash prefix, size, the device's name and the time it was written, and the commands to look at one, keep one or keep both (decision 2.3).
- **The app** shows a conflicted node's versions in its node screen, with a preview, Keep and "Keep all as separate nodes"; a conflicted child shows a badge instead of a thumbnail; a semantic label whose name node is conflicted shows its first version's text with a badge, and is resolved on the name node like any node.
- **Permanent:** key 5 and its validity, "a version is a set-data action's tag", `null` as a version, and that replaces may name tags not yet seen. **Policy:** what counts as a conflict, how versions are named and ordered in output, device names, what each command refuses, what `split` copies, the local tables, and the snapshot shape.

## 1. The register (spec text for "Operations" and "Merge semantics")

### 1.1 The set-data action

| Kind | Action | Fields |
|---|---|---|
| 5 | set data | 1: node (text NID); 2: blob hash (bytes(32)) or `null` for no data; 3: size (uint; present exactly when 2 is a hash); 4: inline content (bytes; optional, labels v3); **5: replaces (array of tag)** |

Key 5 is always present, possibly empty. It lists the tags of the set-data actions whose versions this action supersedes: everything the writer saw as the node's live versions when it wrote. Like a removal's list of removed tags, it is sorted ascending by (device bytes, seq, index) with no duplicates; an operation whose set-data breaks that, or whose key 5 is not an array of tags, is invalid. A tag in it may name an operation the reader has not applied (section 1.3). A tag of this operation at or after the action's own index may appear (a writer never does that; the reader applies it like any other, section 1.3, which makes the version dead on arrival).

### 1.2 Versions and conflicts

A **version** of a node is a set-data action on it, identified by the action's tag. Its value is the hash and size (and inline content) it carries, or `null`. A version is **live** while no applied set-data action lists its tag in `replaces`. The state of a node's data is its set of live versions.

A node **has data** when it has a live version whose value is not `null` (this is the "has data" of the node-existence rule, decision 1.3: a node with a live deletion and a live edit exists, decision 2.1). A node is **conflicted** when its live versions hold more than one distinct value, where two versions are the same value when both are `null` or both carry the same hash. The value of an unconflicted node with data is its single value, whatever the number of live versions carrying it.

Why distinct values and not distinct versions: two devices that concurrently write the same bytes (two first devices setting a system label's fixed-id name node, labels v3 1.6; two imports of one file) have nothing to choose between, and showing them a choice between identical contents would be noise. The rule costs nothing in the format: the next set-data replaces every live tag either way, so devices that disagreed on the rule would still converge. It is local policy and could change.

### 1.3 Applying a set-data

Applying a set-data action with tag `t`, node `n`, value `v`, replaces `R`, in order within its operation:

- for each tag `r` in `R`: delete the data row with tag `r` if there is one and record `r` as a tombstone (the same tombstone table and the same `kill` as removals use; a tag is a tag wherever it lives);
- unless `t` is tombstoned, insert the data row `(t, n, v, operation timestamp)`.

Every step is idempotent and order-independent, like the edge rules: a replaces list that arrives before the version it replaces tombstones the tag, and the version is not made live when it arrives; re-applying a kept, partially decoded operation inserts or ignores. The old rule "replace the data row if the new timestamp is larger or equal" goes; no comparison of timestamps remains anywhere in applying.

Local mode writes the same rows directly without operations, allocating tags from `next_seq` as it does for edges, and replaces by deleting rows (no tombstone is needed, since nothing arrives out of order; switching to synced drops local tombstones anyway).

### 1.4 What writers write

- **Setting data** (`vi`, `text`, `desc`, `:import`, a URL import, the app): one set-data with the new value and `replaces` = the node's live version tags on this device. Written only when the node's value differs from the new value **or the node is conflicted** (so decision 2.6, "saving unchanged data writes nothing", reads: nothing is written when the node is unconflicted and already has the value; on a conflicted node a write of a value it holds is a resolution).
- **Deleting data, and deleting a node** (`rmnf`, the app's delete): a set-data with `null` replacing the node's live versions, when any live version has a value (when the live versions are all `null`, or there are none, nothing is written). A node deletion that meets a concurrent edit leaves the node existing and conflicted between the deletion and the edit (decision 2.1); a deletion that meets a concurrent deletion leaves two `null` versions, one value, no node.
- **Keeping** (section 4.5): a set-data with the chosen version's hash, size and inline content (or `null`) replacing every live tag. The same hash means no blob is written or needed: a conflict can be resolved on a device that has not downloaded either version.
- **Seeds** (switching to synced, re-seeding, the join's merge): one set-data per live version of every node, each with the version's value and an **empty** `replaces`; so a conflicted node stays conflicted through a switch or re-seed, with the same values, and a reader must not assume a seeded node has one version.
- **`mg`** copies the survivor-less data as today (one value, when exactly one node has data, section 4.7) by a set-data with that hash replacing the survivor's live tags (none).

The "commands change only what changes" rule holds: no command writes a set-data whose value the unconflicted node has.

### 1.5 Validity and evolution

Validity still depends only on the bytes. Key 5 is a version-1 field added before the freeze, not an evolution; a later change to what a set-data means is a new action kind, as the spec says. Every version-1 reader knows key 5 (the format is not frozen), so no rule for readers without it is needed.

## 2. Local tables, snapshots, rebuilds, joins, identity

### 2.1 Schema (version 2 of the local schema; the shape follows `edge`)

```sql
CREATE TABLE data (                 -- live data versions (set-data tags)
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL,
  hash BLOB, size INTEGER,          -- NULL hash: the version is a deletion
  inline BLOB,                      -- the content when it came inline (labels v3)
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX data_n ON data (n);          -- a node's live versions
CREATE INDEX data_hash ON data (hash);    -- nodes by content (imports, labels by text)

CREATE TABLE device (               -- names for showing versions; engine-written
  device BLOB PRIMARY KEY, name TEXT, seen_at INTEGER) STRICT, WITHOUT ROWID;
```

The row records the timestamp of its operation for display and ordering only. The atomic-groups draft wanted `seq` in the data row because one group has one timestamp; here the tag is the key, which gives it the same thing. Node existence's "has data" becomes `EXISTS (SELECT 1 FROM data WHERE n = ?1 AND hash IS NOT NULL)`, the same text as today over the new shape. The `device` table is filled by the engine from the per-device status objects (decision 5.1; decision 2.5 puts the device's current name in its record) and with its own device's name on each pass; `ge` and the app only read it. Both tables and the `kill` that covers three tables are local; the two implementations' `apply` share the shape already.

### 2.2 Snapshots (compaction draft, section 3)

The `data` entry of a snapshot becomes per-version rows grouped by device like edges: `data: map device → array of [seq, idx, n, hash or null, size or null, hlc wall, hlc counter, inline or null]`, sorted by `(seq, idx)` within a device. Tombstones of replaced data tags are tombstones like any others and follow the draft's retention rule unchanged: a tombstone for tag `(A, s, i)` matters only until operation `(A, s)` is applied, and a set-data's tag can only be made live by applying that operation, so the draft's safety argument covers data tags word for word. The loader inserts data rows with `INSERT OR IGNORE` (no timestamp comparison), kills tags named by the snapshot's tombstones, and nothing else changes.

### 2.3 Rebuilds and re-applying kept operations

A rebuild replays operations with the rules of 1.3; the result is a function of the set of operations. Re-applying a kept operation after an upgrade upserts data rows by tag and kills listed tags again, both no-ops the second time, so the "equal timestamp fills in fields" clause is no longer needed.

### 2.4 Joining a re-seeded remote (spec, "Re-seeding a lost remote", step 3)

Step 3 today: "sets data for nodes that have data in its old state and none in the new state. Nodes whose data differs between the two are reported, not merged." With the register this special case disappears: for every node, the joining device compares its own live versions (its materialized state, which already includes its unuploaded edits, so step 4 re-issues no set-data) with the new state's live versions **by value**; for each of its values the new state lacks, it writes a set-data with that value and an empty `replaces`. The result is one value when both sides agree, and an ordinary conflict when they differ, shown and resolved like any other: the register is the report. A deletion (`null`) on the joining side against a value on the remote is written too, as a `null` version with empty replaces, so a node the device had deleted and the re-seeding device still had shows as delete-versus-edit, the same conflict decision 2.1 asks for elsewhere. This removes the "data reported in step 3 is compared after step 4" clause and the `join conflict` notice's data case; the notice stays for what else a join cannot merge.

### 2.5 Taking a new identity

Unchanged in principle and simpler in one respect: "rewrite every reference to a tag one of them created" now covers data rows (keyed by tag) and `replaces` lists in the own encodings, the way it covers removed-tag lists; the special rewrite of the `data` row's device by timestamp goes.

### 2.6 Time cuts

A consistent cut at time `T` holds the groups at or before `T`; a node's live versions at `T` follow from those operations alone, since versions and replaces are tags. One timestamp per group (groups-fable) leaves the register untouched: nothing here compares timestamps.

## 3. Why a conflict is not a split into nodes

Decision 2.4 left open whether a conflict should be *represented* as the node split into nodes with their own ids, so that addressing a version would be addressing a node. Three ways to do that were weighed:

- **Virtual nodes:** a conflicted node `N` reads as `N` plus derived ids (`N` with a version suffix) in listings, each with one version and sharing `N`'s edges. Every reader of node ids (the path engine, `ls`, the app's `Node`, tags, timestamps, node existence, completion, `mk`'s node tests) would have to know a second kind of node that exists only while a conflict lasts, writes to a virtual node would have to be mapped back to `N`, and a virtual id would stop meaning anything the moment the conflict is resolved on another device. That is a lasting concept in every component for a state that should be rare.
- **Materialized splits on detection:** a device that sees a conflict writes real nodes for the versions. Detection happens on every device, concurrently, with random ids, so three devices would create three different splits of one conflict, each a new conflict to merge. The random-id rule (new nodes get random ids) forbids the deterministic ids that would avoid it.
- **One node, several versions** (this design): the only concept added is "a node's data may have several live versions", confined to data access; node ids, edges, paths and the app's graph model see nothing. Splitting stays available as an explicit command (`split`, 4.6) that writes ordinary nodes and edges, and is what "keep both" means.

So a version is addressed as part of its node (`p:v`), never as a node.

## 4. `ge`

### 4.1 Referring to a version: `p:v`

A **data reference** is a path to one node followed by an optional version: `p:v`, `p`, or `:v` (the current node). `v` is a prefix of the version's BLAKE3 hash in lowercase hex that is unique among the node's live values, or `none` for the deletion (a `null` version). The data commands take a data reference; nothing else does, and `:v` cannot appear inside a path (`@N:3f9a/a` is a parse error): a version is a value of a node's data, not a place a walk can be at, so the path language is unchanged. `:` is not a character of a plain label, `regex:` is only a step when a quote follows it, and `@N` is followed by an operator or the end today, so `p:v` is unambiguous; a label `regex` followed by a version (`cat regex:3f9a`) reads as that label's edge and the version, which is what it says.

Why a hash prefix and not a number: the versions are numbered in the list (by time, section 4.2), but a number is only stable while the live set is; a third version arriving between the listing and the command would shift it, and a `keep 2` could keep the wrong one. A hash prefix names the content wherever it is: the same on every device, in a message copied from one device to another, and in the app. Six digits are shown (more when two live values share them, which is improbable); any unique prefix is accepted, as a git commit prefix is. The deletion has no hash and is written `none` (shown as `none` in the list; open question 3 has the alternative spelling).

### 4.2 The list of versions

Wherever `ge` lists a conflicted node's versions, it lists its distinct **values**, oldest first by the timestamp of the earliest version carrying the value, then by device bytes: the same order on every device that holds the same live set. Each line has the hash prefix (or `none`), the size (or `no data`), and the device and time of every version that carries the value (several when two devices wrote the same content, or a device kept a value that another had written):

```
  3f9a2c  12,340 bytes  Devin's MacBook Pro  2026-10-28 14:02
  81be07   9,015 bytes  iPhone               2026-10-28 14:05
  none    no data       iPad                 2026-10-28 14:06
```

The device name comes from the `device` table (2.1): the name decision 2.5 chose, with a short id after it when two devices share a name; a device with no row yet (the status objects are not built, or the device never published one) is shown as `device 1a2b3c4d` (the first 8 hex digits of its id). The time is the version's operation timestamp in local time. Sizes and times come from the version's row; the content is not needed to list, so listing never fetches a blob.

### 4.3 Which commands fail on a conflicted node

**One rule:** a command that reads, writes or deletes the data of a conflicted node fails before it changes anything, with the error below, except the two that resolve (`keep`, `split`) and the data readers given a version (`cat`, `si`, `vi` with `:v`). Commands that only touch edges and node ids (`ls`, `cd`, `mk`, `rm`, `mv`, `cp`, `rn`, `cl`, `tag`, `at`, `dd`, `nid`, `d`, completion) never read data and are unaffected; they walk through conflicted nodes like any others.

| command | on a conflicted node |
|---|---|
| `cat` (new, 4.4), `si`, `vi` without a version | fail (`data-conflict`) |
| `cat p:v`, `si p:v` | read that version |
| `vi p:v` | edits that version; saving a changed result sets the data, replacing every live version (resolution by editing); an unchanged result writes nothing and leaves the conflict (4.4) |
| `text`, `desc`, `:import`, a URL in a path | create or set data of nodes they reach; a URL or file whose content hash matches a conflicted node's value finds that node as today (found by hash) and sets nothing, so they fail only when they would set a conflicted node's data, which `text` and `desc` never do (they make new nodes) |
| `rmnf` | fails for a conflicted target (it deletes the data): keep a version or the deletion first (open question 5 has the alternative) |
| `mg` | fails when any node to merge is conflicted (`data-conflict`), before its existing "more than one node has data" check |
| `keep`, `split` | resolve (4.5, 4.6) |
| `ls` | lists as today; a conflicted target is marked (4.8, open question 7) |

The error, for `vi` at the current node:

```ge
$ vi
the data of @0 has 2 versions, written on different devices without one
    seeing the other; nothing was changed. (data-conflict)
  3f9a2c  12,340 bytes  Devin's MacBook Pro  2026-10-28 14:02
  81be07   9,015 bytes  iPhone               2026-10-28 14:05
  look at one:  cat :3f9a2c, si :3f9a2c, vi :3f9a2c (saving a change makes it
      the data)
  keep one:     keep :3f9a2c
  keep both:    split
```

For a command given a path (`si a/b`, `mg a b`) the lines write the reference the command would take (`si a/b:3f9a2c`, `keep a/b:3f9a2c`), and `mg` names the conflicted node by `@N`. With a `none` version the third kind of line reads `none    no data  iPad  2026-10-28 14:06` and the hint adds `keep :none` ("keep the deletion"). The message is the same on a local graph, where a conflict can only come from a join.

### 4.4 Reading data: `cat`, `si`, `vi`

- **`cat [p][:v]`** is new: it writes the data of the one node `p` reaches (the current node without `p`) to standard output, bytes as they are, after its transaction as `ls` prints after its own. Today nothing in `ge` prints data; the decision log assumed a `cat`, and resolving a conflict needs a way to look at a text version from the shell. Without a version it fails on a conflicted node; with one it prints that version.
- **`si [p][:v]`** and **`vi [p][:v]`** gain the optional node (today they act on the current node only, which stays the default) and the version. `si :v` shows that version's image. `vi :v` opens that version's content in the editor; if the editor saved something different from the version, the node's data is set to it, replacing every live version, so a conflict can be resolved by merging in the editor (open `cat :other` in another terminal, or `vi` twice); if it saved the version unchanged, nothing is written and the conflict stands, so looking at a version in `vi` commits the user to nothing. `vi` without a version on a conflicted node fails before starting the editor, as it is refused today before starting one on a node whose graph can't be written.
- A version whose blob is not on the device is fetched through the sync service as data is today; `:none` has nothing to read (`cat :none` and `si :none` fail: "that version is the deletion"; `vi :none` opens an empty editor, and saving content sets the data).

### 4.5 `keep p:v`

`keep` resolves: it sets the data of the one node `p` reaches to version `v`, replacing every live version, in one set-data with `v`'s hash, size and inline content (or `null` for `none`). It never writes a blob and needs no download. It prints the versions it replaced:

```ge
$ keep :3f9a2c
kept 3f9a2c (12,340 bytes, Devin's MacBook Pro 2026-10-28 14:02) as the data of @0;
    the version 81be07 (iPhone 2026-10-28 14:05) is no longer the data
$ keep :none
kept the deletion as the data of @0; the version 3f9a2c (Devin's MacBook Pro
    2026-10-28 14:02) is no longer the data
```

Refusals: `keep` without a version lists the versions and asks for one (the error of 4.3, with "write the version to keep"); a version that matches no live value, or several, lists them (`no version of @0 begins with 3f`, `3f matches 2 versions of @0: 3f9a2c, 3f1e00`); on an unconflicted node that already holds `v`, `keep` says so and writes nothing (`@0 has one version, 3f9a2c; nothing to keep`). The name `resolve` is taken (the path-debugging command), hence `keep`; `--keep` of `mg` already means "the one that survives", which fits (open question 2).

`keep` is `ge`'s only new write besides `split`, and it is an ordinary set-data: `--dry-run` prints `would set the data of @0 to 3f9a2c (12,340 bytes), replacing 2 versions`.

### 4.6 `split [p][:v]`

`split` keeps both (decision 2.4): the node keeps version `v` (without `:v`, the first value of the list, 4.2), and **every other live value with data gets a new node** with a random id, that value as its data (a set-data with the value and an empty `replaces`, the node being new) and **a copy of every live edge of the node, incoming and outgoing**, with the node replaced by the new one (a loop `N -l-> N` becomes `M -l-> M`). A `none` value gets no node (a node with no data and copied edges would be a clone for nothing); when the only other value is `none`, `split` is `keep`. The node's own uses as a label (edges labelled by it, labels v2) stay with the node: the new node is a copy of the node's place in the graph, not of its role as a label. All of it is one change (one group when large). Output:

```ge
graph: 0 -a-> 1, 1 -b-> 2, 7 -""-> 1 (7 is the node of #todo); 1 has 2 data versions
$ split a
split @1: it keeps 3f9a2c (Devin's MacBook Pro 2026-10-28 14:02); the version
    81be07 (iPhone 2026-10-28 14:05) is now the data of @O8OhMSVtjevt, which
    has copies of its 3 edges
+ 0 -a-> O8OhMSVtjevt
+ O8OhMSVtjevt -b-> 2
+ 7 -""-> O8OhMSVtjevt
```

Why every edge: the two versions are two forks of one note, and the user asked for both; a fork that is not reachable from where the note was reachable is lost, and a fork without the note's children is a different note. Copying both directions is the choice a clone of the node would make, edges are set members that cost a few bytes, and the user removes what the fork should not have with `rm`. The incoming copies include the date tree's edges (the fork shows the note's creation time, which is when its content was begun) and tag edges (both are tagged). The alternative, incoming edges only, is open question 6. A new node's creation time is not added to the date tree, since the copied date edges already place it; if that reads as wrong, `split` adds today's date edges to the new node as `mk` does, and the choice is in the same question.

Because `split` writes only adds and one set-data, two devices splitting concurrently leave two forks each, with the same contents, and the node resolved to the same value if both kept the same one: more nodes than wanted, never lost data; `mg` merges the extras.

### 4.7 `mg`

`mg` fails when any merged node is conflicted (4.3). Otherwise unchanged: with exactly one node having data, the survivor takes its value by a set-data with that hash (a copy by hash, no blob read; today `copyRawData` reads the bytes) replacing the survivor's live tags; with `--keep`, the other nodes' data is discarded by their deletion as today. Its message for a conflicted node: `mg cannot merge @3: its data has 2 versions; keep one first (keep @3:…)` with the list.

### 4.8 `ls`

`ls` marks a target whose data is conflicted at the end of its line, after the tags and before the timestamp, as `!data`: `a @1 #todo !data 2026-10-28`. It is one probe into `data_n` per listed node, beside the four reverse hops per child `ls` already makes; the marker is listing-local information, not a search (decision 2.4 wants no command that lists every conflicted node, and there is none). Open question 7 has the alternative (no marker: conflicts show only on access).

### 4.9 Other behaviour

- **Completion** offers nothing after `:` (versions are few and the user has just been shown them).
- **Errors in `at` and `;` lines** follow section 6 of commands.md: a `data-conflict` stops the line.
- **A local graph** can only hold a conflict after a join (2.4) or from a bad writer; everything above applies.
- **Node files** have one data file per node and no versions; `cat`, `si p`, `vi p` work there as on SQLite graphs, `:v`, `keep` and `split` are refused (`needs-sqlite-graph`).
- **New error codes:** `data-conflict`, `no-such-version`, `ambiguous-version`, and the warning `label-name-conflict` (section 6).

## 5. The app

- **Reading.** GraphKit's `DataState` gains `conflicted([DataVersion])`, a version being its hash prefix, hash and size (or deletion), inline content when present, device id, device name from the `device` table, and timestamp; `data(of:)` returns the single value or throws `dataConflict` with the versions. The repository's `NodeWatch` publishes a `DataUpdate.conflicted(versions)`; nothing waits for blobs to list versions.
- **The node screen** shows, in place of the data, a "Versions" section: one row per value with a thumbnail or the first line of inline text when its content is local (otherwise the remote-data styling it uses today, tapping fetches), the device name and time, and a **Keep** button; a footer button **Keep all as separate nodes** (split). Keep asks for confirmation naming the versions that go; both call the repository's `keep(version:of:)` and `split(_:keeping:)`, which write exactly what `ge` writes (4.5, 4.6), as `SQLiteGraphRepository` shares the store's write path.
- **Children** (`TransitionCell`): a child whose data is conflicted shows a "2 versions" badge instead of a thumbnail; its `TransitionVM.dataURL` is `.loaded(nil)` with a `conflict` flag so nothing tries to render it.
- **Deleting a node** from the app on a conflicted node is refused with the same explanation as `rmnf` (4.3) and a link to the versions.
- **Labels** (section 6): the label rows group under the first version's text with a badge; the label's screen shows the name node's versions inline with the same Keep buttons, so a renamed-on-two-devices label is fixed where it is seen.
- **The sync page** lists nothing about conflicts (decision 2.4). Device names shown here are the `device` table's, the same the versions use.

## 6. Conflicts on label-related nodes (labels v2/v3)

- **A semantic label's name node** `N` (`L -<name>-> N`) is conflicted when two devices renamed `L` concurrently. Display in `ge`: the label is written with the **first value's text** (4.2's order, so every device shows the same text) **and always with its id** while the name is conflicted, `author@L`, so the spelling in a listing is typable and visibly unusual; after a command whose output showed such a label, `ge` warns once on stderr: `the name of the label author@L has 2 versions (author, writer); keep one with keep @N:3f9a2c or keep @N:81be07 (label-name-conflict)`. Matching: a typed text matches `L` if it is **any** of the live values (labels v2 2.3, "typing either version finds it"), by hash as v3 matches; `author@L` and `writer@L` both pass the name check. `label rename L x` on a conflicted name is allowed and resolves it (a set-data replacing every live version, the ordinary write rule of 1.4); `label list` shows the versions. A label with several name nodes of which one is conflicted shows the code-point-first **value** among all known names, the same rule as v3 1.5.
- **A plain label node** never has its data set after creation, so a conflict there needs a bad writer; the uniform rules still give it a meaning: it matches a typed text equal to any live value and is shown by the first value with its id; `keep` fixes it.
- **System labels' fixed-id name nodes** (v3 1.6, open question D there): two first devices set the same text; with 1.2 that is one value and no conflict, which was the condition that question stated. Had they set different texts (two program versions with different canonical names), it is a conflict shown as any name conflict; `keep` on either device settles it.
- **Equal content elsewhere:** two devices importing the same URL or file (`:import`) onto one node, two devices writing the same note text: one value, no conflict.
- **The gap** (a label whose creating operation has not arrived, v3 section 1): unchanged; a node whose set-data arrives later than an edge using it has zero versions meanwhile, not a conflict.

## 7. How it syncs: cases

Nothing new travels: set-data actions with key 5 ride in operations and segments as every action does; the own-remote check compares decrypted operations with key 4 ignored (labels v3) and key 5 compared. The engine applies by the rules of 1.3 inside its usual transactions; an invalid operation applies as empty (its set-data neither adds a version nor kills any); a partially decoded operation applies its known actions and is re-applied idempotently. Groups change when the actions become visible, not what they do. Encryption changes nothing. The cases, as the model checked them (`A`, `B`, `C` devices; `a`, `b` values):

| what happened | live values | result |
|---|---|---|
| `A` sets `a`; `B`, having seen it, sets `b` replacing `A`'s tag | `b` | one value |
| `A` sets `a` and `B` sets `b` concurrently | `a`, `b` | conflict |
| `A` sets `a` and `B` sets `a` concurrently | `a` (two versions) | no conflict; the next write replaces both tags |
| `A` edits to `b`, `B` deletes the data or the node concurrently | `b`, `null` | conflict; the node exists (2.1); `keep :none` makes it go if it has no edges |
| `A` and `B` delete concurrently | `null` (two versions) | no data, no conflict |
| `B`'s replaces arrives before `A`'s version it replaces | `b`; `A`'s tag tombstoned | `A`'s version is dead on arrival |
| conflict `a`/`b`; `C` keeps `a`; `B`, before seeing the keep, edits its `b` to `c` replacing only its own tag | `a`, `c` | conflict again, as it must be: `B`'s edit saw neither the keep nor `a` |
| `A` keeps `a` and `B` keeps `b` concurrently | `a`, `b` | conflict again (inherent in a register; each kept what the other threw away) |
| `A` keeps `a` and `B` keeps `a` concurrently | `a` (two versions) | one value |
| `A` splits (keeps `a`, fork `M` with `b`) and `B` concurrently keeps `b` | `N`: `a`, `b` conflict; `M`: `b` | the fork stands; `N` is conflicted again, shows both, and the user keeps one knowing `M` holds `b` |
| `A` splits and `B` splits concurrently, both keeping `a` | `N`: `a`; `M1`, `M2`: `b` | two forks with equal content; `mg M1 M2` (one value) |
| a re-seed and join where the joining device had `a` and the remote has `b` | `a`, `b` | conflict (2.4), no notice needed |

Uploads, discovery, compaction, the own-remote check and taking a new identity need nothing beyond what sections 1 and 2 say; version ids are tags, which every one of those already rewrites, copies or compares.

## 8. What is permanent and what is policy

**Permanent** (in operations or affecting what they mean):

- key 5 `replaces` on set-data: an array of tags, sorted and unique, always present; invalid otherwise;
- a version is a set-data action identified by its tag; live while unreplaced; `null` is a version's value; the replaced-tag semantics (kill wherever it is, record a tombstone, an add of a tombstoned tag is not made live) shared with removals;
- a set-data's value is hash and size (or `null`) with inline content optional (labels v3), unchanged here.

**Policy** (local, changeable without a format change): the conflict predicate (distinct values); how versions are named (`hash prefix`, `none`), ordered and labelled (device names from the `device` table, local time); which commands refuse what; the `vi :v` saving rule; what `split` copies and which version the node keeps by default; the `ls` marker; the `data` and `device` tables, the shared `kill`, the tombstone retention rule applied to data tags; the snapshot's data rows (snapshot formats are not permanent, compaction draft 3); the join's data merge; the app's screens.

## 9. Costs

- **Format:** key 5 adds 2 bytes to every set-data plus about 21 bytes per replaced tag (16 device bytes, seq, index); an ordinary edit replaces one version, so about 23 bytes, on an action of about 90 bytes with hash and size. Seeds replace nothing.
- **Local storage:** one row per live version instead of one per node; unconflicted nodes have one; `null` versions of deleted data stay as rows as today's NULL-hash rows do. One more index (`data_n`); `data_hash` stays. A `device` table of a few rows.
- **Reads:** a node's data is a probe of `data_n` returning one row in the ordinary case; the conflict predicate is `COUNT(DISTINCT hash)` over those rows (with `NULL` counted); a few microseconds. `ls`'s marker is that probe per listed node (4.8).
- **Code:** both `apply` functions lose the timestamp comparison and gain two lines (kill the replaced tags; insert or ignore); `kill` covers a third table; writers collect the live tags before writing (one probe); `GraphDataEditing` gains versions, keep and split; the app gains a section and a badge. The special cases that go: the LWW comparison, the timestamp-keyed identity of data rows in `takeNewIdentity`, join step 3's report, and (with the groups draft) the need for `seq` in the data row.
- **Concepts:** one new lasting concept (several live versions) with two commands and one argument form; nothing new in the path language, node identity or the app's graph model.

## 10. Open questions for the owner

1. **Conflict = distinct values, `null` a value** (recommended): concurrent writes of equal content and concurrent deletions are no conflict. Alternative: distinct versions (every concurrency is shown, even identical content). The first hides nothing the user could act on; the second makes the system-label name nodes of labels v3 1.6 and double imports conflicts.
2. **Command names:** `keep p:v` and `split [p][:v]` (recommended; `resolve` is the path-debugging command). Alternatives: `pick`, `choose`, `accept`; or renaming the debugging command and taking `resolve`, which reads best but costs a rename of a documented command.
3. **The deletion's name:** `none` (recommended: it is what the listing says in the size column, "no data") or `deleted` (clearer in `keep :deleted`; longer and it describes the past rather than the value).
4. **`p:v` as an argument form of data commands only** (recommended) or a path construct usable anywhere a node is. Only data commands can do anything with a version; as a path construct it would need a meaning in `ls`, `cd`, `mk` ("the node, if it has that version"?) that nobody asked for.
5. **`rmnf` on a conflicted node:** refuse (recommended: one rule, and deleting is the one choice that destroys every version at once) or proceed (deleting is a choice too, and `keep :none; rmnf` is two commands for one intent). `mg` follows the same answer.
6. **What `split` gives the fork:** copies of all edges in both directions (recommended) or incoming only; and whether the fork also gets today's date-tree edges (recommended: no, the copies already place it). Which version the node keeps without `:v`: the oldest value (recommended; deterministic) or require `:v`.
7. **`ls` marker** `!data` for conflicted targets (recommended; one probe per line) or none, so that conflicts show only when data is accessed, which is decision 2.4's minimum.
8. **`vi :v` saving a changed result resolves the conflict** (recommended: the editor is the natural merge tool) or `vi :v` is read-only and only `keep` writes (simpler to explain; merging then needs `cat` into a file, editing it, and `vi` after a `keep`).
9. **The join writes differing data as concurrent versions** (recommended) instead of reporting it in a notice. The conflict is then visible where the node is, not in a notice that scrolls away; it depends on nothing else.
10. **Device names** come from the status objects of decision 5.1 (recommended; the mechanism decision 2.5 proposed) and show as `device 1a2b3c4d` until a device's record exists. Alternative: a name field in every operation (permanent, 20 bytes each, and stale after a rename), which decision 2.5 already rejected.
11. **Key 5 always present** (recommended: one shape to validate; 2 bytes) or omitted when empty.
12. **Replaced data tags reuse the tombstone table and `kill`** (recommended: one mechanism, and the compaction draft's pruning applies unchanged) or a separate replaced-versions table (keeps data and edges apart at the cost of a second mechanism with the same rules).
13. **`cat` is added** (recommended) or text versions are read with `vi :v` only.
14. **The label with a conflicted name** shows the first value's text with its id and a warning (recommended) or both texts joined (`author/writer@L`, which is not typable back as one label).

## 11. Problems found in the existing spec and drafts

- The spec's `data` row "identifies its operation by the operation's timestamp, which is unique per device" and `takeNewIdentity`'s rewrite of `data.device` by timestamp both break under one timestamp per group (groups-fable noted it); keying versions by tag removes the dependence.
- The join's step 3 ("reported, not merged") predates the register; with it, a report is a worse conflict than the register's own (2.4).
- The LWW apply rule's "or equal, so that re-applying fills in fields an older version ignored" was a patch for a non-idempotent rule; insert-or-ignore by tag needs none.
- `GraphDataEditing.CopyRawData` reads the bytes to copy data between nodes (`mg`); on a SQLite graph a copy is a set-data by hash and should not need the blob (4.7); today a `mg` of a node whose blob is not downloaded fetches it for nothing.
- The decision log's 2.3 names `cat` among the data commands; `ge` has no `cat` (its data readers are `si` and `vi`, both of the current node only). This design adds it.
- `resolve` is already a command name (path debugging); the decision log's "resolving" vocabulary cannot be the command's name without a rename.
- The labels drafts (v2 4.4, v3 1.5) refer to "the conflict marker that the conflict-syntax batch will define"; section 6 defines it as the id-always spelling plus a warning rather than a marker character, since the spelling must stay typable.
- The spec's node-existence clause "or has data (a non-null data value)" needs the phrase "a live version with a value" (1.2), and "Deleting a node is one operation with … a set-data action with `null` if it had data" needs "replacing its live versions, if any has a value" (1.4).
- `graph-syncd status` and the app's sync page have no place for conflicts and should not get one (decision 2.4); worth saying in the spec so that it is not added by habit.
