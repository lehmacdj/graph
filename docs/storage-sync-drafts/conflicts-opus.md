# Conflicted data: the register, referring to versions, resolving (opus)

Designer: opus. Status: proposal for the owner; nothing is built. It builds on batch 2 of the decision log (multi-value register, delete-against-edit is a conflict, a version is a hash and size, data commands fail on a conflict, resolving is choosing, keeping both is a split, versions labelled by device name and time, unchanged data writes nothing), on decision 4.1 (no state depends on the clock), on decision 5.1 (device records), and on the labels-as-nodes drafts v2 and v3 (name nodes, plain label nodes, inline content with hash always present). `ge` examples are proposed output in the conventions of `cli/docs/commands.md` and were not run; NIDs are shortened (`@1`), and created nodes are shown as `@New1`. The register's semantics were checked with a small executable model (section 12).

Contents: 0 summary; 1 the register; 2 local state, rebuilds, snapshots, identities, joins; 3 what readers see; 4 `ge`; 5 the app; 6 labels; 7 sync; 8 permanent and local; 9 alternatives considered; 10 open questions; 11 problems found in the spec and drafts; 12 the model.

## 0. Summary

- **A data version is a tag.** A set-data action adds one version, identified by its tag `(device, seq, index)` like an add-edge, and kills the versions it lists, exactly as a removal kills the tags it lists. Killed versions are tombstoned in the one tombstone table the spec already has. The current versions of a node are its versions that were added and never killed. This makes the register the same mechanism as edges and node tags: one tag space, one kill rule, one tombstone table, one pruning rule later. "Replaces" lists never need merging: the kills of all applied operations form a grow-only set, so the state is a function of the set of operations.
- **A deletion is a version.** Deleting data (or the node) writes a set-data with no hash that replaces the versions its device saw. The deletion stays as a current version until something replaces it, so an edit made concurrently stays beside it and the node is in conflict (decision 2.1). A node exists if, among the other rules, it has a current version with a hash.
- **What users see is contents, not tags.** A node's value is the set of distinct contents among its current versions (a content is a hash, or "deleted"): none or only deletions is no data; one content is that value; two or more is a conflict. Two concurrent versions with equal content are therefore one value, not a conflict (the labels drafts' question 12). This is a reading rule, not format.
- **`ge` refers to a version by its content**: `^` and a prefix of its hash in hex (`^3fa2c1d0`), or `^deleted`. The same version has the same name on every device and in every listing. Versions are arguments of the data commands, not part of the path language: `vi ^3fa2`, `si ^3fa2`, `cat ^3fa2`, `choose ^3fa2`, `split ^3fa2`. Paths still denote nodes only.
- **Resolving writes a new version** with the chosen content that replaces every version the writer observed (`choose`, the app's "Keep this version", `label rename` of a conflicted name, and saving from `vi ^v`). Killing only the losing versions was rejected: two devices resolving one conflict in opposite ways would kill each other's choice and leave no data at all (section 12 reproduces it); with new versions they get the conflict back, between the two choices.
- **Conflicts are not represented as split nodes.** A split is an explicit command, `split`, which keeps one content on the node and gives each other content a new node with a random id and a copy of every edge incident to the node.
- **Writers list what they observed.** A set-data replaces exactly the versions its writer read: in the same transaction for most commands, the versions read before the editor started for `vi`, the versions on screen for the app. This is what keeps an edit that arrives while `vi` is open from being overwritten silently.
- **New in the format** (set-data, kind 5): key 4 "replaces" (tags, the same type and kill rule as the removed tags of kinds 2 and 4), and an optional key 6 "origin" (the device and time of the version a set-data restates, so that seeds, resolutions and splits keep each version's label). Inline content moves from the labels drafts' key 4 to key 5 (open question 9).
- **Joins of a re-seeded remote** stop reporting differing data in a `join conflict` notice: they re-add the device's differing contents as concurrent versions, which every device then shows as an ordinary conflict.
- **One notice is needed** for a case decision 2.4 would otherwise hide: a node deleted on one device while its data was edited on another survives in conflict, but the deletion removed its edges, so nothing leads to it. The engine adds a `deleted node kept` notice naming the node.

## 1. The register

### 1.1 What a set-data carries

| Key | Field | Type |
|---|---|---|
| 0 | kind, `5` | uint |
| 1 | node | text (a NID) |
| 2 | content hash, or `null` for a deletion | bytes(32) or null |
| 3 | size in bytes, present exactly when key 2 is a hash | uint |
| 4 | **replaces**: the versions this one replaces | array of tag (may be empty) |
| 5 | inline content, present when the size is at most T (labels v3's key 4, renumbered) | bytes |
| 6 | **origin**, optional: the version this one restates | `[device (bytes16), wall (uint), counter (uint)]` |

- **Key 4** has the type and rules of the removed tags of remove-edge and remove-node: tags `[device, seq, index]`, sorted ascending by (device bytes, seq, index), no duplicates. It is always present, so each set-data has one encoding; an empty array means the writer saw no current version.
- **Key 6** says that this version's content was first written as another version, by `device` at HLC `(wall, counter)`. It exists only for labelling (1.7) and changes nothing about how the action applies. Writers set it whenever a set-data restates a version that already exists: in seed operations, `choose`, `split`, and the re-adds of a join.
- **Validity** (from the bytes alone, so every reader agrees): key 2 a hash or null; key 3 present exactly with a hash; key 4 present, sorted and unique; key 5 as labels v3 says (absent with a null hash or a size above T, its length and BLAKE3 hash agreeing with keys 3 and 2); key 6 absent or a well-typed triple with the counter below 2^32. A set-data that fails any of these makes its operation invalid, as today.
- **Size**: a tag is 21 to 30 bytes in CBOR, so an ordinary edit, which replaces one version, grows by about 25 bytes. Origin is about 32 bytes and appears only on restating writes.

### 1.2 Which versions are current

A **version** is the effect of one set-data action: its tag, its node, its hash (or deletion), its size and inline content, the timestamp of its operation and its origin. A version is **current** when its set-data has been applied and its tag has not been killed. A tag is **killed** when any applied action lists it: a set-data's key 4, or a removal's key 4. The current versions of a node are its current versions, in no order.

Applying a set-data, in the order of the actions of its operation:

1. kill each tag in key 4 wherever it is (delete it from `edge`, `node` or `data`, and insert it into `tombstone`);
2. then insert the version unless its tag is tombstoned.

Step 1 before step 2 only matters for an operation that lists its own tag, which only a bad writer makes; fixing the order keeps every reader identical. Re-applying a kept, partially decoded operation after an upgrade upserts the version by its tag (filling in fields an older version ignored) and kills again, both idempotent.

**How replaces lists merge.** They don't need to: each list is a fixed set of tags, and the set of killed tags is the union of every applied list, a grow-only set, as tombstones already are. A version that arrives after a set-data that replaced it was tombstoned on arrival and never becomes current. So the current versions are a function of the set of applied operations, in any order (the model checks this in random orders, section 12). Causally related versions are ordered by the lists alone; concurrent ones stay side by side. No clock decides anything (decision 4.1).

### 1.3 Deletions

A **deletion** is a set-data with a null hash; it is a version like any other. A writer deletes a node's data by writing one that replaces the node's current versions, and deleting a node does that as part of its one operation (beside removing its incident edges and node tags), when the node has a current version with a hash. A node whose only current versions are deletions has no data, and deleting it again writes nothing (decision 2.6).

The deletion version must stay current, rather than only killing what it saw, because it is what records the deletion's side of the conflict: an edit written concurrently does not list it, so both stay current and the node is in conflict (decision 2.1). If a deletion only killed tags, the concurrent edit would arrive alone and win silently.

The cost is a row per node whose data was deleted, kept until something replaces it (section 2.1 has the numbers; pruning lone deletions once no concurrent edit can arrive is local policy for later, open question 13).

### 1.4 Equal contents

The **content** of a version is its hash, or "deleted" for a deletion; two versions with one hash have one content (their sizes agree, since the hash covers the bytes). A node's **value** is read from the distinct contents of its current versions:

| distinct contents | value |
|---|---|
| none, or only "deleted" | no data |
| exactly one hash | that data |
| two or more (hashes, or a hash and "deleted") | **in conflict**, between those contents |

So two devices that write the same content concurrently, or delete concurrently, see no conflict, and the labels drafts' system-label name nodes (set to the same text by whichever device first ensures the hierarchy) never conflict.

The register still keeps both tags. A writer that later sets the data lists both in key 4, since it observed both. Collapsing by content when reading, rather than when applying, is what keeps the rule safe: a "replaces" list naming contents instead of tags would wrongly kill a version with that content that the writer never saw (an edit back to an earlier value elsewhere).

This is a reading rule: it decides what counts as a conflict for commands and display, but every device stores the same versions either way, so it can be changed later without migrating anything.

### 1.5 Node existence

A node exists if it is the origin, has a live node tag, is an endpoint of a live edge, is the label of a live edge (labels v2), or **has a current version with a hash**. So a node in conflict between an edit and a deletion exists (decision 2.1), and a node whose data was deleted exists only through its other facts.

### 1.6 What writers list

A set-data's key 4 lists **exactly the versions its writer observed** as current for that node:

- a command that reads and writes in one transaction lists the node's current versions in that transaction;
- `vi`, which reads in one transaction, runs the editor, and writes in another, lists the versions it read before the editor started; a version that arrived meanwhile stays current and the node is in conflict afterwards (`vi` says so, 4.4);
- the app lists the versions it showed when the user acted (5).

A writer never lists a version it did not observe: that would drop a concurrent edit without anyone seeing it. It writes nothing when the value would not change (decision 2.6): the node is not in conflict and the new content equals its value. Resolving a conflict does change the value, so it always writes.

**Commands change only what changes** keeps its meaning: a rearranging command never restates a node's data that stays. `mg` leaves the survivor's versions alone, as today.

One operation may hold several set-data actions for one node, each with its own list (a join re-adding two contents, 2.4). The groups-fable draft's assumption that a change sets a node's data at most once no longer holds.

### 1.7 Labels of versions

Each version is shown with a device name and a time (decision 2.5): its origin's device and wall time when key 6 is present, otherwise the device of its tag and the wall time of its operation's HLC. A content shared by several current versions is labelled by the earliest of them. Device names come from device records (2.5, 5.1) through the local `device` table (2.1); a device without a known name, or two with one name, add a short id: the first 8 hex digits of the device id.

## 2. Local state, rebuilds, snapshots, identities, joins

### 2.1 Schema

```sql
CREATE TABLE data (                 -- current data versions (live set-data tags)
  device BLOB NOT NULL, seq INTEGER NOT NULL, idx INTEGER NOT NULL,
  n TEXT NOT NULL,
  hash BLOB,                        -- NULL: a deletion
  size INTEGER,
  inline BLOB,                      -- labels v3
  hlc_wall INTEGER NOT NULL, hlc_counter INTEGER NOT NULL,   -- of the operation
  origin_device BLOB, origin_wall INTEGER, origin_counter INTEGER,
  PRIMARY KEY (device, seq, idx)) STRICT, WITHOUT ROWID;
CREATE INDEX data_n ON data (n, hash);
CREATE INDEX data_hash ON data (hash);

CREATE TABLE device (               -- written by the engine from device records
  id BLOB PRIMARY KEY, name TEXT NOT NULL,
  updated_at INTEGER NOT NULL) STRICT, WITHOUT ROWID;
```

- `data` changes from one row per node to one row per current version, keyed by tag like `edge` and `node`. Reading a node's value is one probe of `data_n`. Deciding whether a node is in conflict is the same probe (measured in Python's sqlite3 over 100,000 data rows: 3,000 probes in about 22 ms, most of it interpreter overhead, against about 1.1 s for today's `ls` of 3,000 children; finding every conflicted node by scanning `data` took 29 ms, which only tests would do).
- The row-level identity of a version is now its tag, so the spec's sentence that "a data row identifies its operation by the operation's timestamp, which is unique per device" goes, and with it groups-fable's concern about timestamp uniqueness within a group.
- `device` exists because `ge` has no credentials and no key (encryption), so it cannot read device records. The engine copies each record's name into it (and its own device's name), and `ge` and the app read it. It is local state, rebuilt from the records.
- Rows of lone deletions: one per node whose data was deleted and not set again. Each is under 100 bytes; 10,000 deleted nodes with data cost under 1 MB.

### 2.2 Rebuilds and snapshots

A rebuild is unchanged: the tables are a function of the operations, and the versions and tombstones come out the same whatever order segments arrive in.

A snapshot (both compaction drafts) holds every current version, deletions included, as a row keyed by its tag: `[3, device, seq, index, node, hash or null, size or null, inline or null, hlc wall, hlc counter, origin or null]` (in compaction-opus's shape, with its device table), and its tombstones include killed data tags under the same rule as other tags. Compaction-opus's reading "a covered tag that is not live was removed", on which its tombstone pruning and snapshots rely, holds for data tags unchanged, since a version stops being current only by being killed. Loading a snapshot inserts version rows unless tombstoned, exactly as applying does; both drafts' "replace the local row if its timestamp is at least as large" comparison goes.

### 2.3 Taking a new identity

Renumbering the own operations above `uploaded_seq` treats data versions like edge and node tags: the versions those operations created get the new device id and seq in `data`, `tombstone` and in the encodings, including the key-4 lists of later own operations that replaced them, and no other tag is touched. This replaces the special rule that rewrote the device of `data` rows found by timestamp.

### 2.4 Seeds, re-seeding and joins

**Seed operations** (switching to synced, re-seeding, a join's re-adds) re-add data by content: for each node, one set-data per distinct content among its current versions, with key 4 empty and key 6 set to that content's label (1.7), so versions keep their device and time through the seed, as decision 4.4 keeps creation times for adds. A node whose only content is "deleted" gets nothing; a node in conflict between data and a deletion gets the deletion re-added too, so the conflict survives. A switch from local mode never has a conflict, except one a `vi` made against the app on the same Mac (1.6).

**Joining a re-seeded remote, step 3**, compares data by content, after step 4 as the spec already requires: for each node, the contents of the device's old state (which already includes its own operations not uploaded) and of the new remote:

- equal sets: nothing;
- the old state has data and the new one has none: re-add the old contents (replacing nothing, so no conflict);
- otherwise: re-add each old content that the new state lacks, replacing nothing. The node is then in conflict on every device, between the remote's contents and the device's, and the user resolves it like any conflict.
- an old state with no data adds nothing (the bias towards keeping too much, as for edges).

The data actions of the unuploaded operations are therefore not re-issued in step 4 (their effect is in the old state that step 3 compares); step 4 re-issues edge and node actions only. The `join conflict` notice is no longer needed for data, and the setup draft's "data that differs is reported in a `join conflict` notice" becomes "is in conflict". The same applies to `ge sync join --merge` of a local graph (setup decision 3): two graphs imported from one node-file graph and edited apart show each node edited on both as a conflict. The joiner's old versions are kept in `join_saved_state` with their hash, size, inline content and label.

This is open question 8: the conflicts it creates are sometimes spurious (the re-seeding device may have seen and replaced the joiner's value before the remote was lost), because history before the re-seed is gone and with it the "replaces" lists that would tell.

## 3. What readers see

A reader asks for a node's value and gets one of:

- **no data**;
- **data**: one content, with its hash, size, inline content when present, and the label of its earliest version;
- **in conflict**: the list of contents, each with its hash or "deleted", size, label, and the tags behind it (which a resolution lists in key 4).

Contents in a conflict are listed in the order of their labels' times, then by device id, then by hash, so every reader lists them alike. A content's blob is fetched as node data is today: wanted when it is read, pinned by `pin_all` like every current version's blob.

**How users name a version.** A version, for a user, is a content of the node: `^` followed by the first 8 hex digits of its BLAKE3 hash (`^3fa2c1d0`), or `^deleted`. Reasons:

- the name is the same on every device and in every listing, so a script, a note or a second terminal can use it, and it does not shift when another version arrives or one is resolved (positional names like `1`, `2` would);
- it names exactly what the reading rule of 1.4 treats as one version: two tags with one content are one version for the user;
- it needs no new identifier: the hash is already in every set-data (labels v3) and in every row.

A typed version is `^` and at least 4 hex digits (either case), which must be a prefix of exactly one content of the node (`no-such-version`, `ambiguous-version`). `ge` always prints 8, which stays unambiguous among the two or three contents a conflict has.

## 4. `ge`

### 4.1 The model

The path language is unchanged. A path denotes nodes; a version is a value of one node's data, and the only things done with a version are reading it, choosing it and splitting it off, all of which are data commands. So versions are command arguments. Data commands act on the current node, as `vi` and `si` do today, and `at p cmd` runs them elsewhere, so no command needs a node argument for this.

The `^` sigil is not used by the path language (its operators and tokens are `@ # % ~ * ! " ' / & | + ( )` and `regex:`), so a command could take a path and a version side by side later without ambiguity. For example a future `cat p ^v`: a bare `3fa2c1d0` would be a label.

**Commands that need one content fail on a conflict** (decision 2.3) with the code `data-conflict`, listing the contents and how to name one:

```ge
graph: 0 -notes-> 1; @1 has two versions:
       ^3fa2c1d0 1.2 KB written on Devin's MacBook Pro at Oct 28 14:03,
       ^9b07e2aa 1.3 KB written on iPhone at Oct 28 14:05
$ ge -e 'cd notes; vi'
the data of @1 is in conflict between 2 versions (data-conflict):
  ^3fa2c1d0  1.2 KB  Devin's MacBook Pro  Oct 28 14:03  "Shopping: milk, eggs, …"
  ^9b07e2aa  1.3 KB  iPhone               Oct 28 14:05  "Shopping: milk, bread, …"
open one with `vi ^3fa2c1d0`, keep one with `choose ^3fa2c1d0`, or give each its own node with `split`
[exit code 1]
```

The quoted preview is the start of the first line when the content is UTF-8 text on this device; it is left out otherwise. Times are local, with seconds added when two listed versions would read the same; the year is added when it is not the current one.

### 4.2 Reading a version: `vi`, `si`, `cat`

| command | without a version | with `^v` |
|---|---|---|
| `vi [^v]` | edits the data; fails on a conflict | edits starting from content `v` (`^deleted`: from empty); saving replaces every version `vi` read (1.6), so it resolves the conflict with the edited content; saving `v` unchanged writes nothing |
| `si [^v]` | shows the data as an image; fails on a conflict | shows content `v`; `^deleted` is refused (`deleted-version`) |
| `cat [^v]` | prints the data; fails on a conflict | prints content `v`; `^deleted` is refused |

`ge` has no `cat` today (decision 2.3 names one); the row says how it behaves when it is added. A version also names the value of a node that is not in conflict, so a script can pass one either way. A content whose blob is not on the device is fetched through the sync service as data is today.

`vi ^v` resolving on save is deliberate: it is the way to merge two versions by hand (open one, paste in what is wanted from `cat ^w`, save). Leaving the editor without changing `v` writes nothing, so looking at a version in the editor resolves nothing.

### 4.3 `choose`

`choose ^v` keeps one content of the current node: it writes a version with content `v` (or a deletion for `^deleted`) that replaces every current version of the node, with key 6 set to `v`'s label, and prints a `-` line for each content it replaced:

```ge
$ ge -e 'cd notes; choose ^9b07'
- data ^3fa2c1d0 of @1 (Devin's MacBook Pro, Oct 28 14:03)
$ ge -e 'cd notes; choose ^9b07; choose ^9b07'
- data ^3fa2c1d0 of @1 (Devin's MacBook Pro, Oct 28 14:03)
```

The second `choose` writes nothing: `v` is already the value (decision 2.6). Choosing a content the node does not have fails with `no-such-version`, listing those it has. In a dry run it prints `would replace the data of @1 (2 versions) with ^9b07e2aa`.

`ge` cannot know which versions the user saw in an earlier command's listing, so `choose` replaces those current when it runs, and its `-` lines name each one; a version that arrived in between shows there. (The app replaces exactly what it displayed, section 5.)

Why not reuse `resolve`: `resolve [--mode query|raw] p` already exists (describing what a path resolves to, for debugging).

### 4.4 `split`

`split [^v]` keeps both, or all: the current node keeps content `v` (default: the earliest-labelled content that is not a deletion), and each other content that is not a deletion becomes the data of a new node with a random id, which receives a copy of every edge incident to the current node, in both directions (a loop becomes a loop on the new node). It is one operation:

- on the current node: a set-data with `v` replacing every current version (key 6 `v`'s label);
- for each other content: an add-node (an explicit add) for the new node, a set-data with that content, key 4 empty and key 6 its label, and an add-edge for each copied edge.

```ge
graph: 0 -notes-> 1, 1 -description-> 7; @1 in conflict as in 4.1
$ ge -e 'cd notes; split'
@1 keeps ^3fa2c1d0 (Devin's MacBook Pro, Oct 28 14:03)
@New1 has ^9b07e2aa (iPhone, Oct 28 14:05)
+ 0 -notes-> New1
+ New1 -description-> 7
```

Deletion versions are replaced and not given a node (a node "with a deletion" would just be an empty copy). With fewer than two contents that are not deletions, `split` fails (`nothing-to-split`) and suggests `choose`.

Edges that use the node as a label are not incident and are not copied: a split label node keeps its uses, and its copy starts with none. Copying incident edges is what makes the new node stand where the old one stood (in the same parents, with the same tags and timestamps), so both contents are found the way the node was. Open question 5 has the alternatives (incoming edges only, or only a link from the original).

### 4.5 Every other command

- **`rmnf`** of a node in conflict needs no content: it deletes, writing a deletion that replaces every current version. No error.
- **`mg`** fails with `data-conflict` when it would move or compare the data of a node in conflict (the survivor takes the one node's data, or several have data). With `--keep` the survivor's versions are left alone (in conflict or not), and the other nodes' data is discarded with the usual warning, which lists every content discarded. Open question 12 has the alternative (copying the versions).
- **`ls`** marks each target whose data is in conflict, after its tags: `notes @1 #todo (data in conflict)`. **`cd`** to such a node warns once: `the data of @1 is in conflict between 2 versions; see vi`. This is how conflicts "show up when a conflicted node is accessed locally" (decision 2.4) without a command that lists them all. Open question 10.
- **`label rename`** of a semantic label whose name node is in conflict is allowed (it needs no content) and replaces every version, so it resolves the conflict with the new name (section 6).
- **`text`, `desc`, `:i`, URL imports, `label new`** set data only on nodes they create: unaffected.
- **`vi`** warns after saving when the node is still in conflict (a version arrived while the editor ran): `the data of @1 changed on iPhone while you edited it; it is now in conflict between 2 versions`.
- **Dry runs** describe replaced versions: `would set the data of @1 (12 bytes), replacing 2 versions`.
- **Node-file graphs** have no versions and never conflict; `choose`, `split` and a `^v` argument are refused there (`no-versions-on-node-files`).

### 4.6 Laws and checks

- Paths and their laws are untouched: no path form denotes a version.
- `^v` is resolved against the current node's contents when the command runs. Under `at p cmd` each target resolves it among its own versions, and a target where it matches nothing fails like any failing command under `at`. Since contents differ per node, `at` with a version mostly makes sense for one target.
- Choosing twice, or choosing the value a node already has, writes nothing. `split` followed by `choose` on the original is a choice on a node no longer in conflict, so it is `no-such-version` unless it names the kept content.
- What `ge` prints of a version (`^` and 8 hex digits) can always be typed back.

## 5. The app

**Reading.** `GraphStore` returns a node's value as `.none`, `.data(Version)` or `.conflict([Version])`, where a `Version` has the content (hash or deletion), size, inline content, label, and the tags behind it. The repository's `NeededData` gains a conflict state, and dependency tracking treats the tags as part of the value, so the screen refreshes when a version arrives or goes.

**The node screen** shows a conflict in place of the data, as a section headed "Changed on two devices", with one row per content: the device name and time, the size, and a preview (the first lines of text, or a thumbnail of an image once downloaded; tapping opens the version full screen, downloading it as data is downloaded today). A deletion row reads "Deleted on iPhone, Oct 28 14:05". Actions:

- **Keep this version** on a row: writes the new version with that content, replacing exactly the tags the screen displayed. A version that arrived after the screen was drawn stays, so the conflict stays and the screen shows it; nothing the user did not see is dropped.
- **Keep both** (or "Keep all"), shown when two or more rows are not deletions: `split`, keeping the earliest, and the screen lists the new nodes beside the original in each parent.
- On a deletion row, "Keep this version" is labelled **Delete the data**: it chooses the deletion. The node stays if its edges keep it: the edges the other device's deletion removed are already gone, and those added concurrently survive (decision 1.4).

Children whose data is in conflict show a badge in the parent's rows, from the same probe.

**Writes.** The app's `deleteNode` replaces the versions current in its transaction (it shows no data versions when deleting). The app does not edit data yet; when it does, it lists the versions it showed.

**Notices.** The sync settings screen lists `deleted node kept` notices (7.3) with a link that opens the node.

## 6. Labels

**Semantic labels.** A semantic label's name is the data of a name node, so concurrent renames are a conflict on the name node (labels v2). While it lasts:

- every content matches: typing `author` or `writer` finds the label, as `author@S` and `writer@S` do (the check of `name@N` passes for any of its contents);
- `ge` writes the label with its id, using the first content in code point order (`author@S`), and after the output adds one note per such label:

```ge
graph: 0 -S-> 1; S -name-> N; N in conflict: "author" (Devin's MacBook Pro, Oct 28 14:03),
       "writer" (iPhone, Oct 28 14:05)
$ ls
author@S @1
the name of label @S is in conflict: "author" (Devin's MacBook Pro, Oct 28 14:03), "writer" (iPhone, Oct 28 14:05); keep one with `label rename author@S <name>`, or `at @N choose ^…`
```

- `label rename author@S writer` resolves it (it replaces every version of the name node); so does `at @N choose ^…`, and `at @N split` keeps both as two names of the label (the copied incident edge is `S -name-> New1`), which v2 already allows.
- Completion offers every content; a `regex:` step matches if any content matches.
- The app shows the first name with a conflict badge, and the label's screen opens the name node's conflict with the same actions as section 5.

**Plain labels.** A plain label node's data never changes (writers refuse it), so only a bad writer can put it in conflict. Labels v3 already says a conflicted plain label counts as each of its contents (one hash per content): it matches any of them and is listed with the first content and the same note. Its uses are not rewritten.

**System labels.** Fable v3's fixed-id name nodes for system labels, set by whichever device first ensures the hierarchy, write equal contents concurrently; by 1.4 that is one value and never a conflict, so that option no longer depends on anything else.

**Missing texts.** A name content whose blob is not on the device is matched by hash and shown `*@S` (labels v3); in a conflict note it is shown by its version id (`^3fa2c1d0`, 40 KB) instead of its text.

## 7. Sync

### 7.1 Nothing new on the wire but fields

The register needs no new object, key or ordering: the two new set-data fields travel inside operations, which are encrypted whole (encryption drafts), and the provider learns nothing new. Deferral, discovery and upload are unchanged. Applying needs no causal ordering beyond each device's seq order, because kills and adds commute.

- **Atomic groups**: `choose`, `split` and a join's re-adds are each one change; a split's set-data and copied edges appear together on every device.
- **Labels v3's timestamp-order application** (its C.2) is not needed for data: a replaced version arriving late is tombstoned whatever the order.
- **Device names** travel in device records (5.1, encrypted); the engine copies them into the `device` table, and `ge` never reads the bucket.
- **Blobs**: every current version's blob is referenced. `pin_all` pins them all; reading a version wants its blob. Blob garbage collection, when it comes, keeps every blob a current version (or the history it keeps) refers to.
- **Compaction**: segments are copied as bytes, unchanged. Labels v3's trimming of inline content from "superseded" versions means killed versions; a compactor knows which are killed only from a materialized state (compaction-opus's scratch database has one).

### 7.2 Reseeding and joining

Section 2.4. Data conflicts produced by a join are ordinary conflicts, synced like any versions.

### 7.3 The `deleted node kept` notice

Deleting a node removes its incident edges. If another device edited the node's data concurrently, the node survives in conflict (1.3, 1.5), but usually with no edge left leading to it, so neither `ls`, `cd` nor the app would ever show it, and decision 2.4 (no list of conflicted nodes) would hide the edit for good. The engine therefore adds a notice when an operation it applies leaves a node with both a deletion and a hash among its current versions and no live incoming edge:

`deleted node kept: @Xy3q… was deleted on iPhone while Devin's MacBook Pro changed its data; it was kept, in conflict, and nothing links to it (cd @Xy3q… to resolve it)`

Every device that applies the second of the two operations adds it (the deleting device when the edit arrives, the editing device when the deletion arrives, others when they have both). `ge` shows it like other notices until dismissed. It is local state in `sync_state.notices`, so it is policy and can change. Open question 6 (also: restoring the edges the deletion removed).

## 8. Permanent and local

| | permanent (in operations or stored objects) | local policy (changeable without migration) |
|---|---|---|
| register | a version is a set-data's tag; key 4 kills listed tags anywhere; a null hash is a deletion version; kill before add; node existence counts a current version with a hash | — |
| fields | key 4 replaces (required, sorted, unique), key 6 origin (optional, labelling only), key 5 inline (labels) | — |
| writers | — (any list is valid) | listing exactly what was observed; writing nothing when unchanged; seeds writing one version per content; restating writers setting key 6 |
| reading | — | equal contents collapse to one value; which counts as conflict; order of listed versions; labels' format |
| snapshots | data rows keyed by tag, deletions included (permanent for compaction-opus; derived, re-creatable for compaction-fable) | — |
| `ge` and app | — | `^` names, prefix rules, `choose`, `split`, markers, notes, the notice |
| joins | — | data differences re-added as concurrent versions |
| pruning | — | dropping lone deletions once no concurrent edit can arrive |

Only the first two rows need the owner's sign-off before the freeze; everything else can be revised later.

## 9. Alternatives considered

- **A conflict represented as split nodes, made automatically.** Someone would have to write the split: every device that notices a conflict writing its own split would create duplicate nodes (new nodes get random ids, and ids derived from version tags are both disliked and against the rule that no command creates a node with a chosen id), or the engine would have to author operations, which it never does. The conflict would also turn from a state of one node into a structural change nobody asked for, visible only as an unexplained extra node. Rejected; the explicit `split` gives the same result when wanted.
- **Versions as virtual nodes in paths** (`@1^3fa2` as a node). A version has no edges of its own, so every path rule (what `ls`, `mk`, `cd`, joins and unions do with it) would need an exception for a node that is not one. The only operations on a version are data commands, which take it as an argument. Rejected.
- **Resolving by killing the losing versions** (no new version). It keeps the chosen version's original tag and avoids one spurious conflict (a resolution concurrent with an edit of the chosen version, which shows as a conflict between the two). But two devices resolving one conflict in opposite ways kill both versions and leave the node with no data, silently. Rejected; the model reproduces both cases.
- **"Replaces" naming contents (hashes) instead of tags.** Smaller, and naturally collapses equal contents, but a set-data would kill any version with a listed content, including one written concurrently by a device that edited back to that content. Rejected.
- **Positional version names** (`1`, `2` in the listing). Shorter to type, but they change when a version arrives or another device resolves, and differ between devices. Rejected.
- **A `--version v` flag** instead of `^v`. Unambiguous and self-explaining, longer to type, and not printable as a token the user can copy from output. Open question 3.
- **A deletion that only kills.** Simpler state (no deletion rows), but an edit concurrent with a deletion would then win silently, against decision 2.1.

## 10. Open questions for the owner

1. **Resolution writes a new version replacing what was observed** (recommended: opposite resolutions on two devices give back a conflict between the two choices; the cost is a conflict when a resolution meets a concurrent edit of the chosen version, which is resolved like any other). Or kill only the losers (keeps the original version, but opposite resolutions leave no data at all).
2. **Equal concurrent contents are one value** (recommended; also what Fable v3's system-label name nodes need). Or every concurrent version is a conflict, even with equal content.
3. **How `ge` names a version**: `^` and a hash prefix, `^deleted` (recommended: stable across devices and listings, printable, outside the path syntax). Or a `--version` flag with the same values; or positional numbers.
4. **No automatic split; conflicts stay a state of the node** (recommended), with `split` explicit. Or represent each conflict as nodes (section 9 has why not).
5. **What `split` copies**: every incident edge, both directions (recommended: the new node stands where the old one stood, with its parents, tags, description and timestamps). Or incoming edges only (no copied outgoing structure, but the new node loses its description and children). Or only a link from the original (`@1 -conflict-> @New1`: nothing duplicated, but the new content is found only through the old node).
6. **A deleted node kept by a concurrent edit**: a `deleted node kept` notice (recommended: without it the edit is unreachable, given decision 2.4). Or nothing. Or a system node linking such nodes (needs someone to author an operation for it). Later, possibly: keep the triples of removed edges with their tombstones so that keeping the edit can offer to restore the edges the deletion removed (local schema, lost when tombstones are pruned).
7. **Origin (key 6) on every restating write** (recommended: seeds, `choose`, `split` and join re-adds all keep a version's device and time). Or only on seeds (resolutions then show the resolving device and time). Related: decision 4.4's "originally created at" on adds could take the same `[device, wall, counter]` shape for uniformity, or stay a timestamp.
8. **Joins of a re-seeded remote turn differing data into ordinary conflicts** (recommended: one mechanism instead of a `join conflict` notice that names nodes without a way to act on them). Or keep the notice and add nothing. Spurious conflicts are possible either way, because history before the re-seed is lost.
9. **Key numbering** in set-data: replaces at key 4, matching the removed tags of kinds 2 and 4 (same type, same kill rule), with inline content at 5 (recommended). Or keep the labels drafts' inline content at 4 and put replaces at 5. Purely cosmetic, but permanent.
10. **`ls` marks targets in conflict and `cd` warns** (recommended: cheap, measured above, and the natural meaning of "accessed locally"). Or conflicts appear only when a data command fails.
11. **The resolving command's name**: `choose` (recommended; `resolve` is taken by the path-debugging command). Or `keep`, or renaming the debugging command.
12. **`mg` with data in conflict**: refuse unless `--keep` settles it (recommended: decision 2.3 says data commands fail, and the user decides). Or copy every version onto the survivor, keeping the conflict.
13. **Lone deletion versions**: keep them (recommended for version 1: one small row per deleted node with data). Later, a device may drop one once every device's published version vector (5.1) covers it, so no concurrent edit can still arrive; that is local and needs no format.
14. **`vi ^v` resolves on save** (recommended: it is the way to merge by hand). Or `vi ^v` is read-only and only `choose` and plain `vi` after a choice write.

## 11. Problems found in the spec and drafts

1. **The spec's data rules go**: "Node data is a last-writer-wins register … ordered by (HLC, device, action index)", the apply rule "replace the data row if larger (or equal)", "the node survives with that data exactly when that set-data wins last-writer-wins", and "a data row identifies its operation by the operation's timestamp" in Taking a new identity. HLC then orders nothing in the state (decision 4.1 anticipated this).
2. **`vi` reads and writes in two transactions**, so with any register it must carry the tags it read into its write; writing "the current versions" at save time would overwrite an edit that arrived while the editor was open, exactly the silent resolution batch 2 forbids. `cli/docs/sqlite-graphs.md` describes the two transactions; the CLI's `GraphDataEditing` effect has no way to pass observed versions today (`WriteRawData nid bytes`), so it needs a variant that carries them.
3. **Decision 2.4 hides delete-against-edit conflicts**: the deletion removes the node's edges, so the surviving node is unreachable and never "accessed locally". Section 7.3's notice covers it.
4. **`resolve` is taken** by the debugging command, so the resolving command needs another name.
5. **`ge` has no `cat`**, though decision 2.3 names one.
6. **`ge` cannot read device names**: they are in encrypted device records, and `ge` has neither credentials nor the key. A local table written by the engine is needed (2.1).
7. **The labels drafts put inline content at set-data key 4**; this design proposes key 4 for replaces, to match removals (open question 9).
8. **groups-fable assumes a change sets a node's data at most once**; `split` and join re-adds may write several set-data actions for one node in one change.
9. **Both compaction drafts' data rows** carry last-writer-wins fields and comparisons ("rows whose hash is null, which matter to last-writer-wins"); they become version rows keyed by tag, and null rows matter because they are deletion versions.
10. **The join's step 4 re-issues set-data "by intent"**: with a register, re-issuing would either replace the remote's versions blindly or need the contents the original replaced, which the device no longer has. Comparing contents in step 3 covers the device's own edits, so step 4 should re-issue only edge and node actions.
11. **Labels v3's trimming of "superseded" inline content** needs a definition: killed versions, which a compactor can only know from a materialized state.

## 12. The model

`model/mvr.py` (in this directory) models replicas that apply operations made of set-data actions under the rules of 1.2: kill the listed tags, then add the version unless tombstoned. Values are read by 1.4. Each scenario's operations were applied in 200 random orders and had to give one state; a fuzz test of 300 random histories over three devices (random partial delivery respecting per-device order, random contents and deletions) checked the same. Results, all as designed:

| scenario | result |
|---|---|
| two concurrent edits | conflict between both |
| two concurrent equal edits | one value |
| deletion concurrent with an edit | conflict between the edit and "deleted" |
| two concurrent deletions | no data |
| an edit replaced by a device that saw it, arriving last elsewhere | stays replaced |
| opposite resolutions by new versions | conflict between the two choices |
| opposite resolutions by killing losers (rejected) | **no data**: both versions gone |
| the same resolution on two devices | one value |
| a resolution concurrent with an edit of the chosen version | conflict between the chosen and the edited content |
| `vi` saving while an edit arrived during editing | conflict between both |
| `split` | the node keeps one content, the new node has the other |
| a join re-adding a differing content | conflict between both |

It establishes order independence for these rules and the listed outcomes; it does not model edges, node existence, groups or seeds. `model/probe.py` is the timing probe of 2.1.
