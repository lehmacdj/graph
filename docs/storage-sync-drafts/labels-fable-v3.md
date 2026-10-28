# Edges labelled by nodes: third draft (fable), an addendum to design-v2

This is an **addendum**: design-v2.md stands, and this document amends it where the second revision round asks (the gap of a label whose text has not arrived, and label texts larger than the inline limit). Section 7 lists every amendment by the v2 section it changes; section 8 the open questions that are new or changed. The decision log's "Labels as nodes" section (comparison of the revised drafts, question 5's long-term costs of inline data, the unspecified gap) was read first.

## 0. Summary

- **A label whose text this device does not have** is a normal, transient state with one behaviour for every cause: the label is **shown by id** (`*@N` in `ge`, a short id in the app), **matches no typed text**, is **addressable by id** in every command, and **fetches nothing by waiting**. There are two causes, and the design tells them apart only in what it does afterwards: the creating device's operation has not arrived yet (nothing to fetch; the gap closes when it does), or the text is a blob not on this device (wanted from the engine as node data is; the gap closes when it is stored). Writers that must decide on a text meanwhile decide on what they know: a construction typed while a text is unknown may create a second plain label node with that text, which the existing rule for concurrent duplicates then handles (they count as one; `labels dedup` or `mg` merges them).
- **Label texts of any length work.** A text of at most T bytes (T = 4,096 recommended) travels inline in its set-data action; a longer one is a blob, stored and uploaded as node data is, and fetched when a reader first needs it. **Matching never needs the text**: typed text is matched by its BLAKE3 hash against the `data_hash` index, so a long label is found, used and even created without a duplicate while its blob is missing; only **display** needs the content. The `data_inline` index of v2 goes.
- **Inline data stays**, in the trimmable form the decision log suggests: a set-data always carries hash and size, and inline content is an extra field that a later compaction may drop from superseded versions. Why it stays despite fetching: without it every created node's date-tree label and every tag name would be a blob object (a PUT and a HEAD before each segment upload, a GET per label on a new device before it can list anything), and offline devices would list ids. The engine does not pin label blobs by default (open question A); `pin_all` covers offline use of long labels.
- Encryption changes nothing: inline texts are inside encrypted operations, long texts are encrypted blobs under keyed names.

## 1. The gap: a label whose text has not arrived

### 1.1 Causes

Operations of different devices interleave in any order; only a device's own operations are ordered. Device A creates a plain label node `P` (add-node `P`, add-edge `plain-labels -<member>-> P`, set-data `P` with the text) and an edge using it, all in one operation; device B, having applied it, adds `z -P-> w` in an operation of its own; device C may apply B's before A's. On C, `P` then exists only because it labels a live edge: no membership edge, no data, no name.

The same shape arises for a semantic label `L` whose name node `N` (or `N`'s set-data) has not arrived, for a system label that this program's table does not know (a newer program's), and, with long texts, for a label node whose data row is present but whose blob is not on the device. The spec already has one more: a partially decoded operation (an unknown action kind) applies its known actions, so a newer writer's label-creating operation may apply in part.

The states a reader can see for a label node `N`, and what it knows in each:

| state | what is local | kind known? | text known? |
|---|---|---|---|
| (a) only a use | an edge labelled `N` | no | no |
| (b) plain, text inline | membership from `plain-labels`, data row with inline content | plain | yes |
| (c) plain, text a blob not here | membership, data row with hash and size, no blob file | plain | no, fetchable |
| (d) plain, data not arrived | membership, no data row | plain | no |
| (e) semantic, name present | membership from `labels`, `<name>` edge, `N`'s data | semantic | yes |
| (f) semantic, name node's text missing | as (e) but `N`'s data absent or a blob not here | semantic | no (fetchable when a blob) |
| (g) semantic, no name edge yet | membership from `labels`, no `<name>` edge | semantic | no |
| (h) system label the program knows | its id in the table | system | yes (table) |
| (i) system label the program does not know | hierarchy edge `labels -*@N-> N` from a newer device | no | no |

(d) and (g) last only while a creating operation is partially applied or split across operations by a writer that does not follow the one-operation rule; they are handled like (a).

### 1.2 One behaviour while the text is unknown

**Display.** `ge` writes the label as `*@N` (the full id, typable back), and sorts such labels after every text. The app shows the id shortened, with the same visual treatment as data that is "available remotely" when the text is a blob being fetched (c, f) and plain when nothing can be fetched (a, d, g, i). Neither waits: a listing of 3,000 children with one unknown text prints 3,000 lines at once.

**Warning.** After a command whose output showed labels by id, `ge` warns once on stderr: `the text of 2 labels is not on this device (label-text-missing)`, adding `; it is being fetched` when a blob was wanted and an engine runs, `; no sync service is running` when one was wanted and none runs (`sync-service-not-running`), and nothing more when the label's operation has simply not arrived (which `ge` cannot tell from a label that has no text at all; the wording says "not on this device").

**Matching.** A typed text denotes the label nodes whose data hash is the hash of the text (1.4 and 2.2); a label in state (a), (d), (g) or (i) has no data hash locally and matches nothing; one in state (c) or (f) **does match**, since its hash is known. `*`, `regex:` and completion see only texts that are present. `#t` and the system labels are unaffected.

**Addressing.** `*@N` names the label in every command: `ls x/*@N`, `rm x/*@N`, `rn x/*@N z`, `mv`, `cp`, `at`, `mg *@N author@P`, `label uses *@N`, `rmnf *@N`.

### 1.3 Writers meanwhile

- **Constructions typed while a plain text is unknown.** `mk a/author` on C while `P`'s text (`author`) is in state (a) or (d): no local label carries `author`, so C creates `P2` with that text. When A's operation arrives, `P` and `P2` both carry `author` and the rule for concurrent duplicates applies unchanged: they count as one in queries, listings and removals, constructions use the smaller id, `labels dedup` merges them, the join translates by hash. Nothing in the design is specific to the gap. In state (c) (hash known) the lookup finds `P` and no duplicate is made.
- **While a semantic name is unknown** (f, g): `mk a/author` finds no semantic `author`, so it creates or uses the plain one. After the name arrives the text is carried by a plain node and a semantic label, so constructions typed as bare `author` are refused as ambiguous until the user decides (`rn` the plain uses to `author@L` and remove the plain node, or keep both and type `author@N`). That is the general adoption flow of v2 2.6, reached by another route.
- **`rm`, `mv`, `cp`** of edges whose label text is unknown: by `*@N`, by `*`, or by a regex that cannot match them; they never need the text.
- **`rn x/*@N z`** moves the edge to plain `z`; `rn x/*@N author`, with `author` unknown as well, creates the plain node for `author`.
- **`label rename`** on a label whose name is unknown: in state (f) with a blob missing, the name node `N` is known and the rename is a set-data on `N` that replaces the version whose hash is known: it needs no content and does not conflict. In state (g) (no name edge yet) `label rename` is **refused** (`label-name-unknown`): writing a new name node there would leave the label with two names once the first arrives, and the user would see the old one (code-point-first) after having renamed it; `label rename --add-name` does it on purpose.
- **`mg`** with a label node whose text is unknown works by id and moves the uses. If the merged-away node's creating operation arrives afterwards, its membership edge and data apply to a node that `mg` deleted: they survive (add-wins; `mg` observed no tags of theirs), so the node reappears as a plain label node with its text and no uses, which `labels dedup` reports as unused (decision log question 9). The survivor's uses are unaffected.
- **`rmnf *@N`** in state (a) finds nothing of the node's own to delete and is refused for its uses, as for any label in use; `--and-uses` removes the edges, and the node then disappears until (if) its creating operation arrives, when it is an unused plain label node.
- **The date tree and other program writers** (`transitionsVia`): the lookup of `2026` finds the year label by hash or creates a duplicate; duplicates count as one, so the tree stays navigable and `fetchTimestamps`/`computeNodeWithTimestamp` read the same dates; a child whose time label's text is unknown shows no timestamp until it arrives.
- **The app's writers** (`addTag`, favorites, worse) use system labels and plain tag names; a tag name whose text is unknown is a tag shown by id until it arrives.

### 1.4 Afterwards

When the text arrives (A's operation applies, or the blob is stored), the label node is complete; `ge`'s per-run cache is dropped when `data_version` moves, and the app's repository drops the cache entry for `N` when a change touches `N` or its name node, or the blob store reports `N`'s data stored (the engine commits the want's completion, which moves `data_version` and posts the notification). Listings then show the text. Duplicates made meanwhile stay until merged; nothing conflicts, because the gap only ever adds nodes, never edits one.

### 1.5 Semantic labels and names

The name node `N` is data like any other, so its states are the data states: present inline, a blob here, a blob elsewhere (wanted on first display), not arrived. A label with several name nodes shows the code-point-first **known** name; a label none of whose names is known shows `*@L`. A conflicted name (batch 2) shows its known versions with the conflict marker. Nothing waits for a name.

### 1.6 System labels a program does not know

A newer program may add a system label (say `<language>`): it creates the hierarchy edge `labels -*@Q-> Q` (self-labelled, fixed id `Q`) and writes edges with it. An older program's table does not have `Q`: it shows `*@Q` for the hierarchy edge and the uses, matches it with no text, lets `*@Q` address it, and refuses nothing special (it does not know it is a system node, so `rmnf *@Q` is refused only for the ordinary reason that edges use it). After the upgrade the table knows it. **Recommended addition** (open question D): every system label also gets a **fixed-id name node** whose text the first program to ensure the hierarchy sets (set-data only when the node has no data; two first devices set equal content, which batch 2 should not call a conflict). Then an older program shows `language` instead of `*@Q`, exactly as it shows a user's semantic label, and the table's role is localization and canonical spelling; `label rename` of a system label stays refused in programs that know it.

### 1.7 Join, rebuild, snapshots

- **Join of a merged graph** (v2 2.4): plain label nodes are matched **by data hash**, not by text, so a local label whose blob is not downloaded (state (c)) is still translated to the remote's node with the same text; a local node in state (a) has no hash and is re-added as it is (the remote's version of it is the same node id, so nothing doubles).
- **Rebuild** replays every segment; the gap states appear and close in replay order; nothing is written during a rebuild, so no duplicate is made by it.
- **Snapshots** (compaction batch) carry the materialized `data` rows including inline content, and the hashes of blob-backed values; a device starting from a snapshot is in state (c) for every long text until it fetches or the user pins.
- **Taking a new identity** rewrites tags, not labels: unchanged.

## 2. Label texts of any length

### 2.1 Writers

A label text (a plain label's data, a name node's data) is UTF-8, NFC, without U+0000, of any length. A writer stores it as it stores any data: content of at most T bytes inline in the set-data action (2.3), longer content as a blob written to `blobs/` before the transaction commits (`ge` already runs the transaction again after storing blobs; the app's `blobs.write` precedes `setData`). In synced mode the blob is uploaded before the segment, as the spec requires for every referenced blob. Nothing is refused for length; `label-too-long` of v2 goes.

### 2.2 Matching by hash

A typed text `t` (normalized to NFC) denotes the label nodes whose current data value has hash BLAKE3(`t`): `SELECT n FROM data WHERE hash = ?` through the existing `data_hash` index, then the membership probe (`plain-labels -<member>-> n` through `edge_ols`) for plain labels, or `edge_ols (o = n, l = <name>)` and `labels -<member>-> L` for names. Hashing a typed word costs microseconds; the lookup is the same two or three probes as in v2. Consequences:

- a long label is found and used while its blob is missing, and no duplicate is created for it;
- `data_inline` (v2 6.2) is not needed and is dropped; `data_hash` already exists;
- the writer rule for text data is exact: the bytes of the value are the NFC UTF-8 of the text, nothing more (a name written through `vi` with a trailing newline is another text).

### 2.3 Inline data, trimmable

Set-data keeps the shape the spec has, plus one optional field:

| Kind | Action | Fields |
|---|---|---|
| 5 | set data | 1: node; 2: blob hash (bytes(32)) or `null`; 3: size (uint, with a hash); **4: inline content (bytes), optional**; plus batch 2's "replaces" list |

- A writer includes key 4 exactly when the size is at most T; key 4 with a size above T, or whose hash or length disagrees with keys 2 and 3, is invalid.
- A reader applying a set-data with key 4 stores the content in `data.inline` and needs no blob; one without key 4 (a long value, or a trimmed one) stores hash and size and reads the blob when the content is needed.
- **Trimming** (decision log, question 5): since the meaning of the action is in keys 2 and 3, a stored operation is valid with key 4 removed. The spec says now that compaction may drop key 4 from set-data actions whose version is superseded, and only from those (a current version's content exists nowhere else unless its blob was uploaded, which inline content never is). Devices never re-encode operations otherwise; the own-remote check and content-hashed keys are untouched, because trimming happens only in the rewrite that compaction does anyway.
- The local `data.inline` column stays; `blob_want` never names an inline value; seed operations re-emit inline content; the join saves it in `join_saved_state`.

### 2.4 Is inline data still needed, now that texts are fetched?

Yes, for the reasons the owner's R5 named, now measured against fetching:

- **Objects and requests.** Without inline, every distinct label text is a blob: in the owner's graph at least one per created node (the date tree's time label) and one per tag name, URL and file hash. Each `mk` would upload a blob (a HEAD and a PUT) before its segment; a new device would need one GET per label text before it could list anything by name, tens of thousands for a graph of that size, against the handful of segment GETs that bring the structure.
- **Offline and first use.** With inline, a device that has the structure has every short text and lists everything at once, offline too; long texts, which are rare, degrade to ids until fetched.
- **The engine stays simple.** No rule says "want the blobs of label texts ahead of use"; labels are fetched when a reader shows them, like data.

Against, the long-term costs the decision log lists: inline content is in the history forever (bounded: at most T bytes per version, trimmable for superseded versions by 2.3), every device holds all current inline data (that is requirement 10, and the texts of a graph are small next to its edges: a plain label node costs about 250 bytes locally including its text, v2 7.4, so 100,000 distinct texts are about 25 MB), identical content is not shared (two name nodes `author` are two copies of six bytes).

**T.** 4,096 bytes (open question E): plain words, tag names, URLs, file names and short notes fit; a 4 MiB operation holds a thousand values of the largest size; texts above T are the long-tail case that the blob path exists for.

### 2.5 Wants and pins

- A reader that needs a label text whose value is a blob not on the device **wants it without waiting** (`blob_want`, bit 4), shows the id, and goes on; `ge` says so in its warning. This is a write (a want), so during maintenance `ge` only warns. On a local (unsynced) graph a missing blob is damage, shown as id with `blob-not-downloaded`'s wording.
- **No pin by default.** Label blobs are wanted on use and kept like any downloaded blob; `pin_all` keeps them for offline use with everything else. A pin reason "label text" (bit 8), set by the engine when it applies a set-data on a node that `plain-labels` or a `<name>` edge points to, would keep long labels downloaded everywhere at the cost of a rule in the engine that must also fire when the membership or name edge arrives after the data (the gap); it is open question A, not recommended, since long texts are rare and the degradation is graceful.
- **Listing offline**: short texts always; long texts whose blobs were fetched before; others as ids. **Path resolution offline**: unaffected, since matching is by hash. **Constructions offline**: unaffected.

### 2.6 Encryption

Inline texts are inside operations, which are encrypted whole. Long texts are blobs: encrypted and padded like any blob, named by the keyed hash the encryption design gives blobs, so the provider learns neither the text nor that two graphs share it. The hash in the set-data action is inside the encrypted operation. Nothing about labels is visible that was not visible before.

## 3. Amendments to the CLI (v2 section 4)

- 4.1: `*@N` is also how a label whose text is unknown is written and read back; a nameless label and an unknown one look alike on purpose.
- 4.2: a text resolves through its hash (2.2); labels in states (c) and (f) are matched, labels in (a), (d), (g), (i) are not. Output and completion show only known texts.
- 4.3: `mk`, `text`, `rn` destinations and `dd` accept texts of any length; `label rename` is refused on a label with no known name node unless `--add-name` is given.
- 4.4: unknown-text labels sort last; the `label-text-missing` warning (1.2).
- 4.6: `label list` marks labels whose text is missing and whether a fetch is under way; `labels dedup` reports unused plain label nodes.
- New error codes: `label-text-missing` (a warning), `label-name-unknown`.

## 4. Amendments to the app (v2 section 5)

- The label cache maps a label id to `known(kind, text)`, `fetching(kind)` or `unknown`; `fetching` entries are rechecked at every notification while any exists (the repository already does this for outstanding data wants: `checkRequests`), and `unknown` entries are dropped when a change touches the node, its name node or its membership.
- Display of `fetching` and `unknown` labels: a short id, styled as remote data is, with the sort key placing them last.
- Wanting a label's blob goes through the same path as wanting node data; the repository counts it as an outstanding request of the node that showed the label, so a failed download is reported once per label and `retryData` retries it.

## 5. Amendments to format and schema (v2 section 6)

- 6.1: set-data as in 2.3 (keys 2 and 3 always present with a value, key 4 optional, validity rules, trimming rule).
- 6.2: `data_inline` removed; lookups use `data_hash`. Everything else unchanged.
- 6.3: vectors add set-data with key 4 and consistent hash/size, with inconsistent ones (invalid), with key 4 above T (invalid), and the same action with key 4 dropped (valid, "trimmed"); fixtures add a plain label node with a long text whose blob is absent and a graph in state (a).

## 6. Amendments to migration (v2 section 8)

- Import of node files keeps labels of any length: at most T inline, longer as blobs written to `blobs/`. No label is refused.
- Nothing else changes; the join's matching is by hash (1.7).

## 7. The amendments by v2 section

| v2 section | change |
|---|---|
| 2.1 table | the "found by typing" column is by hash; a row for unknown-text labels (shown `*@N`, match nothing) |
| 2.2 creation | no `label-too-long`; long texts are blobs |
| 2.2 finding | by hash through `data_hash`, then membership |
| 2.3 finding, renaming | names by hash; `label rename` refused without a known name node |
| 2.4 concurrency | the gap is one more way to get duplicates; nothing new is needed |
| 2.4 join | translation by hash |
| 4.x | section 3 above |
| 5 | section 4 above |
| 6.1 set-data | hash and size always, inline optional and trimmable |
| 6.2 | `data_inline` dropped |
| 7.1 | inline still needed, with the reasons weighed against fetching (2.4) |
| 7.3 caches | three states per entry, rechecked on notifications |
| 8 migration | long labels imported, not refused |
| 9 multilingual | unchanged |
| 10 open question 5 | replaced by E below |
| 11 problems | add: the spec's want machinery must accept wants that no command waits for (it does: a want is a row; only `fetchBlob`'s waiting is the CLI's), and `checkRequests` in the app must cover label wants |

## 8. Open questions, new or changed

- **A. Pin label blobs?** No pin by default, fetch on use (recommended), or a "label text" pin reason the engine sets so that long labels are always present (a rule that must also fire when membership or name edges arrive after the data).
- **B. Waiting for a label text.** Never (recommended: listings never block; the warning says what is missing), or a `--wait` on `ls` that waits up to the data timeout for the texts it shows.
- **C. `label rename` on a label whose name has not arrived.** Refuse unless `--add-name` (recommended), or write a second name node.
- **D. Fixed-id name nodes for system labels**, set by the first device to ensure the hierarchy, so that older programs show a newer program's system label by name (recommended), or ids until upgrade. Depends on batch 2 not calling equal concurrent versions a conflict (v2 open question 13).
- **E. T** (replaces v2's 5): 4,096 bytes (recommended) or another value; writers no longer refuse anything, so T only decides where inline ends and blobs begin.
- **F. Trimming** of inline content from superseded versions by compaction: state it in the format now (recommended, it costs one sentence) or leave inline content permanent.
- **G. How unknown-text labels are shown in the app**: by short id styled as remote data (recommended) or hidden behind a placeholder such as "…" until the text arrives.
- v2's open questions 1–4 and 6–13 stand; 1 (random versus derived ids for plain label nodes) gains a fact: with matching by hash, a derived id would be the hash itself, and the gap of 1.3 could not produce duplicates at all.
