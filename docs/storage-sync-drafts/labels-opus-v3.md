# Labels as nodes: design v3 (addendum to design-v2)

Designer: opus. **This is an addendum**: the model of [design-v2.md](design-v2.md) stands (every label is a node; plain label nodes hang from `plain-labels` with their text as data and count as one label per text; semantic labels are their ids with name nodes; system labels from a table; one edge kind in the format). This document changes v2 where the owner's feedback of 2026-10-28 requires it and adds what v2 left unspecified. Section numbers in brackets refer to v2.

What changes, in short:

1. **A label's text is identified by its content hash, not by its content.** Every set-data carries the hash and size; inline content is an optional extra field (A.1). Plain labels with one text are the plain label nodes whose data has one hash. So a device can match, compare and deduplicate label texts it does not hold.
2. **Label texts of any size work.** Texts up to T bytes travel inline; longer ones are blobs. The engine keeps label blobs downloaded (a new pin reason), and until one arrives the label is shown by id and does not match text it would need content for (B).
3. **A label whose text has not arrived** (its creating operation is behind on this device) is shown and handled like a nameless label until the text arrives. Nothing needs repairing afterwards, because a label's kind and text are always read from the current state (C).
4. **The engine applies downloaded operations of all devices in timestamp order** within a pass. This makes the gap in 3 rare, without adding dependency tracking to the format (C.2).
5. **A system label a program doesn't know** is shown by the plain label of its edge from `system-labels` (D).

## A. The format and schema, amended

### A.1 Set data [v2 5.3]

| Kind | Action | Fields |
|---|---|---|
| 5 | set data | 1: node; 2: content hash (bytes(32)) or `null` for no data; 3: size (uint, with a hash); **4: content (bytes), present only when size ≤ T**; plus batch 2's "replaces" list |

- A value is always named by its BLAKE3 hash and size, whatever its size. Content of at most T bytes also travels in key 4 and is never uploaded as a blob. Larger content is a blob, as now.
- Validity, from the bytes alone: key 4 with a null key 2, or with size > T, or whose length differs from key 3, or whose BLAKE3 hash differs from key 2, is invalid.
- **Key 4 may be absent when size ≤ T.** A writer always includes it. A later compaction may drop the content of a superseded version (decision log, question 5: keeping trimming possible), and an operation stored that way stays valid and means the same: it sets the data to the value with that hash. A reader that meets such a version has no way to get its content (no blob was uploaded). That is acceptable only for superseded versions, which compaction must guarantee. The format has to say this now, before the freeze.
- Cost: 34 bytes of hash per set-data and the cost of hashing it. For a plain label's creation (membership edge plus set-data) that is about 135 bytes of operation instead of about 100 for a 10-byte text. The gains:
  - texts are compared by hash on every device, with or without the content (A.3);
  - "never set data to the value it already has" compares hashes, as now;
  - the existing `data_hash` index finds label nodes by text;
  - trimming stays possible later.

  The alternative (content only, no hash, v2's form) is open question N1.

### A.2 Local schema [v2 6]

- `data` keeps `hash` and `size` for every value and gains `inline BLOB`: the content, when it came in key 4. There is no blob file for such a value.
- **v2's `data_inline` index is dropped.** Lookups by text go through the existing `data_hash` index: hash the typed text (NFC), then `data_hash`, then the membership or name edge. That is the same number of probes as v2's lookup, so it should cost about the same (not re-measured).
- `blob_want.pinned` gains bit 8, "a label's text" (B.2).

### A.3 Comparing plain labels [v2 2.3]

Two plain label nodes are the same label when their data has the same hash (one hash per node; a conflicted value counts as each of its versions). v2's rules stand with "the same text" read as "the same hash": queries match both nodes, `ls` shows one line, `rm`/`rn` act on every edge behind the match, writers use the first node by code point order, `label dedupe` merges them, and `join --merge` maps them. None of these needs the content. Matching a typed text needs only the text's hash.

What does need content: displaying the label, matching a `regex:` step against it, completion, sorting by text, and the app's parsing of date-tree texts.

## B. Label texts larger than the inline limit

### B.1 Writing

A plain label's text or a semantic label's name of any length is written as data: inline up to T, a blob beyond (stored before the transaction and uploaded before the segment, like any blob). This replaces v2's refusal (`label-too-long` goes). An import of node files with long labels just works. T can now be chosen for the cost of operations rather than for the longest label (open question N4); v2's 4 KiB still fits the typical cases: every typed label, every date-tree text, most URLs.

### B.2 Keeping label texts on every device: pinning

Requirement 10 (every label's text on every device) now holds once the engine has caught up:

- The engine pins the blob of every label text: after each pass it adds pinned wants (bit 8) for the blobs of plain label nodes' data and of name nodes' data that aren't present. That is one query over the membership and name edges joined with `data`, limited to blob values; such values are rare.
- Bit 8 is a pin reason like bit 2 (the rule "all"). It follows the want rules: the engine serves client wants (bit 4) first and pins afterwards, oldest first; when a label node loses its membership or name edge (or its data changes), the engine clears bit 8, and the row goes when no bit is left.
- Clients never want label blobs: they don't wait for them, so they don't write in order to read (B.3). The app may want one with bit 4 to move it up the queue when the user opens a screen that shows it.
- Encryption: a label blob is a blob like any other. It is encrypted, padded and named by the keyed name, and the provider sees an object of that padded size, as for any file. Inline texts are inside the encrypted operations.

### B.3 Until it arrives

A label whose data is a blob that isn't present (not yet downloaded, offline, or the engine not running):

| reader | does |
|---|---|
| `ge` `ls`, `+`/`-` lines, `resolve` | writes the label as `*@P`, and after the output a note: `labels whose text isn't on this device yet: @P (the sync service is downloading them)`, or that no service runs |
| typed text step | **matches**, since the comparison is by hash (A.3); the line shows `*@P` |
| `regex:` step | doesn't match it; the note says how many labels it couldn't test |
| `*` step | matches (no content needed); shown `*@P` |
| completion | doesn't offer it |
| `mk`, `rn`, `rm`, `mv`, `cp`, `mg`, `label dedupe`, `join --merge` | work: they need hashes, not content |
| `label rename` of a semantic label whose name is a missing blob | works (it sets new data); `label show` shows the size and that the text isn't here |
| the app | shows a placeholder row label ("label not downloaded", with the size) in a neutral group sorted after the texts, and refreshes when the blob arrives (the commit that stores it touches the label node through its data) |
| offline | the same, indefinitely; nothing fails |

No command waits for a label text. Commands wait for node data today because they can't do their job without it. A label without its text can still be matched (by hash), moved and removed, so waiting would only make listings depend on the network. Open question N3 has the alternative (wait up to 30 s, as `cat` does).

### B.4 Is inline data still needed? [v2 5.3]

Yes, for the same reason as in v2, and the long-term costs (decision log question 5) are bounded:

- Without it, every distinct label text would be a blob. That means an encrypted object per text, a download per device, and a file read for every label shown. The date tree alone makes one per created node, and the auto-pin would download all of them before anything could be listed. Inline texts keep listing a database read.
- The costs: inline content is in the history forever (a plain label's text never changes, so it is never superseded or trimmed); every device stores all current inline data; identical content in two values is stored twice. For label texts these costs are the text itself, once per distinct text, which is what requirement 10 asks for anyway. For other small data, compaction can drop superseded content (A.1).
- What blobs now add: texts of any size, at the cost of the placeholder state in B.3.

## C. A label whose creating operation has not arrived

### C.1 How it happens

Device A creates plain label `P` ("author") in operation a: the membership edge `@plain-labels -[tagged]-> P` and `P := "author"` in one operation. Device B applies a, then writes operation b, which adds `x -P-> y`. Device C may apply b before a: devices' operations interleave in any order, and only one device's operations are ordered. On C, between b and a:

- `P` exists (it labels a live edge, v2 1.2) but has no membership edge and no data, so it reads as a **nameless semantic label**: kind unknown, no text, no hash;
- it is not a plain label for any rule that needs one.

Semantic labels behave the same way: `S` used by B's edge before A's operation with `S -[name]-> N` and `N`'s text arrives. Here the kind is right (semantic) but the label has no name.

### C.2 Making it rare: apply in timestamp order (engine policy)

b's timestamp is larger than a's, because B applied a before writing b (the HLC receive rule). So when the engine has both, applying all downloaded operations of all devices in `(HLC, device)` order puts a first. This respects each device's seq order, since a device's timestamps grow with its seq.

**Recommendation: within a discovery pass, the engine applies the operations it downloaded from every device merged by timestamp** (still in transactions of about a second, cut between operations). Rebuilds, joins and a new device's first sync download everything first, so they have no gaps at all except those below. This is receiver policy, not format. What remains:

- **A listing race**: C lists A's prefix, then A uploads a and B uploads b, then C lists B's prefix. The gap closes at the next discovery (30 s while active).
- **a cannot apply on C**: it is in a segment of an unknown format version (until C upgrades), behind a gap left by an invalid segment, or in a group still incomplete. A drift deferral of a delays b too, since b's timestamp is larger. If a is invalid (applied as empty), `P` never gets its text, and the edge stays nameless for good, until a user moves it (`rn x/*@P author`).

Closing every gap would need each operation or segment to carry the writer's version vector, with readers deferring until it is covered. One missing or unreadable operation would then hold back every later operation of every device that saw it, and the spec deliberately limits a stall to one device. That is not recommended (open question N2).

### C.3 Every reader and writer during the gap

| | between b and a on C | after a arrives |
|---|---|---|
| `ls`, edge lines | `*@P`; a note: `labels not known on this device yet: @P (changes that define them haven't arrived)` | the text; the next listing shows `author` |
| app | placeholder label (as in B.3, "label not synced yet") in its own group | regrouped under `author` with the other plain `author` edges (by hash), at the next refresh: a's commit touches `P` |
| typed text `author` | doesn't match `x -P-> y` (no hash yet). If the step's source node has edges with unknown labels, the command notes it: `x has 1 edge whose label isn't known yet; it may be one of these` | matches |
| `*`, `*@P` | match | match |
| `regex:` | doesn't match; counted in the note | matches by text |
| `mk x/author/y` | doesn't see `P`, so it creates plain `author` from x: a node `P'` with "author" (or an existing plain `author` node `Q`), and a new `y'` if the path doesn't hold otherwise. Notes the unknown labels, as above (open question N5: proceed or refuse) | `P` and `P'` have one hash, so they are one label (A.3); x now has two `author` edges, to `y` and `y'`, as two devices' concurrent `mk` would leave. `label dedupe` merges `P` and `P'`; the duplicate target nodes are the user's to merge, as with any concurrent `mk` |
| `rm x/author` | removes only edges whose label is known to be `author`; the `P` edge survives and appears as `author` once a arrives, as a concurrent add does (add-wins) | — |
| `rn x/*@P writer` | works: moves the edge by id | consistent: the edge is `writer` |
| `label dedupe` | can't consider `P` (no hash) | considers it |
| `mg` of `P` into another node | works (by id) and moves the edges `P` labels | if `P` was merged away, a's membership edge and text still land on `P` (a's adds are new to C), so `P` reappears as a plain label with no uses; harmless, and `label dedupe` or `rmnf` removes it |
| `rmnf @P` | refused while edges use it (v2 1.4), unless `--and-uses` | — |
| a's own effects | — | applied as usual; the membership add and set-data apply whatever happened meanwhile (their tags are new to C) |

Conflicts once the text arrives: none specific to labels. `P` gets one data version from a. If C created `P'` meanwhile, that is a separate node with its own version, equal by hash. If two devices set different data on one plain label node (only a bad writer, since writers refuse it), the conflict shows with both texts and the label matches either hash.

**`join --merge` of a merged graph.** The joining device's own graph has no gaps: it holds its own operations, and the blobs it doesn't hold have hashes. The downloaded remote may have gaps (operations a join leaves out, v2 spec step 2). Its local plain labels are mapped by hash onto remote plain label nodes known at the merge. A remote node still in a gap can't be matched, so the local node is re-added with its own id, and the two count as one label once the remote's text arrives. `label dedupe` tidies them.

**Rebuilds and snapshots.** A rebuild applies everything in timestamp order (C.2), so gaps survive it only for the operations in C.2's second bullet. A snapshot is the snapshotting device's state at its version vector. If that state had a gap, the reader inherits it, and it closes when the missing operation is applied, which the reader's version vector, taken from the snapshot, still lacks. Nothing in the snapshot format needs to change.

**Seeds and re-adds.** A switch, re-seed or join re-adds each plain label node's membership edge and data in the same seed run as the edges. Atomic groups make the run one change, so readers don't see the gap.

### C.4 Semantic labels in the gap

`S` with no name yet: shown `*@S` with the same note, matched only by `*` and `*@S`. A user typing `author` gets no match for it. A `label new author` meanwhile creates a homonym, a different label by design (v2 3.3). Once A's name arrives, two semantic labels are named `author`, and the user merges them with `mg` if they meant one. A name node whose text is a missing blob (B) is matched by hash and shown `*@S` until the blob arrives.

### C.5 Kind can change

Between b and a, `P` reads as semantic. When a arrives it reads as plain. Kind is derived from the current state on every read (v2 1.1) and nothing records it per edge, so nothing needs repairing. The app regroups at its refresh, and caches drop `P`'s entry because a's commit touched `P` (v2 9.3).

## D. System labels a program doesn't know

A newer program may add a system label `X` (a fixed id in its table). An older program doesn't know `X`. The format needs nothing (v2 5.4); display does:

- The hierarchy (v2 4.1) links every system label from `system-labels` by an edge labelled with a plain label whose text is the system label's canonical name. The program that knows `X` makes sure that edge exists when it opens a graph, as it does for its other system parts.
- **Rule for every reader:** a label with no membership edge and no name, which `system-labels` links to, is shown and matched by the text of that link's plain label. A program that knows `X` uses its table instead (localized).
- So an older `ge` shows `newthing` and an older app shows the canonical text. Neither gives `X` the behaviour its own program gives it: the edge is just a labelled edge. Writers never create `X` edges unless the user types the name, and even then a bare text creates a plain label (v2 7.3); `newthing@X` writes an `X` edge explicitly.
- Before the hierarchy edge arrives, `X` is a nameless label as in C.

The same rule gives every system label a name inside the graph (the hierarchy's edge), so a reader that has lost its table (a script reading the database) can still show them. It is not a name node, so system labels still have no name nodes, as the owner asked.

## E. Changes to v2's other sections

- [v2 2.2] Finding a plain label by text: NFC, hash, `data_hash`, membership. A text over T is written as a blob rather than refused.
- [v2 3.1] Names: any length; the comparison is by hash.
- [v2 7.1] `*@N` is also how a label without a known text is written in output; the output's note explains which.
- [v2 8] The app's label cache stores "no text yet" and "text not downloaded" states, and refreshes the label when its node is touched.
- [v2 9.3] The engine's pinning query for label blobs runs after each pass. Its cost: one indexed query over membership and name edges limited to blob values, which there are few of.
- [v2 12.9] Replaced by N4. [v2 13.3] The `label-too-long` refusal is not added.

## F. New open questions

- **N1. Hash always in set-data, content optional** (recommended: text identity without content, offline matching of long texts, the existing `data_hash` index, trimming possible later; about 34 bytes per set-data). Or content alone for small values (smaller operations; then matching a long, undownloaded text needs its download, and inline content can never be trimmed).
- **N2. Ordering received operations.** Apply each pass's operations in timestamp order across devices (recommended: removes the gap whenever both operations were downloaded; no format change). Or carry version vectors and defer until causes arrive (removes every gap, but one unreadable operation stalls every device that saw it). Or neither (gaps whenever segments are applied device by device).
- **N3. Waiting for label texts.** Queries never wait and show `*@P` with a note (recommended). Or they wait up to 30 s as data reads do, which makes listings depend on the network and fail offline.
- **N4. T, now independent of label length.** Recommended: keep 4 KiB, so typical labels, names, date-tree texts, most URLs and short notes are inline. A smaller T shortens operations and the history, but makes more blobs, and with them more objects and pinned downloads.
- **N5. Constructions next to labels not known yet.** `mk` proceeds and notes the unknown labels (recommended: a gap must not block writing). Or `mk` refuses when a step's source node has an edge with an unknown label (no duplicate edges from gaps, but writes near any gap fail until it closes).
- **N6. Pinning label blobs.** Pin automatically with a new reason bit (recommended: requirement 10 holds once caught up). Or fetch only when a client asks, which leaves long labels as placeholders until someone looks.
- **N7. Unknown system labels named by their hierarchy edge** (recommended). Or shown by id only.
- **N8. Compaction and dropped content.** Should the format say now that key 4 may be absent from a stored operation (recommended, to keep trimming possible)? The engine's own-remote check, which compares decrypted operations, must then compare them with key 4 ignored.
