# Review of the decided entries: data model, conflicts, rearranging commands, URL imports, clocks

Scope: Part 1 of [storage-sync-decisions.md](../storage-sync-decisions.md), sections "Foundations of the format", "Edges, nodes, adds and removals (batch 1)", "Node data and conflicts", "Commands that rearrange facts, and `mg`", "URL imports and `@file-hashes`", "Clocks and times". Reviewed 2026-11-14 to 2026-11-16.

How it was checked. The decided model is not built: `cli/src/DAL/SQLite` and `Nodal/GraphKit/Sources` still implement text labels and last-writer-wins data, so no `ge` experiment can exercise the register, stubs or node times. Findings therefore rest on reading the decision log, the archive, the drafts each entry cites (conflicts-opus/fable, mg-opus/fable, datetree-opus/fable, compaction-v2 for node times) and the current code where it shows today's behaviour (`cli/src/Graph/Import/ByteString.hs`, `cli/src/Effect/IOWrapper/Editor.hs`), and on working scenarios through by hand. One small experiment was run (vim appending a newline). Each finding says how sure I am.

No finding breaks convergence: every rule I examined is a function of the set of applied operations. The findings are edge cases where the converged state is wrong or hides something, and places an implementer would have to guess.

## Findings, by severity

### 1. Deleting a node that has no data, while another device writes its data or adds an edge from it, leaves the edit silently unreachable (2.1, 1.4, item (6))

**Decision.** 2.1: "Deleting data, or the node, while another device edits it is a conflict." (6): the `deleted node kept` notice fires for a node with "both a deletion and a content among its current versions and no live incoming edge".

**Problem.** Both conflicts drafts write the deletion version only when the node has a current version with a hash (conflicts-opus 1.3: "when the node has a current version with a hash"; conflicts-fable 1.4: "when the live versions are all `null`, or there are none, nothing is written"). So a delete of a node without data records nothing on the data side.

Scenario A: node `n` exists on both devices with no data (made by `mk`, or its data was deleted earlier). Device 1 runs `rmnf n`: remove-edges, remove-node, no set-data. Device 2 concurrently runs `vi n` and saves text: one set-data replacing nothing (or the old lone deletion). After sync on both: `n` has data, so it exists (1.3); it has no edges; it is not in conflict (one content); the notice condition is false (no deletion among the current versions). 2.1 promised a conflict; the user of device 2 sees the note they just wrote vanish from its parent with no marker, warning or notice, and "no command lists every conflicted node" would not help since it is not conflicted.

Scenario B (1.4 alone): device 1 runs `rmnf n`; device 2 concurrently adds a child under it, `n -x-> m`, where `m` is a new node with data. Add wins: the edge survives, and `n` with it. But `n` has no incoming edge, so `n` and the whole new subtree under it are unreachable, again without notice. 1.4's reasoning ("an edge that survives a removal is easy to remove again") assumes the surviving edge is seen; that holds for an edge into the deleted node, not for an edge out of it.

**Confidence.** High that the drafts specify this (quoted above; the executable models check convergence, not this property). Scenario A contradicts 2.1 as worded; B is a consequence nobody recorded.

**Severity.** Wrong behaviour in an edge case; the edit is kept but hidden, which for the user is close to loss. A is plausible in ordinary use (delete an empty node on one device, fill it on another).

**To decide.** Whether a node deletion always writes a deletion version (then A becomes the conflict 2.1 describes, at the cost of a lone deletion row per deleted node, see open question 13), and whether the notice condition should be about the node rather than its data: "a node an applied removal touched still exists and has no live incoming edge" covers A, B and the existing case with one rule.

### 2. Reusing "an existing node whose current data has the same hash" on import picks up nodes that were never imports (`@file-hashes` goes, U4)

**Decision.** "an import reuses an existing node whose current data has the same hash, found through the data table's hash index (no edges)".

**Problem.** Today (`importData`, `cli/src/Graph/Import/ByteString.hs:63`) reuse goes through `@file-hashes`, which holds only nodes made by imports. The `data_hash` index holds every node's data, and under labels as nodes that includes every plain label's text, every name node, tag names and any hand-written note. Cases an implementer must guess, each with a visibly wrong candidate behaviour:

- Importing a file (or URL) whose bytes equal a label text, such as a small file containing `foo` or an empty file when the empty-text plain label exists (it does after migration: `""` edges stay). The import returns the label node. The user's edges and tags then attach to a label node, and a later `vi` on "the imported file" renames every edge using that label ("A plain label's text can be edited by hand").
- Importing a file equal to an unrelated note with the same content (two empty notes, a template). Previously two imports of one file were one node by design; now an import and an arbitrary existing node are fused, and later edits to "the import" edit the note.
- Several nodes with that hash ("Concurrent imports may leave two nodes with the same data; that is acceptable"): which one is reused is not stated. Two devices choosing differently is not a convergence problem, but the same command gives different nodes on different devices.
- A node in conflict where one version has the hash: "current data" is undefined there. A reappeared stub or a node with a `deleted node kept` notice can match too.
- Node-file graphs have no hash index and their `.data` files are not named by BLAKE3; whether `@file-hashes` stays there (as the date tree does, T9) is not said. U2 already notes the same gap for `at`.

**Confidence.** High that the rule as written matches these nodes (labels v3: "A typed text is matched by its hash through the existing `data_hash` index", the same index). The label-node case needs a file whose whole content equals a label text, which is rare except for the empty file.

**Severity.** Wrong behaviour in an edge case (empty and tiny files are the realistic trigger), otherwise underspecified.

**To decide.** What makes a node eligible for reuse (for example: not a plain label, not a name node or system node, not in conflict, not a stub; or only nodes reachable as earlier imports), which of several eligible nodes wins (smallest id would match the plain-label twin rule), and what node-file graphs do.

### 3. 1.2's writer rule cannot hold for label texts that arrive as ordinary data, and `vi` on a label appends a newline (1.2 with "A plain label's text can be edited by hand")

**Decision.** 1.2: "every writer converts label text to Unicode NFC before writing, and comparison is exact after that."

**Problem.** Since labels became nodes, a label's text is node data, and typed text is matched by BLAKE3 of its NFC bytes. Data reaches a label node through generic data writes that do not know, or cannot know, that the node is a label: `vi` (decided 2026-10-30 as the way to edit a plain label's text and the only way to rename a semantic label), `sd p` and `swd p` (another node's bytes), `split`, the app. A node can also become a label after its data was written (any node may label an edge; a name node is made by adding `L -name-> N`). None of these normalize, and "comparison is exact" then means the label can never be typed.

The common case is not exotic Unicode but the newline: labels-fable-v3 2.4 says outright "a name written through `vi` with a trailing newline is another text". Checked: `printf foo > f; vim -es -u NONE -c wq f` leaves `foo\n`, and `interpretEditorAsIOVim` passes the file through untouched. So opening a label's text in vim and saving, even after a real edit, gives a text ending in a newline that no typed label matches; every edge using that node now shows a label that types back wrong, and the next typed use of the intended text creates a twin.

Smaller points under the same entry: NFC of a string containing code points unassigned in one implementation's Unicode tables can differ between the Swift and Haskell libraries and across OS versions (the stability guarantee covers assigned characters only), so two writers can produce two "NFC" texts for one typed string; and under the new `@import-urls` shape the rest of a URL is a label text, so a URL with raw non-NFC characters in its path is stored changed and "downloading again" requests a different URL.

**Confidence.** High for the newline (experiment and the draft's own sentence). High that generic writers do not normalize (nothing in the decisions says they do). The Unicode-version point is from the standard, not tested here.

**Severity.** Wrong behaviour in an edge case that is on the decided path for renaming labels.

**To decide.** Whether a write to a node that is a label at that moment is normalized (NFC, and one trailing newline dropped), or matching is made tolerant on the reading side, or label texts get their own edit command; and what a label node whose data is not valid NFC text reads as (the v2 drafts say: shown with replacement characters, never matched). Whether URL labels are exempt from NFC.

### 4. `rmnf` of a label node against a concurrent use leaves an edge whose label has lost its text for good (1.4 and 2.1 together, "Deleting a label node")

**Decision.** 1.4 add wins; 2.1 data conflicts only against a concurrent edit; labels question 4: `rmnf` of a label node removes the edges it labels.

**Problem.** Device 1 runs `rmnf` on plain label `P` ("foo"): the uses it saw are removed, the membership edge is removed, the text gets a deletion version. Device 2 concurrently types `mk x/foo`, which resolves to `P` and adds `(x, P, y)`. After sync the new edge survives (1.4), `P` exists as its label (1.3), but its only data version is the deletion and its membership edge is gone: the edge shows as `*@P`, a nameless semantic label, permanently. No conflict arises because device 2 wrote no data. The user typed `foo` and got an anonymous label; the text is recoverable only from the log. The same happens to a semantic label's name node.

2.1's reasoning ("edges are lightweight and an edge that survives a removal is easy to remove again, whereas data … points to a larger divergence") does not fit a label node, whose data is what its edges mean.

**Confidence.** High that this follows from the rules as written. Low frequency: nothing deletes label nodes automatically (unused plain labels are kept), so it needs a deliberate `rmnf` of a label that another device is still using.

**Severity.** Wrong behaviour in a rare edge case; a small data loss (one label text per affected edge).

**To decide.** Accept and record it, or make the gap detectable (for example, the notice of finding 1 extended to "a label with live uses and no text and a deletion version").

### 5. The `deleted node kept` notice is per-device, capped and not reproducible (item (6))

**Decision.** The notice is added "after applying an operation", kept in `sync_state.notices`, dismissed by `ge sync dismiss`.

**Problem.** The notice is the only pointer to such a node (no command lists conflicted nodes, and the node has no incoming edge). But it is derived from the act of applying, not from state: `sync_state.notices` keeps the latest 50 and one dismiss deletes the whole key (spec, `sync_state`), so 51 such nodes, or a dismiss of some other notice, drop pointers; a device that starts from a snapshot or rebuilds from one never applies the operation and never gets the notice; a full-log device that rebuilds by replay gets every notice again, including dismissed ones and ones for nodes since resolved if the check runs per operation mid-replay. Each device must dismiss separately. The condition itself is a state predicate and could be queried.

**Confidence.** High on the mechanics (spec text for notices; rebuild rules in the operation log section). Not tested.

**Severity.** Underspecified; with finding 1 it decides whether hidden edits can be found at all.

**To decide.** Whether the set of such nodes is a query over state (shown by `ge sync status` and the app while the condition holds) rather than a stored notice, or what a snapshot load and a replay do about notices.

### 6. `@import-urls` shape: concurrent first imports, changed content, and which nodes are system nodes (I1 to I3, U3)

**Decision.** "One node per domain"; "One node labelled `https` holds both http and https URLs"; "by default a URL in a new session is downloaded again".

**Problem.** Three things are left to the implementer:

- New nodes get random ids. Two devices that each import the first URL of a domain create two domain nodes under `H -i.pximg.net->`; "one node per domain" then does not hold, a path reads both, and a writer needs a rule for which one receives the next URL (and whether anything folds them). The same question applies to the `https` scheme node unless it is a fixed-id system node, which the entry does not say.
- A URL downloaded again whose content changed: the new content is another node (no same-hash node). Whether `D -rest->` then leads to both nodes or moves to the new one is not stated. Today's code (`importUrl`) adds a second edge and keeps the first, so the URL names both.
- Folding http into `https` drops which scheme worked; "tries https first, then http" can fetch different content from the two for the 461 http-only URLs. Recorded as accepted, but the import of an http URL that differs from its https twin now silently lands on the same label.

**Confidence.** High that these are unstated; the first is the same shape as plain-label twins, which did get a rule.

**Severity.** Underspecified. The shape is written into history by the migration, so the fixed-id question should be settled before it.

**To decide.** Fixed ids or not for scheme nodes; the writer's choice among duplicate domain nodes (smallest id, as for plain labels); what a re-download with new content does to the old edge.

### 7. `split` without a conflict is decided but has no meaning (2.4 and (5))

**Decision.** "`split` gives every other version a new random-id node … `split` also works without a conflict, as the manual undo of a merge."

**Problem.** The only written design (conflicts-opus 4.4) says the opposite: "With fewer than two contents that are not deletions, `split` fails (`nothing-to-split`)". With one version there is no "other version" to give a node to. As an undo of `mg a b` it would have to say what the new node gets (a copy of all of `b`'s edges and the same data? nothing?), and it cannot restore `a`'s id, which the stub still holds. Also unstated for the conflict case: two devices splitting one conflict concurrently each make a new node per other version, so every other version ends up on two nodes (convergent, duplicated); and "the original keeps the oldest version" needs a time for imported versions, which T6 says is unknown.

**Confidence.** High that the entry and the draft disagree; the archive line (424) records the owner's confirmation in the same words as the log, with no further definition.

**Severity.** Underspecified. No format impact (split needs no format change), so it need not block the freeze.

**To decide.** What `split` does on a node with one content, or strike that sentence until unmerge is designed.

### 8. Node times are "a function of the operations" only while no operation is redacted or left undecoded (T1, T2, with the purge rules)

**Decision.** T2: modification time "raised by every applied action touching the node"; T1: "the original creation of every node must stay in the history"; purge rules: a redacted action is `{0: 0, 1: d}`, "applied as nothing".

**Problem.** A redacted action no longer names its node, so a device that applied the original has the node's modification time raised by it and a device that replays or builds a snapshot from the redacted form does not; the two differ for good, and snapshots built by different devices at the same version vector differ in bytes (compaction-v2 wants them identical). Redacting an add-node drops the creation time T1 says must stay; nothing in the frozen purge rules forbids it, and a purge of a private node is exactly where one would redact its add-node. The same split appears, temporarily, for an action of an unknown kind (6.5): before the upgrade the reader cannot tell which nodes it touches.

**Confidence.** Medium to high: it follows from the stated shapes; compaction-v2 question 2 covers nodes that no longer exist but not this.

**Severity.** Underspecified, in rules that version 1 freezes. Harmless until purging is built.

**To decide.** Whether times are allowed to differ after a redaction (say so, and exclude node times from the "same snapshot" claim), or the redacted form keeps the node id and time, or a writer rule forbids redacting an add-node.

### 9. The `mg` time entry is decided on top of a lean (Times in `mg`, T10)

**Decision.** "`mg` … writes one add-node with the merged node's creation time (owner, 2026-11-03)", next to "T10 … is only a lean: the survivor of `mg` taking the earlier creation time".

**Problem.** The add-node exists only to give the survivor the earlier creation time, so the decided half presupposes the assumed half. If T10 is answered "no", the add-node should not be written. If "yes", note what it implies under compaction-v2's definition (creation is the earliest add-node time): the time is permanent on the survivor, `split` or unmerge cannot take it back, and an explicit add-node tag on the survivor is one more tag every later `rmnf` must list. Not said either: what is written when the merged node's creation time is unknown (imported without a date-tree instant), presumably nothing.

**Confidence.** High (archive: T10 2026-11-02, the add-node 2026-11-03).

**Severity.** Underspecified; one yes or no settles it.

**To decide.** Confirm T10; then the add-node entry stands as written.

### 10. Smaller points

- **Version times after an import (2.5, (3), T6).** A conflict listing shows "device, time, size" and `split` keeps "the oldest version", but "imported edges and data get an unknown time" and the import flag says the operation's clock counts for nothing. What an imported version shows, and how it orders, is not stated. It only arises when an imported version survives into a conflict (a union of two imports, or a delete against an edit).
- **"Replaces lists may name versions of other nodes" (register mechanism).** No decided writer does this. Since tombstones are global by tag, such a list can kill any tag, including edge and node tags, on nodes the action does not name; T2 and the item (6) check look only at the named node, so they miss it. Convergence is unaffected. Either say that this is tolerated bad-writer behaviour, or that a set-data whose replaces list names a tag of another node is still applied but not expected.
- **Wording, (1) against (6).** "Two or more different contents" counts the deletion as a content (a content and a deletion is a conflict, as 2.1 needs); (6) says "a deletion and a content". conflicts-opus 1.4 defines content as "its hash, or `deleted`"; the log should use one sense.
- **Wording, (2)/X2 and (4).** "Setting the current value writes nothing" is true only on a node not in conflict (conflicts-fable 1.4 spells this out; the log does not). And (4) "saving from `vi` on one version resolves the conflict" against 2.6 "saving unchanged data writes nothing": opening `^3fa2c1` and saving it unchanged must write, or the user who picked a version by looking at it resolves nothing.
- **Wording, "Commands change only what changes".** The spec's version ("writes removals and adds only for the facts that end up different") contradicts "Copied edges are explicit adds … even when the survivor already has the edge" and the same rule for `rn`/`mv` destinations. The log's shorter wording ("never remove and re-add a fact that stays") is compatible; the spec rewrite should take the log's.
- **Outside my sections, noticed in passing.** 5.3 lets a tombstone be pruned "once the local version vector covers a tag", while 6.5 re-applies kept partly decoded operations after an upgrade, "inserting tags unless tombstoned". A kept operation's known add whose tombstone was pruned would come back on re-application. Compaction question 8 is where this belongs.

## Examined and found sound

- **Hashing, identity** (`(device, seq)`, `(device, seq, index)`): redaction keeps action positions, groups are separate operations; no clash found.
- **Automerge not adopted; graph id never in an operation; history and data kept:** consistent with every entry in these sections.
- **One command is one change (3.4, assumed):** consistent with U1, U2 and atomic groups.
- **1.1 edges as plain set members:** sound; three node ids under labels as nodes.
- **1.3 node existence** (with "is a label" and "has a current version with a hash"): a function of state; the odd case of a node that exists only through a surviving edge and disappears with it is intended.
- **1.4 add wins for edges:** converges; see findings 1 and 4 for two consequences.
- **1.5 no force removal; no bulk-kill kind:** both addable later as new kinds, as stated.
- **Explicit re-adds always add; ensure writes stay quiet:** consistent; tags per fact grow only with user actions.
- **`rn`, `cl`, `mv`, `cp`, `dd` as removals of observed tags plus adds; destinations as explicit adds:** consistent with add-wins; double edges after concurrent renames follow as recorded.
- **Register mechanism:** kill sets are grow-only unions and a late version is tombstoned on arrival, so current versions are a function of the applied set in any order; concurrent resolutions to different contents conflict again and to the same content do not, as they should.
- **What is a conflict; 2.2; 2.3 and (3); X1; X3; X5; 2.6:** sound, apart from the wording notes. `^deleted` cannot collide with a hex prefix.
- **`sd`, `swd` as built; resolving without download:** sound.
- **2.5 device names outside operations:** sound; nothing in state depends on them.
- **3.3 `mg` as copy plus stub, `merged-into` as a system label, copied edges as explicit adds:** worked through concurrent adds, removals, opposite merges, forks and chains; all converge, nothing is lost, each irregular outcome is covered by the reappeared-stub and resolution entries.
- **Uses of a merged label move; stub resolution refusing at cycles and forks; Q11 (b); Q12; reappeared stubs and finishing; `rmnf` of a stub; large merges ask first; accepted weak spots; plain labels merge only into same-text twins (smaller id survives, which is also the id concurrent writers pick):** consistent with each other.
- **U1, U2, caching, U3:** sound; downloads stay outside the transaction.
- **4.1 HLC with deferral:** the cut and bound properties hold for applied operations; snapshots are covered by compaction-v2 (a builder stops before a change the drift rule would defer, a reader refuses a snapshot more than `maxDrift` ahead). The cost (a fast device's edits are concurrent with everything for the length of its skew) is the recorded one.
- **4.2, 4.3:** sound.
- **No date tree; T2 as a maximum over the timestamps of actions naming the node; creation as a minimum (compaction-v2's definition):** order-independent; the open point (nodes that no longer exist) is already compaction question 2.
- **T3, T4, T5, T7, T9, Q15, the add-node time field, the import flag, 4.5 dropped:** no conflict found. T6 and T8 are already listed as unreconciled in the log.
