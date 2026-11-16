# Review of the decided entries: Labels as nodes, Label types in the code, Types and extensions

Review of 2026-11-14 to 2026-11-16 of Part 1 of [the decision log](../storage-sync-decisions.md), sections "Labels as nodes", "Label types in the code" and "Types and extensions". Read for it: the whole decision log, [label-types-v2.md](label-types-v2.md), [types-extensions.md](types-extensions.md), the archived log's entry for the label-types answers, parts of the labels v3 drafts and compaction-v2 (inline content only), and the code under `cli/src` that the type decisions build on (`Models/Augmentation/Bundled.hs`, `Graph/Augmentation.hs`, `Models/Node.hs`, `Models/Connect.hs`, `Models/Common.hs`, `Graph/GraphMetadataEditing.hs`, `Models/Augmentation/Tags.hs`, `DAL/SQLite/Operation.hs`).

How it was checked: by reading, and by working scenarios through the decided rules by hand. No experiment was run (no `ge` run, no build, no model). Nothing of labels as nodes, inline data or the label types exists in the code yet (a search of `cli/src` and `Nodal` for `LabelRef`, `LabelInfo`, `plain-labels`, `merged-into`, `labelsWith`, `getNodesWith` and inline content finds nothing; set-data in `DAL/SQLite/Operation.hs` has keys 1 to 3 only), so every finding is about the decisions as written, not about built behaviour.

Second pass, 2026-11-17: the app's tagging and list code (`Nodal/Nodal/Repository/SQLiteGraphRepository.swift`, `GraphRepositoryNodeVM.swift`, `NID+ComputeNodeWithTags.swift`), the CLI's `tag` and `fetchTags`, the spec audit's label items, the spec's label text, and the concurrency, app, tags and "problems found" sections of the first labels drafts and of label-index-fable. That pass changed finding 7, added finding 10 and two wording items; [review-findings-questions.md](review-findings-questions.md) was read first and nothing it already asks is repeated. Read by searching for the passages the findings depend on, not end to end: the labels v2 and v3 drafts, [label-index-opus.md](label-index-opus.md), compaction-v2, and the remaining sections of the first drafts.

No finding breaks convergence: everything in these sections is ordinary edges and data, so the convergence of the underlying format carries over. The findings are about what the converged state means.

## Findings, by severity

### 1. An import can reuse a plain label node (or a name node) as the imported file

**Decisions:** "`@file-hashes` goes" (URL imports: "an import reuses an existing node whose current data has the same hash, found through the data table's hash index") together with "Plain labels" ("a plain label node's data is its text") and "A typed text is matched by its hash through the existing `data_hash` index".

**Problem.** Label texts and file contents are both node data and share one hash index. The import rule excludes nothing, so importing a small file whose content equals a label text finds the plain label node (or a semantic label's name node, or a description node) and reuses it as the file's node. Example: the graph has the plain label `TODO` (node `P`); `:i dir` imports a file `note.txt` containing exactly `TODO`. The import finds `P` by hash and links `dir -note.txt-> P`. Later the user edits the note with `vi`: by "A plain label's text can be edited by hand", that renames every edge labelled `TODO` in the graph. With typing at import (types-extensions 2.2) the same import also makes `P` a member of `text/plain`, although the draft says label texts are never typed. The owner's graph has 1,917 text data nodes of at most 1 KiB and 111,480 label texts, so the two populations overlap in kind (short words, URLs); the reverse direction is safe, since finding a plain label for a typed text also checks the membership edge.

**How sure:** sure of the reading; the rule as written has no exclusion and types-extensions 2.2 repeats it without one. Not run, since neither side is built.

**Severity:** wrong behaviour in an edge case, with silent mass renames as the consequence once it happens.

**To decide:** whether the import's reuse-by-hash skips nodes that are plain labels (and name nodes, and perhaps every node of at most 1 KiB of data), or stops applying to inline-sized data altogether.

### 2. The log does not carry the rule that small data must travel inline, and copies by hash can lose it

Correction after a fuller read: labels-fable-v3 2.3 does state the writer rule ("a writer includes key 4 exactly when the size is at most T; key 4 with a size above T, or whose hash or length disagrees with keys 2 and 3, is invalid"). The log's entry dropped it and says only "optional", and the copy-by-hash entries decided and built afterwards do not account for it. What follows stands with that reading: the rule exists in a draft, not in the log, and the copying commands contradict it as described.

**Decisions:** "Every set-data carries the version's BLAKE3 hash and size; content of at most 1 KiB rides along inline as an optional field (key 4)"; `mg` "copies data by hash, without reading the blob"; "Built: `sd p` … `swd p`; on SQLite both refer to blobs by hash without reading them"; `split`; resolving "needing no download".

**Problem.** The drafts behind the decision say a value that came with key 4 has no blob file and is never uploaded as a blob (labels-opus-v3 A, labels-fable-v3 2.3), and that a reader of a set-data without key 4 "reads the blob when the content is needed". The log says only "optional". So for a value of at most 1 KiB an implementer must guess: must every set-data of it carry key 4, including the copies written by `mg`, `sd p`, `swd`, `split` and `sd ^v`, which today name a hash and nothing else? If a copy omits it: `mg a b` with a 40-byte text on `a` writes set-data(`b`, hash) and deletes `a`'s version. A device applying it can still find the content in `a`'s dead row if it looks by hash, but a device that starts from a snapshot (state only: `b`'s live version "with inline content when the version came with it") gets a hash with no content and no blob in the bucket. The content of `b` is then unreadable there for good, although the log still holds it. Labels are the main users of small data, and plain-label twins are folded exactly by `mg`.

**How sure:** sure the log does not state it; fairly sure of the snapshot scenario from compaction-v2's snapshot row description (line 132); not run.

**Severity:** underspecified, with loss of readable content on snapshot-started devices under one of the two readings.

**To decide:** state the writer rule (in version 1, every set-data whose content is at most 1 KiB carries key 4, copies included; or: a set-data without key 4 promises an uploaded blob), and the reader rule for key 4 that is over 1 KiB or does not match the hash.

### 3. Editing a plain label's text by hand: what bytes count as the text

**Decisions:** "A plain label's text can be edited by hand" (`vi`), "1.2 Label text is normalized" (every writer converts label text to NFC before writing; comparison is exact), "A typed text is matched by its hash".

**Problem.** Matching is by the hash of the typed text's NFC bytes, so a label is found only if its data is byte-for-byte that. Data commands know nothing of labels: `vi` saves what the editor wrote, and `sd p` / `swd p` can put any node's data on a plain label node. Cases an implementer must guess: (a) an editor that ends the file with a newline turns `foo` into `foo\n`, which no typed `foo` matches (the label silently stops being found by its text, and a later `mk x/foo` makes a twin with the clean text that is not a twin by hash); (b) text saved in NFD, same effect; (c) `swd` with an image node, so the "text" is a blob that is not UTF-8; (d) data that arrives from another writer un-normalized, which a receiver cannot fix without changing its hash. 1.2 covers writers of "label text" but the write path here is a data write. For (b) to (d) the v2 drafts have a reader rule, written when the text could not change (labels-fable-v2 section 6, labels-opus-v2 3.1: such data shows with replacement characters and never matches typed text); the log does not carry it, and it makes (a) worse rather than better, since the edited label simply stops matching.

**How sure:** sure. `vi` on a SQLite graph (`editingCopyOfData`, `cli/src/Graph/Command.hs`) writes the data to a temporary file as it is and sets the node's data to the file's bytes afterwards, with no normalization; the default editor is vim, which adds a final newline to a file that lacks one when it saves (its `fixendofline` default). Not run.

**Severity:** wrong behaviour as decided: with the default editor, the first hand edit of a plain label's text yields a label that no typed text finds.

**To decide:** whether data writes to a plain label node (and to name nodes) normalize (NFC, strip one trailing newline) or are refused when not valid label text; and how readers show and match label data that is not NFC or not UTF-8.

### 4. `rmnf` of a plain label against a concurrent use loses the text of the surviving edge

**Decisions:** "Deleting a label node" (`rmnf` of a label node also removes the edges it labels), 1.4 add wins, 1.3 with "node existence must also count being a label", "Writes that only make sure a fact exists stay quiet".

**Problem.** Device A runs `rmnf` on plain label `P` (text `foo`): it removes the membership edge, deletes the data and removes the uses it saw. Device B concurrently runs `mk x/foo`, which uses the existing `P` and therefore writes only the edge `x -P-> y`; it writes nothing for the membership edge or the data, since both exist. After sync the edge survives (add wins) and `P` exists as its label, but `P` has no membership edge and no data, so it reads as a nameless semantic label and B's edge shows as `x -*@P-> y`. The text the user typed on B is gone from the state (it is in history). The `mg` case is covered (a use on a stub is recoverable through `merged-into`); the `rmnf` case has no such trail. The same shape holds for a semantic label's name nodes and index entries. types-extensions 2.5 calls the analogous case for type nodes "the accepted weak spot of every `rmnf` against a concurrent add", but the log records that acceptance only for `mg`/`rmnf a` and edges of the removed node, not for edges it labels.

**How sure:** sure, by the rules as written. The drafts knew the case and described its outcome without recording a ruling: labels-fable-v2 2.3 ("delete against concurrent use: the use survives, the label node exists by it, nameless … shown `*@N`") and label-index-opus 3.7 (an entry whose key was deleted concurrently is "silently dead"). Both v2 drafts recommended refusing `rmnf` of a label in use; answer 4 chose the cascade, which is what widens the window.

**Severity:** wrong behaviour in an edge case (rare: needs `rmnf` of a label that another device uses at the same time).

**To decide:** accept it and say so; or make a use of a plain label an explicit add of its membership edge (about one more action per construction, and the data would still be deleted); or have `rmnf` of a label not delete its data and membership when it labels anything.

### 5. Q2 with Q1: a `Bundled` label detail does not satisfy what an edge label must

**Decisions:** Q1 (`Label ()`, `Node (Label ()) ()`), Q2 (label details are fetchers combined with `#|` into a `Bundled`, `LabelInfo` one fetcher among any others; `labelsWith` fills a node's labels).

**Problem.** `labelsWith` must produce `Node (Label (Bundled ts)) a`. A label sits inside `Set (Connect' n t)`, so `t` must satisfy `ValidTransition t = (Eq, Ord, NFData)` plus `Show` in DEBUG builds (`Models/Common.hs`). A node's augmentation needs only `Eq`. `Bundled` has `Eq`, `NFData`, `DefaultAugmentation` and `ShowableAugmentation` instances and no `Ord` or `Show` (`Models/Augmentation/Bundled.hs`), and existing augmentations are not all `Ord`. So "the same machinery" does not compose as written: either `Bundled` gains `Ord` and `Show` instances and every label fetcher's result must be `Ord` (so node fetchers cannot all be reused for labels), or `Label a` gets hand-written `Eq`/`Ord` on `node` alone. The second also avoids a cost of the derived order that label-types-v2 2.1 dismisses ("the order of `info` never matters"): with derived `Ord`, every comparison of two connects with the same label compares the whole detail before the sink, on every set operation over a node whose edges share a label (the tag node's 60,294 member edges). It then makes two labels with different details equal, which is right only within one read.

**How sure:** sure of the missing instances (read the module); the cost is reasoned, not measured.

**Severity:** underspecified (a type decision that needs one more ruling before it can be built).

**To decide:** `Eq`/`Ord` of `Label a` by id only, or derived with `Ord`/`Show` on `Bundled` and on every label detail.

### 6. Q2: the fetcher's contract is incomplete

**Decision:** Q2 ("A fetcher is `Set NID -> Eff r (Map NID a)`, an `Applicative`, combined with `#|` into a `Bundled` as today … a single-item API compatible with `getNodeWith` stays").

**Problem.** Three things an implementer has to guess. (a) A bare function type cannot be an `Applicative`; it needs a newtype, and its `<*>` must combine two maps. With intersection, the laws hold only if every fetcher answers exactly the keys it was asked (as `LabelInfos` promises: "every label asked for is in the result"); a fetcher that leaves out a key silently drops that node's whole bundle. The decision does not say the map is total over the set. (b) "Combined with `#|` as today" cannot be today's operator: today's `(#|) :: (nid -> m a) -> (nid -> m b) -> nid -> m (Bundled '[a, b])` does typecheck on two set-based fetchers, with `nid = Set NID`, and yields a bundle of maps instead of a map of bundles. (c) Today's `getNodeWith` takes `NID -> Eff r a` and runs it even when the node does not exist; a single-item call on a set-based fetcher gets `Maybe a` from the map unless (a) is settled, and lifting today's single-item fetchers (`fetchTags`, which resolves a path per node) into set-based ones by traversal keeps the per-node cost that Q2 is meant to remove.

**How sure:** sure; checked against `Bundled.hs` and `Graph/Augmentation.hs` by hand, not compiled.

**Severity:** underspecified.

**To decide:** total maps as the contract (my reading of the intent), and that `#|`/`##` are redefined for the newtype.

### 7. Old `""` memberships beside the member label

**Decisions:** "Migration of special labels" (no `""` edge is migrated; new tags use the tag system label), "The member relation is spelled `.`", label-types-v2 2.4 as answered ("`.` matches only edges labelled by the member label, not old `""` tag edges"), "Explicit re-adds always add".

**Problem.** After the migration the owner's graph has 60,294 memberships labelled by the plain label `""` and every new one labelled by the member label; the two are different labels for good, since `favorites`, `worse` and `description` are migrated and `""` is not. The decisions say readers of tags count both, but not what writers and queries do: `tag #t x` when `x` is already a member through `""` adds a second edge, so `ls` of the tag lists `x` under two labels; untagging must remove both or leaves `x` tagged; `x/.` and any `.` query miss every old membership, so the same query gives different answers for old and new tags; and `rn`/`mg` of a tag node carry both kinds along. Part 2 lists only the app's list writes as open, not this.

**What the code does today** (second pass). Every reader already counts membership under any label, which is wider than "both": the CLI's `fetchTags` resolves `~*/…/~*/tags` (`cli/src/Models/Augmentation/Tags.hs`), the app's `computeNodeWithTags` takes every incoming edge from a child of `tags`, and its list members are every outgoing edge of a list node (`GraphRepositoryNodeVM.members(of:)`). The app's removal from a list removes every edge from the list nodes to the child whatever its label (`SQLiteGraphRepository.set`), so it already clears both kinds. Both app writers write `""` (`addTag`, `set`), each as an explicit add. So reading and the app's removal survive the mixed state unchanged; what the decisions leave open is narrower than I first wrote: the label the app's two writers use after the change (they must move together with the CLI's `tag`, or the app keeps producing `""` memberships for good), the duplicate edge when a writer adds the member label beside an existing `""`, and `.` in queries. One further consequence of reading any label: under labels as nodes a tag node's own outgoing edges count as memberships, so a `description` or name edge on a tag node makes its target read as tagged, the same defect types-extensions Q11 raises for type nodes; it exists today for `description`.

**How sure:** sure; the reader and writer behaviour is read from the code named above, the counts are the log's.

**Severity:** underspecified, visible on the owner's graph from the first day after migration.

**To decide:** migrate `""` edges out of tag nodes onto the member label at import (the import is the one moment it costs no modification times), or state the read, write and untag rules for the mixed state.

### 8. The texts of the hard-coded hierarchy plain labels can be edited, and system labels are typed through them

**Decisions:** "The hierarchy" (its plain labels get hard-coded ids), "The label index" (system labels get entries that every program ensures on open), "A plain label's text can be edited by hand" ("every index entry keyed by the node follows its new text").

**Problem.** A system label is typed only through an entry keyed by a hard-coded plain label, and that plain label is an ordinary node whose data can be edited or deleted. `vi` on the plain label that spells `description` renames how the system label is typed on every device, and every hierarchy edge using it. Ensure writes "stay quiet" when the fact exists, and the log does not say whether the fact ensured is the node, or the node with the table's text. Two program versions whose tables disagree on a text would each write it, giving a data conflict on a system node that no one asked for. Related: a system label is shown by the program's table text, and label-types-v2 writes a non-plain label bare only when its shown text is one of its keys, else `text@N`, and refuses a typed `text@N` whose text is not among the label's names and keys; so once table text and key differ, `ge` prints a spelling it refuses to read back.

**How sure:** sure the log leaves it open; the scenarios follow from the rules as written.

**Severity:** underspecified (edge cases a user reaches only by editing system nodes, or by a later change to the table).

**To decide:** whether data writes to hard-coded plain labels are refused like writes under `@plain-labels`, and whether the ensure writes restore the text.

### 10. The decided commands name system nodes with a spelling that does not exist

**Decisions:** "The label index" (`mk @labels/author/@S`, `ls @labels`), "Plain labels" ("the ordinary path `@plain-labels/foo`", `ls @plain-labels`), "No special syntax for system labels" (system nodes "are referred to by the names they have in the system node hierarchy, which `ge` uses").

**Problem.** `ge` has no way to name a system node by its hierarchy name. After `@` the parser takes base62 characters and requires exactly twelve (`pFullNID`, `cli/src/Models/Path/Parse.hs`); fewer is an incomplete id, reported as a parse error (`IncompleteFullNID`, `Models/Path.hs`), and the only shorthand is `#t` for `tags`. So `@labels` is read as a six-character id prefix and refused, and `@plain-labels` stops at the hyphen. The spelling cannot simply be added: hierarchy names made of letters and digits (`labels`, `tags`, `origin`) are valid id prefixes, which the parser keeps for completion, so `@labels` would be both a name and the start of an id. The log treats the notation as existing (indexing is "existing path forms and no new command"), the spec audit records it as a mismatch (its code item 3), labels-fable listed `@labels` sugar as an open question that no answer took up, and review-findings-questions.md does not ask it. Until it is decided, indexing a label is typed `mk @<12-character id of labels>/author/@S`, and the examples in the log, in label-types-v2 and in types-extensions cannot be typed.

**How sure:** sure; read from the parser, not run.

**Severity:** underspecified (syntax only; nothing in the format depends on it).

**To decide:** whether system nodes get a name spelling and which one that cannot collide with an id prefix, or whether the log's examples are notation and users type ids or a path from the hierarchy's root.

### 9. Wording

- "System labels" says "tag names become ordinary label nodes with names", which reads as semantic labels with name nodes. Everything built on it treats tag names as plain labels: label-types-v2's consumer table ("the tag names (plain labels on the edges out of `tags`)"), label-index-fable 5.3 ("tag names are plain"), the first Opus draft's recommendation, the migration (one plain label per distinct text), and the app's `addTag`, which finds a tag node by the text of the edge out of `tags`. The entry should say plain.
- "Migration" creates "one plain label node per distinct text" with random ids, and "The hierarchy" gives the plain labels of the hierarchy's texts hard-coded ids. Neither says that an imported edge whose text is a hierarchy text (`tags`, `origin`, `favorites` as a plain text elsewhere) uses the hard-coded node. If it does not, every such text has a twin from the first day, and "the first in code point order" then picks between a system node and a random one.

- "Same-text plain labels count as one": "writers use the first in code point order" does not say of what; the ids, by label-types-v2. A semantic label's "first name" likewise (labels-fable-v3: the first known name by code point order).
- "Label types in the code", Q2 says `#|` "as today"; see finding 6 (b).
- "Types and extensions" says the draft "changes nothing in the operation format"; true, but it relies on the import flag for typing at migration and on `mime-types`/`file-extensions` being among the hard-coded hierarchy labels, neither of which the entry mentions.
- Checked and fine: `text@N` cannot be confused with a bare text containing `@`, since `@` is not an identifier character and such a label is written quoted (`isPlainLabel`, `cli/src/Models/Path/Parse.hs`).

## Examined and found sound

- **Every label is a node; the operation format has no label kinds** (R6): converges as edges do; nothing new in the format.
- **Two tiers; semantic labels are whatever is used as a label and is not plain or system:** the kind is re-read from current state, so late or reordered operations need no repair.
- **Plain labels marked by the self-labelled edge `(plain-labels, P, P)`:** well defined under add-wins; an edge to `R ≠ P` making nothing plain closes the forged-membership case (apart from finding 4).
- **Same-text plain labels count as one, matched by hash, never merged automatically:** concurrent creation and unions give twins that read as one; consistent with O4.
- **Editable plain label text as a data conflict, found by either text meanwhile:** follows from the multi-value register (apart from finding 3).
- **Names for display only; names by name nodes; no `label rename`:** consistent; a concurrent rename is an ordinary data conflict.
- **The label index `labels -K-> L`, plain labels not indexed, constructions refused when a bare text finds several indexed labels:** concurrent indexing of two labels under one text ends in a refusal that lists both, which is a safe outcome.
- **Homonyms, adopting with `rn`, unused plain labels kept, every text on every device, multilingual out of scope:** nothing to object to.
- **System labels with fixed ids and a program table; no special syntax; unknown system labels named by index key:** workable (apart from finding 8); the open point about hierarchy names is already in Part 2.
- **`text@N`, `*@N`, output that types back, Q14:** consistent with each other; one residue: `text@P` written for a class of twins selects only the first twin when typed back in a query.
- **Completion and regex steps skipping missing texts:** policy, no format consequence.
- **Label texts of any length; matched by hash; fetched on use:** consistent (apart from findings 2 and 3).
- **Trimming stated in the format, off in version 1:** not reviewed in depth (compaction's reviewers have it); nothing in the label sections contradicts it.
- **The gap degrades to the id; `mk` goes ahead with a note; apply order deferred:** sound; the worst case is a twin.
- **Migration: one plain label per distinct text, special labels moved:** sound for a single writer (apart from finding 7).
- **Node-file graphs import only after the owner's migration; Q5, Q3:** sound and temporary.
- **Q1 `Label ()` at the interface:** composes with the generic model types (`Edge' n t`, `Connect' n t`, `Node' n ti to a`, `GraphMetadataEditing' t` are all already generic in `t`; `Label ()` derives everything `ValidTransition` needs).
- **Q4 no system kind in `LabelInfo`:** sound (apart from the display residue in finding 8).
- **Q7 `GetNodeEdges` with `Maybe (Set t)`:** a one-constructor change to an effect already generic in `t`; `Just mempty` should be stated to mean "no edges".
- **Q8, Q9:** measure-first decisions; nothing to object to.
- **Types and extensions (media types and extensions will be edges; nothing in the format):** sound as a format decision, since an optional field on set-data stays possible later; the draft's own open questions and its item 9 (types stay on the node across `sd`, `swd` and conflicts) cover the rest (apart from finding 1).
