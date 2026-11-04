# Media types and file extensions as edges

Draft, 2026-11-04. It answers the item "Types and extensions as edges" in the later batches of [the decision log](../storage-sync-decisions.md), which follows from decision 2.2: a data version carries only its hash and size, and "media type and extension will be modelled as edges in the graph later, so that one file can deliberately be reached under several types or extensions".

The decisions this draft treats as requirements: labels are nodes (plain labels, semantic labels, the index `labels -K-> L`, system labels with fixed ids, the member label written `.`); node times are cached from operations, and adding an edge into a node counts as modifying it (T2); the node-file import writes its operations with the flag that says their clock counts for no node's times (2026-11-03); `@file-hashes` goes and an import reuses a node whose current data has the same hash (2026-11-04); `@import-urls` becomes `@import-urls/https/<domain>/<rest>`; `mg` is copy plus stub (3.3); conflicting data is a multi-value register (batch 2), resolved by `sd ^v`; explicit adds always add, writes that only make sure a fact exists stay quiet.

Reconciled 2026-11-04: the command that resolves a conflict was renamed `set-data` / `sd` on 2026-11-04 (conflicts answer X2), with `swap-data` / `swd` beside it. This draft said `set`; it now says `sd`, and counts `swd` among the commands that write no type. [groups-v2.md](groups-v2.md) (Importing) proposes that the import 2.6 describes be one change, written as an atomic group; typing it as question 4 (a) proposes adds about 2.3 MB to that group.

## 1. How it works today

### 1.1 The structure the code expects

Two system nodes exist in every graph, created by both programs: `file-extensions` (`zsBuPkn5mh8F`) and `mime-types` (`927u9Xyky2pC`), both linked from `system-nodes` (`cli/src/Graph/SystemNodes.hs`, `Graph/SystemNodes/Init.hs`, and by hand in `Nodal/Repository/SQLiteGraphRepository.swift`'s `systemEdges`).

`cli/src/Models/Augmentation/FileType.hs` reads them by resolving paths backwards from a node. The shape it reads, pinned by `Models/Augmentation/FetchSpec.hs`, is the shape of tags:

```
mime-types -image-> K -png-> S -""-> file
file-extensions -png-> E -""-> file
```

`K` stands for the top-level type `image`, `S` for the type `image/png`, `E` for the extension `png`. A file is a member of `S` and of `E`, as a tagged node is a member of its tag node. Any label on the last edge counts (the paths use `~*`).

### 1.2 Readers and writers

Nothing writes this structure, and almost nothing reads it.

- `fetchFileExtension` and `fetchFileType` (the readers above) are called only by `FetchSpec`. They throw ("found multiple file extensions", "found multiple file types") when a node has several, which is the case decision 2.2 wants to allow. The type augmentation is commented out of `Models/Augmentation/Preview.hs`, and `writeTags` in `FileType.hs` is `error "unimplemented"`.
- `Effect/IOWrapper/FileTypeOracle.hs` sniffs content with `file(1)` (`--mime-type` and `--extension`) plus a fallback that recognizes JSON, HTML, XML, a URL and plain text. Its only caller is `Graph/Export/FileSystem.hs` (`exportToDirectory`), which only works on node files and which nothing calls. It takes the first extension `file` offers; for JPEG that is `jpeg` (`file` prints `jpeg/jpg/jpe/jfif`), and for MP4, plain text and JSON `file` prints `???`.
- `scripts/data-to-actual-extension.py` writes a different shape: membership edges from the file to the type node (`file -""-> S`), extensions with a leading dot (`.png`), links `S -extension-> E` and `E -mimetype-> S`, into a `.metadata/<id>.meta.json` layout the CLI no longer uses, and it renames `.data` files. It was never run on the owner's graph (1.3).
- `si` (`Graph/Command.hs`, `ShowImage`) prints whatever data the node has as an image, without checking.
- `vi` edits `<nid>.data` in place on node files, and a copy named `<nid>.data` in a temporary directory on SQLite graphs, so an editor cannot tell the kind of file from its name.
- Imports: `:i dir` (`Graph/Import/FileSystem.hs`) keeps each file's name, extension included, as the label of the edge from its directory node (`-- TODO: possibly add handling of filename extensions`). URL imports (`Graph/Import/ByteString.hs` `importUrl`, `Graph/Command.hs`) keep the URL as the label from `import-urls`. The `Web` effect (`Effect/IOWrapper/Web.hs`) returns only the body, so the `Content-Type` header is lost.
- The app sniffs. `NodeScreen.loadedContent` tries `UIImage(data:)`, then text that is an `http(s)` URL (shown in a `SafariView`), else shows "Node has data with unknown kind". `GraphRepositoryTransitionVM` makes thumbnails the same way, and shows a cloud placeholder when the data is not on the device. "Copy data URL" hands out the blob's path (`blobs/<aa>/<hash>`, no extension) or `<nid>.data`. `Nodal/Model/SystemNodes.swift` lacks both system nodes. The app writes no data.

### 1.3 Measured on the owner's graph

Measured 2026-11-04 on `~/iCloud Drive/pictures` (node files), read only, with [types-extensions-scripts/measure.py](types-extensions-scripts/measure.py) and [types-extensions-scripts/text-nodes.py](types-extensions-scripts/text-nodes.py) (`python3 -I`). The scripts parse every `<id>.json` and run `file --brief --mime-type` (file 5.41, macOS) over every `<id>.data` in batches of 500. Every file was local (no dataless files); sniffing all of them took about 11 seconds.

**No node has a type or an extension.** Both system nodes have no outgoing edges.

25,542 nodes have data (none empty). What `file` says their content is:

| Type | Nodes |
|---|---|
| image/png | 11,565 |
| image/jpeg | 11,288 |
| text/plain | 1,922 |
| image/webp | 682 |
| application/json | 60 |
| video/mp4 | 11 |
| text/html | 5 |
| image/gif | 3 |
| text/csv, image/tiff | 2 each |
| image/avif, text/xml | 1 each |

So 12 distinct types under 4 top-level types; 23,541 nodes (92%) are images.

Where an extension could come from:

- 21,517 data nodes are reached from `import-urls` (407 by several URLs); for 18,755 of them some URL path ends in something like an extension. Compared with the content: `png` → PNG 10,399, `jpg` → JPEG 7,555, `webp` → WebP 614, `jpeg` → JPEG 143. **48 disagree** with the content (`png` that is JPEG 22, `jpg` that is PNG 19, `jpg` or `png` that is WebP 3, `gif` that is MP4 2, and 2 `png` URLs whose saved content is a text or HTML page, presumably an error page), and 12 more end in `php`, `pnj` or `xhtml`. So a URL's extension is wrong for about 0.3% of nodes, and `jpg` outnumbers `jpeg` about 50 to 1.
- About 2,000 data nodes have an incoming label that is a file name from a directory import (`jpg` 987, `png` 820, `json` 60, `jpeg` 53, `webp` 49, `mp4` 7, `tiff` 2; the regex also caught about 150 site names such as `project-imas.wiki`, which are not file names).
- About 4,600 data nodes have no extension hint at all. 31 have several hints, mostly a `jpg` and a `png` URL for one file, one of them wrong.

Text: 1,930 nodes are text (`text/*`), 1,917 of them at most 1 KiB. 964 hold nothing but an `http(s)` URL (the bookmarks the app opens in Safari) and 941 are reached by a `description` edge. Under labels as nodes, these short texts sit beside 111,480 plain-label texts, which are also node data and must never be typed.

How data nodes are reached: 23,645 from `file-hashes`, 16,048 from `sequence-ids`, 25,526 by some other edge; 8 by nothing.

## 2. The design

### 2.1 What is stored

Keep the shape the code already reads (1.1), with the member label of labels as nodes:

```
@mime-types -image-> K -png-> S -.-> file
@file-extensions -png-> E -.-> file
```

- A type is `type/subtype`, the MIME essence: lowercase, without parameters (`text/plain; charset=utf-8` is stored as `text/plain`; text is assumed to be UTF-8). The two parts are two plain labels, so the type is typed and listed with the ordinary path syntax: `ls @mime-types/image/png` lists every PNG, `@mime-types/video/*` every video. A single label `image/png` would need quoting in every path.
- An extension is lowercase, without the dot.
- `K`, `S` and `E` are ordinary nodes with random ids, created when first needed, like tag nodes. Because they are nodes, a type can later carry its own edges (a description, a link from a type to its usual extension) without any new mechanism.
- A file is a member of each of its types and extensions. Membership is an edge from the type node to the file, written with the member label `.`. Readers count an edge with **any** label from a type node as membership, as `FileType.hs` does today and as the app reads list nodes ("any label", app answer 2). This makes node-file graphs, where the member label is written `""` (label-types answer Q5), read the same as SQLite graphs, without a second rule.
- Several types or extensions on one node are a normal state, not an error. "Reached under several" is exactly a node being a member of several type nodes.
- No type and no extension is also normal. It means "not stated", and a reader that needs to know looks at the content (2.4).

This writes nothing into the operation format: every fact is an ordinary edge.

Cost per typed file: one edge for the type and one for the extension. An add-edge action is about 45 bytes of CBOR with three 12-character ids (labels are nodes), so typing all 25,542 data nodes of the owner's graph adds about 51,000 edges and about 2.3 MB of operations, against about 8 MB for the graph's 180,445 existing edges. The type and extension nodes themselves are a few dozen.

**Twins.** Two devices that first use `image/png` at the same time each create an `S`. Both stay, as same-name tags do. Reading by path (`@mime-types/image/png`) already unions them; a writer uses the first by code point order, as `tag` does; `mg` folds them by hand. The import (2.6) creates every type the owner's graph has before any second device exists, so twins need a new type on two devices at once.

### 2.2 Where detection happens

Only programs that bring data in from outside detect a type, and they write it in the same operation as the data, so the type arrives with the data on every device and costs no extra modification time.

- **URL import** (`ge`, any command whose path holds a URL): the type from the content, sniffed (`file(1)`), refined by the response's `Content-Type` when sniffing says only `text/plain` or `application/octet-stream` (a CSS or Markdown file, say). The extension from the URL's path when it agrees with that type, else the program's usual extension for the type (2.3). This needs the `Web` effect to return the `Content-Type` header with the body.
- **Directory import** (`:i dir`): the type from the content as above; the extension from the file's name when it agrees with the type, else the usual one.
- **Node-file import** (the migration): see 2.6.
- **The app**, once it imports anything (share sheet, photo picker): the type from the item's `UTType` (its `preferredMIMEType`), the extension from the file name or `preferredFilenameExtension`.
- **Not**: `vi`, `sd`, `swd`, `mg`, `split`, writing a label, a name or a description, and sync. These write no type. Readers never write (opening a graph never writes), so sniffing at read time never stores its answer.

Detection writes are quiet "make sure" writes: if the node already has that type, nothing is written. An import that finds an existing node with the same data (the hash index) adds only the types and extensions the node lacks, so importing a file already in the graph under a new URL ending in `.jpeg` makes it reachable under `jpg` and `jpeg`. Typing by hand is an explicit add: `tag @mime-types/text/markdown @N` (the existing `tag` command creates the path if needed and adds the member edge); removing a type is `rm` of that edge.

When sources disagree, the content decides the type (48 URLs in the owner's graph name the wrong kind of image), and an extension that contradicts the type is not written. A junk download (an HTML error page saved from a `.png` URL) is then typed `text/html`, which makes it findable.

### 2.3 Usual extensions

A program that needs an extension for a node with none uses its own table from type to extension. For the types in the owner's graph the table is `image/jpeg → jpg` (not `file`'s first answer `jpeg`, nor `UTType.jpeg`'s `jpeg`: the owner's URLs say `jpg` 7,555 times and `jpeg` 143 times), `image/png → png`, `image/webp → webp`, `image/gif → gif`, `image/tiff → tiff`, `image/avif → avif`, `video/mp4 → mp4`, `text/plain → txt`, `text/html → html`, `text/csv → csv`, `text/xml` and `application/xml → xml`, `application/json → json`, else no extension. This table is program policy: two programs that disagree only name an exported copy differently. Storing the extension at import (question 3) keeps the name the same everywhere for imported files.

### 2.4 Reading: several, none, and wrong

- **A node's types** are the type nodes it is a member of, unioned over twins. The same for extensions.
- **Choosing one**, where a reader needs one (the app's viewer, `si`, an exported file's name): the first of the node's types that the program can show, in the program's own order of preference; ties by code point order. The extension is one of the node's extensions that fits the chosen type, else the first by code point order, else the usual one (2.3).
- **None stated**: the program sniffs the content if it is on the device (the app as today, `ge` with `file(1)`); if it is not, the program shows the data as of unknown kind and fetches it only when asked, as it does now.
- **A stated type that the content contradicts** (after `vi`, a merge or a conflict resolution, 2.5): when the content is on the device, display follows the content (the app already falls back when `UIImage(data:)` fails); the stored type is used for what the content can't tell yet, such as data not downloaded. Nothing is rewritten automatically.

What stored types buy, concretely: the app on an iPhone that holds no blobs can tell an image from a video or a note before downloading, choose which cells get a thumbnail fetch, and show a matching placeholder; `ge` and the app can hand a file to another program with an extension; and `ls @mime-types/video/*` finds every video.

### 2.5 Concurrency, conflicts and rearranging commands

- **Concurrent typing** is ordinary add-wins edges. Two devices adding different types give a node with both, which 2.4 handles; there is no type conflict. A removal of a type concurrent with an add of it keeps it.
- **Data conflicts.** Types belong to the node, not to a data version (2.2 of the log). If one device sets a PNG and another a JPEG concurrently, each in an import that types it, the node ends with both versions and both types. `sd ^v` resolves the data and leaves both types; the reader rule in 2.4 keeps display right when the content is local. `split` copies every edge, types included, so each new node may carry the other version's type too.
- **`mg`.** The merged node's type edges move to the survivor like any other edge. With `--keep` and data on both sides, the discarded data's types stay on the survivor. Question 7 asks whether `mg` should instead leave them behind.
- **`rmnf`** removes the membership edges with every other edge. Deleting a type node (`rmnf @mime-types/image/png`) only un-types files; the files stay.
- **Stubs.** A stub left by `mg` loses its type edges with its other edges, so stubs never show up in type listings.

### 2.6 Importing node-file graphs

Node files have no types today, and the migration is the one moment when all data is on one device and one writer writes everything. Recommended: the import sniffs every data node and writes its type and extension inside the import's own operations (2.2's rules, with the extension from a URL or file name when one agrees). Those operations carry the flag that keeps their clock out of node times, so typing doesn't make 25,542 nodes look modified on the import date. Typing later with a separate command would: by T2 every added membership edge raises the file's modification time.

Measured cost on the owner's graph: about 11 seconds of `file(1)`, about 51,000 edges, about 2.3 MB of operations (2.1). Data that is the text of a label or a name is never typed (it is not file content); under labels as nodes the import creates those nodes itself and knows which they are.

A node-file graph that does have type edges in the shape of 1.1 imports them as ordinary edges. Their `""` member labels stay `""`, as every `""` edge does, and readers accept any label (2.1), so nothing special is needed.

### 2.7 What `ge` and the app need

`ge`:
- `Models/Augmentation/FileType.hs`: return sets of types and extensions, not throw on several; delete `writeTags`.
- URL and directory imports: detect and write (2.2); the `Web` effect returns the content type.
- `si`: refuse readably when the chosen type is not an image (or, with none stated, when the content doesn't sniff as one), naming the type.
- `vi` on SQLite graphs: name the temporary copy `<nid>.<ext>`, so the editor picks its mode.
- `FileTypeOracle`: the usual-extension table of 2.3 replaces "the first of `file --extension`".
- `exportToDirectory`: delete it, or make it read types from the graph; it has no caller.
- Nothing in `ls` by default. A type can be listed as a node's membership like a tag if the owner wants it shown.

The app (GraphKit and Nodal):
- A batched read of the types of a set of nodes (one indexed query for a listing).
- The viewer and thumbnail choice of 2.4, with typed placeholders for data not on the device.
- Sharing and "open in" hand out a copy named with the extension (or an item provider with the `UTType`), not the blob path.
- Add `mime-types` and `file-extensions` to `Nodal/Model/SystemNodes.swift`.
- When the app gains imports, detection from `UTType` (2.2).

Runtime cost of reading types for a listing of 3,000 children: one lookup of edges into each child, then two lookups up from each candidate source towards `mime-types`; a few milliseconds expected, not measured.

### 2.8 What it implies for the label design and the operation format

- Nothing in the operation format. An optional media-type field on set-data could still be added later without breaking older readers, because a new field may add information a reader can ignore (spec, "Evolving the format"). So 2.2 of the log is not locked in by the freeze either.
- The type tree uses only plain labels (`image`, `png`) and the member label; no semantic or system label is needed, and nothing goes in the label index.
- The hierarchy names `mime-types` and `file-extensions` are among the hierarchy texts whose plain labels get hard-coded ids (labels answer 8); that list must include them.
- Label texts and name nodes are data that is never typed; readers must not sniff a plain label's data as a file.

## 3. Permanent and policy

Nothing here changes the frozen operation format.

Lasting, though not format:
- The two system node ids, which already exist in every graph.
- The shape of the type tree (2.1), once the owner's graph is migrated with it. Changing it later is a migration that writes operations (about 51,000 removals and 51,000 adds for the owner's graph, kept in the history forever) and moves modification times unless written with the import flag. So the shape should be decided before the real migration, which comes after the freeze (label-types answer Q10).
- Writing types in the import's operations (2.6), for the same reason.

Policy, changeable at any time: which commands detect; which source wins; the usual-extension table; which type a reader chooses among several; what `si`, `vi` and the app do; whether `mg` moves type edges.

## 4. Open questions for the owner

**Q1. Shape.** Background: decision 2.2 says types are edges; 1.1 is the shape the code already reads. Example: a PNG reachable at `@mime-types/image/png`. Options: (a) tag-like, as in 2.1: `@mime-types -image-> K -png-> S -.-> file`, one node per type with files as members; (b) keyed like the new `@import-urls`: `@mime-types -image-> K -png-> file`, the last label pointing straight at the file, no node per type; (c) one label per type, `@mime-types -"image/png"-> file`. All cost one edge per file. (a) gives every type a node that can carry its own edges and lets `tag` set a type by hand; (b) saves one lookup per read and has no per-type twins, but the `png` on the last edge is the plain label `png` shared with every other `png` edge, so nothing can be said about the type itself; (c) needs quoting in every path. Recommendation: (a).

**Q2. Values.** Background: types and extensions are text keys. Example: `file` reports `text/plain; charset=us-ascii` with parameters, URLs end in `.JPG`. Options: store as found, or normalize. Recommendation: the MIME essence in lowercase without parameters, and extensions in lowercase without the dot (the old script wrote `.png`).

**Q3. What an import writes.** Background: an extension can usually be derived from a type and the reverse. Example: a JPEG from `…/123_p0.jpg`. Options: (a) both a type and an extension, always (the extension from the source when it agrees, else the usual one); (b) a type always, an extension only when the source names one; (c) an extension only, the type derived from it. On the owner's graph (a) writes about 51,000 edges, (b) about 46,000 (about 20,900 nodes have some extension hint), (c) about 25,500 but loses `@mime-types/video/*` and makes the type depend on the program's extension table. Recommendation: (a): one simple rule, and every imported file has the same name on every device.

**Q4. Typing the owner's graph at migration.** Background: 2.6. Example: 25,542 data nodes, none typed. Options: (a) the import types every data node in its own operations; (b) leave them untyped, readers sniff; (c) a later command types them (every file then shows a modification on that date, by T2). Cost of (a): about 11 s and about 2.3 MB. Recommendation: (a).

**Q5. Text data.** Background: 1,930 data nodes are short text: 964 bookmarks (a URL alone), 941 descriptions. Options: (a) type them like any data (`text/plain`); (b) type them, bookmarks as `text/uri-list` (what the old oracle chose); (c) leave text untyped. Recommendation: (a): one rule for every imported node; the app keeps recognizing a bookmark by its content, as now.

**Q6. Which source decides.** Background: content, `Content-Type` and the URL's extension can disagree; 48 of the owner's URLs name the wrong image format. Options: (a) content decides the type, `Content-Type` refines a generic sniff, an extension that contradicts the type is not written; (b) the URL's extension decides (what a browser's file name would say); (c) write every claim, so a misnamed file is reached under both. Recommendation: (a).

**Q7. `mg --keep` with data on both sides.** Background: today the discarded data goes with a warning, and its types would move to the survivor with the other edges. Example: `mg --keep a b`, `a` a PNG, `b` a JPEG: `a` ends typed both. Options: (a) move type edges like every other edge, and say in the warning that its types stay; (b) leave the discarded data's type and extension edges behind (a rule in `mg` that knows the type tree). Recommendation: (a): no special case, and readers already fall back to content (2.4); (b) is a small change later if wrong types show up in practice.

**Q8. Several types.** Background: 2.4. Example: a file typed `text/plain` and `text/markdown`. Options: (a) each program picks the first type it can show in its own preference order, ties by code point order; (b) a stored "preferred" mark (a further edge). Recommendation: (a); (b) can be added later as ordinary edges if wanted.

**Q9. Editing data.** Background: `vi`, `sd` and `swd` replace data without knowing its type. Example: `vi` on a node typed `text/plain` saving Markdown. Options: (a) write no type; (b) re-sniff after the edit and add the new type, or replace the old one. (b) would undo a type set by hand, and replacing needs a rule for which types were detected. Recommendation: (a).

**Q10. Detection on two platforms.** Background: `ge` sniffs with `file(1)`; the app would use `UTType` and ImageIO. They name a few types differently (`file` says `text/xml` where the old heuristic said `application/xml`). Options: (a) accept that one file imported on both may get two names for one type; (b) a shared alias table in `docs/storage-sync-vectors/` that both normalize through. Recommendation: (a) now, adding aliases if duplicates appear; the app imports nothing yet.

## 5. Problems found

1. `fetchFileExtension` and `fetchFileType` treat several values as an error, which is the case decision 2.2 is meant to allow; they are tested but unused, and `writeTags` is `error "unimplemented"`.
2. `scripts/data-to-actual-extension.py` writes a shape the CLI doesn't read (membership from the file towards the type, extensions with a dot, extra `extension`/`mimetype` links), into a `.metadata/` layout the CLI no longer uses, and renames `.data` files, which would break a node-file graph. It should be deleted or rewritten to 2.1.
3. `FileTypeOracle` takes `file --extension`'s first answer, so JPEGs would get `jpeg` while the owner's URLs use `jpg` about 50 times as often; `UTType.jpeg` also prefers `jpeg`.
4. `exportToDirectory` has no caller, and sniffs with `file(1)` instead of reading the graph.
5. The `Web` effect drops response headers, so a URL import can't use `Content-Type`.
6. `si` displays any data as an image without checking.
7. `Nodal/Model/SystemNodes.swift` still lacks `mime-types` and `file-extensions` and spells `system-node` (found before by the labels drafts; still true), and `SQLiteGraphRepository.systemEdges` copies the CLI's list by hand.
8. Decision 2.2 says data "is always accessed with the generic `.data` extension" today. That holds for node files; on SQLite graphs a blob has no extension at all (`blobs/<aa>/<hash>`), and the app's "Copy data URL" hands out that path.
9. Types live on the node and data versions don't carry them, so after a conflict between versions of different kinds, `sd ^v` and `split` leave the other version's type in place. The conflict decisions don't mention it; 2.4's reader rule covers display, and listings by type may include the stale type.
10. The spec's merge semantics still describe node data as last-writer-wins and a delete against a concurrent set-data as decided by last-writer-wins (`docs/storage-sync.md`, Merge semantics), against batch 2; known, noted for completeness, since type edges written with a set-data rely on the multi-value register for their data to survive.
