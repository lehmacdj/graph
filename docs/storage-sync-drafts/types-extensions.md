# Media types and file extensions as edges

Draft, 2026-11-04. It answers the item "Types and extensions as edges" in the later batches of [the decision log](../storage-sync-decisions.md), which follows from decision 2.2: a data version carries only its hash and size, and "media type and extension will be modelled as edges in the graph later, so that one file can deliberately be reached under several types or extensions".

The decisions this draft treats as requirements: labels are nodes (plain labels, semantic labels, the index `labels -K-> L`, system labels with fixed ids, the member label written `.`); node times are cached from operations, and adding an edge into a node counts as modifying it (T2); the node-file import writes its operations with the flag that says their clock counts for no node's times (2026-11-03); `@file-hashes` goes and an import reuses a node whose current data has the same hash (2026-11-04); `@import-urls` becomes `@import-urls/https/<domain>/<rest>`; `mg` is copy plus stub (3.3); conflicting data is a multi-value register (batch 2), resolved by `sd ^v`; explicit adds always add, writes that only make sure a fact exists stay quiet.

Reconciled 2026-11-04: the command that resolves a conflict was renamed `set-data` / `sd` on 2026-11-04 (conflicts answer X2), with `swap-data` / `swd` beside it. This draft said `set`; it now says `sd`, and counts `swd` among the commands that write no type. [groups-v2.md](groups-v2.md) (Importing) proposes that the import 2.6 describes be one change, written as an atomic group; typing it as question 4 (a) proposes adds about 2.3 MB to that group.

Refined 2026-11-14 (a review of the draft against the decision log, the code and `file(1)`'s behaviour). What changed, each marked where it is made:

- Membership in a type is read as tag membership is, not "any label" (2.1, new Q11): with "any label", a description or a name attached to a type node would itself count as a file of that type.
- A second import of a file that is already in the graph no longer adds types to it (2.2): by U3 a URL is downloaded again in every new session, so the old rule would have put back a type the owner removed by hand.
- "An extension that agrees with the type" is now defined, by one table that also gives the usual extension (2.3).
- The path for "every video" was wrong (`@mime-types/video/*` names the subtype nodes); subtypes containing `+` need quotes (2.1, Q1).
- 2.5's conflict example could not happen (an import never replaces the data of an existing node); the commands that really leave a wrong type behind are `sd p` and `swd p`, now covered by Q9.
- Imports on node-file graphs write no types before the migration (2.2, 2.6).
- Q3's recommendation changed from (a) to (b); Q4, Q5, Q6 and Q9 gained options or costs that were missing. Section 4 now says which questions must be answered before the migration and which can wait.

Notation: `@mime-types` and `@file-extensions` are the decision log's way of writing a system node by its hierarchy name. Today's `ge` parses only ids after `@`, so the same node is typed `@927u9Xyky2pC` (`mime-types`) or `@zsBuPkn5mh8F` (`file-extensions`).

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
- `Effect/IOWrapper/FileTypeOracle.hs` sniffs content with `file(1)` (`--mime-type` and `--extension`) plus a fallback that recognizes JSON, HTML, XML, a URL and plain text. Its only caller is `Graph/Export/FileSystem.hs` (`exportToDirectory`), which only works on node files and which nothing calls. It takes the first extension `file` offers; for JPEG that is `jpeg` (`file` prints `jpeg/jpg/jpe/jfif`), and for MP4, plain text, JSON, HTML, XML and CSV `file` prints `???` (checked 2026-11-14 with file 5.41 on small samples of each; PNG, WebP and GIF give `png`, `webp`, `gif`).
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

- A type is `type/subtype`, the MIME essence: lowercase, without parameters (`text/plain; charset=utf-8` is stored as `text/plain`; text is assumed to be UTF-8). The two parts are two plain labels, so the type is typed and listed with the ordinary path syntax: `ls @mime-types/image/png` lists every PNG (the children of `S`), and the path `@mime-types/video/*/*` matches every video (`@mime-types/video/*` matches the subtype nodes, not the files; refined 2026-11-14). A single label `image/png` would need quoting in every path. Most subtypes type bare (letters, digits, `-`, `.`, `_`, `'`: `png`, `x-tar`, `vnd.ms-excel`); a subtype with `+` needs quotes, since `+` is a path operator: `@mime-types/image/"svg+xml"`.
- An extension is lowercase, without the dot. It is what follows the last dot of a file name or of a URL path's last segment, so `a.tar.gz` has the extension `gz`.
- `K`, `S` and `E` are ordinary nodes with random ids, created when first needed, like tag nodes. Because they are nodes, a type can later carry its own edges (a description, a link from a type to its usual extension) without any new mechanism.
- A file is a member of each of its types and extensions. Membership is an edge from the type node to the file, written with the member label `.`, and read exactly as tag membership is read: the member label, or the plain label `""` that old tags and node-file graphs use (the member label is written `""` on node files, label-types answer Q5, and `""` edges are not migrated). Refined 2026-11-14: the draft had readers count an edge with **any** label, as `FileType.hs` does today (`~*`). That contradicts the previous point: with any label, `S -description-> D` makes the description `D` a file of type `image/png`, and a name edge on `E` gives the name node an extension. Q11 asks.
- Only the two-level shape counts. A member of a node directly under `mime-types` (`tag @mime-types/markdown @N`) has no type; readers ignore it.
- `mime-types` and `file-extensions` accept ordinary writes by path, as `tags` does (writes under `plain-labels` are refused; these are not).
- Several types or extensions on one node are a normal state, not an error. "Reached under several" is exactly a node being a member of several type nodes.
- No type and no extension is also normal. It means "not stated", and a reader that needs to know looks at the content (2.4).

This writes nothing into the operation format: every fact is an ordinary edge.

Cost per typed file: one edge for the type and one for each extension written. An add-edge action is about 45 bytes of CBOR with three 12-character ids (labels are nodes), so typing all 25,542 data nodes of the owner's graph with a type and an extension each adds about 51,000 edges and about 2.3 MB of operations (about 46,000 edges and 2.1 MB if an extension is written only where a source names one, Q3 (b)), against about 8 MB for the graph's 180,445 existing edges. The type and extension nodes themselves are a few dozen.

**Twins.** Two devices that first use `image/png` at the same time each create an `S` (and each a `K`, if `image` is new too). Both stay, as same-name tags do. Reading by path (`@mime-types/image/png`) already unions them, at both levels; a writer uses the first by code point order, as `tag` does; `mg` folds them by hand. The import (2.6) creates every type the owner's graph has before any second device exists, so twins need a new type on two devices at once.

### 2.2 Where detection happens

Only programs that bring data in from outside detect a type, and they write it in the same operation as the data, so the type arrives with the data on every device and costs no extra modification time.

- **URL import** (`ge`, any command whose path holds a URL): the type from the content, sniffed (`file(1)`). When sniffing gives only a generic answer (`text/plain` or `application/octet-stream`; a CSS or Markdown file, say) and the response's `Content-Type` names something more specific, the `Content-Type` is used. The extension is the one in the URL's path when it agrees with that type (2.3 defines "agrees"); Q3 asks what is written when the URL names none. This needs the `Web` effect to return the `Content-Type` header with the body (the session cache decided with U1 to U3 needs the response's headers anyway).
- **Directory import** (`:i dir`): the type from the content as above (there is no `Content-Type`, so `notes.md` is `text/plain` with the extension `md`); the extension from the file's name when it agrees with the type.
- **Node-file import** (the migration): see 2.6.
- **The app**, once it imports anything (share sheet, photo picker): the type from the item's `UTType` (its `preferredMIMEType`), the extension from the file name.
- **Not**: `vi`, `sd`, `swd`, `mg`, `split`, `desc` and `text`, writing a label, a name or a description, and sync. These write no type (Q9 asks about `sd p` and `swd p`). Readers never write (opening a graph never writes), so sniffing at read time never stores its answer.
- **Not on node-file graphs** (refined 2026-11-14): until the migration, imports on a node-file graph write no types. The migration types every data node anyway (2.6), so typing there would only add a node-file variant of every rule here (`""` membership, re-dating by the date tree) that is used for a few weeks.

**A file that is already in the graph** (refined 2026-11-14). An import that finds an existing node with the same data (the hash index) writes a type only if that node has no type at all, and an extension only if it has no extension at all. The draft had it add every type and extension the node lacks. By U3 a URL is downloaded again in every new session, so with that rule a type the owner removed by hand (`text/plain`, after adding `text/markdown`) would come back the next time the URL is used. With this rule a correction made by hand stays, and a second import of a typed file writes nothing, so it does not raise the file's modification time either. The cost: importing a JPEG again from a URL ending in `.jpeg` does not add `jpeg` beside `jpg`; reaching one file under several extensions is done by hand, which is what decision 2.2 describes ("deliberately").

Typing by hand is an ordinary explicit add: `tag @mime-types/text/markdown @N` (the existing `tag` command creates the path if needed and adds the member edge); removing a type is `rm` of that edge. Both raise the file's modification time (T2).

When sources disagree, the content decides the type (48 URLs in the owner's graph name the wrong kind of image), and an extension that contradicts the type is not written. A junk download (an HTML error page saved from a `.png` URL) is then typed `text/html` with no extension from the URL, which makes it findable (`ls @mime-types/text/html`). Q6 asks.

### 2.3 Usual extensions

Each program has one table that lists, for each type it knows, the extensions that belong to it, the usual one first. It answers two questions (refined 2026-11-14: the draft used "agrees" without defining it, and `file --extension` cannot supply it, since it prints `???` for most non-image types).

- **The usual extension** of a type, for a program that needs an extension for a node with none: the first one listed. For the types in the owner's graph: `image/jpeg → jpg` (not `file`'s first answer `jpeg`, nor `UTType.jpeg`'s `jpeg`: the owner's URLs say `jpg` 7,555 times and `jpeg` 143 times), `image/png → png`, `image/webp → webp`, `image/gif → gif`, `image/tiff → tiff`, `image/avif → avif`, `video/mp4 → mp4`, `text/plain → txt`, `text/html → html`, `text/csv → csv`, `text/xml` and `application/xml → xml`, `application/json → json`, else no extension.
- **Whether a source's extension agrees with a detected type.** The further entries are the other spellings: `image/jpeg`: `jpg`, `jpeg`, `jpe`, `jfif`; `image/tiff`: `tiff`, `tif`; `text/html`: `html`, `htm`; `video/mp4`: `mp4`, `m4v`. An extension agrees with a type when the table lists it under that type. An extension the table lists nowhere (`md`, `hs`, `log`) agrees with a generic type (`text/plain`, `application/octet-stream`) and with a type the table lacks, since nothing contradicts it. Everything else disagrees and is not written: `png` on a JPEG, `png` on a text error page, `php` on a PNG.

The table is program policy: two programs that disagree only name an exported copy differently, or keep or drop a rare extension at import. Whether an import also stores the usual extension when its source names none is Q3.

### 2.4 Reading: several, none, and wrong

- **A node's types** are the type nodes it is a member of, unioned over twins. The same for extensions.
- **Choosing one**, where a reader needs one (the app's viewer, `si`, an exported file's name): the first of the node's types that the program can show, in the program's own order of preference; ties by code point order. The extension is one of the node's extensions that fits the chosen type, else the first by code point order, else the usual one (2.3).
- **None stated**: the program sniffs the content if it is on the device (the app as today, `ge` with `file(1)`); if it is not, the program shows the data as of unknown kind and fetches it only when asked, as it does now. Data of at most 1 KiB is always on the device, because it travels inline in its operation, so short texts (bookmarks, descriptions) can always be sniffed and gain nothing for display from a stored type.
- **A stated type that the content contradicts** (after `sd p`, `swd p`, `vi`, `mg --keep` or a conflict resolution, 2.5): when the content is on the device, display follows the content (the app already falls back when `UIImage(data:)` fails); the stored type is used for what the content can't tell yet, such as data not downloaded. Nothing is rewritten automatically. Listings by type (`ls @mime-types/image/png`) show what is stored, so they include such a node until its type is corrected by hand.

What stored types buy, concretely: the app on an iPhone that holds no blobs can tell an image from a video or a note before downloading, choose which cells get a thumbnail fetch, and show a matching placeholder; `ge` and the app can hand a file to another program with an extension; and `@mime-types/video/*/*` finds every video.

### 2.5 Concurrency, conflicts and rearranging commands

- **Concurrent typing** is ordinary add-wins edges. Two devices adding different types give a node with both, which 2.4 handles; there is no type conflict. A removal of a type concurrent with an add of it keeps it. Two devices that import the same file at the same time make two nodes (accepted with `@file-hashes` going), each typed.
- **Data replaced without its type** (refined 2026-11-14). Types belong to the node, not to a data version (2.2 of the log), and only imports write them, always on a node they create or on one that already holds the same data. So a stored type goes wrong only when a later command replaces the node's data: `sd p` (the data of another node), `swd p` (exchange with another node), `vi`, and `mg --keep`. The commonest case is likely `swd`: after exchanging a JPEG with a PNG, each node carries the other's type and extension. The reader rule in 2.4 keeps display right where the content is local; listings by type and placeholders for data not downloaded are wrong until corrected by hand. Q9 asks whether `sd p` and `swd p` should carry the types along. (The draft's example, two imports setting different data on one node concurrently, cannot happen.)
- **Data conflicts** add nothing new. A conflicted node has the types it had; `sd ^v` resolves the data and writes no type; `split` copies every edge, types included, so each new node carries the same types, right for at most one of them if the versions were of different kinds.
- **`mg`.** The merged node's type edges move to the survivor like any other edge. With `--keep` and data on both sides, the discarded data's types stay on the survivor. Q7 asks whether `mg` should instead leave them behind.
- **`rmnf`** removes the membership edges with every other edge. Deleting a type node (`rmnf @mime-types/image/png`) only un-types files; the files stay. If another device types a file as PNG at the same time, add-wins keeps that one membership edge and with it the node `S`, but `S` is no longer under `mime-types`, so the file reads as untyped (and is sniffed, 2.4). This is the accepted weak spot of every `rmnf` against a concurrent add; the stray node shows in the file's backlinks.
- **Stubs.** A stub left by `mg` loses its type edges with its other edges, so stubs never show up in type listings.

### 2.6 Importing node-file graphs

Node files have no types today, and the migration is the one moment when all data is on one device and one writer writes everything. Recommended: the import sniffs every data node and writes its type and extension inside the import's own operations, by 2.2's rules. The sources of an extension are the URLs the node is reached by from `import-urls` and the labels of its other incoming edges that look like file names; each distinct extension that agrees with the type is written (31 nodes of the owner's graph have several hints, mostly one right and one wrong, a few `jpg` and `jpeg`). Those operations carry the flag that keeps their clock out of node times, so typing doesn't make 25,542 nodes look modified on the import date. Typing later with a separate command would: by T2 every added membership edge raises the file's modification time, unless that command also wrote with the flag, which the log reserves to the import ("the node-file import is its only writer").

Measured cost on the owner's graph: about 11 seconds of `file(1)`, about 51,000 edges, about 2.3 MB of operations (2.1; about 46,000 and 2.1 MB under Q3 (b)). The import then needs `file(1)` and every `.data` file on the device (iCloud downloads any that are not). Data that is the text of a label or a name is never typed (it is not file content); under labels as nodes the import creates those nodes itself and knows which they are.

A node-file graph that does have type edges in the shape of 1.1 imports them as ordinary edges. Their `""` member labels stay `""`, as every `""` edge does, and readers count `""` as membership, as they do for old tags (2.1), so nothing special is needed. A node typed that way counts as having a type, so the import adds none to it (2.2, "a file that is already in the graph"). The owner's graph has no such edges (1.3).

### 2.7 What `ge` and the app need

`ge`:
- `Models/Augmentation/FileType.hs`: return sets of types and extensions, not throw on several; read membership as `fetchTags` does instead of `~*` (2.1, Q11); delete `writeTags`.
- URL and directory imports on SQLite graphs: detect and write (2.2); the `Web` effect returns the content type.
- `si`: refuse readably when the chosen type is not an image (or, with none stated, when the content doesn't sniff as one), naming the type.
- `vi` on SQLite graphs: name the temporary copy `<nid>.<ext>`, so the editor picks its mode.
- `FileTypeOracle`: the table of 2.3 replaces "the first of `file --extension`" and the one-entry `extensionLookupTable`; its fallback's `text/uri-list` and `application/xml` answers go or stay with Q5 and Q10.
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

Policy, changeable at any time: which commands detect; which source wins; what a second import of an existing file adds; the table of 2.3; which edges from a type node readers count as membership; which type a reader chooses among several; what `si`, `vi` and the app do; whether `mg`, `sd p` and `swd p` move type edges. A change of policy applies to what is written from then on; what the migration wrote under the old policy stays in the graph and in history unless a command rewrites it.

## 4. Open questions for the owner

Refined 2026-11-14. Nothing here touches the frozen operation format, so none of these blocks the freeze. **Q1 to Q6 must be answered before the owner's graph is migrated**, because the migration writes their answers into the graph and its history for 25,542 nodes; changing one afterwards means about as many removals and adds, which stay in history and move modification times. **Q7 to Q11 are policy** that only affects what is written or shown from then on; each can be answered later or changed at any time, and the recommendation is what gets built meanwhile.

Terms: `K`, `S`, `E` are the nodes of 2.1 (top-level type, type, extension). "The table" is the program's list of extensions per type (2.3). "Generic" types are `text/plain` and `application/octet-stream`, what sniffing says when it recognizes nothing more.

**Q1. Shape.** Background: decision 2.2 says types are edges; 1.1 is the shape the code already reads (and nothing has written yet). Example: a PNG reachable at `@mime-types/image/png`. Options:
- (a) Tag-like, as in 2.1: `@mime-types -image-> K -png-> S -.-> file`, and `@file-extensions -png-> E -.-> file`. One node per type, with files as members. A type is set by hand with the existing `tag`; a type node can carry edges of its own later (a description, its usual extension); two devices that first use a type at the same time make twin nodes, read as one like twin tags.
- (b) Keyed like the new `@import-urls`: `@mime-types -image-> K -png-> file` and `@file-extensions -png-> file`, the last label pointing straight at the file, no node per type. One lookup less per read and no twins at the subtype level (twins of `K` remain). But the last edge's label is the plain label `png`, shared with every other edge labelled `png` in the graph, so nothing can be attached to the type itself. Readers need no membership rule (Q11 falls away). A type is set by hand with `mk` or `ln` instead of `tag`.
- (c) One label per type, `@mime-types -"image/png"-> file`: as (b), one node less, and every type needs quotes in every path.

All cost one edge per file per type, and the same effort to build; (a) is the only one whose reader exists (it needs the changes of 2.7). Under (a) and (b) a subtype containing `+` needs quotes (`"svg+xml"`); none of the owner's 12 types does. Recommendation: (a): it is the tag structure again, so it adds no new shape to learn, and it is the only one that leaves room to say something about a type.

**Q2. Values.** Background: types and extensions are stored as label texts and compared exactly. Example: `file` reports `text/plain; charset=us-ascii` with parameters, URLs end in `.JPG`, the old script wrote `.png` with the dot. Options: (a) normalize: the type without parameters and in lowercase, the extension in lowercase without the dot, taken after the last dot (`a.tar.gz` gives `gz`); (b) store as found, so `JPG` and `jpg` are two extension nodes and readers must fold case. Recommendation: (a). What (a) gives up: a text file's character set is not recorded (text is taken to be UTF-8), and compound extensions are not kept whole.

**Q3. What an import writes.** Background: a type is always known (the content is sniffed). An extension is known only when the source names one: a URL path or a file name ending in `.jpg`. About 4,600 of the owner's 25,542 data nodes have no such hint. For those the program can derive the usual extension from the type with its table, at import or whenever it is needed. Example: a JPEG downloaded from `…/img?id=123`. Options:
- (a) A type and an extension, always: the source's extension when it agrees with the type, else the usual one from the table. About 51,000 edges on the owner's graph. Every file has a stored extension, so every program names an exported copy the same. But for the 4,600 the stored extension is the table's answer on the day of the import, kept in history: if the table changes, or the app's differs (`UTType` prefers `jpeg`, 2.3), old and new files or the two programs' imports differ in the graph, where under (b) they would differ only in an exported name.
- (b) A type always, an extension only when the source names one that agrees. About 46,000 edges. The graph holds only what a source said; a reader that needs an extension for a node without one uses the table, a rule readers need under every option for files typed by hand. `ls @file-extensions/jpg` then lists the files whose source said `jpg`, not every JPEG (under (a) it does not list every JPEG either: those from `.jpeg` URLs are under `jpeg`); the complete listing is by type.
- (c) An extension only, the type derived from it by the table. About 25,500 edges, but no listing by type, and the type then depends on each program's table.
- (d) A type only, never an extension. About 25,500 edges; loses what the source said (`jpeg` or `jpg`, `md` on a text file).

Effort is the same for all. Recommendation, changed 2026-11-14 from (a) to (b): the two differ only for files whose source names no extension, and for those (a) stores a derived value that is permanent once the migration writes it, while (b) derives it when asked, with the rule that exists anyway. It is a close call: choose (a) if the same exported name from every program matters more than keeping derived values out of the graph. Going from (b) to (a) later costs a pass that raises modification times; going from (a) to (b) costs removals.

**Q4. Typing the owner's graph at migration.** Background: 2.6. The owner's 25,542 data nodes have no type today. After the migration, an iPhone holds no blobs, so it can tell what an untyped node is only by downloading it. Options:
- (a) The import sniffs every data node and writes the types in its own operations. About 11 s of `file(1)`, 46,000 to 51,000 edges, 2.1 to 2.3 MB added to an import of about 24 MB. No modification time moves, because the import's operations carry the import flag. What `file(1)` gets wrong is written too and is corrected by hand afterwards (the table in 1.3 shows nothing implausible).
- (b) Leave them untyped; readers sniff what is on the device. Nothing is written. Devices without the blobs show these 25,542 nodes as of unknown kind for good, and listing by type finds only files imported after the migration.
- (c) A separate command types them later. It must run on a device that holds every blob. Every file then shows as modified on that day (T2), unless the command is allowed to write with the import flag, which the log now reserves to the import.

Recommendation: (a). It is also the reason Q1, Q2, Q3, Q5 and Q6 have a deadline; choosing (b) here lets all of them wait.

**Q5. Text data at migration.** Background: 1,930 of the owner's data nodes are text, 1,917 of them at most 1 KiB: 964 bookmarks (nothing but a URL; the app opens them in Safari) and 941 descriptions (written with `desc`). After the migration, `desc`, `text` and `vi` write no type (2.2), and data of at most 1 KiB is on every device inline, so it can always be sniffed. Options:
- (a) Type them like any data, as `text/plain` (with `txt` under Q3 (a)). One rule for the import: every data node gets a type. About 1,900 to 3,800 edges. But descriptions and bookmarks made after the migration are untyped, so `ls @mime-types/text/plain` lists the old ones and not the new ones.
- (b) As (a), with bookmarks as `text/uri-list`, which the old oracle's fallback knows. Bookmarks are then found by type, but only those that existed at the migration, unless the commands that make them start writing a type.
- (c) The import leaves generic text (`text/plain`) untyped; it types everything `file(1)` recognizes as something more specific (images, video, JSON, HTML, CSV, XML). One exception in the import, and old and new short texts are alike: untyped and sniffed. The few plain-text files over 1 KiB (at most 13) stay untyped too and are sniffed once downloaded.

Recommendation: (a), as before, but it is close: (a) keeps the import's rule whole, (c) keeps the graph uniform. The app keeps recognizing a bookmark by its content under all three.

**Q6. Which source decides.** Background: the content, the response's `Content-Type` and the extension in a URL or file name can disagree. In the owner's graph 48 of 18,755 URL extensions name the wrong format (a `png` URL that delivers a JPEG), 12 more end in `php`, `pnj` or `xhtml`, and 2 `png` URLs delivered an error page. Example: `https://…/a.png` delivering a JPEG. Options:
- (a) The content decides the type; `Content-Type` is used only when sniffing gives a generic answer; an extension that disagrees with the type (2.3) is not written. The example is typed `image/jpeg` with no extension from the URL (the URL itself stays in `@import-urls`). Needs the table to list each type's extensions, about 20 lines for the types met so far, to be kept up as new types appear; an extension the table does not know is kept only on generic types.
- (b) The source's name decides: the URL's extension is written as it is and the type is derived from it, as a browser would name the download. No sniffing and no table for agreement, but the example is stored as a PNG, 60 of the owner's files get a wrong type or a non-extension, and the 4,600 files without an extension get no type unless they are sniffed after all.
- (c) Write every claim: the sniffed type, and the extension as named, even when they disagree. No agreement rule. The example is `image/jpeg` with the extension `png`, and readers must then pick an extension that fits the type (2.4 already does) or hand other programs a misnamed file.

Recommendation: (a): sniffing is needed in any case for the files with no hint, and (a) is the only option under which what is stored is not known to be wrong.

**Q7. `mg --keep` with data on both sides.** Background: `mg` moves the merged node's edges to the survivor. When both nodes have data, `mg` refuses unless `--keep` names the node whose data stays; the other's data is discarded with a warning. Its type edges would move to the survivor with the other edges. Example: `mg --keep a b`, `a` a PNG, `b` a JPEG: `a` survives holding the PNG, typed `image/png` and `image/jpeg`. Options: (a) move type edges like every other edge, and say in the warning that the discarded data's types stay; (b) `mg` leaves the discarded data's type and extension edges behind, which is one rule in `mg` that knows the type tree. Recommendation: (a): no special case, and readers already follow the content where it is local (2.4); (b) can be added later if wrong types show up in practice. When the two nodes hold the same data, or only one has data, moving is right under both options.

**Q8. Several types.** Background: 2.4. Example: a file typed `text/plain` and `text/markdown`. Options: (a) each program picks the first type it can show in its own preference order, ties by code point order; nothing stored; (b) a stored "preferred" mark (a further edge), which every program honours. Recommendation: (a); (b) can be added later as ordinary edges if wanted.

**Q9. Commands that replace data.** Refined 2026-11-14 (the question covered only re-sniffing). Background: `vi`, `sd` and `swd` replace a node's data, and the node's types stay as they were (2.5). Two cases differ. `vi` and `sd ^v` produce content whose type the program can learn only by sniffing. `sd p` and `swd p` take the data of another node, whose types are already in the graph. Example: `swd` between a node holding a JPEG and one holding a PNG: afterwards each has the other's type, and an iPhone without the blobs believes the stored one. Options:
- (a) No command but an import writes a type. No rule added; wrong types after `sd p` and `swd p` are corrected by hand, and display is right wherever the content is local.
- (b) `sd p` and `swd p` carry the types and extensions with the data: `swd` exchanges the two nodes' type and extension edges, `sd p` replaces the node's with `p`'s. One rule in two commands that knows the type tree; a few more edges per command; types added by hand travel with the data too. `vi` and `sd ^v` still write none.
- (c) Sniff after every write of data and add the new type, or replace the old ones. Covers `vi`, but replacing undoes a type set by hand (a Markdown file sniffs as `text/plain`), and adding leaves the stale type in place.

Recommendation: (a) for now, as before, since it is the design with no exception; (b) is the option to take if `swd` between files of different kinds turns out to be common, and it can be added at any time. (c) is not recommended.

**Q10. Detection on two platforms.** Background: `ge` sniffs with `file(1)`; the app, once it imports, would use `UTType` and ImageIO. They name a few types differently (`file` says `text/xml` where `ge`'s old fallback said `application/xml`). Options: (a) accept that the two programs may store the same kind of file under two names, so a listing by type can miss some; (b) a shared alias table in `docs/storage-sync-vectors/` that both normalize through, kept in step in two code bases. Recommendation: (a) now, adding aliases if duplicates appear. This can wait until the app imports anything; it imports nothing yet.

**Q11. Which edges from a type node count as membership.** **Answered (owner, 2026-11-27): (a), read as tag membership is read; since review question 5, SQLite readers count only the member label (node-file graphs keep `""`).** New 2026-11-14; only under Q1 (a). Background: `FileType.hs` today counts an edge with any label from a type node to a node as "that node has this type" (`~*`), and the draft kept that. Example: the owner describes a type, `S -description-> D`, or names an extension node. Options: (a) as tag membership is read: the member label `.`, or the plain label `""` that old tags and node-file graphs use; an edge with another label says something about the type node. No new rule: it is the tag rule. (b) Any label, as the code reads today and as the app reads list nodes (app answer 2): then `D` above is itself a file of type `image/png`, and type nodes can carry no edges of their own, which was the reason for choosing Q1 (a) over (b). Recommendation: (a). The owner's graph has no type edges, so nothing existing depends on either.

## 5. Problems found

1. `fetchFileExtension` and `fetchFileType` treat several values as an error, which is the case decision 2.2 is meant to allow; they are tested but unused, and `writeTags` is `error "unimplemented"`.
2. `scripts/data-to-actual-extension.py` writes a shape the CLI doesn't read (membership from the file towards the type, extensions with a dot, extra `extension`/`mimetype` links), into a `.metadata/` layout the CLI no longer uses, and renames `.data` files, which would break a node-file graph. It should be deleted or rewritten to 2.1.
3. `FileTypeOracle` takes `file --extension`'s first answer, so JPEGs would get `jpeg` while the owner's URLs use `jpg` about 50 times as often; `UTType.jpeg` also prefers `jpeg`.
4. `exportToDirectory` has no caller, and sniffs with `file(1)` instead of reading the graph.
5. The `Web` effect drops response headers, so a URL import can't use `Content-Type`.
6. `si` displays any data as an image without checking.
7. `Nodal/Model/SystemNodes.swift` still lacks `mime-types` and `file-extensions` and spells `system-node` (found before by the labels drafts; still true), and `SQLiteGraphRepository.systemEdges` copies the CLI's list by hand.
8. Decision 2.2 says data "is always accessed with the generic `.data` extension" today. That holds for node files; on SQLite graphs a blob has no extension at all (`blobs/<aa>/<hash>`), and the app's "Copy data URL" hands out that path.
9. Types live on the node and data versions don't carry them, so a command that replaces a node's data (`sd p`, `swd p`, `vi`, `mg --keep`) leaves the old data's type in place, and `split` copies it to every new node. The decisions on `sd` and `swd` (2026-11-04) don't mention it; 2.4's reader rule covers display, listings by type include the stale type, and Q9 asks. (Refined 2026-11-14: the draft named conflicts between versions of different kinds as the cause; those need one of these commands first.)
10. The spec's merge semantics still describe node data as last-writer-wins and a delete against a concurrent set-data as decided by last-writer-wins (`docs/storage-sync.md`, Merge semantics), against batch 2; known, noted for completeness, since type edges written with a set-data rely on the multi-value register for their data to survive.
11. (Added 2026-11-14.) `fetchFileExtension` and `fetchFileType` count an edge with any label from a type node as membership (`~*`), so anything attached to a type node would read as a file of that type (2.1, Q11). `fetchFileType` also throws "file type found but no file extension" for a node with a type and no extension, a normal state under 2.1.
12. (Added 2026-11-14.) `@mime-types` and the other `@name` spellings of system nodes used in the decision log and in this draft do not parse in today's `ge`, which accepts only an id after `@` (`Models/Path/Parse.hs`, `pFullNID`); only `#t` is a shorthand, for `tags`.
