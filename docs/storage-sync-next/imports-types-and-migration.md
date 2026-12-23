# Imports, types and migration

## URL imports

A URL in a command's path imports what it names, and the path then means the node that holds it. A URL import is part of the change of the command that names it. If the command fails, nothing from the import stays in the log. Inside `at`, each target's import is part of that target's command. The blob that was downloaded may stay in the local blob store without an operation, since it is stored before the transaction. It takes only space until it is collected (see Blobs). On a node-file graph, a URL import is a change of its own and stays if its command fails. That doesn't change. [AGENT CHOICE: node-file-url-imports]

**Order.** `ge` first checks that it may write the graph. It then asks any question it has (for example, about a dualized graph), fetches the URL, and computes the hash of the content and stores it. Only then does it begin the transaction. So a refused command has fetched nothing, and no transaction waits for the network.

**Caching.** Downloads are cached in memory for the session, according to the response's cache headers: until they expire, and with revalidation where the response allows it. Later commands of the session use the cache even if the command that downloaded the URL failed. The cache is never stored in the graph, and is not kept between sessions. Within one command line, each URL is fetched once.

**In a new session,** a URL is downloaded again by default. Reusing the node of an earlier import from `@import-urls` without downloading is opt-in: the user names it by its ordinary path from `@import-urls`, such as `@a0fVkm0kR7KE/https/"i.pximg.net"/"img-original/123_p0.png"`. There is no other spelling. [AGENT CHOICE: url-reuse-opt-in]

### Where imported URLs are stored

```
@import-urls -https-> H -i.pximg.net-> D -img-original/…/123_p0.png-> node
```

- **The scheme** comes first, so that other schemes such as ssh and ftp can be added. `H` is a system node with a fixed id, one for each scheme the program knows. The node labelled `https` holds both http and https URLs. Downloading one again tries https first, then http.
- **The domain** has one node. Its label is the domain in lowercase, with the port if the URL has one. If two devices each import their first URL of a domain, there are twin domain nodes. They are handled like plain-label twins: readers read all of them, writers use the one with the smallest id, and `mg` folds them by hand.
- **The rest of the URL** is one label on the edge from the domain node to the imported node. It keeps its case, and includes the query string and the fragment. There is no node for each part of the path. It is not specified exactly how a URL is split. Examples are an empty path or one that is only `/`, the slash before the path, a user name in the URL, and a URL without a path but with a query. [OPEN: url-splitting]

The labels are plain labels, so they are normalized to NFC. This can change a URL that contains characters outside NFC, though URLs are normally percent-encoded. This is accepted. Such URLs are counted at the migration. [OPEN: nfc-url-labels]

The edges to an imported node are ensure writes. If the content is the same, downloading a URL again writes nothing. If its content changed, the import adds an edge to the node with the new content and keeps the old one, so that the URL leads to everything that it has served.

## Directory imports

`:i dir` imports a directory under the origin. Each directory and file becomes a node, and its name is the label of the edge that leads to it. A file's content is its node's data. The files are read, hashed and stored before the transaction, and the import is one change. The creation time of a new node is the creation date of its file or folder, rounded down to whole milliseconds, with counter 0. It can be before 1970. Its modification time is that of the import, as for every node that the change touches. A node that the import reuses keeps its creation time. The add-node of a new node also records the file's or folder's own modification date, which nothing shows yet (see Operations: Add node). It stays in the log only, not in the local tables or snapshots, and `mg` doesn't carry it over. Parts of the directory that can't be read are skipped, with a warning that names each one and says why (`unreadable-files`). If the given directory can't be read, the command fails (`unreadable-directory`).

## Reusing a node with the same content

A SQLite graph has no `@file-hashes`. Content is named by its SHA-256 hash, so the blob store already keeps one copy of it. An import finds nodes that hold the same content through the `data_hash` index (see Local database). It reuses one that has the same hash and the media type that the import detects (below). [OPEN: reuse-by-hash] Label texts, names and descriptions made by hand have no type, so they are never reused. [OPEN: reuse-by-hash] If several nodes are eligible, the one with the smallest id is used. [OPEN: reuse-by-hash] A node whose data is in conflict is never reused. [OPEN: reuse-by-hash] If no node is eligible, the import creates one.

Two devices that import a file at the same time may leave two nodes with the same content. This is accepted. Node-file graphs go on using `@file-hashes` while they can be edited. [OPEN: reuse-by-hash]

## Media types and file extensions

Types and extensions are ordinary edges, so a file can deliberately have several of them. They belong to the node, not to a version of its data, and the operation format knows nothing of them.

```
@mime-types -image-> K -png-> T -.-> file
@file-extensions -png-> E -.-> file
```

- `K`, `T` and `E` stand for the top-level type, the type and the extension. They are ordinary nodes with random ids, created when they are first needed. They can have edges of their own, such as a description. [OPEN: type-tree-shape]
- A file is a member of each of its types and extensions. Their two labels are plain labels, and membership is the member label, exactly as for tags (see Labels and system nodes). [OPEN: type-tree-shape]
- `ls @mime-types/image/png` lists every PNG, and the path `@mime-types/video/*/*` matches every video. `@mime-types/video/*` matches the type nodes. A subtype that contains `+` needs quotes, as in `@mime-types/image/"svg+xml"`. [OPEN: type-tree-shape]
- Only this shape counts. A member of a node directly under `mime-types` has no type. [OPEN: type-tree-shape]
- Ordinary writes by path under `mime-types` and `file-extensions` are allowed, as under `tags`. To set a type by hand, use `tag @mime-types/text/markdown @N`. To remove one, remove its member edge. Both raise the file's modification time. [OPEN: type-tree-shape]
- Two devices that each use a new type for the first time create twin nodes. Reading by path unites them, a writer uses the first by id in code point order, and `mg` folds them. [OPEN: type-tree-shape]
- Deleting a type node removes the type from its files, not the files. If another device gives a file that type at the same time, its member edge keeps the type node, but the node is no longer under `mime-types`, so the file reads as untyped. [OPEN: type-tree-shape]
- A stub has no type edges, so it is not in any list of a type.

**Values.** A type is in lowercase, without parameters: `text/plain; charset=utf-8` is stored as `text/plain`. Text is taken to be UTF-8. [OPEN: normalized-type-values] An extension is in lowercase and without the dot. It is what follows the last dot of a file name, or of the last part of a URL's path, so `a.tar.gz` has the extension `gz`. [OPEN: normalized-type-values]

A node may have several types or extensions, or none. None means that the type is not stated, not that there is a fault.

### What an import writes

Only programs that bring in data from outside write types, in the same change as the data. `vi`, `sd`, `swd`, `mg`, `split`, `desc` and `text` do not, and neither do sync and writing a label, a name or a description. A program that reads a type by looking at the content never stores it. Imports on node-file graphs write no types before the migration, which types all data. [OPEN: migration-typing]

- **What is written:** always a type. An extension is written only if the source names one that agrees with the type. [OPEN: import-types]
- **Which source decides:** the content decides the type. `ge` uses `file(1)`. If that gives only `text/plain` or `application/octet-stream`, which are the **generic** types, and the response's `Content-Type` is more specific, that is used. Directory imports have no `Content-Type`. [OPEN: import-type-source]
- **The extension** is the one in the URL's path or the file's name. If it contradicts the type, it is not written. [OPEN: import-type-source] For example, an error page saved from a `.png` URL has the type `text/html` and no extension.
- **The app,** once it imports anything, takes the type from the item's `UTType` (`preferredMIMEType`) and the extension from the file name. The app and `ge` share no table of aliases for types. The app imports nothing yet, so this has no effect until it does. The owner must be asked before the app can import. [AGENT CHOICE: type-detection-on-two-platforms]
- **An import that reuses a node** writes a type only if the node has none, and an extension only if it has none. [OPEN: import-types] Otherwise, importing again would undo a type or extension that the user corrected by hand, and would raise the file's modification time. With the rule for reuse above, a reused node always has a type. [OPEN: reuse-by-hash]

Text of labels and names is never given a type, and readers never inspect it to find one.

**Extensions of a type.** Each program has a table of the extensions of each type that it knows, with the usual one first:

| Type | Extensions |
|---|---|
| `image/jpeg` | `jpg`, `jpeg`, `jpe`, `jfif` |
| `image/png` | `png` |
| `image/webp` | `webp` |
| `image/gif` | `gif` |
| `image/tiff` | `tiff`, `tif` |
| `image/avif` | `avif` |
| `video/mp4` | `mp4`, `m4v` |
| `text/plain` | `txt` |
| `text/html` | `html`, `htm` |
| `text/csv` | `csv` |
| `text/xml`, `application/xml` | `xml` |
| `application/json` | `json` |

An extension agrees with a type if the table has it under that type. If the table doesn't have the extension at all, it agrees with the generic types and with any type that isn't in the table. Everything else disagrees, such as `png` for a JPEG, and `php` for a PNG. [OPEN: import-type-source] A program uses the first extension of a type when it needs one and the node has none. Types that are not in the table have no usual extension. The table can change at any time.

### Reading types

- A node's types are the type nodes that it is a member of, united over twins. Its extensions are found the same way.
- A program that needs one type uses the first that it can show, in its own order of preference, and then the first in code point order. No preferred type is stored. For the extension, it uses one that fits the type, otherwise the first in code point order, otherwise the usual one. [AGENT CHOICE: choosing-among-types]
- If no type is stated and the content is on the device, the program inspects the content. If not, it shows the data as of unknown kind, and downloads it only when asked. Inline content is always on the device.
- If the stated type contradicts the content, and the content is on the device, the program shows what the content is. The stated type is used for what the content can't tell yet, such as data that has not been downloaded. Nothing is corrected automatically, so lists by type show the stored types until the user corrects them.

Types may be wrong after the data changes (see Commands that rearrange facts: `sd` and `swd`). In a data conflict, the node has the types it had. `split` copies them to every new node.

### What uses types

- `si` refuses data whose chosen type is not an image, with a readable error that names the type. If no type is stated, it inspects the content.
- `vi` names its temporary copy of the data `<nid>.<ext>`, so that the editor knows the kind of file. If it has no extension to use, it names it `<nid>.data`.
- `ls` doesn't show types by default.
- The app reads the types of a set of nodes in one indexed query. It uses them to choose a viewer, thumbnails, and placeholders for data that is not on the device. Sharing and "open in" give out a copy named with the extension, or an item provider with the `UTType`, but not the blob's path.

## Importing node files

`ge --import-node-files <src.g> <dir>` makes a new SQLite graph at `<dir>` from the node-file graph at `<src.g>`. This is also how the owner's graph is migrated. It has one writer. The source graph is not changed. No SQLite graph is migrated: there are only development graphs, which are discarded together with their buckets, or imported again.

**Before it writes:** `<dir>` must not exist, or must be empty (`target-exists`). Its parent must exist (`no-parent-directory`), and so must the source (`no-graph-directory`). A damaged source is refused (`damaged-graph`), with a message that names `fsck` and `fix`. The import does not go with `--dry-run`. The graph is built beside `<dir>`, where no other process opens it, and is moved there when it is complete. A failed import leaves nothing behind. Blobs are stored before the transaction. Afterwards, `ge` says how many nodes, edges and data values it imported, and goes on as `ge <dir>` does.

**The import is one change,** the first in the new graph's log. It is one operation with the import flag (see Changes). An import whose operation would be larger than 512 MiB is refused (see Operations: Limits). It is the only writer of that flag. No other write adds a whole graph's facts again.

| In the node files | In the SQLite graph |
|---|---|
| nodes | the same ids, each with an add-node |
| data | set-data, with inline content up to 1 KiB, and otherwise blobs. Its time is unknown |
| each distinct label text, after NFC | one plain label, with its membership edge and text. Labels may be of any length. Labels that are the same after NFC become one |
| a text of the hierarchy | the hierarchy's plain label [OPEN: hierarchy-label-edits] |
| `favorites`, `worse` and `description` edges | the same edges with the system labels |
| `""` edges out of tag nodes and out of favorites and worse list nodes | the same edges with the member label |
| other `""` edges | edges with the plain label of the empty text |
| edges under `import-urls` | the new shape (see Where imported URLs are stored). http and https URLs go under `https` |
| `file-hashes` and its edges | not imported |
| the date tree and `import-dates` | times (below), and not imported |
| other edges | the same edges, with plain labels and no times |

It also writes the system nodes, the hierarchy, and the index entries of the system labels that have one. Data that the import creates for labels never gets a type. More `""` edges may be migrated later, as more places get a meaning.

**Times.** In node files, a time of a node `n` is a chain of edges `import-dates -YYYY-> y -MM-> m -DD-> d -HH:MM:SS.ffffffffffff-> n`, in UTC. `import-dates` is `S00KkOYoVpFu`, and the hash index, `file-hashes`, is `AhQufiPzgyRf`. The labels have 4, 2 and 2 digits, then a time of day with 12 digits after the point. A chain counts only if its four labels have these shapes and give a valid date and time. A node's creation time is its earliest time in the date tree. It is carried by the time field of the add-node (see Operations). It is not specified whether the import also writes the other times that the tree has for a node, or what that would do to the node's modification time. It is also not specified how the tree's times, which are finer than a millisecond, are converted. [OPEN: import-creation-times] A node that has no time in the tree gets no time. Its add-node has no time field, and the import flag keeps the operation's clock out of its times. Edges have no times, and imported data has an unknown one. A time that is later than its operation is handled as in Merge semantics.

The import doesn't read the modification times of the node files. [OPEN: import-file-times]

The import converts the date tree before it creates plain labels, so its time texts become neither labels nor nodes. It is not specified what happens to a year, month or day node that also has other edges or data, or to anything else under `import-dates` or `file-hashes` that these programs did not write. `import-dates` is removed completely, so nothing can stay under it. [OPEN: converted-tree-remnants]

**Types.** The import gives each data node a type, by the rules in What an import writes. It needs `file(1)` and every data file on the device. [OPEN: migration-typing] Text gets a type like any other data, including `text/plain`. [OPEN: import-text-data] Its sources for extensions are the URLs that lead to the node, and labels of its other incoming edges that look like file names. It writes each distinct extension that agrees with the type. [OPEN: import-types] [OPEN: migration-typing] These writes are in the import's own change, so they raise no modification time. Typing the data in a later command would raise all of them. [OPEN: migration-typing] A node whose type is already stated in the shape above keeps it, and gets no other. [OPEN: migration-typing] Its member edges count only if they use the member label, and the import does not convert `""` member edges of types. [OPEN: type-tree-shape]

## Node-file graphs until the migration

Node-file graphs become a source for imports only, once the owner has migrated `~/iCloud Drive/pictures`. That happens after the format is frozen and the owner is comfortable with it. Until then, the CLI goes on editing node-file graphs. They go on writing the date tree and keep `import-dates`. A feature without an answer for node files is refused there, with a readable error and its code.

Labels are text in node files, and all of them read as plain labels, except as below. Above the storage, `ge` gives each text a virtual label id, which is never stored and names no node.

| Label | Written as | Read as |
|---|---|---|
| `favorites`, `worse`, `description` | the same text | the system label |
| member | `""` | the plain label `""` |
| `merged-into` | `"merged-into"` | a plain label, so a stub there is inert |
| `name` | refused | |
| any other label that is not plain | refused (`no-semantic-labels-in-node-files`) | |

Node-file graphs have no edges under `labels` or `plain-labels`, and writes there are refused. A virtual label id used as a node (`cd`, `rmnf`, `mg`, or a search for the edges it labels) is refused, with a note that the graph stores labels as text. Readers of node-file graphs count `""` as membership. In the app, a node whose file can't be read counts as unavailable. A screen that can do without it is shown, and a missing child has no time rather than one that never loads.
