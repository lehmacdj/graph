# Imports, types and migration

## URL imports

A URL in a command's path imports what it names, and the path then means the node that holds it. A URL import is part of the change of the command that names it. If the command fails, nothing from the import stays in the log. Inside `at`, each target's import is part of that target's command. The blob that was downloaded may stay in the local blob store without an operation, since it is stored before the transaction. It takes only space. On a node-file graph, a URL import is a change of its own and stays if its command fails. That doesn't change. [AGENT CHOICE: node-file-url-imports]

**Order.** `ge` first checks that it may write the graph. It then asks any question it has (for example, about a dualized graph), fetches the URL, and computes the hash of the content and stores it. Only then does it begin the transaction. So a refused command has fetched nothing, and no transaction waits for the network.

**Caching.** Downloads are cached in memory for the session, according to the response's cache headers: until they expire, and with revalidation where the response allows it. Later commands of the session use the cache even if the command that downloaded the URL failed. The cache is never stored in the graph, and is not kept between sessions. Within one command line, each URL is fetched once.

**In a new session,** a URL is downloaded again by default. Reusing the node of an earlier import from `@import-urls` without downloading is opt-in: the user names it by its ordinary path from `@import-urls`, such as `@a0fVkm0kR7KE/https/"i.pximg.net"/"img-original/123_p0.png"`. There is no other spelling: a directive around the URL would add a word to the language for what a path does already. [AGENT CHOICE: url-reuse-opt-in]

### Where imported URLs are stored

```
@import-urls -https-> H -i.pximg.net-> D -img-original/…/123_p0.png-> node
```

- **The scheme** comes first, so that other schemes such as ssh and ftp can be added. `H` is a system node with a fixed id, one for each scheme the program knows. The node labelled `https` holds both http and https URLs. Downloading one again tries https first, then http.
- **The domain** has one node. Its label is the domain in lowercase, with the port if the URL has one. A domain means the same in any case, and as typed it could get several nodes. [AGENT CHOICE: domain-in-lowercase] If two devices each import their first URL of a domain, there are twin domain nodes. They are handled like plain-label twins: readers read all of them, writers use the one with the smallest id, and `mg` folds them by hand.
- **The rest of the URL** is one label on the edge from the domain node to the imported node. It is stored exactly as the user typed it, apart from the normalization to NFC, and includes the query string and the fragment. The download uses the URL as typed too. A rewritten URL, such as one whose `//` in the path became `/`, is another URL (RFC 3986), and its download can fail. There is no node for each part of the path, which would add about 28,000 nodes to the owner's graph. If a slash follows the domain, the rest starts after it. Otherwise the rest is everything after the domain. A URL can be split if it has the scheme http or https, in any case, then `://` and a domain that isn't empty, which ends at the first `/`, `?` or `#`. What characters the domain and the rest have doesn't matter. [AGENT CHOICE: url-root-and-user-names] So `https://a.com` and `https://a.com/` both have the empty rest, and `https://a.com?q=1` and `https://a.com/?q=1` both have the rest `?q=1`. A URL with a user name or password is refused (`url-with-user-name`). Storing the user name would put passwords into listings and into the history for good, and dropping it would store a URL that doesn't download again. [AGENT CHOICE: url-root-and-user-names]

The labels are plain labels, so they are normalized to NFC. That changes no URL written in ASCII, as URLs with percent-encoding are.

The edges to an imported node are ensure writes. If the content is the same, downloading a URL again writes nothing. If its content changed, the import adds an edge to the node with the new content and keeps the old one, so that the URL leads to everything that it has served.

## Directory imports

`:i dir` imports a directory under the origin. Each directory and file becomes a node, and its name is the label of the edge that leads to it. A file's content is its node's data. The files are read, hashed and stored before the transaction, and the import is one change. The creation time of a new node is the creation date of its file or folder, rounded down to whole milliseconds, with counter 0. It can be before 1970. Its modification time is that of the import, as for every node that the change touches. A node that the import reuses keeps its creation time. The add-node of a new node also records the file's or folder's own modification date, which nothing shows yet (see Operations: Add node). It stays in the log only, not in the local tables, and `mg` doesn't carry it over. Parts of the directory that can't be read are skipped, with a warning that names each one and says why (`unreadable-files`). If the given directory can't be read, the command fails (`unreadable-directory`). An import is refused before it opens anything if one of the files is a database file of the open graph, by whatever path or link it is reached (`open-database`, see Local database: Only SQLite opens the files of an open database).

## Reusing a node with the same content

A SQLite graph has no `@file-hashes`. Content is named by its SHA-256 hash, so the blob store already keeps one copy of it. An import finds nodes that hold the same content through the `data_hash` index (see Local database), in this order:

1. **The same place.** If the edge that it would write already leads to a node with this content among its current versions, it uses that node and writes nothing. If it looked for the content everywhere first, a URL that is downloaded again could get a second edge, to another node with that content. [AGENT CHOICE: same-place-first]
2. **The same file elsewhere.** Otherwise, it uses a node that has this content already and that has, among its types, the type that the import finds for it (see Media types and file extensions), whatever led to that node. A node whose data is in conflict doesn't count. If there are several, it uses the one with the smallest id. Nodes that the same import has made count too.
3. Otherwise it creates a node.

An import that uses an existing node writes no type for it. The size of the content doesn't matter:

- **A label is never taken for a file.** Plain labels, nodes that hold a label's name and system nodes are never reused, even if the user gave one a type. [AGENT CHOICE: labels-without-types] So a file that contains only `TODO` doesn't become the node of the label `TODO`.
- **Small files are shared like large ones.** The same small file in two folders is one node, and so are a file and a note or description with the same text. Editing it in one place changes the other.
- **A type that was changed by hand counts as it is now.** If the user replaces `text/plain` by `text/markdown`, an import of the same text from another place makes a new node. If they add `text/markdown` beside it, the import finds the node.

Two devices that import a file at the same time may leave two nodes with the same content. This is accepted. Node-file graphs go on using `@file-hashes` while they can be edited.

## Media types and file extensions

Types and extensions are ordinary edges, so a file can deliberately have several of them. They belong to the node, not to a version of its data, and the operation format knows nothing of them.

```
@mime-types -image-> K -jpeg-> T -.-> file
@file-extensions -jpg-> T
@file-extensions -jpeg-> T
```

- **`T` is the type itself,** one node, and the trees are names for it: its MIME type, and each extension that its files may have. So the names can't disagree, and a file is linked to its type once.
- `K` stands for the top-level type. `K` and `T` are ordinary nodes with random ids, created when they are first needed. They can have edges of their own, such as a description. A type may lack a MIME type or an extension.
- A type can have several extensions, and an extension several types: `ts` leads to TypeScript and to a kind of video. The labels are plain labels, and membership is the member label, exactly as for tags (see Labels and system nodes).
- **The extension that a file came with** stays in the name on the edge that leads to it. A `.jpg` and a `.jpeg` have the same type. [AGENT CHOICE: type-relationships]
- **A variant is a type of its own** that is a kind of the other. A user who wants to tell `.jpeg` files apart makes a node `V` with `V -kind-of-> T`, moves `@file-extensions/jpeg` from `T` to `V`, and also puts `V` under `@mime-types/image/jpeg`. Files under `V` are then exported as `.jpeg`, are still listed as `image/jpeg`, and still count as JPEG everywhere. Later imports of `.jpeg` files use `V`. A writer that looks for a type by its MIME type uses the node there that isn't a kind of another one there, and the first by id if there are several or none. [AGENT CHOICE: type-relationships] `mg @mime-types/image/jpeg` merges everything under that name, so it also undoes such a split. Nothing prevents that.
- `ls @mime-types/image/png/.` lists every PNG that has a type, and the path `@mime-types/video/*/.` matches every such video. `@mime-types/video/*` matches the type nodes. A subtype that contains `+` needs quotes, as in `@mime-types/image/"svg+xml"`.
- Only this shape counts. A member of a node directly under `mime-types` has no type. [AGENT CHOICE: types-as-tags]
- `@file-extensions/jpg/.` lists the same files as `@mime-types/image/jpeg/.`, and moving a file from `@file-extensions/zip` to `@file-extensions/docx` makes it a Word file.
- **If an extension has several types,** a command in `ge` that puts a file under it uses the type that an import with this extension would use. If there is none, it refuses and lists them with their MIME types. [AGENT CHOICE: types-and-extensions-together]
- **A path that names a type of the programs' table** creates the type node if the graph has none yet, with all its names, as an import would. [AGENT CHOICE: types-and-extensions-together]
- Ordinary writes by path under `mime-types` and `file-extensions` are allowed, as under `tags`. To set a type by hand, use `tag @mime-types/text/markdown @N`. To remove one, remove its member edge. Both raise the file's modification time. [AGENT CHOICE: types-as-tags]
- Two devices that each use a new type for the first time create twin nodes. Reading by path unites them, a writer uses the first by id in code point order, and `mg` folds them.
- Deleting a type node removes the type from its files, not the files. If another device gives a file that type at the same time, its member edge keeps the type node, but the node is no longer under `mime-types`, so the file reads as untyped.
- A stub has no type edges, so it is not in any list of a type.

**Types that are a kind of another.** The system label `kind-of` leads from a type to a more general one: [AGENT CHOICE: type-relationships]

```
text/x-script.python -kind-of-> text/plain
Word's type   -kind-of-> application/zip
```

- Every file of the one type can also be read as the other. A type can be a kind of several others, and the relationship passes on. A reader follows these edges as far as they go and ignores a cycle.
- **A file is a member of its own type only,** not of the more general ones. So `@mime-types/text/plain/.` doesn't list Python files. `@mime-types/text/plain/~kind-of/.` lists the files of every type that is directly a kind of plain text.

**Where the types come from.** `shared/file-types.json` holds the types that the programs know, with their MIME type, their extensions, the usual one first, and what they are a kind of. It should be complete before the migration, since a type node that exists never gets names or relationships that are added to the table later. A program that creates a type node also writes these edges for it, in the same change. After that, the graph counts: the user can add or remove such edges and make types of their own, and no program puts back what was removed. For a type that has no node yet, the table counts, but only for its own edges: where they lead to a type that has a node, the graph counts from there on. So a type is judged the same just before and just after its node is made, and the order of the files in an import makes no difference. [AGENT CHOICE: type-relationships]

**Values.** Programs look for types in lowercase and without parameters, such as `text/plain`, and for extensions in lowercase and without the dot, such as `jpg`. What the user sets by hand is stored as typed, like a tag. [AGENT CHOICE: types-as-tags] Text is taken to be UTF-8.

A node may have several types or extensions, or none. None means that the type is not stated, not that there is a fault.

### Text without a final newline

`text/noeol` is the type of text that doesn't end in a newline. It is a kind of `text/plain`, and has no extension.

- **Labels have it without an edge:** every plain label and every node that holds a label's name counts as `text/noeol`. [AGENT CHOICE: labels-without-types] That labels have this type is the owner's decision, and only that they have it without an edge is the agents' choice.
- The user can give it to any other text, like any type. No program finds it from the content.
- **`vi` drops one final newline** from what the editor saved if the data has this type, unless the data ended in a newline before the edit. It corrects the type first (see When a file changes), so nothing is dropped if the new content isn't text. Nor if it isn't UTF-8 without U+0000, since in UTF-16, say, that byte can be half of a character. It stores all other data exactly as the editor saved it, text included. So a note that is edited in vim ends in a newline afterwards.

### Who writes types

**Whoever first gives a node its data also writes its type,** in the same change. That covers the migration, for every data file whatever its size, imports of URLs and folders, `text`, `desc`, `vi` on a node without data, and notes written in the app. So descriptions have types too. [AGENT CHOICE: type-with-first-data]

- It writes one type, found as the next section says. If several nodes stand for the top-level type, it uses a type node that exists under any of them before it makes a new one. If the node has a type already, it writes none. [AGENT CHOICE: type-with-first-data]
- **Labels get no type edge:** neither plain labels nor the nodes that hold a label's name. They count as `text/noeol` without one. [AGENT CHOICE: labels-without-types] With type edges, the list of texts would be mostly labels. [AGENT CHOICE: labels-without-types] The data of system nodes gets none either. [AGENT CHOICE: labels-without-types]
- **A later change of the data** corrects the type where the content leaves no doubt (see When a file changes). A node that gets its first data from `sd` or `swd` stays without a type, since its content may not be on the device. A type that is added to such a node later shows it as modified on that day. [AGENT CHOICE: type-with-first-data]
- On node-file graphs, nothing writes types. The migration does that for every file.

A program that finds a type only to show some data never stores it.

If the user has made a type node a tag as well, every file that gets this type has the tag too, also in an import. That follows from types being tags, and no program prevents it.

### How a type is found

The content says what kind of file it is, and the extension says which one exactly. What a server says doesn't count. [AGENT CHOICE: types-and-extensions-together]

**What the content shows.** `ge` asks `file --brief --mime-type`, takes the first line of the answer in lowercase, and the content is one of these:

- **A bookmark:** UTF-8 without U+0000 that holds one or more URLs and nothing else. Each line that isn't blank must be one URL, with a scheme, `://` and no white space.
- **Text:** any other UTF-8 without U+0000, unless `file` says `application/pdf`, and what `file` names as a type under `text`.
- **A known kind:** what `file` recognizes otherwise, such as `image/png` or `application/zip`.
- **Unknown:** `application/octet-stream` that isn't text, and an empty file.

**A type fits** the content as follows. Any type that doesn't fit contradicts it.

- `text/uri-list` fits a bookmark, but no other text.
- A bookmark or a text fits every other type under `text`, and every type that is a kind of `text/plain`, such as those of mail, JSON and SVG. So a guess about text never contradicts another kind of text.
- A known kind fits its own type, every type that is a kind of it, and every type that it is a kind of. So a ZIP fits Word's type, and a Word file fits `application/zip`.
- Unknown content fits every type. So content that `file` doesn't recognize never corrects anything, and `check-types` doesn't list it.

**The type of new data** is the first of these. `ge` finds it before the transaction.

1. `text/uri-list` for a bookmark.
2. A type of the extension that the file came with. Only a type that fits the content counts (see above), so text takes any type under `text` or of a kind of `text/plain` but `text/uri-list`, a known kind takes its own type or one that is a kind of it, unknown content takes one that isn't text, and an empty file takes any. If there are several, the first in the table is used, and `ge` says so. If several nodes with one MIME type have the extension, the one that is a kind of another of them is used, and otherwise the first by id. If the name that the file came with is a URL, also in an import of node files, and `file` says `text/html`, only types that are a kind of it count, since a page about `README.md` isn't Markdown. An extension without such a type changes nothing.
3. For text, what `file` says, unless that is `text/plain`, `text/csv`, `message/rfc822` or not a kind of text. `file` takes notes with a few commas for CSV, and a note that starts with a date for mail, so those two need the extension.
4. `text/markdown` for text that looks like Markdown (see below), and `text/plain` for any other text and for an empty file.
5. Otherwise what `file` said.

**Markdown** can only be guessed, since nearly every text is valid Markdown. The owner asked for a best effort. A text without a usable extension counts as Markdown if it has at least two different signs of Markdown, outside fenced code: a heading (`#` to `######` and a space at the start of a line), a link or image (text in square brackets, with a target in parentheses right after it), a closed fence of three backticks, a task (`- [ ]` or `- [x]`), a list of at least two items, text between `**`, or a table's separator line. [AGENT CHOICE: markdown-detection] One sign alone would make Markdown of shell comments and of plain lists. The extension comes first, since texts of other kinds, such as many YAML files, have such signs too. [AGENT CHOICE: markdown-detection]

So a bookmark is `text/uri-list`, and a note with a heading and a list is `text/markdown`. A short note with one sign stays `text/plain`, and the user can give it `text/markdown` by hand.

An extension is what follows the last dot of a file's name or of the last part of a URL's path, in lowercase.

**The app** has no `file`. For text that is written in it, a bookmark, Markdown and plain text are enough. It imports no files yet. The two programs share no table of names for other kinds.

**If two programs or versions name a kind differently,** new files go under the new name, and nothing that is stored changes. The same file from another place then becomes a second node. `mg` on the two type nodes makes them one type with both names, for old and new files. [AGENT CHOICE: type-detection-on-two-platforms]

### Reading types

- A node's types are the type nodes that it is a member of, united over twins. Its extensions are those that lead to its types.
- A program that needs one type uses the first that it can show, in its own order of preference, and then the first in code point order. No preferred type is stored. For the extension, it uses the type's usual one from the programs' table if the graph still has it, and otherwise the first in code point order. An extension from the graph that isn't only letters and digits, up to 20 of them, isn't used for a file name. A stored mark would be one more thing to set and to keep up to date, and programs differ in what they can show anyway. [AGENT CHOICE: choosing-among-types]
- If no type is stated and the content is on the device, the program inspects the content: `ge` as above, and the app by what it can show. [AGENT CHOICE: type-detection-on-two-platforms]
- If the content isn't on the device either, the program shows the data as of unknown kind, with its size, and downloads it only when asked. Inline content is always on the device.
- If the stated type contradicts the content, and the content is on the device, the program shows what the content is. The stated type is used for what the content can't tell, such as data that has not been downloaded, or that the app has no way to show. A reader corrects nothing.
- In the app, opening a node downloads its data if it has at most 20 MB, with or without a stated type. Larger data has a button that names its size, on every kind of connection. A limit for mobile data only would be a second rule. The 20 MB are an estimate. [AGENT CHOICE: downloads-on-opening]

In a data conflict, the node has the types it had. `split` copies them to every new node.

### When a file changes

**New content.** After a command that sets a node's data (`sd`, `swd` or `vi`), `ge` corrects the types in the same change: [AGENT CHOICE: types-and-extensions-together]

- A stored type that fitted the old content and contradicts the new one is replaced by the type found for the new content. No name or extension counts for that. If `sd` or `swd` copies the data of another node, that node's types that fit the content are used instead. A type that is replaced can be one that the user set.
- **Between texts, nothing is corrected** and there is no warning, since every text fits them all. The one exception is a bookmark that no longer holds only URLs.
- A type that contradicted the old content too was set by the user, and stays.
- If there was no content before, or it isn't on the device, can't be read or was in conflict (so also when the command resolves the conflict), nothing is corrected. If a stored type contradicts the new content, `ge` warns and names the commands that correct it. If the new content isn't on the device, nothing happens.
- `ge` prints what it corrected, such as `type changed: image/png → audio/mpeg`. A dry run prints it too. It reads the contents before the write transaction.

**Another type.** The user changes the type by moving the file to another type node, by any of its names. That is the whole change. If the type contradicts the content, such as Word's type on a PNG, `ge` warns, and programs go on showing the PNG. [AGENT CHOICE: types-and-extensions-together]

**The app** recognizes only text, so it corrects only a bookmark that became a note, and leaves the rest as it is. [AGENT CHOICE: types-and-extensions-together]

### Types that no longer fit

`ge check-types` lists the files whose types don't fit their content. It finds what the rules above miss: content that wasn't on the device, edits in the app, and changes that two devices made at once.

- **`check-types`** takes no path and reads the whole graph. For each file that has types, it finds the type of the content as an import without a name would, and lists the file if a stored type contradicts the content, even if another one fits. Two devices can leave such a type, and so can `split`. For each, it prints the node, its stored types, the type found, and the commands that correct them. It writes nothing. [AGENT CHOICE: check-types]
  - A file whose content isn't on the device, or whose data is in conflict, can't be checked. The last lines say how many files were listed, and how many couldn't be checked for each of the two reasons. A file that is damaged or can't be opened gives a warning of its own, and the check goes on. It downloads nothing. [AGENT CHOICE: check-types]
  - A file without any type isn't listed, since that means only that none is stated. Labels aren't listed either, and nothing corrects their type. [AGENT CHOICE: check-types]
  - Its exit code is 0 whether or not it lists files, since a type that doesn't fit is no damage. On a graph of node files it is refused with a readable error, as nothing writes types there. [AGENT CHOICE: check-types]

### What uses types

- `si` goes by the content if it is on the device. It refuses data that is not an image, with a readable error that names the type.
- `vi` names its temporary copy of the data `<nid>.<ext>`, so that the editor knows the kind of file. If it has no extension to use, it names it `<nid>.data`.
- `ls` doesn't show types by default. The edge from a type to its file is an incoming edge like any other.
- The app reads the types of a set of nodes in one indexed query. It uses them to choose a viewer, thumbnails, and placeholders for data that is not on the device. Sharing and "open in" give out a copy named with the extension, or an item provider with the `UTType`, but not the blob's path.

## Importing node files

`ge --import-node-files <src.g> <dir>` makes a new SQLite graph at `<dir>` from the node-file graph at `<src.g>`. This is also how the owner's graph is migrated. It has one writer. The source graph is not changed. No SQLite graph is migrated: there are only development graphs, which are discarded together with their buckets, or imported again.

**Before it writes:** Nothing may be at `<dir>`, not even an empty directory or a link (`target-exists`). Its parent must exist (`no-parent-directory`), and so must the source (`no-graph-directory`). `<dir>` must not be inside the source (`target-inside-source`), in iCloud Drive (`target-in-icloud`) or on a network drive (`target-on-network-drive`). [AGENT CHOICE: import-target] An empty directory isn't accepted either, since the import would replace it, and its permissions and attributes would be lost. [AGENT CHOICE: import-target] For a target in Documents, on the Desktop or in Downloads, it warns (`protected-folder`). [AGENT CHOICE: import-target] The import does not go with `--dry-run`. The graph is built beside `<dir>`, where no other process opens it, and is moved there when it is complete. An import that fails or is interrupted leaves nothing behind. Only a kill that no program can catch, or a loss of power, leaves a hidden directory `.<name>.importing<number>` beside `<dir>`. It is never used, and the next import to `<dir>` names it, so that the user can delete it. Blobs are stored before the transaction. Afterwards, `ge` says how many nodes, edges and data values it imported, and goes on as `ge <dir>` does.

**Times later than now.** No node can show a time later than the change that carries it, so an import with a clock that is behind would cut every later time to its own, for good. The log would keep the true times, but nothing in version 1 shows them. So the import asks if the source has a time later than now (`times-in-the-future`). It says what this device's clock shows, and names nodes with their times, both in local time, as `ge` shows times elsewhere. If the clock is wrong, the user sets it, and the import looks again. If the times are, those nodes show the moment of the import. `--cut-future-times` gives that answer without a question. [AGENT CHOICE: import-future-times] Naming the nodes only afterwards would be too late: with a clock that is years behind, they would be nearly all of them, in a change that can't be taken back once it is synced. [AGENT CHOICE: import-future-times] A clock that is behind goes unnoticed if the source has no later time, but then nothing is cut either.

**A source that changes meanwhile.** The import notes the name, size, modification date and inode of every file in the source before it reads the first one, and compares them again before it moves the graph into place. If a file was added, removed or changed, it stops (`source-changed`), names some of the files, and offers to look again, with the answers that the user gave. If the source looks damaged, it first looks whether it changed. [AGENT CHOICE: import-source-unchanged]

**Files that the import doesn't know** don't stop it. It leaves them out, and they stay with the old graph. It says nothing about them, whether `.gitignore`, `.git` or any other name. Only a conflict copy of iCloud (`<id> 2.data`, `<id> 2.json`) is named at the end: whether it is the same as the file without the number, differs from it, or is the only one. If it is the only one, the node arrives without this data. What belongs to a node but can't be read is asked about (`unreadable-files`): a placeholder of iCloud (`.<id>.json.icloud`, `.<id>.data.icloud`), which the user can download, and a directory, a broken link, a pipe, a socket or a device with the name of a data file. [AGENT CHOICE: import-edge-cases] One with the name of a node file is damage (`damaged-graph`). If a node file is missing and its placeholder or a conflict copy of it is there, the message on the damage names that too, since `fix` would remove the edges to that node: the download may cure the damage, or the copy may hold the node. A link that leads to a file counts as that file.

**What has no place in the new graph.** `import-dates`, `file-hashes`, and the year, month and day nodes of the date tree are not imported. If one of them is used for anything else, that has to be settled first (`nodes-left-out-in-use`). That is the case if it has data, or an edge that belongs neither to a valid time (see Times, below) nor to the hash index, and that doesn't come from `system-nodes` or `sequence-ids`. Year, month and day nodes that lead to no node any more are left out as well, and `ge` says how many. The same goes for a day or month that doesn't exist, such as February 30 or month 13: if it leads to nothing, it is left out, and otherwise it counts as in use. The year 0000 exists. If an edge makes a system node a year, month or day, and the node has another use as above, that edge has to go, and with it the times below it. Without another use, the times below it are kept like any others. The system node's own edges and data stay, unless it is one of those left out. A time that is spelled under such a node counts as a time, also where another label would have to be settled. Also in use is `import-urls` with a label that is not an http or https URL that can be split (see Where imported URLs are stored), such as one with a user name, and `file-hashes` with a label that isn't a SHA-512 hash in 128 hex digits. An edge from `system-nodes` that has the name of a system node that is directly under it in the new graph, and leads to another node, needs another name (`system-name-in-use`), since that name would then lead to two nodes, and `ge` couldn't create anything by that path. [AGENT CHOICE: left-out-nodes-in-use] A day that keeps its own id instead would look like the day itself, without saying which one it was. [AGENT CHOICE: left-out-nodes-in-use] An edge to `import-dates` or `file-hashes` is kept too, to a new, empty node, since Enter would otherwise drop something. [AGENT CHOICE: left-out-nodes-in-use]

**Questions before the import.** What the import can't carry over as it is, it settles only in the new graph, and the user chooses how. A list of what to change in the old graph first would be overwhelming. The source stays as it is, down to the modes and dates of its files. At a terminal, the import asks one question for each kind below, in this order, with the number of cases and up to two of them. The kinds from `system-node-data` on have only one fix, which loses nothing, so they share a question. [AGENT CHOICE: import-questions]

| What there is | Enter | Other answers |
|---|---|---|
| a file that iCloud hasn't downloaded (`unreadable-files`) | look again | import without it |
| data without permission to read (`data-not-imported`) | look again | import the node without data |
| a directory, a broken link or the like in place of data (`unreadable-files`) | look again | import the node without data |
| no program `file` (`no-file-type`) | look again | |
| nodes with times later than now (`times-in-the-future`) | look again | they show the moment of the import |
| data larger than 4 GiB (`blob-too-large`) | stop | import the node without data |
| a field in a node file that `ge` doesn't know (`unknown-fields`) | stop | leave it out |
| a system node that is in use and also a date, which gives times to nodes (`nodes-left-out-in-use`) | stop | leave out these times |
| data files and nodes without data whose names differ only in capitals, in several ways (`data-without-node`) | stop | decide on each, or leave them out |
| a data file whose name differs only in capitals from that of one node without data (`data-without-node`) | use it as the data of the node, as `ge` does on a file system that ignores capitals | decide on each, or leave them out |
| a node that is left out but in use (`nodes-left-out-in-use`) | keep its data and its other edges, in a new node | decide on each, or leave them out |
| data on a system node (`system-node-data`) | move it to a new node | |
| U+0000 in a label (`label-with-nul`) | take it out | |
| the name of a system node on an edge to another one (`system-name-in-use`) | add a number to the name | |
| a node with one of the fixed ids that node files don't use (`fixed-ids-in-use`) | give it a new id | |
| a day with a second date that doesn't exist (`nodes-left-out-in-use`) | use the other date | |
| a system node that is in use and also a date, which gives no times (`nodes-left-out-in-use`) | make it no date | |

- **Enter never drops anything,** so that it is safe to press it at every question. Where every answer would drop something, it stops the import or looks again, also where the other answer is the usual one. [AGENT CHOICE: import-questions]
- **Look again** reads the source once more, after the user downloaded a file, say, and keeps the answers so far. Where a command helps, the question has it.
- **Damage** comes first, since the rest can't be read reliably (`damaged-graph`). The import says what `fix` would add, rebuild or remove, and can do the same to what it has read. Enter stops. If `fix` couldn't repair everything, the import can only look again. [AGENT CHOICE: import-questions]
- **After the last question** it says what it will do, and asks once more. A source without any such case is imported without a question.
- `q`, Ctrl-C and the end of the input stop the import at any question. Nothing stays behind, and it says that nothing was changed (`import-stopped`).
- **Without a terminal** for its input, or if its messages go to a file, the import asks nothing. It refuses, with one line for each kind: how many there are, the code and one case. Since the questions depend on the graph, a script's answer could go to another question than the one it was meant for. [AGENT CHOICE: import-questions]

**New nodes.** All nodes that these fixes make hang from one new node, to which the origin leads by `migrated-nodes`, so that they don't clutter the origin. It is made only if it is needed, and is always a new one, also if the origin has such an edge already. The labels below it say where each node comes from, such as `from the day 2024-03-02`, `data of 000000000000` or `instead of <id>`, and several can be the same. [AGENT CHOICE: migrated-node-labels] A new node gets the edges from and to the node that it stands for. An edge between two nodes that are left out leads between their new nodes. For `import-urls`, only the edges that are no URLs move. A new node has the time of the import.

**The import is one change,** the first in the new graph's log. It is one operation with the import flag (see Operations: The import flag). An import whose operation would be larger than 512 MiB is refused (see Operations: Limits). It is the only writer of that flag. No other write adds a whole graph's facts again.

| In the node files | In the SQLite graph |
|---|---|
| nodes | the same ids, each with an add-node |
| data | set-data, with inline content up to 1 KiB, and otherwise blobs. Its time is unknown |
| the type of each data file | a member edge from the node of that type |
| each distinct label text, after NFC | one plain label, with its membership edge and text. Labels may be of any length. Labels that are the same after NFC become one |
| a text of the hierarchy | the hierarchy's plain label, which the import writes first |
| `favorites`, `worse` and `description` edges | the same edges with the system labels |
| `""` edges out of tag nodes, type nodes, extension nodes, and favorites and worse list nodes | the same edges with the member label |
| other edges out of tag nodes and favorites and worse list nodes | the same edges with their labels, and a member edge beside them (see below) |
| other `""` edges | edges with the plain label of the empty text |
| edges under `import-urls` | the new shape (see Where imported URLs are stored). http and https URLs go under `https`, so links to the same address become one |
| `file-hashes` and its edges | not imported |
| the date tree and `import-dates` | times (below), and not imported |
| other edges | the same edges, with plain labels and no times |

It also writes the system nodes, the hierarchy, and the index entries of the system labels that have one.

**Times.** In node files, a time of a node `n` is a chain of edges `import-dates -YYYY-> y -MM-> m -DD-> d -HH:MM:SS.ffffffffffff-> n`, in UTC. `import-dates` is `S00KkOYoVpFu`, and the hash index, `file-hashes`, is `AhQufiPzgyRf`. The labels have 4, 2 and 2 digits, then a time of day with 12 digits after the point. A chain counts only if its four labels have these shapes and give a valid date and time. A node's creation time is its earliest time in the date tree. It is carried by the time field of the add-node (see Operations). The import writes one add-node for each time that the tree has for a node, rounded down to whole milliseconds, with counter 0, and only one for times that are then equal. The latest so becomes the modification time, and lists show the same date as before, unless it was in the future. A node that has no time in the tree gets no time. Its add-node has no time field, and the import flag keeps the operation's clock out of its times. Edges have no times, and imported data has an unknown one. A time that is later than its operation is handled as in Merge semantics.

The import uses no dates of the graph's files, neither of the node files nor of the data files. A node without a time in the date tree stays without one, since the dates of these files often say when a program copied them.

The import converts the date tree before it creates plain labels, so its time texts become neither labels nor nodes. `import-dates` is removed completely, so nothing can stay under it.

**What the import says at the end.** First it says what it imported. Then comes what the user should look at, or that nothing needs them: data files of no node, conflict copies of iCloud that differ from the original or are the only one, edges that no longer give a tag, and tags without a name. Up to 20 cases of each are listed, and otherwise the first ten and how many more there are. Last comes what changed: what was settled, `migrated-nodes` with its id, and what looks different but needs nothing. Of these, up to three cases of a kind are listed, and otherwise only their number. If there is more, all of it is in a file beside the new graph, `<dir>.import.txt` or the first free name with a number, whose path it prints. [AGENT CHOICE: import-report] Listing everything could be thousands of lines, which would hide what matters. The new graph's own directory is no place for such a file, and nobody would look into `ge`'s data directory. [AGENT CHOICE: import-report] The file also says: [AGENT CHOICE: import-report]

- the data files that have Finder tags or other extended attributes that a user sets, with their number: these aren't imported, and stay with the old files;
- how many member edges it added for edges with labels of their own (see Tags through a named edge below); the count of imported edges leaves these out;
- the edges that gave a node a tag or a place in a list, which it doesn't have any more (see there). Those with a system label, such as from a tag to its own favorites list, are no loss, since the list was never meant to have the tag. Only their number is said on the screen;
- the conflict copies with the same content as the original, which the user can delete (on the screen, only their number);
- the data files whose extension belongs to several types, of which the import used the first (`several-types`);
- how many links became one with another, and how many links from `system-nodes` and `sequence-ids` to nodes of the date tree, to `import-dates` and to `file-hashes` were left out;
- how many times of nodes that aren't imported themselves were left out, such as the time at which the old `ge` created the node of a day.

**Tags through a named edge.** In a node-file graph, any edge from a tag gives the node the tag, and only the member label does in the new graph. So where a tag node leads to a node only by edges with labels of their own, the import adds a member edge, and keeps the named ones. The same goes for favorites and worse lists. [AGENT CHOICE: import-edge-cases] So no node loses a tag or its place in a list, except in these cases. The import adds no edge for one that gets a system label, such as `description`, none out of `import-urls`, whose edges are addresses, and none out of `tags` itself, also if that node is a tag or a list, since the new graph would show a tag without a name. [AGENT CHOICE: import-edge-cases] If `sequence-ids` is a tag, it gets none either, since `ge` doesn't count it as a tag in node-file graphs. As a favorites or worse list, it does. [AGENT CHOICE: import-edge-cases] Where a node loses a tag or its place in a list in one of these cases, the import names the edge at the end. [AGENT CHOICE: import-edge-cases] The added edge has the import flag, like the others.

**Types.** The import writes a type for every data file that has none yet (see Who writes types), as a member edge like the user's own. A member edge that the import itself adds for a tag or a list (see Tags through a named edge) doesn't count as a type here, since nobody has said that the file is of that type. [AGENT CHOICE: import-edge-cases] Since the type's edge has the import flag, no file shows as modified for it. Any label of an edge into a file counts as a name that it came with, since node files don't say which edges came from an import. If their extensions give several types, the first label in code point order counts. If the type of a file can't be found (`no-file-type`) or its data can't be read after all (`data-not-imported`), the import stops. A data file whose node has no node file isn't imported. The import names it at the end (`data-without-node`), and it stays in the old graph's directory. A node with one of the fixed ids that the old graph doesn't use itself needs another id, since it would otherwise become a system node. An edge without a text that leads out of `file-extensions` names no extension, and is imported like any other edge. [AGENT CHOICE: import-edge-cases]

Edges that are already under `mime-types` or `file-extensions` are imported like any others.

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

Node-file graphs have no `labels` or `plain-labels`. The names mean nothing there, so `mk %system-nodes/labels/a` makes ordinary nodes, as with any other name, and an import then gives them other names (see Importing node files). A virtual label id used as a node (`cd`, `rmnf`, `mg`, or a search for the edges it labels) is refused, with a note that the graph stores labels as text. Readers of node-file graphs count `""` as membership. In the app, a node whose file can't be read counts as unavailable. A screen that can do without it is shown, and a missing child has no time rather than one that never loads.