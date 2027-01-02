# Imports, types and migration

How the commands behave is in [the manual](../../cli/docs/sqlite-graphs.md).

## URL imports

A URL import is part of the change of the command that names it, so a command that fails leaves nothing of it in the log. On a node-file graph it is a change of its own and stays. That doesn't change. [AGENT CHOICE: node-file-url-imports]

Questions and downloads come before the transaction, so that no transaction waits for the user or the network.

A new session downloads a URL again, since reusing the earlier import is opt-in: the user names its node by the ordinary path from `@import-urls`. A directive around the URL would add a word to the language for what a path does already. [AGENT CHOICE: url-reuse-opt-in]

### Where imported URLs are stored

```
@import-urls -https-> H -i.pximg.net-> D -img-original/…/123_p0.png-> node
```

- **The scheme** comes first, so that others such as ssh and ftp can be added. `H` is a system node with a fixed id, one for each scheme the program knows. The node labelled `https` holds both http and https URLs.
- **The domain** is in lowercase, with the port if the URL has one. As typed, one domain could get several nodes. [AGENT CHOICE: domain-in-lowercase] Twin domain nodes are handled like plain-label twins.
- **The rest of the URL** is one label, exactly as the user typed it but for the normalization to NFC, with the query string and the fragment. A rewritten URL, such as one whose `//` in the path became `/`, is another URL (RFC 3986), and its download can fail. A node for each part of the path would add about 28,000 nodes to the owner's graph.
- **The split:** the domain ends at the first `/`, `?` or `#`, and a slash right after it belongs to neither part. So `https://a.com?q=1` and `https://a.com/?q=1` both have the rest `?q=1`. [AGENT CHOICE: url-root-and-user-names]
- **A URL with a user name or password is refused.** Storing the user name would put passwords into listings and into the history for good, and dropping it would store a URL that doesn't download again. [AGENT CHOICE: url-root-and-user-names]

If the content of a URL changed, a new import keeps the old edge beside the new one, so that the URL leads to everything that it has served.

## Directory imports

The creation time of a new node is the creation date of its file or folder. The add-node also records the modification date, which nothing shows (see Operations: Add node).

An import never opens a database file of the open graph (see Local database: Only SQLite opens the files of an open database).

## Reusing a node with the same content

An import that finds its content in the graph uses that node instead of a new one:

- **The same place comes first:** the node that the edge leads to already. Otherwise a URL that is downloaded again could get a second edge, to another node with that content. [AGENT CHOICE: same-place-first]
- **Elsewhere, the node must also have the type** that the import finds. So if a user replaced the type of a text by hand, the same text from another place gets a new node.
- **A label is never taken for a file,** nor is a node that holds a label's name or a system node, even if the user gave it a type. [AGENT CHOICE: labels-without-types] Otherwise a file that contains only `TODO` would become the node of that label.
- **Small files are shared like large ones,** also with a note that has the same text. Editing it in one place changes the other.
- Two devices that import a file at the same time may leave two nodes with the same content. This is accepted.

## Media types and file extensions

Types and extensions are ordinary edges. They belong to the node, not to a version of its data, and the operation format knows nothing of them.

```
@mime-types -image-> K -jpeg-> T -.-> file
@file-extensions -jpg-> T
@file-extensions -jpeg-> T
text/x-script.python -kind-of-> text/plain
```

- **`T` is the type itself,** one node, and the trees are names for it. So the names can't disagree, and a file is linked to its type once.
- `K` and `T` are ordinary nodes with random ids. The labels are plain labels, and membership is the member label, as for tags.
- Only this shape counts. A member of a node directly under `mime-types` has no type. [AGENT CHOICE: types-as-tags]
- A file can have several types, a type several extensions, and an extension several types: `ts` leads to TypeScript and to a kind of video. A node without a type is no fault: its type is not stated.
- **The extension that a file came with** stays only in the name on the edge that leads to it. [AGENT CHOICE: type-relationships]
- **The system label `kind-of`** leads from a type to a more general one. [AGENT CHOICE: type-relationships] Every file of the one type can also be read as the other. A type can be a kind of several others, and the relationship passes on.
- **A file is a member of its own type only,** not of the more general ones. So `@mime-types/text/plain/.` doesn't list Python files.
- **A variant is a type of its own.** To tell `.jpeg` files apart, a user makes a node `V` with `V -kind-of-> T`, moves the extension `jpeg` to it, and puts it under `@mime-types/image/jpeg` beside `T`. So of several nodes there, a writer uses the one that isn't a kind of another. [AGENT CHOICE: type-relationships]
- Two devices that each use a new type for the first time create twins. A writer uses the first by id in code point order.
- Programs look for types in lowercase and without parameters, and for extensions in lowercase and without the dot. What the user sets by hand is stored as typed, like a tag. [AGENT CHOICE: types-as-tags] Text is taken to be UTF-8.

**Where the types come from.** `shared/file-types.json` holds the types that the programs know. It should be complete before the migration, since a type node that exists never gets what is added to the table later. A program that makes a type node writes its names and relationships in the same change. After that, the graph counts, and no program puts back what the user removed. For a type without a node, the table counts for its own edges, so that a type is judged the same just before and just after its node is made. [AGENT CHOICE: type-relationships]

### Text without a final newline

`text/noeol` is the type of text that doesn't end in a newline. The user can give it to any text, and no program finds it from the content.

- Labels and nodes that hold a label's name count as `text/noeol` without an edge. [AGENT CHOICE: labels-without-types] That labels have this type is the owner's decision, and only that they have it without an edge is the agents' choice.
- For data of this type, `vi` drops the newline that an editor adds at the end. It never does so if the data ended in one before, or if the content isn't UTF-8 text without U+0000: in UTF-16, say, that byte can be half of a character. All other data is stored exactly as the editor saved it.

### Who writes types

**Whoever first gives a node its data also writes its type,** in the same change. [AGENT CHOICE: type-with-first-data] A program that finds a type only to show some data never stores it.

- **Labels, nodes that hold a label's name and system nodes get no type edge.** The list of texts would be mostly labels. [AGENT CHOICE: labels-without-types]
- A node that gets its first data from `sd` or `swd` stays without a type, since its content may not be on the device. [AGENT CHOICE: type-with-first-data]
- If the user has made a type node a tag as well, every file that gets this type has the tag too. That follows from types being tags, and no program prevents it.

### How a type is found

The content says what kind of file it is, and the extension says which one exactly. What a server says doesn't count. [AGENT CHOICE: types-and-extensions-together] The [shared vectors](../storage-sync-vectors/README.md) have the cases. The reasons behind them:

- An extension counts only if its type fits the content. For a web page, only kinds of HTML do, since a page about `README.md` isn't Markdown.
- Text fits every kind of text but a list of URLs, so a guess about text never contradicts another kind of text. A ZIP fits Word's type, and a Word file fits that of ZIP. Content that `file` doesn't recognize never corrects a type that is stored. When a type is first found, such content fits every type but those of text, so a file `a.txt` of unknown bytes isn't text.
- `file` takes notes with a few commas for CSV, and a note that starts with a date for mail, so those two types need the extension.
- **Markdown** can only be guessed, since nearly every text is valid Markdown. The owner asked for a best effort. One sign of it alone would make Markdown of shell comments and of plain lists, so it takes two different ones. [AGENT CHOICE: markdown-detection] The extension comes first, since texts of other kinds, such as many YAML files, have such signs too. [AGENT CHOICE: markdown-detection]

**If two programs or versions name a kind differently,** new files go under the new name, and nothing that is stored changes. The same file from another place then becomes a second node. `mg` on the two type nodes makes them one type with both names. [AGENT CHOICE: type-detection-on-two-platforms]

### Reading types

- Of several types, a program uses the first that it can show, in its own order of preference. A stored mark for the preferred one would be one more thing to keep up to date, and programs differ in what they can show anyway. [AGENT CHOICE: choosing-among-types]
- When the app shows an image or gives it to another program, what the content is counts more than the stated type, since an image can be told by its content. For all else only the stated type counts, since the content of a text doesn't say which kind of text it is. `ge`'s `vi` names the file for the editor by the stated type, also for an image, and by the content if none is stated. The stated type is also all there is of data that has not been downloaded. A reader corrects nothing.
- Opening a node in the app downloads its data only up to 20 MB, on every kind of connection. A limit for mobile data only would be a second rule. The 20 MB are an estimate. [AGENT CHOICE: downloads-on-opening]
- **Other programs never get a blob's path,** only a copy, since a program that saves over the file destroys the data.

### When a file changes

A command of `ge` that sets a node's data corrects its types in the same change, but only where the content leaves no doubt. A type that contradicted the old content too was set by the user, and stays. If `ge` can't tell what the old content was, it corrects nothing. [AGENT CHOICE: types-and-extensions-together]

`ge check-types` finds what this misses: content that wasn't on the device, edits in the app, and changes that two devices made at once. It only lists. Its exit code is 0 all the same, since a type that doesn't fit is no damage. [AGENT CHOICE: check-types]

## Importing node files

`ge --import-node-files <src.g> <dir>` makes a new SQLite graph from a node-file graph. This is also how the owner's graph is migrated. No SQLite graph is migrated: there are only development graphs, which are discarded together with their buckets, or imported again.

**What must hold for the data:**

- The source is never changed, down to the modes and dates of its files.
- The new graph appears at `<dir>` only when it is complete.
- Nothing may be at `<dir>` before, not even an empty directory: the import would replace it, and its permissions and attributes would be lost. [AGENT CHOICE: import-target]
- If the source changes meanwhile, the import stops. [AGENT CHOICE: import-source-unchanged]
- What belongs to a node and can't be read is asked about. [AGENT CHOICE: import-edge-cases]
- Conflict copies of iCloud and data files without a node stay with the old files, and the import names them at the end. So do Finder tags and other attributes that a user sets. [AGENT CHOICE: import-report]
- If two devices changed a file at once, iCloud can keep one version as the file and the others where no directory shows them. The import takes the file, and names those with other versions at the end, since the old graph may never be opened again. It also names the files for which it got no answer, since the system says of what isn't there, or is no file, that there are no other versions. [AGENT CHOICE: import-report]

**Times later than now.** No node can show a time later than the change that carries it, so an import with a clock that is behind would cut every later time to its own, for good. The log would keep the true times, but nothing in version 1 shows them. So the import asks first. Naming the nodes only afterwards would be too late: with a clock that is years behind, they would be nearly all of them, in a change that can't be taken back once it is synced. [AGENT CHOICE: import-future-times] A clock that is behind goes unnoticed if the source has no later time, but then nothing is cut either.

**Questions before the import.** What can't be carried over as it is gets settled only in the new graph, and the user chooses how. A list of what to change in the old graph first would be overwhelming.

- **Enter never drops anything,** so that it is safe to press it at every question. Where every answer would drop something, it stops the import or looks at the source again, also where the other answer is the usual one. [AGENT CHOICE: import-questions]
- **A file whose newest version is only in iCloud is asked about before it is read.** That goes for a file whose content the system took off the device, and for one that has an old content here while the device knows of a newer one, which an import would otherwise take without a word. Reading the first would download it without a word, or fail where the system lets a terminal's programs download nothing. So the import also has the system download nothing for it, and looks at the graph again if reading fails after macOS took a content away meanwhile. Apple's manual promises that for files that a program reads itself, and says nothing of coordinated reads, so the import asks for these without a download. Where the system doesn't say whether there is a newer version, the import takes what is here and names these files at the end: to stop there would keep a graph whose files are all the newest from being imported. If the disk is full, the import stops and says so instead of looking again: macOS takes files away to make room, and downloading them again would only fill it again. If it is a node file, the import can only look again, since what others say of the node would be damage without it. [AGENT CHOICE: import-questions]
- **A node without a data file is asked about if `file-hashes` has a hash for it.** Its file may still be on its way from the device that added it, which this device can't know: there isn't even a placeholder. Otherwise the import would leave the data out without a word. [AGENT CHOICE: import-missing-data]
  - The hash stays when `ge` removes the data, or moves it to another node, and an import that was stopped can leave one too. So the question says that such a node can go without data. The newest nodes come first: if data was removed from many nodes long ago, the ones that may be missing would be lost among them. [AGENT CHOICE: import-missing-data]
  - If iCloud left only a conflict copy of the data file (`<id> 2.data`), the question names it, since that is probably the data. The import doesn't take it by itself: the file may have been removed on purpose. [AGENT CHOICE: import-missing-data]
  - It compares no content with the hash, since an edit with `vi` leaves the old one. Data that never had a hash, such as a text written with `vi`, can be missing unnoticed. [AGENT CHOICE: import-missing-data]
- **Damage comes before the other questions,** since the rest can't be read reliably. [AGENT CHOICE: import-questions] If a node file is missing and a placeholder of iCloud or a conflict copy of it is there, the question names that too, since the repair would remove the edges to a node that the file may still hold. If a file with a problem was changed on several devices at once, the question says so, since that likely caused it and the import takes only one version. A conflict copy with the same content doesn't count: nothing that is missing can be in it. It asks the system only about these files, since asking about all can take minutes. [AGENT CHOICE: import-questions]
- **Changes that this device hasn't heard of leave no trace** on it, unless only some of the files of an edit have arrived: then it looks like damage. So the import warns of a source that a cloud service syncs, for which it asks the system and doesn't only look at the path, since iCloud can also sync Documents and the Desktop. And the question about damage says that what is missing may still be coming. [AGENT CHOICE: import-questions]
- **An answer holds only for exactly the cases that its question had,** also if the graph changed and the import looked at it again: the user hasn't seen any others. [AGENT CHOICE: import-questions]
- **Without a terminal** the import refuses instead of asking. The questions depend on the graph, so a script's answer could go to another question than the one it was meant for. [AGENT CHOICE: import-questions]

**What has no place in the new graph.** The date tree and `file-hashes` are not imported. What else hangs on their nodes goes to a new node, unless the user drops it. A day that kept its own id instead would look like the day itself, without saying which one it was. [AGENT CHOICE: left-out-nodes-in-use] If the day has a creation time, the new node was created then too, and modified at the import, so that it doesn't look like something new. [AGENT CHOICE: creation-of-new-nodes] The new nodes hang from one node, to which the origin leads by `migrated-nodes`, so that they don't clutter the origin. The labels below it say where each comes from. [AGENT CHOICE: migrated-node-labels] A node with one of the fixed ids that node files don't use gets a new id, since it would otherwise become a system node.

**The import is one change,** the first in the new graph's log. It is one operation with the import flag, and the only writer of that flag (see Operations: The import flag).

**What it writes.** Nodes keep their ids. `formalization/import/rules.py`, a second implementation, has the rules for every kind of edge. These have reasons that it doesn't show:

- **Times** come only from the date tree. It can have several for a node, and each becomes an add-node, so that the earliest is the creation time, the latest is the modification time, and lists show the same date as before. A node without one gets none: the dates of the graph's files often say when a program copied them. Edges have no times, and data has an unknown one.
- **Tags through a named edge.** In a node-file graph, any edge from a tag gives the node the tag, and only the member label does in the new graph. So where a tag leads to a node only by edges with labels of their own, the import adds a member edge beside them, also for favorites and worse lists. [AGENT CHOICE: import-edge-cases] It adds none out of `import-urls`, whose edges are addresses, and none out of `tags` itself, since the new graph would show a tag without a name. Where a node loses a tag or its place in a list by an exception, the import names the edge. [AGENT CHOICE: import-edge-cases]
- **Types.** Every data file without a type gets one. A member edge that the import adds for a tag doesn't count as one, since nobody has said that the file is of that type. [AGENT CHOICE: import-edge-cases] Any label of an edge into a file counts as a name that it came with, since node files don't say which edges came from an import.
- **Empty labels** become the member label only where they mean membership: out of tags, types, extensions, and favorites and worse lists.

**The report at the end** shows a few cases of each kind, since a full list could be thousands of lines, which would hide what matters. What the user chose to leave out is under what to look at, and not only said to have changed: the report is the last that the user reads before the old graph is put away. [AGENT CHOICE: import-report] The whole report is in a file beside the new graph, in the same order: among everything else, nobody would find there what the terminal named only in part. [AGENT CHOICE: import-report] The graph's own directory is no place for such a file, and nobody would look into `ge`'s data directory. [AGENT CHOICE: import-report] A file that is there is never replaced, since the graph that it is about may have been moved elsewhere, and the end of the import says that it is from an earlier one. [AGENT CHOICE: import-report]

## Node-file graphs until the migration

Node-file graphs become a source for imports only, once the owner has migrated `~/iCloud Drive/pictures` (see Implementation plan: Gates). Until then, the CLI goes on editing them, with the date tree and `file-hashes`. A feature without an answer for node files is refused there.

Labels are text in node files:

| Label | Written as | Read as |
|---|---|---|
| `favorites`, `worse`, `description` | the same text | the system label |
| member | `""` | the plain label `""`, which counts as membership |
| `merged-into` | `"merged-into"` | a plain label, so a stub there is inert |
| `name`, and any other label that is not plain | refused | |
