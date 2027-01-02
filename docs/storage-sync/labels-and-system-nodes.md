# Labels and system nodes

Every edge label is a node (see Data model). This chapter says what kinds of label nodes there are, how a program finds, shows and creates them, and which system nodes every graph has. None of it is in the operation format: kinds, names and index entries are ordinary nodes, edges and data.

**Notation.** In this document, `@tags`, `@labels`, `@plain-labels`, `@import-urls`, `@mime-types` and `@file-extensions` stand for the system node of that name. They are not `ge` syntax (see Naming system nodes in `ge`). `P` is a plain label node, `S` a semantic label node, `L` any label node and `N` any node. Ids are shortened in examples.

## Kinds of labels

The kind and texts of a label are worked out from the current state at every read. Nothing records them on an edge, so nothing needs repair when an operation or a text arrives late, or when a text is edited.

- **Plain labels** are the default. Each edge can be renamed on its own. Plain labels with the same text count as one label.
- **Semantic labels** are shared by many edges and are renamed together. What makes a node a semantic label is being used as a label without being a plain label or a system label. Any node may label an edge, even one without a name.
- **System labels** have fixed ids that programs know.

Label nodes are ordinary nodes. They may have edges and data of their own, be walked to, and be linked to. For example, a plain label may carry a disambiguation that points to semantic labels it might mean. A node also exists by being the label of a live edge (see Merge semantics).

## Plain labels

A node `P` is a plain label exactly when the edge `(plain-labels, P, P)` is live. This is its **membership edge**, written `plain-labels -P-> P`. An edge `plain-labels -P-> R` with `R ≠ P` makes nothing a plain label.

- The text of a plain label is its node's data. `ls @plain-labels` lists each plain label by its own text, and `@plain-labels/foo` is the ordinary path that finds the plain labels with the text `foo`.
- The membership edge is not a use of the label. An unused plain label labels only its own membership edge, and listings of a label's uses leave that edge out.
- Writes under `@plain-labels` by path are refused, as other writes into system nodes are (`plain-labels-by-path`).
- Unused plain labels, such as a typing mistake whose edge was renamed, are kept.

**Same-text plain labels count as one label.** They are called **twins**. Whether two labels are twins is worked out from their current texts at every read, and nothing records it. They arise when two devices first use a text at the same time, while a text has not arrived, or from a merge of two graphs. Twins have the same data hash, and they are matched by it, without needing their content.

- A query for the text matches edges labelled by any of them, and a listing shows one label, unless it writes their ids (see Typing labels).
- A command that takes away an edge takes away every edge with the same source and sink whose label is a twin. It lists every live tag of each. A path that names one twin by its id acts only on that one.
- A writer uses the one with the smallest node id, in code point order.
- They are never merged automatically. `mg` folds them by hand (see Commands that rearrange facts: `mg` on labels). There is no separate command for it.

**The plain label for a text.** A writer that needs a plain label for a text does the following:

1. It converts the text to NFC (see Merge semantics). A text that contains U+0000 is refused (`label-with-nul`).
2. It finds the plain labels with the text's hash. If there are any, it uses the one with the smallest id.
3. If there is none, it creates a node with a random id. In the same change it writes the membership edge and a set-data with the text.

The membership edge and the text are written only for a new node: they only make sure that the plain label exists. A plain label is created only when the command is certain to write its edge, so a refused or ambiguous construction creates nothing.

**Editing a text.** `rn`, `mv` and similar commands never change a plain label's text. They move the edge to another plain label. But a user may edit the data of a plain label node with `vi`, which changes the text of every edge that uses that node. It does not change its twins, which from then on are labels with another text, and no longer its twins. Every index entry keyed by the node follows its new text. Concurrent edits are an ordinary data conflict, and until it is resolved the label is found by either text. So in `ge`, `rm x/a` also removes an edge whose label is in conflict between `a` and `b`, as the path finds it. The app shows such a label in a row of its own, and removing an edge there removes only edges whose labels have the same set of texts. [AGENT CHOICE: removing-conflicted-labels]

## Semantic labels

A semantic label is primarily its node id, not its name. Several semantic labels may share a name, such as "author", with different meanings. The meaning comes from the programs that know the label, or from a description attached to it.

- **Names** are nodes: `S -name-> N`, where `name` is the system label and `N`'s data is the text. Our commands and our app never make a plain label node a name. That would not be enough for names in several languages, and it would tie the name to whatever else is attached to the plain label. No program refuses one that a user makes by hand, and it is shown like any name.
- A label may have several names. The one shown is the first known name in code point order.
- Renaming a label means editing the data of its name node. Every edge that uses the label then shows the new name. Concurrent renames are a data conflict on the name node.
- **Names are only for display.** A name never makes a text find its node. Only an index entry does (see The label index). Finding nodes by name is what tags are for.
- Nothing stops a user from creating a second semantic label with an existing name.
- Semantic labels are made by hand with ordinary commands: create a node, give it a name node, index it if it should be found by typing, and use it. There is no `label new`, `label rename` or `label promote`.
- An edge adopts a semantic label through `rn`, like any other rename, for example `rn x/author author@S`. Use `at … rn` for several edges.
- If a user adds a name before the label's first name has arrived, the label has two names.

## The label index

The system node `labels` holds **index entries**. An entry `labels -K-> L` says that typing the text of the plain label `K` finds the label `L`. `K` is the entry's **key**.

- The index holds only semantic and system labels. Plain labels have no entries, since they are found by their own text. `ls @labels` is therefore a short list of the labels that can be typed by a text of their own.
- A reader counts an entry only when its key is a plain label whose data it knows (the hash is enough) and its sink is not a plain label. Keys that are twins count as one key.
- An index entry is not a use of its key.- If the sink is a stub, readers resolve it to its survivor with the rules for stub ids. They refuse at cycles and forks. The stub still counts as reappeared (see Commands that rearrange facts: Stubs).
- Any node may be indexed. It becomes a semantic label the first time it is used as a label.

**Writing entries.** Indexing needs no new command. `mk @labels/author/@S` indexes `S` under `author`, and `rm @labels/author/@S` removes the entry, from every twin of the key. Adding an entry is an explicit add.

A construction step out of `labels` resolves a bare text only to the plain label for that text, never to an indexed label. This is needed because an entry must be keyed by a plain label, and once `S` is indexed, a bare `author` would mean `S` itself. Any other write under `labels` is refused with a readable error: an entry whose key is not a plain label (`index-key-not-plain`), or whose sink is a plain label (`index-plain-sink`).

Concurrent changes to the index need no rules of their own. Indexing a label while another device un-indexes it leaves it indexed. If two devices index two labels under one text, a construction with that text is refused as ambiguous until the user removes an entry or merges the labels. An entry whose key was deleted concurrently has no effect.

## System nodes

System nodes are ordinary nodes with fixed ids. Each program has a table of them, which it needs in order to create them.

| System node | Id | Purpose |
|---|---|---|
| origin | `000000000000` | the graph's first node |
| `system-nodes` | `0daCJjMrQel8` | the root of the hierarchy |
| `tags` | `pbYxBO6fzBQV` | the tag nodes |
| `offline` | `00gephe9oQob` | the tag of what every device keeps (see [The tag `offline`](#the-tag-offline)) |
| `import-urls` | `a0fVkm0kR7KE` | URLs that were imported |
| `historical-special-nodes` | `3JJvxFUHGAA1` | nodes kept from earlier versions |
| `sequence-ids` | `VEfLhuTgZ88Z` | under `historical-special-nodes` |
| `system-edges` | `DuWkrVrjGKG6` | the system labels |
| `mime-types` | `927u9Xyky2pC` | the media types |
| `file-extensions` | `zsBuPkn5mh8F` | the file extensions |
| `labels` | `sbNe1A5z9tzK` | the label index |
| `plain-labels` | `zYrd5il95iVo` | the membership edges of plain labels |
| the system labels | below | |
| the scheme node `https` | `IEF5acK3lPYh` | one per URL scheme the program knows, under `import-urls` |
| the plain labels of the hierarchy | in the shared file | one per text in it |

[`shared/system-nodes.json`](../../shared/README.md) defines all of them: the nodes, the hierarchy, the plain labels that spell its names, which system labels are indexed, and the description of the member label. Every program takes its table from this file, so that all use the same ids and texts. The label `https` that leads to the scheme node is one of the hierarchy's plain labels, so it has a fixed id too.

A SQLite graph has no `import-dates` node and no `file-hashes` node. Node-file graphs keep both for as long as they can be edited.

**Creating them.** Every program makes sure that the system nodes, the hierarchy and the index entries (see System labels) exist: when it creates or opens a graph that it may write. These writes only make sure that something exists, so they write nothing that is already there. During maintenance, and when a program only looks at a graph without offering edits, such as a comparison or a dry run, opening writes nothing. `ge` offers edits, so it does this also if the command that follows only reads. `ge` looks for missing parts in a transaction that only reads, and adds them in a transaction of its own. A system node that was deleted is therefore repaired the next time a program opens the graph to write it. `ge` never deletes a system node with `rmnf`, and never merges one away.

**Programs refer to system nodes by id only.** No program finds a system node or a system label by its name or by a label's text, except where it looks up what the user typed. A text in the hierarchy therefore only decides what the user types and sees. Node files have no ids for labels, so there the texts stay (see Imports, types and migration: Node-file graphs until the migration).

**Data of system nodes.** `ge` and the app refuse to change the data of the nodes in the table above, the origin included, and of the member label's description. The plain labels of the hierarchy are labels like any other in this, so their texts can be edited.

- **Example.** The user opens the label `description` in `vi` and changes it to `note`. Typing `note` then finds the system label, and lists show `note`. Every description stays one, and `desc` goes on working. Typing `description` makes an ordinary label. As for any plain label, the user's own edges with that label show the new text too.
- **Two labels with one text.** If the user gives `description` the text `name`, a construction with `name` is refused as ambiguous until one of them is changed.
- **Programs never overwrite such a text.** When a program ensures a hierarchy label, it creates the node and its membership, and it sets the text only if the node has no current version. [AGENT CHOICE: hierarchy-texts] Setting it again would undo a rename of the user's, and two versions of a program with different texts for one id would each write theirs, which is a data conflict. [AGENT CHOICE: hierarchy-texts] The text that a program has for a fixed id never changes between its versions: a new text gets a new id. [AGENT CHOICE: hierarchy-texts]

If one of these nodes has data in a node-file graph, the origin included, an import moves the data to a new node (`system-node-data`, see Importing node files). [AGENT CHOICE: import-origin-data]

### System labels

| System label | Id | Written by | Meaning |
|---|---|---|---|
| `.`, called the member label here | `mdW7mzTB3E8C` | `tag`, and the app's tag, favorite and list writers | is in: from a tag node, list node, type node or extension node to a member |
| `name` | `wp5H8wIhlWDD` | the user, by hand | from a node to its name node |
| `description` | `qu1Rvx46g1Pn` | `desc` | from a node to its description |
| `favorites` | `OSUGVpQHVbat` | the app | from a parent to its favorites list node |
| `worse` | `1xBVwSoUx0oe` | the app | from a parent to its worse list node |
| `merged-into` | `4EaGEVNlNrqz` | `mg` | from a stub to its survivor |
| `kind-of` | `SsuIal8QeBGq` | programs that create type nodes, and the user | from a type to a more general one |

- A system label has no name node. The text it is shown by comes from the program's table, which maps its id to a string. `ge` and the app use the canonical name. If the label has keys in the index and the canonical name is no longer one of them, the user has renamed it. It is then shown by its first key in code point order. [AGENT CHOICE: hierarchy-texts]
- The member label is named `.`, and it has a description in every graph: `Membership: the node this edge leads to is in the node it comes from.` The description is an ordinary one, on a node with a fixed id (`kRexjxFKjOSg`), and programs create it with the system nodes. That node counts as a system node. [AGENT CHOICE: member-label-description] An edge that a user labels `member` has an ordinary label.
- Because `merged-into` is a system label, an edge that a user writes with the text `merged-into` never redirects anything, unless the user has indexed the system label under a text by hand.
- Every program ensures index entries for `name`, `description`, `favorites`, `worse` and `kind-of`, each keyed by the hierarchy's plain label for its name. A user who removes such an entry therefore finds it again later. The member label and `merged-into` get none, so typing `"."` or `merged-into` on a new edge makes an ordinary label. An entry that a user adds for them by hand works like any other.
- A program that doesn't know a system label, because a newer program added it, reads it like any other label that is not plain. It shows it by its index key, and the user can type that key. One without a key is shown as `*@N`. Nothing names an unknown system label by its edge in the hierarchy.
- System labels have no syntax of their own, apart from `.` for the member label. A label whose text is `.` is written `"."`. `*` means any edge, and `mk` never creates an edge for it. `.` is for creating or naming a child as a member. Queries for members can use either.
- As in any step, a bare text in a label position finds a system label only through its index entry. The names in the hierarchy play no part in it. [AGENT CHOICE: typing-system-labels]

### The hierarchy

`system-nodes` links directly to each other system node, with an edge labelled by its name. There are six exceptions: `system-edges` links to the system labels, `tags` links to `offline`, `historical-special-nodes` links to `sequence-ids`, `import-urls` links to the scheme nodes, the member label links to its description with `description`, and the hierarchy's own plain labels have only their membership edges.

The labels of these edges are plain labels with hard-coded ids. They count as system nodes, so they can't be deleted or merged away, but their texts can be edited. Each has its membership edge and its text. Their texts include `mime-types`, `file-extensions` and `https`.

The hierarchy is the first thing written in every graph, an imported one included. So an edge with one of its texts uses the hierarchy's plain label, and the text has no twin from the first day. If a twin arises later, the usual rules for twins apply, and the hierarchy's label has no precedence. [AGENT CHOICE: hierarchy-texts]

Searches that walk backwards from a node, such as the one that finds its tags, do not go through `plain-labels`, `labels` or the other large system nodes.

### The tag `offline`

The system node `offline` is also a tag. Every device keeps the files of what has this tag, unless the user turned that off for the device (see Blobs: Keeping nodes). One edge from `tags` makes it both a tag and a part of the hierarchy, so `#offline` is typed, listed and taken off like any other tag.

- **Only the node with this id counts,** since no program finds a system node by its name. [AGENT CHOICE: offline-by-id]
- **A graph that exists gets it** as it gets any system node that it lacks: the next time that a program which knows it opens the graph to write. Nothing is downloaded by that, since nothing has the tag yet.
- **A program that doesn't know it** sees an ordinary tag. It can tag nodes with it, and can also delete it or merge it into another system node, such as the origin. A newer program then adds the tag again, without the nodes that had it.
- **If the user has a tag named `offline` already,** it stays a node of its own. The two are read as one tag, as tag nodes of one name are, but only what hangs from the system node is kept. The user may have meant something else by theirs, and it can be many GB. [AGENT CHOICE: offline-by-id] What is tagged from then on goes to the system node, since writers use the first tag node by id. Its id begins with two zeros for that, which puts it before all but about one in 5,000 random ids. [AGENT CHOICE: offline-by-id] `mg #offline` merges the two, and then what had the old tag is kept too.
- **Merging and deleting.** Other nodes can be merged into it. A program that knows it refuses to merge it away or to delete it, as for any system node. If its edge from `tags` is removed, the next program that opens the graph adds it again. What is tagged stays kept meanwhile.
- **Renaming.** If `rn` gives that edge another label, the edge with the name `offline` comes back in the same way, and the tag has both names. The text of its label can be edited like that of any label in the hierarchy. Neither changes what is kept.
- **A tag that is tagged `#offline`** counts as a kept node like any other. So each node that has this tag stays with its own file, and what those nodes link to doesn't. [OPEN: what-offline-covers]

### Naming system nodes in `ge`

`ge` has two directives for system nodes: `%system-nodes` stands for the root of the hierarchy, and `%origin` for the origin. Each means the same as the node's id written with `@`, in every path and in both kinds of graphs. [AGENT CHOICE: directives-in-node-file-graphs] Where `ge` takes only an id and not a path, as in `!{@…}`, a directive is a parse error. Any other system node is an ordinary path from the root: `mk %system-nodes/labels/author/@S` indexes `S`. The names are the edges of the hierarchy itself, so the parser needs no table of them, and the paths follow the hierarchy if it changes. `#t` stays as the shorthand for a tag node. A system node can also always be written by its id. These documents write `@labels` and the like for the node, which `ge` doesn't read: a name after `@` can be the start of an id.

## Membership, tags, descriptions and lists

The **member label** says that a node is in something. Every writer writes it, and readers of SQLite graphs count only the member label as membership, so `x/.` finds every member. Other edges out of a tag node, a list node or a type node say something about that node itself, for example its description.

- **Tags.** `@tags -t-> T` links to the tag node `T`, and `T -.-> x` tags `x`. A tag's name is the label of the first edge, normally a plain label. Tag nodes of one name are read as one tag, and a writer uses the first by node id in code point order. `tag #t x` creates what is missing, then adds the member edge to `T` as `mk` would. The app trims white space from the start and end of tag names, and normalizes them to NFC. `ge` normalizes them too, but keeps white space that the user typed inside quotes. In the app, "Remove tag" in the menu of a row deletes the member edges from all tag nodes of that name.
- **Tags on an open node in the app.** Each tag has a row of its own, named `#name`, in the section Tags, which stands between the links and the backlinks. The row leads to the tag node. Two tag nodes of one name have a row each, and a tag node with several names has one row that shows them all. A swipe reveals the button that removes the tag, as on the rows of links. It deletes only the edge of this row.
- **Backlinks that are tags.** The backlinks leave out exactly the member edges that have a row under Tags. An edge from a tag node with any other label stays among the backlinks with its label. In a node-file graph, where every label counts as membership, only an edge without a label text is left out. [AGENT CHOICE: tags-among-backlinks]
- **Removing a link or a tag in the app.** On SQLite graphs, the menu of a row offers both, and a swipe on a row reveals the button that removes its link. The buttons say only "Remove", and their accessibility labels say what is removed. Only the submenu with the tags of a node is called "Remove tag", to tell it from "Remove" beside it. If nothing else leads to the node from the origin or a tag, as plain `gc` in `ge` counts it, the app asks first, and says that the node and its data stay in the graph. If the user has left the screen before the app knows, it says instead that nothing was removed. Removing the last link from a parent also takes the node out of that parent's favorites and worse lists. The app looks only at the node itself: where `gc` never lists the node, such as a type or a label, what can be reached only through it drops out of view without a question. [AGENT CHOICE: removing-links-in-the-app]
- **Deleting a node in the app.** Before it asks, the app counts the links that will be deleted with the node: those from and to it, and those between other nodes that it labels. The question says both numbers, and that they go on every device. The second matters most, since the screen of a label shows only the first, so a label that is used a thousand times looks like a nearly empty node. [AGENT CHOICE: deleting-nodes-in-the-app] Counting the nodes that nothing else leads to was rejected: it takes a walk through the graph for each, and `gc` in `ge` lists them later. [AGENT CHOICE: deleting-nodes-in-the-app]
- **A deleted node that is open in the app.** Its screen says that the node was deleted, whichever device deleted it, and offers no edits. Tagging it would make it again without its data. [AGENT CHOICE: deleting-nodes-in-the-app]
- **System labels in the app** don't look like labels that the user typed. The member label is shown as a symbol and the word "member", not as `.`. How the others look is an agent choice: each has a symbol and its name, in the secondary color. [AGENT CHOICE: system-labels-in-the-app]
- **Descriptions.** `desc` links the current node to a new node that holds the text, with the system label `description`.
- **Favorite and worse.** The app puts a child of a node in a **list node**, which the node links to with `favorites` or `worse`. It adds the member edge from the list node to the child as an explicit add. If there are several list nodes, it uses the first by node id in code point order. If there is none, it creates one with a random id. Taking a child out removes its member edges from every list node of that list. The list nodes are shown as ordinary child rows. A child must be a child of the parent before it is put in a list. Callers do this only for a child, and only debug builds assert it, because another device may remove the link at that moment.

## Typing labels

| Form | Meaning |
|---|---|
| `author`, `"a b"` | the plain labels with this text, and every label indexed under it |
| `author@N`, `"a b"@N` | the label node `N`, which must have this text |
| `*@N` | the label node `N`, whatever its text |
| `.` | the member label |
| `*` | any label |
| `regex:"…"` | any label with a text that matches |

A typed text is converted to NFC and hashed. Through the `data_hash` index (see Local database), its hash finds the plain labels with that text. Their index entries find the labels indexed under it. So a label is found, used and not duplicated even when its text is long and is not on this device. A name alone never matches, and neither does other data with the same hash.

**The texts of a label** are the text of a plain label, or the names and keys of any other label. For a system label that the program knows, they also include its text from the program's table (in `ge`, the canonical name). A plain label or a name whose data is in conflict has the text of each of its current versions.

- **`text@N`** is refused unless the text is one of the texts of `N`. It is mainly for choosing a plain label where the bare text would mean another label. A written id must exist, as anywhere in a path.
- **`*@N`** is written that way because `@N` alone in a step already tests the node. `*@N` (labelled by `N`) and `*/@N` (any edge to `N`) differ by only one character.
- **In a query,** a bare text matches every label found by it, of any kind. `*` and regexes test every label's texts, whether or not it is indexed. The member label's text is `.`, so `regex:"m"` doesn't find it and `regex:".*"` does. A query step `.` matches only the member label.
- **In a construction,** a step that must create an edge chooses its label from what the text finds. One label that is not plain is used, so `mk x/description` uses the system label. Several such labels are refused as ambiguous, with each listed as `text@N`. If there is none, the plain label for the text is used. Where the walk can follow an existing edge, it does, as in any construction.
- **A stub as a label** means the stub itself in a query. Creating an edge labelled by one is refused (see Commands that rearrange facts: Stubs).

**Completion** may scan the labels of the edges at a node, without an index of label texts. Nodes rarely have more than about 1,000 edges, and larger ones may take longer. A label whose text is not on the device is offered as `*@id`. It offers each label as a listing would write it, so one that isn't plain and isn't indexed is offered as `text@L`.

**Output can be typed back.** `ge` writes labels in a listing by these rules:

- The member label is written `.`. A plain label with the text `.` is written `"."`, and any other text that would not be read back is quoted.
- A plain label is shown by its text. If its texts are in conflict, the first in code point order is used. A system label that the program knows is shown as System labels says. Any other label is shown by its first name in code point order, otherwise by its first key, otherwise by its id.
- A label that is not plain is written bare only when the text it is shown by is one of its keys and no other label in the listing is shown by that text. Otherwise it is written `text@L`. A semantic label that is not indexed is therefore always written `text@L`.
- A plain label is written bare. The exception is when a label in the same listing is indexed under its text. Then the plain label is written `text@P`, since the bare text would mean the indexed label in a construction. `P` is the label node that the edge really uses, so edges that differ only in which twin labels them have a line each. Typed back, `text@P` selects only the label node `P`, never its twins.
- A label with no text to show is written `*@N`.
- Labels are sorted by the text they are shown by, in code point order, and then by label id and target id. Labels with no text come last. The app uses the same order, after any time it sorts by first. [AGENT CHOICE: label-listing-details]
- If a label's name is in conflict, `ge` writes the label with its id and adds one note that gives the versions and how to keep one on the name node. [AGENT CHOICE: label-listing-details]

When `mk` or `tag` creates a plain label, it prints `created 1 plain label` instead of the lines for the membership edge and index entry. `ls @S` shows a label's keys as its incoming edges from `labels`.

## Label texts on a device

Every device stores the text of every label, apart from texts that are long enough to be blobs. A text may have any length, and none is refused for its length. Writers include a text of at most 1 KiB inline in its set-data. A longer text is a blob, and is stored, encrypted and fetched like any node data (see Operations and Blobs). No separate table of label texts is kept: resolving the texts of 3,000 children takes 0.1 to 10 ms.

**Nothing waits for a label text by default.** Long texts are fetched when they are shown, and nothing pins them automatically. Pinning everything makes them available offline. A program that shows a label whose text is a missing blob wants the blob as a client does, shows the label by its id, and goes on. If no engine runs, the want stays for the next one. During maintenance, the program only notes that the text is missing.

Regex steps skip labels whose texts are missing or over 64 KiB, and say how many they skipped. If a command that changes the graph needs a single node or edge there, as `rn` does, and a step skipped a label, it refuses, since the skipped one could match too. The error says why, and names the ways out: the id, waiting for the texts, or `label-texts = skip` written out, which takes what matches among the labels that could be tested. Commands that take many go on with those that match. [AGENT CHOICE: skipped-label-and-single-target] A query can ask to download the missing texts and wait for them, so that its regex steps test every label. It is written `%override({label-texts = wait}, p)`, around the path or a part of it, and covers the labels that this part tests. Around the whole path it also covers display: the listing shows every text. If a text doesn't arrive within the time that a client waits for a file, or no engine runs, the command fails with the error of the wanted file, before it writes anything. The default is `label-texts = skip`. [AGENT CHOICE: label-text-wait-spelling]

**A label whose text or creation has not arrived.** Because operations of different devices arrive in any order, an edge can arrive before the operation that creates its label. A name node or its data can also arrive late. Until then:

- `ge` shows the label as `*@N`, and adds one note after the command's output on stderr: `the text of 2 labels is not on this device (label-text-missing)`. It adds `; it is being fetched` when an engine is fetching a wanted text, or `; no sync service is running` when a text is wanted and no engine runs. When the operation has not arrived, `ge` can't tell that from a label without a text. [AGENT CHOICE: listing-markers]
- The app shows the label's full node id, all 12 characters, in secondary grey and monospaced. Where the text can be fetched, it adds a cloud symbol until the text arrives. Showing the label already asks for the text, so there is nothing to tap. It shows the id and not the hash because the id is always known, even when only a use of the label has arrived, and because `*@N` takes it.
- Without a known hash, the label matches no typed text. If its hash is known and only its content is missing, it matches as usual. `*` matches it, and every command accepts it by id.
- Constructions aren't refused for it, unless a regex step on the way to a single target skipped a label (see above). `mk` goes ahead with a note when a step's source has labels whose text is unknown. It may create a second plain label with the same text, and the two count as one once the first one's text arrives.
- In a graph that isn't synced, also one that was synced before, `mk` doesn't give that note, because nothing can still arrive there. [AGENT CHOICE: unknown-label-text-note]
- A merge of a plain label with a label whose kind is not known yet is refused until its operations arrive.

**A text whose file is damaged or can't be read** counts as one that is missing, so it never stops a command that doesn't ask for the text itself. The label is shown by its id, typed text still finds it by its hash, and a regex step skips it. The note says why, with the path and the system's reason for a file that can't be read. A damaged file is fetched again like a missing one (see Blobs). One that can't be read isn't, since it is there. The same holds for a text in the database whose bytes don't give its hash: no download helps, so `ge` names the damage, and the app shows the label without the cloud symbol. Only `label-texts = wait` fails, and reading the label's data, as with `cat` or `vi`. A regex step that skips a label selects nothing by it. [AGENT CHOICE: unreadable-label-texts]

**Data that is not valid label text.** Label texts are ordinary data, so a label or name node may hold something else, for example a node that had data before it became a name. Data that is not valid UTF-8, or not in NFC, counts as no text. The label is shown as one whose text is missing (`*@N` in `ge`, the node id in the app), but without the note and without the cloud symbol. No typed text matches it, because the hash of a typed text is always that of its NFC bytes. A text over 64 KiB is shown in the same way, and programs don't read it to show a node, since a label's data can be a file of any size. Typed text still finds it, by its hash. [AGENT CHOICE: long-label-texts]

A command of `ge` that gives a plain label or a name node its data (`vi`, `text`, `sd`, `swd`, `split`, `mg`) stores text composed, and says so if that changed its bytes (`label-text-composed`). Text that looks right, such as a file name copied on a Mac, would otherwise make a label that no typed text finds. Only the text of a label, or the name of a node, is changed: all other data keeps the bytes that it was given, since a user may want to store a text in either form. Refusing the text of a label instead would leave the user with one that they can hardly type otherwise. Data that isn't UTF-8, or has U+0000 in it, stays as it is, since composing makes no typed text of it. [AGENT CHOICE: composing-label-data] So does text over 64 KiB that is copied from another node, which would have to be read for it. [AGENT CHOICE: composing-label-data] A node that becomes a label or a name later keeps its data, until `vi` saves it. [AGENT CHOICE: composing-label-data] The store itself checks none of this: the data of a label is data like any other to it, and the sync service must keep what another program wrote.

`vi` drops the final newline that an editor such as vim adds, but only for data of the type `text/noeol`, which labels have (see Imports, types and migration: Text without a final newline). Otherwise the first edit in such an editor would leave a label that no typed text finds. When `vi` or `text` gives a label data that isn't UTF-8, or a text with U+0000, `ge` stores it and warns that no typed text finds the label by it (`label-not-text`). [AGENT CHOICE: label-not-text]

Two programs may normalize a text differently if one of them doesn't know some of its characters yet. This is accepted: until that program is upgraded, it can show the label by its id, or make a second one, and nothing is lost. [AGENT CHOICE: nfc-unassigned-code-points] With one frozen Unicode version instead, both programs would ship their own tables for good, and newer characters would never be normalized. [AGENT CHOICE: nfc-unassigned-code-points] For characters that both know, they must agree, which the [shared vectors](../storage-sync-vectors/README.md#label-text-vectors) check.

## Deleting a label node

`rmnf` of a label node also removes every edge it labels. There is no further check, because `rmnf` already means that the user is certain.

- For a plain label, this includes the index entries that it keys. `rmnf` lists them: `un-indexed @S from author`. They are not moved to a twin. Indexing again takes one `mk`.
- Entries that point to the deleted label go with its other edges.
- `rmnf` of a stub deletes only the stub (see Commands that rearrange facts: Stubs).

**A concurrent use.** One device deletes a plain label while another device adds an edge that uses it. The edge survives, and so does the label node, but without its membership edge and its text. The edge shows as `*@P`. The log still holds the text. Until the edge is renamed, typing the text doesn't find it. This is accepted, with no extra writes when a label is used.