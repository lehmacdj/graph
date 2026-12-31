# Data conflicts in use

Merge semantics says what data versions are, and which are current. This chapter says how programs show, read and resolve them.

## What is a conflict

A node's data is **in conflict** when its current versions have two or more different contents. A content is a hash, or the deletion. The same content written concurrently is one value, and two deletions are no conflict. This is how a reader interprets the versions. It is not part of the format: every device stores all the current versions, and the next write replaces all those that its writer saw.

| Contents of the current versions | The node's data |
|---|---|
| none, or only the deletion | no data |
| one hash and no deletion | that content |
| two or more | in conflict between those contents |

A conflict is always shown with every content. No rule, such as taking the latest, resolves it silently. It stays a state of one node, and is never shown as several nodes.

## Naming and showing a version

**Names.** `^` and a prefix of the content's SHA-256 hash in hex name a version, such as `^3fa2c1`. `^deleted` names the deletion. A version is an argument of data commands, not part of the path language: a path names nodes. These names are the same on every device and in every list, and don't change when another version arrives.

`ge` prints 6 hex digits, or as many more as it needs to tell the node's contents apart. It accepts any prefix of at least one digit, in upper or lower case, that matches exactly one of the contents. Otherwise it fails with `no-such-version` or `ambiguous-version`, and lists the contents. On a node whose data is not in conflict, the name of its only content is accepted. [AGENT CHOICE: version-names]

**What is shown with a version:** the device's name, the time it was written, and its size. The name is shown by the rules in Devices and the directory. `ge` adds `(this device)` after its own device's name. The time is that of the version's operation, in local time. A version that restates another, when a conflict is resolved by choosing a version or in `split`, shows the device and time of the operation that restates it. If a time is ambiguous in the list, seconds are shown too, and the year is shown if it isn't the current one. `ge` reads names from its local table (see Local database), since it has neither credentials nor keys. The name is not in the operation, so a device that was renamed shows its new name on every version it wrote. Listing never downloads anything.

A version from the import shows the time of the import's operation, like any other version, although node times leave that time out. It can therefore look newer than an edit. An import's version is in a conflict only after a merge of two graphs that have the same node ids.

**Order.** Contents are listed by the earliest current version of each content, whose device and time are the ones shown: by its change's `(wall, counter, change id)` (see Identifiers and clocks), then by its index. A version that another one replaced doesn't count, also if it had the same content. This also decides which content is the oldest. It uses the change's own timestamp even if the import flag says that its clock counts for no node's times. So every device that has the same versions uses the same order. [AGENT CHOICE: version-order]

## `ge`

**A command that needs the data of a node whose data is in conflict fails** before it changes anything, unless it is given a version. The error lists the contents and says how to name one:

```
$ ge -e 'cd notes; vi'
the data of @1 is in conflict between 2 versions (data-conflict):
  ^3fa2c1  1.2 KB  Devins-MacBook-Pro (this device)  Oct 28 14:03  "Shopping: milk, eggs, …"
  ^9b07e2  1.3 KB  iPhone                            Oct 28 14:05  "Shopping: milk, bread, …"
open one with `at @1 vi ^3fa2c1`, keep one with `at @1 sd ^3fa2c1`, or give each its own node with `at @1 split`
```

Each of the commands names the node, since the prompt where the user pastes it is often at another one. There `split` would copy that node, and `sd ^deleted` could delete its data.

The quoted text is the start of the first line, if the content is UTF-8 text on this device. A deletion is listed as `^deleted  no data`. No command lists every node whose data is in conflict.

| Command | On a node whose data is in conflict |
|---|---|
| `cat`, `si`, `vi` | fail |
| `cat ^v`, `si ^v` | print that version, or show it as an image. `^deleted` is refused (`deleted-version`) |
| `vi ^v` | edits that version. `^deleted` starts empty. Saving resolves the conflict |
| `sd ^v`, `sd ^deleted` | resolve it. There is no separate command for this: `resolve` is the command for debugging paths |
| `sd p` | resolves it. It fails if the data of `p`'s node is in conflict |
| `swd p` | fails if the data of either node is in conflict |
| `split [^v]` | gives each other content its own node |
| `mg` | fails, with or without `--keep` |
| `rmnf` | goes ahead. Its deletion replaces every version |
| commands that only use edges and node ids | not affected |

`cat [^v]` prints the data of the current node unchanged. Like all output, it is written after the transaction ends. If a content is not on this device, the command fetches it through the sync engine, as for any data.

**`vi`** reads the data in one transaction, runs the editor, and writes in another. On a node in conflict, `vi ^v` first prints the versions that saving will replace, from the same read, since one can have arrived after the user last listed them. They are the ones that its set-data names. Its set-data replaces exactly the versions that it read before the editor started. A version that arrives meanwhile therefore stays, and `vi` says so after saving: `the data of @1 changed on iPhone while you edited it; it is now in conflict between 2 versions`. If the node was deleted or merged away meanwhile, what was saved is still its data, and nothing leads to it. `vi` says so, with the command that links the node again or finishes the merge. [AGENT CHOICE: edit-of-a-lost-node]

Saving data that has not changed writes nothing. The exception is saving one version of a conflict with `vi ^v`: it resolves the conflict even if the content is the same. Leaving the editor without saving writes nothing and resolves nothing. `ge` must therefore be able to tell whether the editor saved the file, even if its content is the same. If `vi` starts without a version on a node whose data is in conflict, it fails before it starts the editor. It never shows several versions in one file with conflict markers.

**Markers.** `ls` marks each target whose data is in conflict with `(data in conflict)` at the end of its line, after its tags. [AGENT CHOICE: listing-markers] Only the wording and the place are the agents' choice: that `ls` marks it is the owner's decision. `cd` to such a node warns once: `the data of @1 is in conflict between 2 versions; vi lists them`.

**A dry run** says which versions it would replace: `would set the data of @1 (12 bytes), replacing 2 versions`.

**Resolving** writes a version with the chosen content, or a deletion, that replaces every current version the writer saw. It needs no download. It must not only kill the other versions: if two devices then chose differently, each would kill the other's choice, and no data would be left. With a new version on each device, the two choices are in conflict again. If two devices choose the same content, there is one value. If one device resolves the conflict while another edits a version, the result and the edit are in conflict.

Names and plain label texts in conflict match any of their texts (see Labels and system nodes). Resolve them on the name node or the plain label, as for any other data. Node-file graphs have no versions. `split` and every version name but `^deleted` are refused there (`no-versions-on-node-files`).

## The app

A node screen shows a conflict in place of the data, under the heading "Conflicting versions". Each content has a row with its device, time and size, and a preview: the first lines of a text, or a thumbnail of an image that is on the device. A tap shows the whole version, and downloads it if needed. A deletion's row reads, for example, "Deleted on iPhone, Oct 28 14:05". The actions are: [AGENT CHOICE: app-conflict-screen]

- **Keep this version**, on each row. For a deletion it is called **Delete the data**. [AGENT CHOICE: app-conflict-screen]
- **Keep both**, or **Keep all** if there are more than two, when at least two contents are not deletions. This is `split`, with the oldest content that is not a deletion kept. [AGENT CHOICE: app-conflict-screen]

A child whose data is in conflict has a badge on its row. [AGENT CHOICE: app-conflict-screen] If a label's name is in conflict, it also has a badge, and its screen shows the versions of the name node with the same actions. [AGENT CHOICE: app-conflict-screen] The app has no screen that lists every conflict, as no command lists them. [AGENT CHOICE: app-conflict-screen]

Keeping a version replaces exactly the versions that the screen showed. If another version arrived after the screen was drawn, it stays, and the screen then shows it. Nothing that the user didn't see is dropped. Deleting a node whose data is in conflict goes ahead, as `rmnf` does. The node's screen refreshes when a version arrives or is replaced.

## Nodes that dropped out of view

Concurrent changes can leave a node that a user can't walk to:

- One device deletes a node while another edits its data, or adds an edge out of it. The node still exists, but the deletion removed the edges that led to it.
- Two devices each move a node under the other one. Each node then has an edge only from the other (see Commands that rearrange facts).

Nothing repairs this, and no notice is stored. A notice stored with the deletion would miss the nodes that only a new edge keeps. Garbage collection finds them all, and also the nodes that were moved under each other.

## Garbage collection

Garbage collection finds the nodes that the origin doesn't lead to. It only lists them. The user deletes them with `rmnf`, or links them again. A list walks the whole graph, so it is made only when the user asks.

The nodes are in three groups, by what still leads to them:

1. neither the origin nor any system node;
2. `import-urls` or another system node, but not `tags`;
3. `tags`, possibly along with the above.

A node counts as reached if a path of any length leads to it. That includes the edge from a type or an extension to its file, so a file is hardly ever in the first group. The walk from the origin stops at `tags`, which the hierarchy links to. Otherwise every tagged node would count as reached from the origin. A walk from a system node stops at the origin and at `tags`. Otherwise everything would count as reached from a system node. So two folders that were moved into each other are in the first group, unless something in one of them has a tag or an import URL and links back to the folder. `gc` in `ge` lists the first two groups, each under its own heading, and `--tagged` adds the third. [AGENT CHOICE: gc-options]

It leaves out system nodes, labels (every node that labels an edge) with their names and descriptions, and the nodes that make up the trees of tags, types, extensions and import URLs. Deleting one of those would untag or untype its members. It also leaves out the stubs of merges, if they have one redirect and no other live edge or data, since those are unreachable on purpose. A deletion that `mg` left on the stub doesn't count as data. [AGENT CHOICE: gc-leaves-out]

**Accident or intention.** An operation names the tags that it removes or replaces, but not the other changes that its writer had seen. A part of the graph can also be cut off on purpose. So the list can't say in general whether a node was cut off by accident. Some cases show in the current state. A deletion or a merge removes every node tag that its writer saw, so a node that still exists without a node tag was usually deleted or merged on one device while another used it. In rare cases, its creation hasn't arrived yet. The list shows these nodes separately in each group, as deleted or merged but still in use. It includes stubs that have reappeared. [AGENT CHOICE: gc-deleted-but-kept]