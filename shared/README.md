# Shared definitions

Data that every implementation of the graph uses. Read it from here instead of copying it into code. The source of SQLite is here too, in [`sqlite/`](sqlite/README.md).

## `system-nodes.json`

The system nodes, as [Labels and system nodes](../docs/storage-sync-next/labels-and-system-nodes.md#system-nodes) describes them.

- `nodes`: each system node's `id` and canonical `name`. `parent` names the node that links to it in the hierarchy, with an edge labelled by its name. The root has none.
  - `systemLabel`: it is a label that programs write. `system-edges` holds these labels.
  - `indexed`: programs keep an entry for it in the label index, so typing its name finds it.
  - `description`: the `id` and `text` of a node that describes it. Programs create that node and link to it with the system label `description`.
  - `nodeFilesOnly`: it exists only in node-file graphs. SQLite graphs don't have it. Nothing marks the nodes that only SQLite graphs have, such as `labels` and `system-edges`: programs don't read this file for node-file graphs, whose system nodes stay as they are.
- `plainLabels`: the plain labels that spell the names in the hierarchy of a SQLite graph.

An id never changes its meaning or its text. A new name gets a new id.

## `sync-problems.json`

Cases of what is wrong with syncing a graph, and how the programs say it ([Commands and configuration](../docs/storage-sync-next/commands-and-configuration.md)). `ge`'s warnings when it opens a graph, `ge sync status` and the app's status have the same words, and the tests of both implementations check them against these cases. The programs don't read this file.

- `directory`: that of the graph in every case. Times are in UTC.
- `now`: when the programs look, in every case.
- `cases`: each with a `state` and the `warnings` that it gives, in this order. `app` is what the app says on a Mac: on iOS it leaves out how to start the sync service, which isn't there. What a state leaves out is false, nothing or zero, but `isSynced` is true. An `unsent` of 100000 means that many or more, since the programs count no further.
  - `place` and `configured`: the places that the graph's database and its configuration entry name, if the case is about them. `origin`: that of the entry, as the file has it.
  - `kind`: `repair` for what someone has to do something about, which the app shows in red; `waits` for what can end by itself; `notSyncing` for what the user chose, a pause or a recovery.
  - `ge` and `app`: the text on a Mac, which names commands, and on iOS.

## `service-configuration.json`

Entries of the sync service's configuration file, and why each can't be read ([Commands and configuration](../docs/storage-sync-next/commands-and-configuration.md#sync-configuration)). `graph-syncd`, the app and `ge` read the file, and the tests of both implementations check them against these cases. The programs don't read this file.

- `cases`: each with an `entry` and the `reason` that the programs give, or null if the entry can be read. A reason never shows a value, which can be a secret. The cases are of a Mac. On iOS, where only the app reads the file, a directory may be relative.

## `graph-places.json`

What the programs say of a place where a graph can't be ([Local database](../docs/storage-sync-next/local-database.md)). The tests of both implementations check their texts against it. The programs don't read this file.

- `directory`: where the graph would be.
- `target-in-icloud`: the refusal if that is in iCloud Drive.
- `target-on-network-drive`: the refusal if that is on a network drive.

## `syntax.json`

Command lines and the trees that they are read as, or null for those that are refused. The trees come from the [grammar](../formalization/language/syntax.peg), and [tree.py](../formalization/language/tree.py) says what they look like. The tests of `ge` check its parser against these cases, and another implementation can do the same. The programs don't read this file.

To add a case, add its `line` and run `formalization/language/tree.py --write`.

## `file-types.json`

The types of files that the programs know, as [Media types and file extensions](../docs/storage-sync-next/imports-types-and-migration.md#media-types-and-file-extensions) describes them. A program that first uses a type in a graph makes a node for it, with these names and relationships. After that the graph counts, so a type that has a node never gets what is added here later.

- `types`: the types. If several have an extension, the first that fits a file's content is used.
  - `mime`: its MIME type, in lowercase and without parameters. Where `file` prints a name, it is that name, also if the registry has another one (such as `application/javascript`), since imports find types by it.
  - `extensions`: the extensions of its files, in lowercase and without the dot, the usual one first. A type may have none.
  - `kindOf`: the types here that it is directly a kind of: each of its files can also be read as one of those. Every type under `text` is a kind of `text/plain`.
