# Shared definitions

Data that every implementation of the graph uses. Read it from here instead of copying it into code.

## `system-nodes.json`

The system nodes, as [Labels and system nodes](../docs/storage-sync-next/labels-and-system-nodes.md#system-nodes) describes them.

- `nodes`: each system node's `id` and canonical `name`. `parent` names the node that links to it in the hierarchy, with an edge labelled by its name. The root has none.
  - `systemLabel`: it is a label that programs write. `system-edges` holds these labels.
  - `indexed`: programs keep an entry for it in the label index, so typing its name finds it.
  - `description`: the `id` and `text` of a node that describes it. Programs create that node and link to it with the system label `description`.
  - `nodeFilesOnly`: it exists only in node-file graphs. SQLite graphs don't have it. Nothing marks the nodes that only SQLite graphs have, such as `labels` and `system-edges`: programs don't read this file for node-file graphs, whose system nodes stay as they are.
- `plainLabels`: the plain labels that spell the names in the hierarchy of a SQLite graph.

An id never changes its meaning or its text. A new name gets a new id.

## `file-types.json`

The types of files that the programs know, as [Media types and file extensions](../docs/storage-sync-next/imports-types-and-migration.md#media-types-and-file-extensions) describes them. A program that first uses a type in a graph makes a node for it, with these names and relationships. After that the graph counts, so a type that has a node never gets what is added here later.

- `types`: the types. If several have an extension, the first that fits a file's content is used.
  - `mime`: its MIME type, in lowercase and without parameters. Where `file` prints a name, it is that name, also if the registry has another one (such as `application/javascript`), since imports find types by it.
  - `extensions`: the extensions of its files, in lowercase and without the dot, the usual one first. A type may have none.
  - `kindOf`: the types here that it is directly a kind of: each of its files can also be read as one of those. Every type under `text` is a kind of `text/plain`.
