# Shared definitions

Data that every implementation of the graph uses. Read it from here instead of copying it into code.

## `system-nodes.json`

The system nodes, as [Labels and system nodes](../docs/storage-sync-next/labels-and-system-nodes.md#system-nodes) describes them.

- `nodes`: each system node's `id` and canonical `name`. `parent` names the node that links to it in the hierarchy, with an edge labelled by its name. The root has none.
  - `systemLabel`: it is a label that programs write.
  - `indexed`: programs keep an entry for it in the label index, so typing its name finds it.
  - `description`: the `id` and `text` of a node that describes it. Programs create that node and link to it with the system label `description`.
  - `nodeFilesOnly`: it exists only in node-file graphs. SQLite graphs don't have it.
- `plainLabels`: the plain labels that spell the names in the hierarchy of a SQLite graph.

An id never changes its meaning or its text. A new name gets a new id.
