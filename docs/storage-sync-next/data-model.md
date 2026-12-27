# Data model

## Scope

- Single user, several devices. There are no permissions for several users, and no sharing.
- All structure and metadata replicate to every device, as state. The history replicates to object storage and to every device (see Local database: The log).
- Blob contents are partial: a device downloads a blob when it is needed, or on request for offline use (see Blobs).
- Everything in object storage is encrypted and authenticated (see Encryption). The local database with its log, the local blob files and backups of them are not encrypted by the protocol.
- There is no embedded graph database and no off-the-shelf sync engine. None has a change feed that fits, and the sync engines assume a canonical server database.
- Signing operations per device is left for later. A signature can come with a new object version.

## The graph and its log

A graph is a set of nodes and a set of edges `(source, label, sink)`. Source, label and sink are all node ids. An edge is a plain set member, with no count and no attributes: data about an edge is modelled with ordinary nodes. A node may have data, which is bytes of any length.

**The operation log is the definitive copy of a graph.** A graph is the set of its operations, and every graph keeps its log, local graphs included. Each device materializes the operations it has applied into SQLite tables for reading. The tables are a function of those operations and can be rebuilt from them (see Rebuilding and recovery).

Object storage holds the log of a synced graph too, and every device holds a complete copy.

The log is the definitive copy of metadata only. It names each content by hash and size, and may carry small content inline, but blob contents are not part of it. The complete history is kept. Blobs are kept forever for now (see Blobs).

Each edge is stored once, by its source, with a row for each live tag. Queries see it as one triple, however many tags it has. The incoming edges of a node come from an index on the sink, not from a second copy, so there are no two records of an edge that could disagree.

The graph may break the schema. For example, a node reached through `tags` may lack the expected shape. That is never a reason to refuse a write that came from another device. Version 1 doesn't look for such nodes or report them. The chapters on tags and labels say what readers make of them.

## Labels are nodes

Every label is a node, and any node may label an edge. The operation format has no label kinds and knows nothing of system nodes: plain, semantic and system labels are told apart by ordinary graph data and by the node ids that programs know (see Labels and system nodes). System nodes are ordinary nodes, and their hierarchy is ordinary graph data.

A label's text is ordinary node data, not part of the edge. Every label's text is stored on every device when it travels inline; a longer text is a blob, fetched when it is used.

## Comparing ids and text

Node ids, and texts whose content is present, are compared exactly, as sequences of code points (equivalently, as UTF-8 bytes). Implementations must not use comparisons that apply canonical equivalence. Swift's `String ==` and `Hashable` do, so compare `unicodeScalars` or `utf8` instead. Text must be bound to SQLite with its explicit byte length.

Label text is normalized when it is written, and a typed label text is matched by its hash (see Merge semantics: Label text and twins). Node ids need no normalization rule, since they are ASCII.