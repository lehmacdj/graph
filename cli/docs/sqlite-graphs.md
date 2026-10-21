# SQLite graphs

A graph can be stored as a SQLite database instead of node files. The format, the merge semantics and the plan for syncing are specified in [docs/storage-sync.md](../../docs/storage-sync.md); this page is about using such graphs with `ge` and about the code. Only local mode is implemented: a graph whose database says it is synced is refused (`synced-graph-unsupported`) until the next step of the plan.

## Using them

A directory that contains `graph.sqlite3` is a SQLite graph; any other directory is a graph of node files. `ge <dir>` opens either kind, and every command works the same on both, apart from the differences below.

- `ge --new --sqlite <dir>` creates an empty SQLite graph (only where nothing is: a missing or empty directory) and goes on as `ge <dir>` does. `--sqlite` without `--new` is refused.
- `ge --import-node-files <src.g> <dir>` creates a SQLite graph at `<dir>` with every node, edge and node data of the graph of node files at `<src.g>`, says how many it imported, and then goes on as `ge <dir>` does (`-e` runs a command on the new graph). `<dir>` must not exist or be empty, and a damaged source graph is refused: run `fsck` and `fix` on it first. The graph is built next to `<dir>` and moved there when it is complete, so a failed import leaves nothing behind. It does not go with `--dry-run`.
- `fsck` and `fix` say that there is nothing to do: the damage between node files that they look for can't occur in a SQLite graph.
- `vi` gives the editor a copy of the node's data in a temporary file and sets the node's data to what the editor saved there when it ends, also when it fails or is interrupted. Removing the file removes the data.
- `ge --dry-run` runs every command in a transaction that is rolled back, after printing what it would have changed (`would add the edge …`, `would remove the node …`, `would set the data of … (N bytes)`, `would delete the data of …`). Unlike on node files, `vi` writes nothing in a dry run either.
- Removing the last edge to a node leaves the node, as it does with node files: a node that `ge` creates (an endpoint of an edge it adds, a node whose data it sets) gets a node tag of its own, so it stays until it is deleted. Setting the data of a node that isn't there adds it, which node files don't.
- A label with the character U+0000 in it is refused (`label-with-nul`).
- A write is refused while the sync service maintains the database (`graph-in-maintenance`), or once another program has made its schema newer (`newer-database`); reading goes on.

## The code

- `DAL.SQLite.Database`: the schema, creating and opening a database (`busy_timeout` 5000, WAL, refusing a newer `user_version`), and transactions. Creating a database writes `meta.copy_marker` (`currentCopyMarker`): the 16 bytes of `gethostuuid()` followed by the inode number of `graph.sqlite3` as 8 bytes big-endian. Nothing compares it yet: synced mode does that when it opens a database, where `openSQLiteGraph` says so. `withTransaction` starts the outermost transaction of a thread with `BEGIN IMMEDIATE` and makes one inside it a savepoint whose changes belong to the outer one. Every change is recorded with `recordAction`, which gives it its tag from `next_seq` and the database's device id; the first one of a transaction checks `user_version`, `meta.mode` and `meta.maintenance` again, since another process may have changed them since the database was opened. `finishOperation` runs before the outermost transaction commits. Synced mode hooks in there: the operation's actions are all in the transaction's pending state, in order, with their indices.
- `DAL.SQLite.Store`: the graph's semantics on the tables (node existence, adding and removing edges and nodes, data as blobs), each change skipped when it would change nothing.
- `DAL.SQLite.Blobs`: BLAKE3 hashes and the blob store, `blobs/<aa>/<hash>`, written through a temporary file that is flushed with `F_FULLFSYNC` before it is renamed into place, before the transaction that refers to it commits. A file whose content doesn't have its name's hash counts as absent. `vi` never waits in a transaction: it reads the data in one, runs the editor, and sets the data in another.
- `DAL.Interpreters.SQLiteGraphEditing`: `runGraphEditingSQLite` interprets `GraphMetadataEditing` and `GraphDataEditing` in one transaction. `Graph.AppInterpreters.runScopedGraphEditing` picks it or the node-file interpreter for each `provideList_ @GraphEditing` by the `GraphStore` that `RawGraph` gives (`GetGraphStore`).
- `DAL.SQLite.Import`: `importNodeFiles`.

The libraries are `direct-sqlite` (which bundles SQLite 3.45, new enough for `STRICT` tables) and `blake3` (an extra-dep in `stack.yaml`, with its x86 assembly turned off so that it builds on arm64).

## Tests

- `DAL.Interpreters.SQLiteGraphEditingSpec`: random sequences of changes give the same reads and the same graph through the SQLite interpreter as through the interpreters in memory, in one transaction and in several; transactions are atomic, nest, wait for another writer, and take sequence numbers; old and synced databases are refused.
- `DAL.SQLite.Import`: importing `examples/simple.g` gives the same nodes, edges and data.
- `Executable.GraphEditor.GoldenSpec`: `sqlite-integration` runs every golden test that doesn't start from a damaged graph once more on a SQLite graph imported from its base graph, and expects the same output, graph and data; `sqliteGraph` covers what only a SQLite graph does. Like the other tests that run `ge`, these need to run outside the sandbox.
