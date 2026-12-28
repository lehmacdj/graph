# SQLite

The SQLite of every program here: `sqlite3.c` and `sqlite3.h` of the amalgamation, byte for byte as [sqlite.org](https://www.sqlite.org/download.html) releases them. The version is in `sqlite3.h` (`SQLITE_VERSION`). SQLite is in the [public domain](https://www.sqlite.org/copyright.html), so the licence of this repository doesn't apply to these two files.

- **We never patch it**, and compile it with the options that the release has by default: no `SQLITE_` options in `Package.swift`, the Xcode project or `package.yaml`. What a program needs, it sets when it opens a database (`LogStore.openDatabase`, `DAL.SQLite.Database.openDatabase`).
- **An update** is `scripts/update-sqlite.py <version>`, which takes the files from sqlite.org and compares them with the hash that is published there. `jj` refuses files of this size unless the commit is made with `jj --config snapshot.max-new-file-size=12MiB`; only a commit that adds them needs that.
- **`SHA3-256`** has the hashes of both files, and `scripts/update-sqlite.py --check` compares them. The description of the script says where they come from.
- **A program has exactly one copy.** Closing a file through one copy of SQLite drops the locks that another copy in the same process holds on it, which can damage the database. `scripts/check-sqlite.sh` looks for a second copy, and for calls of the system's library, in programs that are built. In the app, a test of `Nodal/NodalTests` does.

It is a directory of its own because the C target of GraphKit is a link to it, and so is `cli/sqlite`.
