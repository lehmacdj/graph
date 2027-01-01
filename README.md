[![CI](https://github.com/lehmacdj/graph/actions/workflows/cli.yml/badge.svg)](https://github.com/lehmacdj/graph/actions/workflows/cli.yml)

# graph

A place for files and notes that is a graph instead of a tree of folders. A node can hold data (a text, an image, any file), and labeled links lead from it to other nodes. The same node can be reached in many ways, so nothing has to be filed in only one place, and tags are links too.

- **[`ge`](cli/)** is the command line program, in Haskell. Its [path language](cli/docs/path-language.md) selects and changes many nodes at once, and [Commands and paths](cli/docs/commands.md) says what each command does.
- **[Nodal](Nodal/)** is the app for iPhone, iPad and Mac, in Swift. Its package [GraphKit](Nodal/GraphKit/README.md) also holds the sync engine and the Mac's sync service, `graph-syncd`.
- **[infra](infra/README.md)** makes the bucket that devices sync through, on Cloudflare R2, Amazon S3 or Azure Blob Storage.
- **[browser-extension](browser-extension/)** copies the URLs of images on a web page, and aspires to be a web clipper.

`cd cli && stack run ge -- --help` builds `ge` and shows its options. On a Mac, `scripts/install.sh` installs `ge`, Nodal and the sync service, and with `--iphone` also Nodal on the iPhones it can reach.

To read on: [how storage and sync work](docs/storage-sync.md), and [what is proved, modeled and tested about them](docs/storage-sync-formalization.md). The license is the [AGPL, version 3](LICENSE).
