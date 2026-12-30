# Checking the import of node files

`check.py` makes random graphs of node files, imports each with `ge`, and compares the result and the messages with a second implementation of the import's rules. That one is written without the importer's code, so that a mistake in one shows as a difference. [Importing node files](../../docs/storage-sync-next/imports-types-and-migration.md#importing-node-files) has the reasons for the rules.

    export GE=/path/to/ge       # or --ge /path/to/ge as the first argument
    ./check.py 0 3000           # seeds 0 to 2999, with 3 processes: 10 minutes
    ./check.py reduce 42 TEXT   # a small graph with a difference that has TEXT
    ./check.py cases            # targets, changes meanwhile, interruptions
    ./check.py big 50000        # one large graph, with the time it takes

It needs Python 3.9 or later and `file`, and exits with 1 if anything differs. Run it outside a sandbox, since `ge` opens node files through macOS's file coordination. Inside one, `ge` can't open any: every graph is "refused" with `REFUSED WRONGLY file-coordination-error`, which says nothing about the import. A pipe such as `./check.py 0 3000 | tail` gives the exit code of `tail`, so a difference looks like a success there: use `set -o pipefail`, or write the output to a file. `check.py` writes only to temporary directories, and gives `ge` one for its history.

- `source.py` reads node files, `settle.py` puts right what the questions are about, `rules.py` works out what the import has to give, and `result.py` reads the SQLite graph with `formalization/graph_log.py` and compares.
- For each graph, it checks which kinds are refused, in both directions, or else every node, edge, data value, time and count, and that the source is unchanged. For every third graph, it also compares what `ge` lists at each node in both graphs, imports it twice, and plants differences to see that they are noticed.
- If something has to be settled first, the check imports the graph twice. Without a terminal, the import has to refuse, with each kind and its number. At a pseudo-terminal, the check answers the questions by one of three plans: Enter wherever that goes on, leaving out, or a decision for each case. `settle.py` works out from the text what these answers do to the graph, and the new graph has to be that. A damaged graph is compared with a copy that `ge`'s `fix` repaired.
- Half of the graphs with times later than now are imported with `--cut-future-times`. In some, every time is later than now, as on a device whose clock is far behind.
- A quarter of the graphs also have files that the import leaves out. No message may name one, apart from conflict copies of iCloud, which the summary has to name with what they are, and lines at the end for the files that `ge` doesn't know and for the copies that `fix` kept.

Not checked: targets in iCloud Drive, changes that keep a file's name, size, date and inode, a full disk, and a kill that can't be caught.
