# Testing

Prefer Hspec `spec_*` tests over `test_*` ones with a `testGroup`; tasty-discover finds both by their names. They stand beside the code they test, in the same file. A `*Spec.hs` file in the same directory is for tests that need more imports than the module.

A `MyPrelude` module imports `Utils.Testing.External`, since `Utils.Testing` imports `MyPrelude`; everything else imports `Utils.Testing`, which adds the helpers for golden tests, graphs and parsers.

## Tasty

`stack test --ta` splits its argument at spaces. A pattern of one word needs no more quoting (`stack test --ta '-p Compile'`); one of several words has to be quoted again inside it (`--ta '-p "residuation properties"'`), or the test program refuses the second word as an invalid argument.

### Beside other builds and suites

On a Mac, `../scripts/on-ram-disk.sh stack test` runs the tests with their temporary files on a disk in memory, which is faster while other programs use the disk: there, each write that makes a file longer waits while any program flushes (`F_FULLFSYNC`). Plain `stack test` works as well, only slower. The script needs to run outside a sandbox. Flushes, locks, file coordination, clones and full disks behave the same there. What a loss of power leaves is tested on neither disk. On Linux, where `/dev/shm` is in memory and flushing it does nothing, the check on GitHub runs `TMPDIR=/dev/shm stack test`.

### Speed

A test that guards a speedup counts work, for example allocations (`allocatedBy`) or SQL statements (`setTrace`), and compares two sizes of the same input. It never reads a clock, since that depends on what else the machine does.

[`scripts/bench-ge.py`](../../scripts/bench-ge.py) times about 20 commands on a generated graph, for one build of `ge` or to compare two by turns. Run it by hand before and after a change that is about speed; no test run includes it. Results go into the commit message, not into a file.

`sync-bench`, a target of [GraphKit](../../Nodal/GraphKit/README.md), does the same for syncing: how long a first sync, a second device and an edit take, with the real engine and a bucket on this disk that answers as slowly as one is told. In `Nodal/GraphKit`, with a new directory for the graphs:

```
swift build -c release --product sync-bench
bench() { .build/release/sync-bench <dir> "$@"; }
bench make --files 2400 --sizes 10000-2000000
bench upload --up 100 && bench join --down 500 && bench edit
```

A graph that `ge` has imported can take the place of the one that `make` writes, as `<dir>/a`. Without arguments it says the rest. The files take their size three times on the disk. What the bucket does isn't the service's: no TLS, no slow start of a connection and no limit on requests.

## Golden Tests

`goldenTest` and its siblings in `Utils.Testing` compare a text, bytes or a shown value with a file under `test/`, at the path of the module that calls them. `--ta '-p … --accept'` writes the files anew.

### CLI golden tests

`test/golden/ge/**/*.golden` run `ge` on some input and compare its stdout, stderr and resulting graph (see `Executable.GraphEditor.GoldenSpec`). A test can start from an inline base graph:

```
==========graph==========
0 -a-> 1
1 data "existing text"
==========input==========
rn a b
==========stdout==========
```

Nodes are `smallNID`s (node 0 is the origin). The system nodes that `ge` gives every graph, and the edges between them, are written too. Such tests also show every node's data in a trailing `data` section. Regenerate expectations with `--ta '-p integration --accept'` and review the diff.

The `graph` section can also describe a graph that `ge` cannot produce, to test what happens on a damaged one; the comment on `writeBaseGraph` in that module has the notation. The one on `geEnvironment` says what keeps a run away from your own files and editor.

An `exit-code` section follows `stderr` when `ge` did not exit with 0, and output that does not end with a newline is followed by a `<no newline at the end>` line.

The input is fed to the REPL. To run one command line as `ge -e` does (which is where the exit code tells whether the command failed), head the section `expression` instead of `input`.

### Examples in the documents

[`docs/check-examples.py`](check-examples.py) runs the `ge` blocks of `path-language.md` and `commands.md` with the `ge` that was built last, and lists each command that prints something else than the document says. GitHub runs it after the tests on macOS. Run it yourself, outside a sandbox, after a change to a message or to what a path finds; `--fill` writes the new output into the document, for you to review. The top of the script has the notation.

### Random command lines

After changing the path language or a command, run `test/fuzz/fuzz.py` (outside a sandbox): it runs the installed `ge` on random graphs of both kinds and command lines and checks what must hold for all of them. After a change that should leave what `ge` prints and writes as it was, give it the `ge` from before as `--old`. The top of the file says what that is and how to run a case again.

### A test program that hangs

`stack test --ta "-p SQLiteGraph"` has hung a few times in the tests of editing, idle and with no child process, and the cause isn't known: if it happens again, take a `sample` and an `lsof` of the process before you stop it.
