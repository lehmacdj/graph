# Testing Best Practices

## Creating Readable Tests
Use helper functions to make tests more readable:

```haskell
test_formatMaybeRelativeTimestamp :: TestTree
test_formatMaybeRelativeTimestamp =
  testGroup "formatMaybeRelativeTimestamp"
    [ 60 `formatsTo` "1 min ago",
      3600 `formatsTo` "1 hour ago"
    ]
  where
    formatsTo :: NominalDiffTime -> String -> TestTree
    formatsTo offset expected =
      testCase (show offset ++ " -> " ++ show expected) $
        formatMaybeRelativeTimestamp utc ref (addUTCTime offset ref)
          @?= expected
```

Benefits:
- Concise test cases that look like data
- Descriptive test names generated automatically
- Easy to add new test cases

## Tasty
- We use the tasty-discover as our test runner. To run specific tests use `stack test --test-arguments "--pattern <string pattern>"`.
- `stack test --ta` splits its argument at spaces. A pattern of one word
  needs no more quoting (`stack test --ta '-p Compile'`); one of several
  words has to be quoted again inside it
  (`--ta '-p "residuation properties"'`), or the test program refuses the
  second word as an invalid argument.
- Prefer writing Hspec `spec_` tests, over using `testGroup`

### Beside other builds and suites

On a Mac, `../scripts/on-ram-disk.sh stack test` runs the tests with their temporary files on a disk in memory, which is faster while other programs use the disk: there, each write that makes a file longer waits while any program flushes (`F_FULLFSYNC`). Plain `stack test` works as well, only slower. The script needs to run outside a sandbox. Flushes, locks, file coordination, clones and full disks behave the same there. What a loss of power leaves is tested on neither disk. On Linux, where `/dev/shm` is in memory and flushing it does nothing, the check on GitHub runs `TMPDIR=/dev/shm stack test`.

### Speed

A test that guards a speedup counts work, for example allocations (`allocatedBy`) or SQL statements (`setTrace`), and compares two sizes of the same input. It never reads a clock, since that depends on what else the machine does.

[`scripts/bench-ge.py`](../../scripts/bench-ge.py) times about 20 commands on a generated graph, for one build of `ge` or to compare two by turns. Run it by hand before and after a change that is about speed; no test run includes it. Results go into the commit message, not into a file.

## Test Organization

### In-File Tests (Preferred)
- **Prefer** placing tests directly in the same file as the implementation
- Place test functions alongside regular functions (no preprocessor directives needed)
- Example: `Models/Path/Parse.hs`, `MyPrelude/Time.hs`

### Separate Test Files
- Use `*Spec.hs` files for tests that require additional dependencies
- Place in same directory structure under `cli/src/`
- Use `tasty-discover` naming: `test_*` for `TestTree`, `spec_*` for Hspec `Spec`

## Test Utilities

### Utils.Testing vs Utils.Testing.External
- **Utils.Testing.External**: Use in MyPrelude modules to avoid cyclic imports
  - Only depends on ClassyPrelude and testing libraries
  - Re-exports: Tasty, HUnit, Hspec, QuickCheck
- **Utils.Testing**: Use in application code
  - Includes all of Utils.Testing.External
  - Additional utilities: golden tests, graph helpers, parser testing

## Golden Tests

Use golden tests for snapshot testing of output:

```haskell
goldenTest :: String -> Text -> TestTree
goldenTestBinary :: String -> ByteString -> TestTree
goldenTestShow :: (Show a) => String -> a -> TestTree
```

- Test files placed in `test/` mirroring module structure
- Uses `HasCallStack` to automatically determine file location
- Example: test in `Models.Example` creates golden file at `test/Models/Example/<testName>`

### CLI golden tests

`test/golden/ge/**/*.golden` run `ge` on some input and compare its
stdout, stderr and resulting graph (see
`Executable.GraphEditor.GoldenSpec`). A test can start from an inline base
graph:

```
==========graph==========
0 -a-> 1
1 data "existing text"
==========input==========
rn a b
==========stdout==========
```

Nodes are `smallNID`s (node 0 is the origin). The system nodes that `ge`
gives every graph, and the edges between them, are written too. Such tests
also show every node's data in a trailing `data` section. Regenerate
expectations with `--ta '-p integration --accept'` and review the diff.

The `graph` section can also describe a graph that `ge` cannot produce,
to test what happens on a damaged one:

```
0 -b-> 2 !out     only node 0's outgoing record of the edge
0 -b-> 2 !in      only node 2's incoming record of the edge
missing 2         no file for node 2
raw 2 "{not json" the file of node 2 holds exactly this text
id 2 3            the file of node 2 says its id is 3
no system nodes   none of ge's system nodes (a graph made by an old ge)
```

`missing`, `raw` and `id` are applied in order after every node's file is
written. A node can also be given by its whole id (`raw @pbYxBO6fzBQV "{"`),
which is how to damage a system node. With `no system nodes`, `ge` creates
them when it opens the graph, and says so. An `exit-code` section follows `stderr` when `ge` did not exit
with 0, and output that does not end with a newline is followed by a
`<no newline at the end>` line. Each run of `ge` gets its own
`XDG_DATA_HOME`, so the tests do not touch the history file of the REPL, and
`true` as its `EDITOR` (and no `VISUAL`), so `vi` starts nothing that
waits for input.

The input is fed to the REPL. To run one command line as `ge -e` does
(which is where the exit code tells whether the command failed), head the
section `expression` instead of `input`.

### Examples in the documents

`docs/path-language.md` and `docs/commands.md` show what `ge` prints in
fenced `ge` blocks: a `graph:` line in the notation above with the edges
separated by commas, then `$` lines with a command each, each followed by
what `ge` printed for it on a fresh copy of that graph. The blocks were
produced by running `ge`, but no test in the suite runs them again, so a
change to a message or to what a path finds has to be carried into the
documents by hand. A block has what a golden test has (the graph, the
input, the output), so they could be run through
`Executable.GraphEditor.GoldenSpec`.

### Random command lines

After changing the path language or a command, run `test/fuzz/fuzz.py` (outside a sandbox): it runs the installed `ge` on random graphs and command lines and checks what must hold for all of them; the top of the file says what that is and how to run a case again.

### A test program that hangs

In December 2026, 3 of about 55 runs of `stack test --ta "-p SQLiteGraph"` hung in the tests of editing. The test program was idle: it had no database open and no child process, and all its threads waited. 40 runs of the test program itself, with a signal handler to list its threads, didn't hang, so the cause isn't known. If it happens again, take a `sample` and an `lsof` of the process before you stop it.

## Avoiding Cyclic Imports

When writing tests in MyPrelude modules:
1. Import `Utils.Testing.External` instead of `Utils.Testing`
2. Avoid importing application-level modules
3. Keep tests focused on the module's own functions

## Test Naming Conventions

- `test_functionName` for TestTree-based tests (Tasty)
- `spec_functionName` for Spec-based tests (Hspec)
- Test groups should match the function/feature being tested
