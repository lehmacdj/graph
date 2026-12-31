# Commands and paths

[The document](../../cli/docs/commands.md) · [All documents](README.md)

<details><summary>12 of 367 rules have no test</summary>

- … as Ctrl-G at the prompt does. [↓](#no-test-1)
- A graph of node files keeps the times in its tree of dates: the earliest that a node has there is when it was created, and the latest when it was last changed. [↓](#no-test-2)
- A list of more than 20 is cut short. [↓](#no-test-3)
- The size that `mk` and `tag` estimate (4.8) is estimated of the path as typed with each `%all(…)` counted as one step, before anything is looked up, and again of the path that each round of expanding leaves: the first … [↓](#no-test-4)
- … again of the path that each round of expanding leaves … [↓](#no-test-5)
- In the expanded path every match is a route of its own, counted with the steps before it, so a `%all(…)` with `n` matches after `k` steps counts about `n × (k + 1)` of the 256. [↓](#no-test-6)
- The edge that one step of a join creates is never one that another step of the same join follows. [↓](#no-test-7)
- An edge that one of them creates counts for other steps at the distance of the step that created it. [↓](#no-test-8)
- An `ls` or `at` of a URL counts as writing, since it imports the URL (2.7; an interrupted `ls` on a SQLite graph undoes its import with it), and so … [↓](#no-test-9)
- … one right after Enter stops that line's command. [↓](#no-test-10)
- … also for a regex inside a `%targets(…)` in `p`. [↓](#no-test-11)
- … `fix` under `ge --dry-run` lists them and then `Would write node: …` lines … [↓](#no-test-12)

</details>

<details><summary>Sections</summary>

- [1. Which commands take paths](#1-which-commands-take-paths)
- [2. Queries](#2-queries)
  - [2.1 `ls` and `preview`](#21-ls-and-preview)
  - [2.2 `cd`](#22-cd)
  - [2.3 `rmnf`](#23-rmnf)
  - [2.4 `at`](#24-at)
  - [2.5 `mg`](#25-mg)
  - [2.7 History and URLs](#27-history-and-urls)
  - [2.8 `resolve`](#28-resolve)
  - [2.9 `%all(p)`](#29-allp)
- [3. The edge commands: `rm`, `mv`, `cp`, `rn`, `cl`](#3-the-edge-commands-rm-mv-cp-rn-cl)
  - [3.1 `rm`](#31-rm)
  - [3.2 `mv` and `cp`](#32-mv-and-cp)
  - [3.3 `rn` and `cl`](#33-rn-and-cl)
- [4. `mk`](#4-mk)
  - [4.1 What a step does](#41-what-a-step-does)
  - [4.2 When a step has several edges to follow](#42-when-a-step-has-several-edges-to-follow)
  - [4.3 The list and its `use:` lines](#43-the-list-and-its-use-lines)
  - [4.4 Unions in `mk`](#44-unions-in-mk)
  - [4.5 Nodes written by their id](#45-nodes-written-by-their-id)
  - [4.6 `tag`](#46-tag)
  - [4.7 One command after another](#47-one-command-after-another)
  - [4.8 Paths that `mk` refuses for their shape](#48-paths-that-mk-refuses-for-their-shape)
- [5. Settings and limits](#5-settings-and-limits)
  - [5.1 What a path compiles to](#51-what-a-path-compiles-to)
  - [5.2 Walks: `--max-repairs`](#52-walks---max-repairs)
  - [5.3 `%override({plus = …}, p)`](#53-overrideplus---p)
  - [5.4 `%override({label-texts = …}, p)`](#54-overridelabel-texts---p)
- [6. When a command fails](#6-when-a-command-fails)
- [7. Damaged graphs](#7-damaged-graphs)

</details>

## [1. Which commands take paths](../../cli/docs/commands.md#1-which-commands-take-paths)

<b>Every path is parsed before anything on the command line runs, so a parse error anywhere runs nothing</b>.

- ge: [cli/test/golden/ge/one-shot/parse-error.golden](../../cli/test/golden/ge/one-shot/parse-error.golden)
- Not checked: No test has a command that would change the graph before the part that does not parse.

When a command runs, <b>each of its paths is expanded</b> (its directives `%targets(…)`, `%last`, `%history(n)`, URLs and …

- ge: [cli/test/golden/ge/directives/at-targets-per-target.golden](../../cli/test/golden/ge/directives/at-targets-per-target.golden)
- ge: [cli/test/golden/ge/directives/seq-expands-in-order.golden](../../cli/test/golden/ge/directives/seq-expands-in-order.golden)

… <b>`+` unions are read as the table says</b> …

- ge: [cli/test/golden/ge/path/union-mk-shared-default.golden](../../cli/test/golden/ge/path/union-mk-shared-default.golden)
- ge: [cli/test/golden/ge/path/union-query-per-copy.golden](../../cli/test/golden/ge/path/union-query-per-copy.golden)
- Not checked: Shown for `mk` and `ls`, not for each command of the table.

… <b>the path is checked (path-language.md) before the command reads or edits the graph for it</b>.

- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)
- ge: [a refused path is refused whatever the graph holds](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L910)

<b>`ls [--created] [--modified] [p]`, `preview …` · `p`, default `*`</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/ls-times.golden](../../cli/test/golden/ge/path/ls-times.golden)
- other check: [ls, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L29)

<b>`resolve [--mode query|raw] p`</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/resolve.golden](../../cli/test/golden/ge/path/resolve.golden)
- other check: [resolve, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L30)
- other check: [mode, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L73)

<b>`cd p`</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [cd, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L28)

<b>`mk [--max-repairs N] p`</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/mk-max-repairs-is-the-commands.golden](../../cli/test/golden/ge/path/mk-max-repairs-is-the-commands.golden)
- other check: [mk, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L32)
- other check: [repairs, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L74)

<b>`rm [--dry-run] p`</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [lists the edges that rm would delete, and deletes nothing](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L958)
- other check: [rm, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L37)
- other check: [dry run, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L67)

<b>`rmnf [--dry-run] p`</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [lists the nodes that rmnf would delete with their edges, each once](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L972)
- other check: [rmnf, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L38)
- other check: [dry run, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L67)
- Not checked: shared/syntax.json has `rmnf` only with `--dry-run`.

<b>`mv p q`, `cp p q`</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [mv, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L50)
- other check: [cp, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L52)

<b>`rn [--all-parents] p q`, `cl`/`clone`/`alias [--all-parents] p q`</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/clone-all-parents.golden](../../cli/test/golden/ge/path/clone-all-parents.golden)
- ge: [cli/test/golden/ge/path/clone-long-name.golden](../../cli/test/golden/ge/path/clone-long-name.golden)
- other check: [rn, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L51)
- other check: [cp, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L52)
- other check: [alias, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L53)
- other check: [all parents, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L69)

<b>`tag [--max-repairs N] p q`, `t …`</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/directives/tag-history.golden](../../cli/test/golden/ge/directives/tag-history.golden)
- other check: [tag, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L34)
- other check: [repairs, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L74)

<b>`++` in `p`, `|` in `q`</b>

- ge: [cli/test/golden/ge/path/tag-independent-prefixes.golden](../../cli/test/golden/ge/path/tag-independent-prefixes.golden)
- ge: [cli/test/golden/ge/path/tag-way-contains-another.golden](../../cli/test/golden/ge/path/tag-way-contains-another.golden)
- Not checked: No test has a `+` in `q`, nor compares a `+` in `p` that a fork copies with `++`.

<b>`at p cmd` · `p`; `cmd` has paths of its own</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [at \* ls, in cli/docs/commands.md](../../cli/docs/commands.md#L159)
- other check: [at, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L39)

<b>`mg [--yes] [--keep] p1 [--keep] p2 …`</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/mg/keep-middle.golden](../../cli/test/golden/ge/mg/keep-middle.golden)
- other check: [mg, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L33)
- other check: [kept, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L66)

<b>`sd p` (`set-data`) and `swd p` (`swap-data`) take a path that must reach one node, and `sd ^v` takes none</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/data/set-data-not-single-node.golden](../../cli/test/golden/ge/data/set-data-not-single-node.golden)
- ge: [cli/test/golden/ge/data/swap-data-not-single-node.golden](../../cli/test/golden/ge/data/swap-data-not-single-node.golden)
- other check: [set data, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L56)
- other check: [swap data, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L57)
- other check: [version, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L78)

<b>`dd l` (`dedup`) and `text l …` (`mkt`) take a label, not a path</b>, and `desc …` (`describe`) takes free text.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [dedup, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L40)
- other check: [text, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L35)

… <b>`desc …` (`describe`) takes free text</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/describe-keeps-existing-data.golden](../../cli/test/golden/ge/path/describe-keeps-existing-data.golden)
- other check: [describe, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L36)
- other check: [rest, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L82)

<b>`cat`, `si` (`show-image`), `vi` and `split` take nothing or a version `^v` of the current node's data</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [cat, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L43)
- other check: [show image, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L44)
- other check: [vi, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L54)
- other check: [split, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L55)
- other check: [version, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L78)

The other commands (`nid`, `d`, `back n`, `gc [--tagged]`, `check-types`, `fsck`, <b>`fix [--dry-run] [@id …]` (whole node ids, not paths)</b>, `:i dir` (`:import`), `:d` (`:debug`)) take no path.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [fix, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L49)

… <b>take no path</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [nid, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L41)
- other check: [d, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L31)
- other check: [back, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L58)
- other check: [gc, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L46)
- other check: [check types, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L47)
- other check: [fsck, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L48)
- other check: [fix, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L49)
- other check: [import, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L45)
- other check: [debug, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L42)

<b>`vi` edits the current node's data with the editor that `$VISUAL`, or `$EDITOR`, names</b> (`vim` when neither is set), as Ctrl-G at the prompt does.

- ge: [runs VISUAL rather than EDITOR when both are set](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1523)
- ge: [edits a node's data with vi, through a copy](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1481)

… <b>`vim` when neither is set</b> …

- ge: [says when VISUAL and EDITOR are set but empty, and vim runs](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1530)
- Not checked: The test sets both to the empty text; none leaves them unset.

<a name="no-test-1"></a>… <b>as Ctrl-G at the prompt does</b>.

- **Nothing checks this.**
- Not checked: No test has an editor for both.

<b>A shell runs it, so the variable may hold arguments and quotes</b> (`EDITOR="code --wait"`).

- ge: [runs an EDITOR with arguments and quotes the way a shell does](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1506)

<b>When an editor fails (`editor-failed`), what it saved to the data before that stays</b>.

- ge: [says readably that the editor failed, with its exit status](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1514)
- ge: [edits a node's data with vi, through a copy](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1481)

<b>If the node was deleted or merged away while the editor ran, a graph of node files keeps what it saved in `unsaved/` in `ge`'s data directory</b>, and `ge` names the file (`vi-edit-kept`); see SQLite graphs for those.

- ge: [keeps what the editor saved of a node that was deleted meanwhile, and leaves no data without a node](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1548)

<b>`vi` at a current node whose file is gone is refused, as `cd` and `text` are</b>.

- ge: [cli/test/golden/ge/one-shot/vi-deleted-current-node.golden](../../cli/test/golden/ge/one-shot/vi-deleted-current-node.golden)
- ge: [cli/test/golden/ge/no-match/neighbours.golden](../../cli/test/golden/ge/no-match/neighbours.golden)
- Not checked: `text` at such a node is not tested.

<b>`cat` prints the current node's data as it is, with no newline added, and nothing if it has none</b>.

- ge: [prints data unchanged](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3401)

<b>`sd p` (`set-data`) sets the current node's data to the data of the one node that `p` reaches</b>, and refuses a node without data, so that a mistyped path cannot remove data.

- ge: [cli/test/golden/ge/data/set-data.golden](../../cli/test/golden/ge/data/set-data.golden)
- ge: [cli/test/golden/ge/data/set-data-replaces.golden](../../cli/test/golden/ge/data/set-data-replaces.golden)

… <b>refuses a node without data</b> …

- ge: [cli/test/golden/ge/data/set-data-source-without-data.golden](../../cli/test/golden/ge/data/set-data-source-without-data.golden)

<b>`sd ^deleted` removes the current node's data</b>; `^` names a version of the data rather than a node, and `^deleted` is the …

- ge: [cli/test/golden/ge/data/set-data-deleted.golden](../../cli/test/golden/ge/data/set-data-deleted.golden)

… <b>`^deleted` is the only one that a graph of node files has</b> …

- ge: [cli/test/golden/ge/data/set-data-version.golden](../../cli/test/golden/ge/data/set-data-version.golden)
- ge: [says that node files have no versions](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L3735)

<b>`swd p` (`swap-data`) exchanges the current node's data with that of the one node `p` reaches</b>; either may have none.

- ge: [cli/test/golden/ge/data/swap-data.golden](../../cli/test/golden/ge/data/swap-data.golden)

… <b>either may have none</b>.

- ge: [cli/test/golden/ge/data/swap-data-one-side.golden](../../cli/test/golden/ge/data/swap-data-one-side.golden)
- Not checked: No golden test has both without data.

<b>On a SQLite graph neither needs the data (it refers to the blob by its hash)</b>, so they work on data that is not on the device, and there setting the data a …

- ge: [copies and swaps data without reading blobs](../../cli/src/DAL/Interpreters/SQLiteGraphEditingSpec.hs#L356)

… <b>there setting the data a node already has writes nothing</b>.

- ge: [writes neither edges nor data that stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2191)

<b>To change another node's data, use `at`: `at p sd q`</b>.

- ge: [cli/test/golden/ge/data/set-data-at.golden](../../cli/test/golden/ge/data/set-data-at.golden)

<b>`:i dir` imports the directory `dir` of the file system under the origin, and moves there</b>: an edge named after it to a node for it, and so on for what it holds, each …

- ge: [cli/test/golden/ge/import/import-twice.golden](../../cli/test/golden/ge/import/import-twice.golden)
- Not checked: That `:i` moves to the origin is not shown: the test runs it at the origin.

… <b>an edge named after it to a node for it, and so on for what it holds</b> …

- ge: [cli/test/golden/ge/import/import-twice.golden](../../cli/test/golden/ge/import/import-twice.golden)
- ge: [imports what it can read of a directory and names the rest, and fails without the directory](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1105)

… <b>each file's content becoming the data of a node (files with the same content share one)</b>.

- ge: [cli/test/golden/ge/import/import-twice.golden](../../cli/test/golden/ge/import/import-twice.golden)

<b>`dir` is relative to the working directory</b>, and a `~` at its start, alone or before a `/`, is the home directory.

- ge: [cli/test/golden/ge/import/import-twice.golden](../../cli/test/golden/ge/import/import-twice.golden)

… <b>a `~` at its start, alone or before a `/`, is the home directory</b>.

- ge: [reads a \~ at the start of the path as the home directory](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1410)

<b>A directory that can't be read imports nothing and fails (`unreadable-directory`)</b>.

- ge: [fails, saying readably why, when the directory can't be read](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1347)

<b>Links are followed. The parts of it that can't be read are skipped, with a warning that names each (`unreadable-files`), and so are links to what isn't there (`broken-link`) or back to a directory that they are in (`directory-cycle`), and pipes, sockets and the like (`not-a-file`).</b>

- ge: [imports what it can read, and says readably what it skipped](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1366)
- ge: [names the links that lead nowhere or back, and what is no file, and imports the rest](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1125)

<b>Commands can be sequenced with `;` or a line break and grouped with `{ … }`</b>, so the input given to `ge -e` can hold one command per line.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [commands, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L15)
- other check: [sequence, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L16)
- other check: [term, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L19)
- other check: [break, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L18)

<b>Blank lines and indentation are ignored, including before a `}` and after a `{` or a `;`</b>, but a `;` still needs a command after it (`nid;` and `{nid; }` are errors).

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [commands, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L15)
- other check: [break, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L18)

… <b>a `;` still needs a command after it (`nid;` and `{nid; }` are errors)</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [sequence, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L16)

<b>A line break can't stand inside a command</b>: `at a` and its command, or a path such as `(a & b)`, are on one line.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [at, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L39)
- other check: [break, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L18)

The exception to sequencing is `text`, `desc` and `:i`: <b>they take the rest of the line, as the text or the directory, so a `;` or a `}` after them is part of it</b>, and none of the three can stand inside braces or before a `;`:

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [desc hello; nid, in cli/docs/commands.md](../../cli/docs/commands.md#L42)
- other check: [text, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L35)
- other check: [describe, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L36)
- other check: [import, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L45)
- other check: [rest, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L82)

… <b>none of the three can stand inside braces or before a `;`</b>:

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [text, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L35)
- other check: [describe, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L36)
- other check: [import, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L45)
- other check: [rest, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L82)

<b>TAB completion offers what can come at the cursor, in every command of the line</b>: the names of commands, the few values that some options take, ids, files, …

- ge: [offers only what leaves a whole line whole](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L155)
- ge: [offers them where a command begins](../../cli/src/Models/Completion.hs#L556)

… <b>the names of commands</b> …

- ge: [completes the names of commands, the REPL's own too](../../cli/src/Executable/GraphEditor/Completion.hs#L195)
- ge: [offers the names that begin with what is typed, finished](../../cli/src/Models/Completion.hs#L551)

… <b>the few values that some options take</b> …

- ge: [cli/test/completion-cases.jsonl](../../cli/test/completion-cases.jsonl)

… <b>ids, files, once they are begun options and names after a `%`</b> …

- ge: [offers the nodes whose id begins with what is typed](../../cli/src/Models/Completion.hs#L647) – the candidates are whole ids with their @, and replace the @ that is typed too
- ge: [the path of :import, in cli/src/Models/Completion.hs](../../cli/src/Models/Completion.hs#L566)
- ge: [offers only names that the path parser takes after %](../../cli/src/Models/Completion.hs#L617)

… <b>the labels with which the path finds something, also after an `at` or a `cd` in the line, in the argument of a directive and after a `~`</b>.

- ge: [completes a path with the labels with which it matches something](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L334)
- ge: [completes a label inside a \~ and at the nodes to which the command moves](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L374)

<b>The rest of the line after the cursor stays as it is, and only what fits before it is offered</b>.

- ge: [offers only what leaves a whole line whole](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L155)
- ge: [keeps the line before what is typed](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L233)

<b>Completion prints no warning</b>.

- ge: [completes past damage without a warning or an error](../../cli/src/Executable/GraphEditor/Completion.hs#L342)

Beside an `&` <b>it offers all labels that are there, whatever the other sides find</b>: the path may go on after the label, and TAB doesn't look how it could end at …

- ge: [cli/test/completion-cases.jsonl](../../cli/test/completion-cases.jsonl)

<b>After a group it offers the labels that any side has</b>, since in `ls (a & b)/(c | d)` one may take the `c` and the other the `d`.

- ge: [offers after a group the labels that one of its sides has, and after a join those of the node where they meet](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L341)

Where the sides meet they count together: <b>`ls (a & b)/@/` offers the labels of the nodes that both lead to</b>.

- ge: [offers after a group the labels that one of its sides has, and after a join those of the node where they meet](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L341)

A line that is wrong before the cursor <b>is read on after what is wrong, so that its end can still be completed</b>: `ls #something/(a & b/ & c/` offers the labels after `c`, though the step after `b/` is missing.

- ge: [reads on after what is wrong](../../cli/src/Executable/GraphEditor/CompletionSpec.hs#L163) – (after a merge the next command runs elsewhere)

No labels <b>are offered after a path with a directive in it (other than `%override`)</b>, after one that is refused, or after `back`, `mg`, `:i` and `d` in the same line.

- ge: [offers nothing for a path with a directive](../../cli/src/Executable/GraphEditor/Completion.hs#L320)
- Not checked: That `%override` is the exception is not shown with labels.

… <b>after one that is refused, or after `back`, `mg`, `:i` and `d` in the same line</b>.

- ge: [cli/test/completion-cases.jsonl](../../cli/test/completion-cases.jsonl)
- ge: [nothing to complete, in cli/src/Models/Completion.hs](../../cli/src/Models/Completion.hs#L532)
- Not checked: The cases have a refused path, `mg` and `d`. Neither `back` nor `:i` is there.

Nothing <b>is offered when the candidates are not ready in about half a second</b>, which includes a node file that cannot be read yet (another program is …

- ge: [gives up on candidates that are not evaluated in time](../../cli/src/Executable/GraphEditor/Completion.hs#L615)
- ge: [offers nothing after a prefix that does not finish compiling](../../cli/src/Executable/GraphEditor/Completion.hs#L590)
- Not checked: The tests give the wait themselves or do not measure it, so the half second is not checked.

… <b>which includes a node file that cannot be read yet</b> …

- ge: [does not wait for work that cannot be stopped where it is](../../cli/src/Executable/GraphEditor/Completion.hs#L653)
- Not checked: The test blocks a stand-in, not the read of a file.

The prompt is usable again after that, and <b>Ctrl-C during it gives a new one at once</b>.

- ge: [passes an interrupt on without waiting for such work](../../cli/src/Executable/GraphEditor/Completion.hs#L658)

<b>Of a path that reaches very many nodes or edges it looks at some</b>, so there can be more labels than it offers.

- ge: [reads some of the nodes of a path that reaches very many](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L294)

Quotes: <b>a label is offered between quotes when it is not a plain word</b> (path-language.md) or begins with `--`, as options do (`rm --d` to `rm "--dry-run"`).

- ge: [quotes a label that is not a plain word, in cli/src/Models/Completion.hs](../../cli/src/Models/Completion.hs#L402)

… <b>or begins with `--`, as options do</b> …

- ge: [quotes a label that a command would read as an option](../../cli/src/Models/Completion.hs#L507)

<b>In a quote that is not closed the label is completed and its quote closed</b> (`ls "he` to `ls "hello world"`).

- ge: [completes a label in a quote, closing it, in cli/src/Models/Completion.hs](../../cli/src/Models/Completion.hs#L415)

In a group that is not closed <b>the label continues the path to the group</b> (`ls a/(x & b` offers the labels after `a`), and a space does not start a new …

- ge: [in an open group, in cli/src/Models/Completion.hs](../../cli/src/Models/Completion.hs#L315)

… <b>a space does not start a new path: after `ls (a ` only an operator can follow, and `/` is offered</b>.

- ge: [offers / after a finished term](../../cli/src/Models/Completion.hs#L350) – a space does not end the argument in a group: a finished label is followed by an operator, of which / is offered as after any term that is finished

After `:i` (`:import`) and a space <b>it offers the files and directories whose path begins with what is typed, a `~` alone also as `~/`</b>.

- ge: [offers the files and directories that begin with the path](../../cli/src/Executable/GraphEditor/Completion.hs#L288)
- ge: [offers files whose name begins with \~ as well as \~/](../../cli/src/Executable/GraphEditor/Completion.hs#L304)

<b>Hidden files, and `./` and `../`, are offered once a `.` is typed</b>.

- ge: [offers hidden files, . and .. once a . is typed](../../cli/src/Executable/GraphEditor/Completion.hs#L295)

<b>No space is added after a file</b>: it would be in the path.

- ge: [completes the path of :import without a space after it](../../cli/src/Executable/GraphEditor/Completion.hs#L157)

## [2. Queries](../../cli/docs/commands.md#2-queries)

<b>A query never changes the graph by itself</b>; `rm`, `rmnf`, `mv`, `cp`, `rn`, `cl` and `mg` are queries that then edit what they found.

- ge: [ls (@7/@8 \| a), in cli/docs/commands.md](../../cli/docs/commands.md#L81)
- ge: [resolve a/(b & x), in cli/docs/commands.md](../../cli/docs/commands.md#L227)

<b>prints `no targets`</b>

- ge: [ls zz/@7, in cli/docs/commands.md](../../cli/docs/commands.md#L78)
- ge: [cli/test/golden/ge/path/small-rules.golden](../../cli/test/golden/ge/path/small-rules.golden)

<b>`ls` names every node without a node file that an `@N` of its path refers to, before its result, whether or not a walk gets there</b>, unless the side it is written in is dropped for tests that contradict each other.

- ge: [ls zz/@7, in cli/docs/commands.md](../../cli/docs/commands.md#L78)
- ge: [cli/test/golden/ge/path/preview-nonexistent-node.golden](../../cli/test/golden/ge/path/preview-nonexistent-node.golden)

… <b>unless the side it is written in is dropped for tests that contradict each other</b>.

- ge: [ls (@7/@8 \| a), in cli/docs/commands.md](../../cli/docs/commands.md#L81)

<b>The other queries say nothing about such a node: a path through it matches nothing</b> (`at @7 nid` runs nothing, `cd @7` fails as any `cd` without a target does).

- ge: [cli/test/golden/ge/no-match/neighbours.golden](../../cli/test/golden/ge/no-match/neighbours.golden)

`tag` constructs its first path (4.6), so <b>`tag @7 a` fails as `mk` does for a written node that does not exist</b> (`MissingNodes`, 4.5).

- ge: [cli/test/golden/ge/path/spec-tag-written-nodes.golden](../../cli/test/golden/ge/path/spec-tag-written-nodes.golden)

### [2.1 `ls` and `preview`](../../cli/docs/commands.md#21-ls-and-preview)

`ls p` <b>prints one line for each distinct way the \*first walk\* of the path was walked, in every alternative of a union</b>: the labels of that walk and the node it ended at, followed by the node's tags and timestamp.

- ge: [ls a/c & b, in cli/docs/commands.md](../../cli/docs/commands.md#L101)
- ge: [cli/test/golden/ge/path/preview-selected-route.golden](../../cli/test/golden/ge/path/preview-selected-route.golden)

… <b>the labels of that walk and the node it ended at, followed by the node's tags and timestamp</b>.

- ge: [cli/test/golden/ge/directives/mk-tag-targets.golden](../../cli/test/golden/ge/directives/mk-tag-targets.golden)
- ge: [cli/test/golden/ge/path/preview-selected-route.golden](../../cli/test/golden/ge/path/preview-selected-route.golden)

<b>A reversed step is shown by its label alone, without the `~`</b>.

- ge: [cli/test/golden/ge/path/small-rules.golden](../../cli/test/golden/ge/path/small-rules.golden)

<b>Without a path, `ls` lists every edge out of the current node</b>.

- ge: [cli/test/golden/ge/hello-world.golden](../../cli/test/golden/ge/hello-world.golden)
- ge: [cli/test/golden/ge/damaged/one-shot-fsck-then-ls.golden](../../cli/test/golden/ge/damaged/one-shot-fsck-then-ls.golden)

<b>Two lines can show the same labels and target when the walk went through different nodes on the way</b>; a walk that is not the first is not shown, however it went:

- ge: [ls a/c, in cli/docs/commands.md](../../cli/docs/commands.md#L98)

… <b>a walk that is not the first is not shown, however it went</b>:

- ge: [ls b & a/c, in cli/docs/commands.md](../../cli/docs/commands.md#L104)

<b>The time is when the node was last changed</b>.

- ge: [shows the modification time, without saying whether it is another](../../cli/src/Models/Augmentation/Preview.hs#L112)
- ge: [lists when nodes were last changed, and with --created when they were created](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1089)

<b>`ls --created` shows when it was created instead</b>, and `ls --created --modified` shows both, in either order of the options with …

- ge: [shows the creation time instead](../../cli/src/Models/Augmentation/Preview.hs#L115)
- ge: [cli/test/golden/ge/path/ls-times.golden](../../cli/test/golden/ge/path/ls-times.golden)

… <b>`ls --created --modified` shows both, in either order of the options with the creation time first</b>.

- ge: [shows both, the creation time first, at the same distance](../../cli/src/Models/Augmentation/Preview.hs#L118)
- ge: [cli/test/golden/ge/path/ls-times.golden](../../cli/test/golden/ge/path/ls-times.golden)

<b>`ls --modified` is the same as `ls`</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/ls-times.golden](../../cli/test/golden/ge/path/ls-times.golden)
- other check: [ls, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L29)
- other check: [times, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L72)

<b>A node without a known time shows none; where only one of both is known, the other is a `-`</b>:

- ge: [shows both, the creation time first, at the same distance](../../cli/src/Models/Augmentation/Preview.hs#L118)
- Not checked: The case where only the creation time is known is not tested.

<a name="no-test-2"></a>A graph of node files keeps the times in its tree of dates: <b>the earliest that a node has there is when it was created, and the latest when it was last changed</b>.

- **Nothing checks this.**
- Not checked: In path/ls-times.golden all times are of the same moment.

<b>Beside a time of the last hour, `ls` says there how many more the tree has for the node</b>, as in `5 mins ago [+2]`.

- ge: [says how many more times the tree of dates has beside a recent change](../../cli/src/Models/Augmentation/Preview.hs#L125)

### [2.2 `cd`](../../cli/docs/commands.md#22-cd)

<b>`cd p` needs exactly one target and moves there</b>; otherwise it is an error naming the targets (none, or several), and the location does not change.

- ge: [cd a; nid, in cli/docs/commands.md](../../cli/docs/commands.md#L124)
- ge: [cli/test/golden/ge/directives/cd-targets.golden](../../cli/test/golden/ge/directives/cd-targets.golden)

… <b>otherwise it is an error naming the targets (none, or several)</b> …

- ge: [cd c, in cli/docs/commands.md](../../cli/docs/commands.md#L126)
- ge: [ge -e 'mk q; cd zz; mk r', in cli/docs/commands.md](../../cli/docs/commands.md#L759)

… <b>the location does not change</b>.

- ge: [cli/test/golden/ge/path/mk-small-rules.golden](../../cli/test/golden/ge/path/mk-small-rules.golden)

<b>`nid` prints the current node</b>.

- ge: [cd a; nid, in cli/docs/commands.md](../../cli/docs/commands.md#L124)

<b>`cd %origin` goes to the origin from anywhere, and `cd %system-nodes` to the root of the system nodes</b> (path-language.md).

- ge: [cli/test/golden/ge/directives/system-nodes.golden](../../cli/test/golden/ge/directives/system-nodes.golden)

### [2.3 `rmnf`](../../cli/docs/commands.md#23-rmnf)

`rmnf p` <b>deletes every target node, with all its edges</b>; with no target it does nothing and prints nothing.

- ge: [rmnf a, in cli/docs/commands.md](../../cli/docs/commands.md#L137)
- ge: [rmnf c, in cli/docs/commands.md](../../cli/docs/commands.md#L140)

… <b>with no target it does nothing and prints nothing</b>.

- ge: [cli/test/golden/ge/no-match/neighbours.golden](../../cli/test/golden/ge/no-match/neighbours.golden)

A system node (the origin, `tags`, …) is never deleted: <b>if one is among the targets the command fails and deletes nothing, not the other targets either</b>.

- ge: [cli/test/golden/ge/damaged/rmnf-system-node.golden](../../cli/test/golden/ge/damaged/rmnf-system-node.golden)

<b>`rmnf --dry-run p` deletes nothing and lists what `rmnf p` would delete: each target node, then each of their edges once</b>.

- ge: [lists the nodes that rmnf would delete with their edges, each once](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L972)

<b>It refuses what `rmnf` refuses</b>.

- ge: [refuses rmnf --dry-run of a system node as rmnf does](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L988)

### [2.4 `at`](../../cli/docs/commands.md#24-at)

`at p cmd` <b>expands `p` once, then runs `cmd` at each target in turn</b> (none: nothing runs, silently).

- ge: [at \* ls, in cli/docs/commands.md](../../cli/docs/commands.md#L159)
- ge: [cli/test/golden/ge/directives/at-targets-per-target.golden](../../cli/test/golden/ge/directives/at-targets-per-target.golden)
- Not checked: That `p` is expanded once is not shown by itself.

… <b>none: nothing runs, silently</b>).

- ge: [cli/test/golden/ge/no-match/neighbours.golden](../../cli/test/golden/ge/no-match/neighbours.golden)

<b>`at p c1; c2` is `at p c1` and then `c2`, once, at the original node</b>; write `at p {c1; c2}` to run both at each target.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [at, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L39)
- other check: [sequence, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L16)

… <b>write `at p {c1; c2}` to run both at each target</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [at a {cd b; nid}, in cli/docs/commands.md](../../cli/docs/commands.md#L167)
- other check: [at, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L39)
- other check: [term, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L19)

Paths in `cmd` <b>are relative to the target, and their directives are expanded there</b>: `at * mk z/%targets(@)` adds a `z` loop on every child.

- ge: [cli/test/golden/ge/directives/at-targets-per-target.golden](../../cli/test/golden/ge/directives/at-targets-per-target.golden)

<b>`at` adds no entry to it: inside `cmd`, `%history(0)` is the node `at` was run from and `%last` the node before that</b>.

- ge: [cd a; at b ls %last, in cli/docs/commands.md](../../cli/docs/commands.md#L163)
- ge: [cd a; at b ls %history(0), in cli/docs/commands.md](../../cli/docs/commands.md#L165)

<b>Afterwards `at` restores the history</b>, so the location is what it was before.

- ge: [cli/test/golden/ge/directives/at-restores-history.golden](../../cli/test/golden/ge/directives/at-restores-history.golden)

A `cd` inside `cmd` <b>changes the history (`%history(0)` then names the node it moved to) but not the node the following commands of `cmd` run at</b>.

- ge: [at a {cd b; ls %history(0)}, in cli/docs/commands.md](../../cli/docs/commands.md#L169)
- ge: [at a {cd b; mk q}, in cli/docs/commands.md](../../cli/docs/commands.md#L171)

<b>`at` stops at the first target where `cmd` fails; what it did at the targets before stays</b> (section 6).

- ge: [cli/test/golden/ge/damaged/one-shot-at-partly.golden](../../cli/test/golden/ge/damaged/one-shot-at-partly.golden)
- ge: [ge -e 'at (a + c) {nid; cd \~a}', in cli/docs/commands.md](../../cli/docs/commands.md#L767)

<b>An `rm`, `mv` or `cp` whose path matches nothing at a target is no failure</b> (3).

- ge: [cli/test/golden/ge/no-match/at.golden](../../cli/test/golden/ge/no-match/at.golden)
- ge: [at \* rm b, in cli/docs/commands.md](../../cli/docs/commands.md#L294)
- Not checked: Shown for `rm`; not looked for at `mv` and `cp`.

A warning about a path (path-language.md) <b>is given once, not once per target</b>.

- ge: [cli/test/golden/ge/path/join-does-nothing.golden](../../cli/test/golden/ge/path/join-does-nothing.golden)

### [2.5 `mg`](../../cli/docs/commands.md#25-mg)

`mg p1 p2 …` <b>merges every node its arguments reach into one</b>.

- ge: [cli/test/golden/ge/mg/several-arguments-several-nodes.golden](../../cli/test/golden/ge/mg/several-arguments-several-nodes.golden)
- ge: [cli/test/golden/ge/mg.golden](../../cli/test/golden/ge/mg.golden)

<b>It takes one argument or more, each of which must reach at least one node</b>, and the nodes must be two or more, a node reached more than once counted …

- ge: [cli/test/golden/ge/mg/not-single-node.golden](../../cli/test/golden/ge/mg/not-single-node.golden)
- ge: [cli/test/golden/ge/mg/same-label.golden](../../cli/test/golden/ge/mg/same-label.golden)

… <b>the nodes must be two or more, a node reached more than once counted once</b> …

- ge: [cli/test/golden/ge/mg/one-node.golden](../../cli/test/golden/ge/mg/one-node.golden)
- ge: [cli/test/golden/ge/mg/duplicate-arguments.golden](../../cli/test/golden/ge/mg/duplicate-arguments.golden)

… <b>which leaves one `foo` edge</b>.

- ge: [cli/test/golden/ge/mg/same-label.golden](../../cli/test/golden/ge/mg/same-label.golden)

<b>The nodes' edges are moved onto the one that survives (edges between merged nodes become loops)</b>, and the location is then the survivor.

- ge: [cli/test/golden/ge/mg-complex.golden](../../cli/test/golden/ge/mg-complex.golden)

… <b>the location is then the survivor</b>.

- ge: [cli/test/golden/ge/mg/keep-first.golden](../../cli/test/golden/ge/mg/keep-first.golden)
- ge: [mg c; nid, in cli/docs/commands.md](../../cli/docs/commands.md#L192)

<b>Only the edges that the survivor lacks are added to it, and its own edges and data are left as they are</b>, so that on a synced graph `mg` undoes no concurrent change of them elsewhere.

- ge: [writes neither edges nor data that stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2191)
- ge: [writes only what mg changes: the survivor's other edges stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1898)

`--yes` only matters on SQLite graphs, where `mg` follows other rules: <b>which node survives doesn't depend on the arguments, and the others redirect to it</b>.

- ge: [moves every edge to the first node by id, wherever the other one stood](../../cli/src/DAL/Log/MergeSpec.hs#L21)
- ge: [writes neither edges nor data that stay](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2191)

<b>A system node (the origin, `tags`, …) is never merged away: if one of the nodes is one, it survives whatever the order of the arguments</b>; two system nodes, or `--keep` on another node, is an error that changes nothing.

- ge: [cli/test/golden/ge/mg/origin-survives.golden](../../cli/test/golden/ge/mg/origin-survives.golden)

… <b>two system nodes, or `--keep` on another node, is an error that changes nothing</b>.

- ge: [cli/test/golden/ge/mg/origin-keep-error.golden](../../cli/test/golden/ge/mg/origin-keep-error.golden)

Otherwise <b>`--keep` before one argument (at most one) marks the survivor, which keeps its NID and its data</b>; the other nodes' data is discarded with a warning.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/mg/keep-middle.golden](../../cli/test/golden/ge/mg/keep-middle.golden)
- other check: [kept, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L66)

… <b>the other nodes' data is discarded with a warning</b>.

- ge: [cli/test/golden/ge/mg/keep-first.golden](../../cli/test/golden/ge/mg/keep-first.golden)

<b>That argument must reach exactly one node</b>.

- ge: [cli/test/golden/ge/mg/not-single-node.golden](../../cli/test/golden/ge/mg/not-single-node.golden)

<b>Otherwise the first node of the first argument survives</b>.

- ge: [cli/test/golden/ge/mg/several-arguments-several-nodes.golden](../../cli/test/golden/ge/mg/several-arguments-several-nodes.golden)
- ge: [mg c; nid, in cli/docs/commands.md](../../cli/docs/commands.md#L192)

<b>At most one of the nodes may then have data (an empty file is data too)</b>, and the survivor takes it, whichever node it came from; with data on several, …

- ge: [cli/test/golden/ge/mg/data-conflict.golden](../../cli/test/golden/ge/mg/data-conflict.golden)
- ge: [cli/test/golden/ge/mg/empty-data.golden](../../cli/test/golden/ge/mg/empty-data.golden)

… <b>the survivor takes it, whichever node it came from</b> …

- ge: [cli/test/golden/ge/mg/no-data-conflict.golden](../../cli/test/golden/ge/mg/no-data-conflict.golden)

… <b>with data on several, nothing changes and the error suggests a `--keep`</b> …

- ge: [cli/test/golden/ge/mg/data-conflict.golden](../../cli/test/golden/ge/mg/data-conflict.golden)

… <b>or naming that node when its argument reaches others too</b>).

- ge: [cli/test/golden/ge/mg/same-label-data-conflict.golden](../../cli/test/golden/ge/mg/same-label-data-conflict.golden)

### [2.7 History and URLs](../../cli/docs/commands.md#27-history-and-urls)

<b>In one command line they are expanded when their command runs, so in `cd a; cd %last` the `%last` is the location before `cd a`</b>.

- ge: [cd a; cd %last; nid, in cli/docs/commands.md](../../cli/docs/commands.md#L207)
- ge: [cli/test/golden/ge/directives/seq-expands-in-order.golden](../../cli/test/golden/ge/directives/seq-expands-in-order.golden)

<b>The import happens while the path is expanded, before the path is checked and before the command runs</b>.

- ge: [keeps the import of a URL on node files when its command fails](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1972)
- Not checked: That a refused path has imported its URL is not looked for here; the test has a command that fails.

<b>On a graph of node files it stays even if the path is then refused or the command fails</b>.

- ge: [keeps the import of a URL on node files when its command fails](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1972)
- Not checked: A refused path is not tested, only a command that fails.

<b>On a SQLite graph it is part of the command's one change and goes with the rest of the command if that fails</b> (for `at`, whose command is a change of its own at each target, the import of …

- ge: [imports a URL in the operation of the command that has it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1928)

… <b>for `at`, whose command is a change of its own at each target, the import of a URL in its path is a change of its own</b>).

- ge: [imports a URL of at in the operation of each target, and nothing for one that fails](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L1950)
- Not checked: The test has the URL in the command of `at`; one in the path of `at` was not confirmed.

<b>Each distinct URL is fetched at most once per command line, however often it is written or expanded</b> (repeated across `;` or at each target of an `at`), and later uses take the …

- ge: [fetches a URL once for a command line, also after its node was deleted](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L968)

… <b>later uses take the node of the first import while that node exists</b> …

- ge: [reuses a cached node that exists](../../cli/src/Graph/Command.hs#L724)
- ge: [imports again when the cached node was deleted](../../cli/src/Graph/Command.hs#L727)

… <b>makes a second node of the one download</b>).

- ge: [fetches a URL once for a command line, also after its node was deleted](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L968)
- ge: [imports again when the cached node was deleted](../../cli/src/Graph/Command.hs#L727)

<b>The URL is used exactly as it is typed: for the download, as the label of its edge (on a SQLite graph in NFC, like every label) and to tell URLs apart</b>.

- ge: [fetches a URL and labels its edge exactly as it was typed, in both stores](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L939)
- ge: [stores the fragment of a URL, and its text in NFC, but fetches it as typed](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L922)

<b>It begins with `http://` or `https://`, in any case, and a domain that isn't empty</b>, and letters such as `é` and brackets need no escapes.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [url, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L127)
- other check: [domain, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L130)
- Not checked: shared/syntax.json has no line whose domain is empty after `http://`.

… <b>letters such as `é` and brackets need no escapes</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [stores the fragment of a URL, and its text in NFC, but fetches it as typed](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L922)
- other check: [url char, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L132)

It extends to the next space, `{`, `}`, `|` or `"`, so <b>one followed by `;` or `)` needs a space before it</b>: `mk x/URL; ls`.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [url, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L127)
- other check: [url char, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L132)

### [2.8 `resolve`](../../cli/docs/commands.md#28-resolve)

`resolve p` <b>shows how `p` resolves at the current node: the route patterns it compiles to and what each matched</b> (path-route-ir.md).

- ge: [cli/test/golden/ge/path/resolve.golden](../../cli/test/golden/ge/path/resolve.golden)

<b>With `--mode query`, the default, the path is resolved as every query resolves it</b>, with `/@` after it, which joins its outputs; with `--mode raw` it is resolved …

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [resolve a/(b & x), in cli/docs/commands.md](../../cli/docs/commands.md#L227)
- other check: [resolve, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L30)
- other check: [mode, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L73)

… <b>with `--mode raw` it is resolved as written, so that the ends of the sides of a `&` need not meet</b>:

- ge: [resolve --mode raw a/(b & x), in cli/docs/commands.md](../../cli/docs/commands.md#L231)

Each alternative of the path (a side of a union) <b>gets a heading saying whether it matched</b>.

- ge: [cli/test/golden/ge/path/resolve.golden](../../cli/test/golden/ge/path/resolve.golden)

<b>Those that matched come first, in the order that commands go through them</b>.

- ge: [cli/test/golden/ge/path/resolve.golden](../../cli/test/golden/ge/path/resolve.golden)
- ge: [cli/test/golden/ge/path/mk-small-rules.golden](../../cli/test/golden/ge/path/mk-small-rules.golden)

The routes of the pattern, joined by `&`: <b>`current` is the node the path starts at, `$0`, `$1`, … are the nodes a match is free to choose, `@id` is a node the path names</b>, and each step is a numbered pattern edge (`e0`, `e1`, …) with its label, `*` or regex.

- ge: [cli/test/golden/ge/path/resolve.golden](../../cli/test/golden/ge/path/resolve.golden)

… <b>each step is a numbered pattern edge (`e0`, `e1`, …) with its label, `*` or regex</b>.

- ge: [cli/test/golden/ge/path/resolve.golden](../../cli/test/golden/ge/path/resolve.golden)

<b>A `where` line gives the tests on vertices, if any</b>.

- ge: [cli/test/golden/ge/path/mk-small-rules.golden](../../cli/test/golden/ge/path/mk-small-rules.golden)

The components of a match (the variables connected without passing a bound node, and their edges), <b>each with its solutions: a node for each variable, and the label taken by each edge whose label the pattern does not spell out</b>.

- ge: [cli/test/golden/ge/path/resolve.golden](../../cli/test/golden/ge/path/resolve.golden)

The witnesses, <b>counted (one solution of every component), and the targets</b>.

- ge: [cli/test/golden/ge/path/resolve.golden](../../cli/test/golden/ge/path/resolve.golden)

<b>After the alternatives come the nodes that resolving found missing</b>.

- ge: [cli/test/golden/ge/path/resolve.golden](../../cli/test/golden/ge/path/resolve.golden)

<a name="no-test-3"></a><b>A list of more than 20 is cut short</b>.

- **Nothing checks this.**
- Not checked: No golden of resolve lists so many missing nodes.

### [2.9 `%all(p)`](../../cli/docs/commands.md#29-allp)

`%all(p)` is the fork of every match of `p` from the node the walk is at, for a command that is to act on all of them: <b>`tag #group/members/%all(*) q` tags `q` with every member, where `tag #group/members/* q` asks which one</b>.

- ge: [cli/test/golden/ge/directives/all-tag.golden](../../cli/test/golden/ge/directives/all-tag.golden)
- ge: [cli/test/golden/ge/directives/all-ambiguous.golden](../../cli/test/golden/ge/directives/all-ambiguous.golden)

<b>Every command takes it</b>.

- ge: [cli/test/golden/ge/directives/all-tag.golden](../../cli/test/golden/ge/directives/all-tag.golden)
- ge: [cli/test/golden/ge/directives/all-note.golden](../../cli/test/golden/ge/directives/all-note.golden)
- Not checked: Shown for `tag`, `mk` and `ls`, not for the others.

<a name="no-test-4"></a>The size that `mk` and `tag` estimate (4.8) <b>is estimated of the path as typed with each `%all(…)` counted as one step, before anything is looked up</b>, and again of the path that each round of expanding leaves: the first …

- **Nothing checks this.**
- Not checked: No test comes near the limit with a %all.

<a name="no-test-5"></a>… <b>again of the path that each round of expanding leaves</b> …

- **Nothing checks this.**
- Not checked: No test comes near the limit with a %all.

<a name="no-test-6"></a>In the expanded path every match is a route of its own, counted with the steps before it, so <b>a `%all(…)` with `n` matches after `k` steps counts about `n × (k + 1)` of the 256</b>.

- **Nothing checks this.**
- Not checked: No test comes near the limit with a %all.

## [3. The edge commands: `rm`, `mv`, `cp`, `rn`, `cl`](../../cli/docs/commands.md#3-the-edge-commands-rm-mv-cp-rn-cl)

<b>The edge is the \*last step of the first walk\*</b>: the path is resolved as a query, and in each way it matched, the first walk …

- ge: [rm a & b, in cli/docs/commands.md](../../cli/docs/commands.md#L264)
- ge: [rm b & a, in cli/docs/commands.md](../../cli/docs/commands.md#L266)

<b>`rm` deletes that edge in every match; `mv` and `cp` move or copy it in every match</b>; `rn` and `cl` need exactly one \*distinct first walk\*: several matches that …

- ge: [rm c, in cli/docs/commands.md](../../cli/docs/commands.md#L308)
- ge: [mv c @1, in cli/docs/commands.md](../../cli/docs/commands.md#L326)
- Not checked: `cp` with several matches is not shown.

… <b>`rn` and `cl` need exactly one \*distinct first walk\*: several matches that agree on the first walk are one</b> …

- ge: [rn (a & b/c) z, in cli/docs/commands.md](../../cli/docs/commands.md#L274)
- ge: [rn (b/c & a) z, in cli/docs/commands.md](../../cli/docs/commands.md#L277)

… <b>no match is an error</b>.

- ge: [cli/test/golden/ge/path/edge-command-errors.golden](../../cli/test/golden/ge/path/edge-command-errors.golden)

<b>The order of the conjuncts decides which edge that is, and so whether `rn` finds one</b>:

- ge: [cli/test/golden/ge/path/rename-first-a.golden](../../cli/test/golden/ge/path/rename-first-a.golden)
- ge: [cli/test/golden/ge/path/rename-first-b.golden](../../cli/test/golden/ge/path/rename-first-b.golden)

<b>A reversed step names the edge it walked: `rm ~a` at the target of an `a` edge deletes that edge</b>.

- ge: [cli/test/golden/ge/path/rename-incoming.golden](../../cli/test/golden/ge/path/rename-incoming.golden)
- ge: [cli/test/golden/ge/path/move-incoming.golden](../../cli/test/golden/ge/path/move-incoming.golden)
- Not checked: Shown for `rn`, `mv` and `cp`; `rm ~a` was not found.

<b>A path whose first walk has no step (`rm (@ & a)`) is an error (`NoEdgeSelected`)</b>: put the conjunct with the edge first, `rm (a & @)`.

- ge: [cli/test/golden/ge/path/remove-zero-edge-source.golden](../../cli/test/golden/ge/path/remove-zero-edge-source.golden)
- ge: [cli/test/golden/ge/no-match/neighbours.golden](../../cli/test/golden/ge/no-match/neighbours.golden)

`rm`, and `mv` and `cp` for their first argument, <b>change nothing and print a notice on stderr</b>.

- ge: [cli/test/golden/ge/no-match/rm.golden](../../cli/test/golden/ge/no-match/rm.golden)
- ge: [cli/test/golden/ge/no-match/mv.golden](../../cli/test/golden/ge/no-match/mv.golden)
- ge: [cli/test/golden/ge/no-match/cp.golden](../../cli/test/golden/ge/no-match/cp.golden)

The notice is no failure: <b>the rest of a `;` line runs</b>, `ge -e` exits with 0, and `at p cmd` goes on to its other targets, where the …

- ge: [cli/test/golden/ge/no-match/seq.golden](../../cli/test/golden/ge/no-match/seq.golden)
- ge: [rm zz; ls a, in cli/docs/commands.md](../../cli/docs/commands.md#L289)

… <b>`ge -e` exits with 0</b> …

- ge: [cli/test/golden/ge/one-shot/warning.golden](../../cli/test/golden/ge/one-shot/warning.golden)

… <b>`at p cmd` goes on to its other targets, where the path may match (the notice then names the target)</b>.

- ge: [cli/test/golden/ge/no-match/at.golden](../../cli/test/golden/ge/no-match/at.golden)
- ge: [at \* rm b, in cli/docs/commands.md](../../cli/docs/commands.md#L294)

<b>A path of which some side of a union matches is a match, and prints nothing</b>.

- ge: [rm (a + zz), in cli/docs/commands.md](../../cli/docs/commands.md#L292)
- ge: [cli/test/golden/ge/no-match/neighbours.golden](../../cli/test/golden/ge/no-match/neighbours.golden)

### [3.1 `rm`](../../cli/docs/commands.md#31-rm)

`rm p` <b>deletes the selected edge of every match</b>.

- ge: [rm c, in cli/docs/commands.md](../../cli/docs/commands.md#L308)
- ge: [rm a/b, in cli/docs/commands.md](../../cli/docs/commands.md#L306)

<b>`rm --dry-run p` deletes nothing and lists the edges that `rm p` would delete, each once, also if several matches end in it</b>; when the path matches nothing it gives the same notice.

- ge: [lists the edges that rm would delete, and deletes nothing](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L958)
- ge: [lists an edge once that several walks end in](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L966)

… <b>when the path matches nothing it gives the same notice</b>.

- ge: [says rm --dry-run matched nothing as rm does](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L983)

### [3.2 `mv` and `cp`](../../cli/docs/commands.md#32-mv-and-cp)

`mv p q` <b>moves the selected edge of every match so that it leaves from `q`'s target instead</b> (for a reversed step, so that it arrives there); `cp p q` adds such an edge and keeps the original.

- ge: [mv c @1, in cli/docs/commands.md](../../cli/docs/commands.md#L326)
- ge: [cli/test/golden/ge/path/move-selected-branch.golden](../../cli/test/golden/ge/path/move-selected-branch.golden)

… <b>for a reversed step, so that it arrives there</b> …

- ge: [cli/test/golden/ge/path/move-incoming.golden](../../cli/test/golden/ge/path/move-incoming.golden)
- ge: [cli/test/golden/ge/path/copy-incoming.golden](../../cli/test/golden/ge/path/copy-incoming.golden)

… <b>`cp p q` adds such an edge and keeps the original</b>.

- ge: [cp a/b c/@3, in cli/docs/commands.md](../../cli/docs/commands.md#L324)
- ge: [cli/test/golden/ge/path/copy-into-folder.golden](../../cli/test/golden/ge/path/copy-into-folder.golden)

<b>`q` must reach exactly one node</b>, and is checked first: a bad `q` is an error even when `p` matches nothing.

- ge: [cli/test/golden/ge/no-match/neighbours.golden](../../cli/test/golden/ge/no-match/neighbours.golden)
- ge: [mv zz qq, in cli/docs/commands.md](../../cli/docs/commands.md#L85)

… <b>is checked first: a bad `q` is an error even when `p` matches nothing</b>.

- ge: [mv zz qq, in cli/docs/commands.md](../../cli/docs/commands.md#L85)
- ge: [cli/test/golden/ge/no-match/neighbours.golden](../../cli/test/golden/ge/no-match/neighbours.golden)

### [3.3 `rn` and `cl`](../../cli/docs/commands.md#33-rn-and-cl)

`rn p q` renames the one selected edge: `q` is a \*destination\*, a path whose last step is a literal label and <b>whose prefix (everything before that label) must reach exactly one node</b>; the edge is recreated under that node with the new label, and the original is …

- ge: [cli/test/golden/ge/path/clone-to-prefix.golden](../../cli/test/golden/ge/path/clone-to-prefix.golden)
- ge: [cli/test/golden/ge/path/rename-several-parents.golden](../../cli/test/golden/ge/path/rename-several-parents.golden)

… <b>the edge is recreated under that node with the new label, and the original is deleted (`cl` keeps it)</b>.

- ge: [rn a z, in cli/docs/commands.md](../../cli/docs/commands.md#L339)
- ge: [cl a/b c/@3/z, in cli/docs/commands.md](../../cli/docs/commands.md#L351)

The new edge hangs under the prefix node, not where the old one was: <b>with a bare label the prefix is the current node, so `rn a z` renames `a` in place but `rn a/b z` moves the edge up to the current node</b>.

- ge: [rn a/b z, in cli/docs/commands.md](../../cli/docs/commands.md#L342)

<b>A reversed source step is the edge it walked; renamed to a forward label it is turned round, and to a reversed label (`~z`) it keeps its direction</b>.

- ge: [at a rn \~a z, in cli/docs/commands.md](../../cli/docs/commands.md#L345)
- ge: [at a rn \~a \~z, in cli/docs/commands.md](../../cli/docs/commands.md#L348)
- ge: [cli/test/golden/ge/path/rename-incoming.golden](../../cli/test/golden/ge/path/rename-incoming.golden)

<b>the last step of its first walk is not a literal label (`*` or a regex: `DestinationLabelNotLiteral`), or it has no step at all (`@`: `NoDestinationLabel`)</b>;

- ge: [cli/test/golden/ge/path/edge-command-errors.golden](../../cli/test/golden/ge/path/edge-command-errors.golden)
- Not checked: A regex as the last step is not tested.

<b>its prefix reaches no node, or a node test after the label fails (`NoDestinationParent`)</b>, or it reaches several (`SeveralParents`; `--all-parents` then creates the edge under each);

- ge: [cli/test/golden/ge/path/edge-command-errors.golden](../../cli/test/golden/ge/path/edge-command-errors.golden)
- ge: [cli/test/golden/ge/path/rename-missing-destination.golden](../../cli/test/golden/ge/path/rename-missing-destination.golden)

… <b>or it reaches several (`SeveralParents`; `--all-parents` then creates the edge under each)</b>;

- ge: [cli/test/golden/ge/path/rename-several-parents.golden](../../cli/test/golden/ge/path/rename-several-parents.golden)
- ge: [cli/test/golden/ge/path/rename-all-parents.golden](../../cli/test/golden/ge/path/rename-all-parents.golden)
- ge: [cli/test/golden/ge/path/clone-all-parents.golden](../../cli/test/golden/ge/path/clone-all-parents.golden)

<b>it matches through several alternatives of a union that would make different edges</b> (`(y | z)`, `(y + z)`, or a `%targets(…)` with several nodes), which …

- ge: [cli/test/golden/ge/path/edge-command-errors.golden](../../cli/test/golden/ge/path/edge-command-errors.golden)
- ge: [rn --all-parents a (c \| d)/z, in cli/docs/commands.md](../../cli/docs/commands.md#L363)

<b>A `*` in the prefix is one alternative with several parents and does work with `--all-parents`</b>.

- ge: [rn --all-parents a \*/z, in cli/docs/commands.md](../../cli/docs/commands.md#L367)

<b>Alternatives that come to the same edge are no error</b>: `rn a (b/z | c/z)` works where `b` and `c` lead to one node.

- ge: [cli/test/golden/ge/path/rename-witnesses-one-parent.golden](../../cli/test/golden/ge/path/rename-witnesses-one-parent.golden)

A node test written after the last label is no step: <b>it tests the node at which the destination ends, which has to be the node at which the selected source walk ends</b>.

- ge: [rn a z/@1, in cli/docs/commands.md](../../cli/docs/commands.md#L378)
- ge: [cli/test/golden/ge/path/edge-command-errors.golden](../../cli/test/golden/ge/path/edge-command-errors.golden)

The end of the walk is not always the node the new edge leads to: <b>for a reversed last label it is the node the new edge leaves from, and for a reversed source step it is the source of the edge renamed</b>:

- ge: [rn a \~z/@1, in cli/docs/commands.md](../../cli/docs/commands.md#L381)
- ge: [at @1 rn \~a z/@0, in cli/docs/commands.md](../../cli/docs/commands.md#L384)

## [4. `mk`](../../cli/docs/commands.md#4-mk)

`mk p` makes the path hold from the current node: it walks `p` from left to right, <b>follows the edges that are there and creates the nodes and edges that are missing</b>.

- ge: [mk a/b/c, in cli/docs/commands.md](../../cli/docs/commands.md#L399)
- ge: [mk x/@1/b, in cli/docs/commands.md](../../cli/docs/commands.md#L422)

<b>It then says how many it created; if the path already holds, that is `created 0 new nodes and 0 new edges`</b>.

- ge: [cli/test/golden/ge/path/already-satisfied.golden](../../cli/test/golden/ge/path/already-satisfied.golden)
- ge: [mk a/b/c, in cli/docs/commands.md](../../cli/docs/commands.md#L399)

<b>`mk` does not append `/@`: the walks of a fork need not end at one node</b>.

- ge: [mk a & b, in cli/docs/commands.md](../../cli/docs/commands.md#L404)
- ge: [mk (a & b)/@, in cli/docs/commands.md](../../cli/docs/commands.md#L408)

A `+` in `mk` is `++`: <b>one side is chosen for the whole path</b>.

- ge: [cli/test/golden/ge/path/union-mk-shared-default.golden](../../cli/test/golden/ge/path/union-mk-shared-default.golden)

<b>Every node `mk` creates is a new node with a new id</b>.

- ge: [mk a/b/c, in cli/docs/commands.md](../../cli/docs/commands.md#L399)

Some paths have no such order, or are more than that walk is made for; <b>`mk` refuses them for their shape alone, before it reads the graph, also where the path already holds</b>, and says what to write instead (4.8).

- ge: [but a refused path is refused also when it resolves: mk b + \*/\*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L640)
- ge: [cli/test/golden/ge/path/spec-mk-refused-whatever-the-limit.golden](../../cli/test/golden/ge/path/spec-mk-refused-whatever-the-limit.golden)

### [4.1 What a step does](../../cli/docs/commands.md#41-what-a-step-does)

<b>A step written after a join stands in every walk that comes to the join, and its distance is the greatest it has in them</b>: in `(a/b & c)/@0/d` the `d` is at distance

- ge: [mk (a/b & c)/@0/d/@2 & x/@0/d, in cli/docs/commands.md](../../cli/docs/commands.md#L450)

<b>If there is one, it follows it. If there is none, it creates a new node and the edge to it</b>.

- ge: [mk a/b with an a edge puts b under its node](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L338)
- ge: [mk a/b/c, in cli/docs/commands.md](../../cli/docs/commands.md#L399)

<b>A step followed by `@N` goes to node `N`: along an edge if there is one, and along an edge it creates otherwise</b>.

- ge: [mk x/@1/b, in cli/docs/commands.md](../../cli/docs/commands.md#L422)
- ge: [mk a/@2, in cli/docs/commands.md](../../cli/docs/commands.md#L419)
- ge: [write a/@1/b/@2 for node 1](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L385)

The steps into a join (`/@` or `/!{…}`) go together: <b>to a node that one of them can follow an edge to, the others creating their edges to it</b>; or, if none can follow an edge, to one new node.

- ge: [a join takes a node one of its steps could follow an edge to](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L437)
- ge: [cli/test/golden/ge/path/walk-join-follows-or-asks.golden](../../cli/test/golden/ge/path/walk-join-follows-or-asks.golden)

… <b>if none can follow an edge, to one new node</b>.

- ge: [with none it creates one node with an edge for each step](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L442)

<a name="no-test-7"></a><b>The edge that one step of a join creates is never one that another step of the same join follows</b>.

- **Nothing checks this.**
- Not checked: No test names it. The random tests of mk against its laws may reach it.

<b>Two steps with the same label from the same node make one new node</b> (`a/b & a/c` creates one `a` edge).

- ge: [mk a/b & a/c shares the a node](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L327)

With `1 -b-> 2`, <b>`mk a/b/@2` does not look for a node that already has a `b` edge to 2</b>: it creates `0 -a-> new -b-> 2`.

- ge: [with 1 -b-\> 2, mk a/b/@2 creates 0 -a-\> new1 -b-\> 2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L382)
- ge: [cli/test/golden/ge/path/walk-far-side-edge-not-followed.golden](../../cli/test/golden/ge/path/walk-far-side-edge-not-followed.golden)

<b>`mk a/b/@2 & c/b/@2` creates two nodes; write `(a & c)/@/b/@2` for one</b>.

- ge: [mk a/b/@2 & c/b/@2 creates two nodes](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L375)
- ge: [mk (a & c)/@/b/@2 creates one](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L379)
- ge: [cli/test/golden/ge/path/walk-not-from-the-right.golden](../../cli/test/golden/ge/path/walk-not-from-the-right.golden)

<b>An edge that this command creates counts for a step like an edge of the graph, if the step that creates it is no further from the start of its walk than the step itself</b>:

- ge: [mk a & a/@2 creates only 0 -a-\> 2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L319)
- ge: [mk a/\~a creates only 0 -a-\> new1: it is still going left to right](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L321)
- ge: [the other way round the step follows: mk x/\~x/a & a/@2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L486)

`mk a & b/~b/a/@2` creates `0 -a-> new`, `0 -b-> new` and `0 -a-> 2`: <b>the first `a` is at distance 1 and does not see an edge that is created at distance 3</b>. Nor does it in `mk a/~a/a/@2`.

- ge: [mk a & b/\~b/a/@2 creates all three: the first a is one step along, the edge is created three along](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L483) – a step follows an edge this command creates only if the step that creates it is no further from the start of its route
- ge: [not an edge created further along the same route: mk a/\~a/a/@2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L506)

<b>The steps into a join are taken together, at the distance of the furthest of them</b>: they follow the edges created that far from the start or nearer, so in \`mk …

- ge: [a join is as far as the furthest of its steps: mk (x/y & a)/@ & a/@2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L497)

<a name="no-test-8"></a><b>An edge that one of them creates counts for other steps at the distance of the step that created it</b>.

- **Nothing checks this.**
- Not checked: No test names it. The random tests of mk against its laws may reach it.

<b>Where steps might each create an edge that another of them could follow, in a circle, there is no such order, and `mk` refuses the path</b> (`CircularSuppliers`, 4.8), as in `mk a & ~a`.

- ge: [steps that could follow each other's edges in a circle are refused](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L547)
- ge: [cli/test/golden/ge/path/walk-circle.golden](../../cli/test/golden/ge/path/walk-circle.golden)

<b>Steps that ask for the same edge are no circle: they are taken together, and `mk a & a` creates one `a` edge</b>.

- ge: [mk a & a is one edge](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L325)
- ge: [cli/test/golden/ge/path/duplicate-conjunction-repair.golden](../../cli/test/golden/ge/path/duplicate-conjunction-repair.golden)

They do when each is one step with the same label, direction, distance and test, such as `!{…}`, into a node that is not written: <b>`mk a/!{@1} & a/!{@1}` is one request, `mk a/!{@1} & a` is refused</b>.

- ge: [cli/test/golden/ge/path/mk-small-rules.golden](../../cli/test/golden/ge/path/mk-small-rules.golden)

<b>A `*` or regex step follows any edge whose label matches and that counts by rule 6, existing or created</b> (`mk * & a` creates only `a`).

- ge: [mk \* & a creates only 0 -a-\> new1](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L567)
- ge: [cli/test/golden/ge/path/walk-wildcard-follows-created.golden](../../cli/test/golden/ge/path/walk-wildcard-follows-created.golden)

<b>When it has to create an edge it has no label to create it with, and the command fails (`UnsupportedLabel`)</b>; it does not fall back to another way of creating the path that needs no label.

- ge: [a step that has to create one needs a label: mk \*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L589)
- ge: [cli/test/golden/ge/path/spec-mk-wildcard-label.golden](../../cli/test/golden/ge/path/spec-mk-wildcard-label.golden)

… <b>it does not fall back to another way of creating the path that needs no label</b>.

- ge: [cli/test/golden/ge/path/spec-mk-alternative-label.golden](../../cli/test/golden/ge/path/spec-mk-alternative-label.golden)
- ge: [mk \* + a, in cli/docs/commands.md](../../cli/docs/commands.md#L464)

<b>A way that needs a label but creates everything another way creates and more is dropped before that</b> (4.2), so `mk a + a/*` creates the `a`.

- ge: [a label-needing superset of another possibility is not needed: mk a + a/\*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L643)
- ge: [mk a + a/\*, in cli/docs/commands.md](../../cli/docs/commands.md#L474)

### [4.2 When a step has several edges to follow](../../cli/docs/commands.md#42-when-a-step-has-several-edges-to-follow)

If a step has edges to several nodes that it could follow, `mk` does not choose: it tries each, and <b>unless one way of creating the path is left by the rules below, it creates nothing, lists what it could create, and asks</b>.

- ge: [mk a/b with two a edges lists both](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L396)
- ge: [mk a/b, in cli/docs/commands.md](../../cli/docs/commands.md#L485)

<b>It makes no difference whether the edges are existing ones, ones this command creates, or both</b>.

- ge: [mk a & b & \*/c asks: c under the new a node or the new b node](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L571)
- ge: [cli/test/golden/ge/path/walk-existing-not-preferred.golden](../../cli/test/golden/ge/path/walk-existing-not-preferred.golden)

To choose, <b>write `@N` after the step for the node it should go to, or `!{@N}` for nodes it should not go to</b>.

- ge: [mk a/!{@1, @2}/b, in cli/docs/commands.md](../../cli/docs/commands.md#L495)
- ge: [cli/test/golden/ge/path/spec-mk-suggest-pin.golden](../../cli/test/golden/ge/path/spec-mk-suggest-pin.golden)

<b>A join has a way for each node that one of its steps could go to</b>: with `0 -a-> 1` and `0 -c-> 5`, `mk (a & c)/@` asks whether the two meet at 1 or at

- ge: [and asks when they could follow edges to different nodes](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L439)
- ge: [cli/test/golden/ge/path/walk-join-follows-or-asks.golden](../../cli/test/golden/ge/path/walk-join-follows-or-asks.golden)

<b>The order of the steps is decided from the path alone, before the graph is read, so `mk` refuses the path</b> (4.1, rule 7).

- ge: [two a steps with different tests could follow each other's edge: mk a/!{@1}/b & a/c is refused](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L403)

<b>Writing the node the other `a` goes to leaves nothing to decide: `mk a/!{@1}/b & a/@1/c`</b>.

- ge: [two a steps with different tests could follow each other's edge: mk a/!{@1}/b & a/c is refused](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L403)

<b>If the path already holds in some way, nothing is done</b>.

- ge: [one that creates nothing means the path resolves](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L455)
- ge: [a path that already resolves is a no-op: mk a + \*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L635)

<b>A way of creating the path that creates everything another way creates and more (up to the naming of new nodes) is not listed</b>, and ways that create the same are listed once.

- ge: [not one that creates everything another creates and more](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L449)

… <b>ways that create the same are listed once</b>.

- ge: [equal ones count once: mk a + a/@](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L453)
- ge: [a possibility is listed once, also with one much like it between its two walks](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L360)

<b>They are ordered by the number of nodes and edges created, then by a fixed order of their text</b>.

- ge: [cli/test/golden/ge/path/union-mk-shared-default.golden](../../cli/test/golden/ge/path/union-mk-shared-default.golden)
- ge: [cli/test/golden/ge/path/tag-way-contains-another.golden](../../cli/test/golden/ge/path/tag-way-contains-another.golden)
- Not checked: That the order of the text is fixed is only seen in the lists of the golden tests.

<b>None means that the path cannot hold (`Unsatisfiable`</b>, as in `mk a/%targets(zz)` when `zz` reaches nothing, 2.6), or that it needs a …

- ge: [cli/test/golden/ge/path/mk-cannot-be-constructed.golden](../../cli/test/golden/ge/path/mk-cannot-be-constructed.golden)
- ge: [cli/test/golden/ge/directives/empty-targets-note.golden](../../cli/test/golden/ge/directives/empty-targets-note.golden)

### [4.3 The list and its `use:` lines](../../cli/docs/commands.md#43-the-list-and-its-use-lines)

<b>An ambiguous `mk` lists at most five ways and says how many more there are</b>.

- ge: [cli/test/golden/ge/path/walk-more-than-five.golden](../../cli/test/golden/ge/path/walk-more-than-five.golden)
- ge: [cli/test/golden/ge/path/chain-scoped-mk-no-spelling.golden](../../cli/test/golden/ge/path/chain-scoped-mk-no-spelling.golden)

<b>Each is shown as the walks of the path with every position at a node (existing nodes as `@N`, new nodes as `new1`, `new2`, …), then `creates:` with the edges</b>, then, where there is one, `use: mk …` with a path that creates exactly that, …

- ge: [mk a/b & a/c, in cli/docs/commands.md](../../cli/docs/commands.md#L515)
- ge: [cli/test/golden/ge/path/ambiguous-construction.golden](../../cli/test/golden/ge/path/ambiguous-construction.golden)

… <b>`use: mk …` with a path that creates exactly that</b> …

- ge: [every line over the corpus creates exactly its possibility](../../cli/src/Models/PathPattern/Suggest.hs#L504)
- ge: [cli/test/golden/ge/path/spec-mk-suggest-run.golden](../../cli/test/golden/ge/path/spec-mk-suggest-run.golden)

<b>The path is the written path with `@N` after each step that went to an existing node where it had several to go to</b>, and `!{@N, …}` naming the others after each step that went to the new one.

- ge: [writes the node a step took: mk a/b with two a children](../../cli/src/Models/PathPattern/Suggest.hs#L424)

… <b>`!{@N, …}` naming the others after each step that went to the new one</b>.

- ge: [excludes the other nodes for the created one: mk c & \*/b](../../cli/src/Models/PathPattern/Suggest.hs#L456)

<b>It is written with `|` and `++` only (never `+`)</b>, so it means the same in every command.

- ge: [cli/test/golden/ge/path/mk-small-rules.golden](../../cli/test/golden/ge/path/mk-small-rules.golden)
- Not checked: The lines of the test have no union left in them.

<b>When the command ran at another node than the prompt's (inside `at`) the line is `use: at @N mk …`</b>, for `tag` it is a `tag` command, and when the command was given …

- ge: [cli/test/golden/ge/path/spec-mk-suggest-at.golden](../../cli/test/golden/ge/path/spec-mk-suggest-at.golden)
- ge: [at a mk b/c, in cli/docs/commands.md](../../cli/docs/commands.md#L533)

… <b>for `tag` it is a `tag` command</b> …

- ge: [cli/test/golden/ge/path/tag-sides-written-out.golden](../../cli/test/golden/ge/path/tag-sides-written-out.golden)

… <b>when the command was given `--max-repairs N` (5.2), the line gives it too</b>.

- ge: [cli/test/golden/ge/path/mk-max-repairs-is-the-commands.golden](../../cli/test/golden/ge/path/mk-max-repairs-is-the-commands.golden)

<b>A line is only shown when running it creates exactly what it stands beside, and when it is not a path that `mk` refuses</b> (4.8).

- ge: [every line over the corpus creates exactly its possibility](../../cli/src/Models/PathPattern/Suggest.hs#L504)
- ge: [shows no line that no command runs: mk a/!{@2} & (l/a/(c & d) & b)/(e & f)](../../cli/src/Models/PathPattern/Suggest.hs#L478)
- ge: [shows no line that would create something else: mk (a & b)/(@ + a)](../../cli/src/Models/PathPattern/Suggest.hs#L487)

<b>Otherwise `(no command was found that creates just this)` is printed in its place</b>:

- ge: [cli/test/golden/ge/path/chain-scoped-mk-no-spelling.golden](../../cli/test/golden/ge/path/chain-scoped-mk-no-spelling.golden)

<b>when the step could also have gone to another new node, which has no name to write</b>, even if the path would do without a name (section 8).

- ge: [has no line where the other node is a created one: mk a & b & \*/c](../../cli/src/Models/PathPattern/Suggest.hs#L467)
- ge: [cli/test/golden/ge/path/walk-wildcard-asks.golden](../../cli/test/golden/ge/path/walk-wildcard-asks.golden)

<b>when the copies of a step went different ways</b>, as in `mk a/(b & c)` with two `a` nodes: what is written after the one `a` applies to both copies;

- ge: [has no line where copies of a step went different ways: mk a/(b & c)](../../cli/src/Models/PathPattern/Suggest.hs#L471)

<b>when the way's side of a `|` union has no spelling as a path without unions</b>.

- ge: [cli/test/golden/ge/path/chain-scoped-mk-no-spelling.golden](../../cli/test/golden/ge/path/chain-scoped-mk-no-spelling.golden)

### [4.4 Unions in `mk`](../../cli/docs/commands.md#44-unions-in-mk)

A `+` is `++`: <b>no way of creating `mk (a + b)/(c & d)` mixes the sides between the copies</b>, so on an empty graph there is one way per side, and `mk` asks which.

- ge: [mk (a + b)/(c & d), in cli/docs/commands.md](../../cli/docs/commands.md#L557)
- ge: [cli/test/golden/ge/path/union-mk-shared-default.golden](../../cli/test/golden/ge/path/union-mk-shared-default.golden)

<b>A `|` written in `mk` chooses per copy, and offers the mixed ways too</b>: `mk (a | b)/(c & d)` has four, among them `a/c & b/d` and `b/c & a/d`.

- ge: [cli/test/golden/ge/path/union-mk-shared-default.golden](../../cli/test/golden/ge/path/union-mk-shared-default.golden)

<b>Where a side has several edges to follow, each is a way of its own: `mk (a/b ++ z)` with two `a` edges has three</b>.

- ge: [cli/test/golden/ge/path/mk-small-rules.golden](../../cli/test/golden/ge/path/mk-small-rules.golden)

### [4.5 Nodes written by their id](../../cli/docs/commands.md#45-nodes-written-by-their-id)

A node that the path writes as `@N` has to exist already: <b>a way of creating the path that would need a node `@N` that does not exist is no way</b>.

- ge: [a side of a union that needs one is no possibility; the others are](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L469)

<b>If that leaves none, `mk` fails (`MissingNodes`) and changes nothing</b>.

- ge: [ge -e 'mk a/@7', in cli/docs/commands.md](../../cli/docs/commands.md#L575)
- ge: [every written node that does not exist is named: mk a/@7/b/@8 & c/@2](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L463)
- ge: [cli/test/golden/ge/path/spec-mk-written-node.golden](../../cli/test/golden/ge/path/spec-mk-written-node.golden)

<b>A side of a union that needs such a node is left out, and the other sides are created as if it were not written</b>; a note names the side left out and the node, also when the path already …

- ge: [mk a/@7 + b, in cli/docs/commands.md](../../cli/docs/commands.md#L580)
- ge: [a side of a union that needs one is no possibility; the others are](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L469)

… <b>a note names the side left out and the node, also when the path already holds, and also after the list of an ambiguous `mk`</b>.

- ge: [cli/test/golden/ge/path/mk-left-out-side.golden](../../cli/test/golden/ge/path/mk-left-out-side.golden)
- ge: [cli/test/golden/ge/path/spec-mk-written-node-other-side.golden](../../cli/test/golden/ge/path/spec-mk-written-node-other-side.golden)

<b>This is not so for a side that `mk` refuses for its shape: that refuses the whole path</b> (4.8).

- ge: [a side with such a shape refuses the path, though another could be built: mk (c ++ b) & \~b](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L412)

<b>A node inside `!{…}` need not exist</b>: it only says where a step may not go.

- ge: [a node that is only excluded is no obstacle: mk a/!{@7}](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L467)
- ge: [mk a/!{@7}, in cli/docs/commands.md](../../cli/docs/commands.md#L585)

Since every walk starts at a node that exists, <b>every node `mk` creates hangs by an edge from the graph</b>.

- ge: [cli/test/golden/ge/path/mk-current-node-deleted.golden](../../cli/test/golden/ge/path/mk-current-node-deleted.golden)
- ge: [nor is the node it stands on created](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L477)
- Not checked: No test states it for all paths.

### [4.6 `tag`](../../cli/docs/commands.md#46-tag)

`tag p q` (or `t p q`) <b>is `mk p/./@T`, where `T` is the one node that `q` reaches</b> (none or several is an error, section 2): it creates what is missing for `p` …

- ge: [tag \#todo a/b, in cli/docs/commands.md](../../cli/docs/commands.md#L598)
- ge: [cli/test/golden/ge/path/tag-sides-written-out.golden](../../cli/test/golden/ge/path/tag-sides-written-out.golden)

… <b>none or several is an error, section 2</b> …

- ge: [cli/test/golden/ge/path/edge-command-errors.golden](../../cli/test/golden/ge/path/edge-command-errors.golden)

`#t` is `@<tags>/t`, so <b>`tag #todo a/b` tags the target of `a/b` with `todo`, creating the tag node if needed</b>.

- ge: [tag \#todo a/b, in cli/docs/commands.md](../../cli/docs/commands.md#L598)

As in `mk`: it reads `+` in `p` as `++`, <b>takes `--max-repairs N` before `p`</b> (5.2), estimates the size of `p` as typed (4.8), and refuses and fails as `mk` does (4.5, 4.8).

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/mk-max-repairs-is-the-commands.golden](../../cli/test/golden/ge/path/mk-max-repairs-is-the-commands.golden)
- other check: [tag, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L34)
- other check: [repairs, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L74)

… <b>estimates the size of `p` as typed (4.8), and refuses and fails as `mk` does</b> …

- ge: [cli/test/golden/ge/path/mk-refused-shapes.golden](../../cli/test/golden/ge/path/mk-refused-shapes.golden)
- ge: [cli/test/golden/ge/path/spec-tag-written-nodes.golden](../../cli/test/golden/ge/path/spec-tag-written-nodes.golden)
- ge: [does not refuse a path at the limit, though its edges to the target are more](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L481)

<b>When some match of `p` already has every end linked to `T`, `tag` changes nothing</b>.

- ge: [cli/test/golden/ge/path/tag-already-holds.golden](../../cli/test/golden/ge/path/tag-already-holds.golden)

<b>Otherwise it does not choose between several ways, and lists them as `mk` does (4.3), each with the `""` edges it creates</b>.

- ge: [cli/test/golden/ge/path/tag-several-matches.golden](../../cli/test/golden/ge/path/tag-several-matches.golden)
- ge: [cli/test/golden/ge/path/tag-sides-written-out.golden](../../cli/test/golden/ge/path/tag-sides-written-out.golden)

<b>It asks when `p` matches in several ways</b>; when `p` matches one way but could also be created another way (with \`0 -a-\> …

- ge: [cli/test/golden/ge/path/tag-several-matches.golden](../../cli/test/golden/ge/path/tag-several-matches.golden)

… <b>when `p` matches one way but could also be created another way</b> …

- ge: [cli/test/golden/ge/path/tag-prefix-holds-one-way.golden](../../cli/test/golden/ge/path/tag-prefix-holds-one-way.golden)

… <b>when a way creates what another creates and more</b> …

- ge: [cli/test/golden/ge/path/tag-way-contains-another.golden](../../cli/test/golden/ge/path/tag-way-contains-another.golden)

<b>To tag with every match of a path, write `%all(…)`</b>: `tag #group/members/%all(*) q` (2.9).

- ge: [cli/test/golden/ge/directives/all-tag.golden](../../cli/test/golden/ge/directives/all-tag.golden)

<b>`tag` does not say how much it created</b>.

- ge: [cli/test/golden/ge/directives/tag-history.golden](../../cli/test/golden/ge/directives/tag-history.golden)
- ge: [tag \#todo a/b, in cli/docs/commands.md](../../cli/docs/commands.md#L598)

<b>When it creates something, the target and the nodes it created get the same timestamp</b>; when it changes nothing, no timestamp is added.

- ge: [cli/test/golden/ge/directives/mk-tag-targets.golden](../../cli/test/golden/ge/directives/mk-tag-targets.golden)

… <b>when it changes nothing, no timestamp is added</b>.

- ge: [cli/test/golden/ge/path/tag-already-holds.golden](../../cli/test/golden/ge/path/tag-already-holds.golden)

<b>On a SQLite graph several tag nodes `@tags/t` are one tag, so `tag #t q` uses the first of them by id and does not ask</b>.

- ge: [tags with the first of several nodes that are one tag](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2595)

<b>If `T` has no node file, the edge into it is not written</b> (damaged-graphs.md).

- ge: [cli/test/golden/ge/damaged/missing-file-tag.golden](../../cli/test/golden/ge/damaged/missing-file-tag.golden)

### [4.7 One command after another](../../cli/docs/commands.md#47-one-command-after-another)

<b>It does (call these paths the \*class\*) when `q` begins with a step, both commands decide without asking, and the path writes no label twice and has no `*` or regex</b>, with one exception (below).

- ge: [leaves what mk p/q alone leaves, where no label is written twice, but for the exception](../../cli/src/Models/PathPattern/WalkSpec.hs#L439)

<b>After `mk a & b`, `mk (a & b)/@` asks at which of the two new nodes they meet</b>.

- ge: [cli/test/golden/ge/path/mk-small-rules.golden](../../cli/test/golden/ge/path/mk-small-rules.golden)

And <b>`mk a` cannot know that the `a` was to lead to node 2, so its node is left over</b>:

- ge: [but not cut just before @N: mk a then mk a/@2/(a & b) leaves an extra edge](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L690)
- ge: [cli/test/golden/ge/path/walk-staging-cut-before-node.golden](../../cli/test/golden/ge/path/walk-staging-cut-before-node.golden)

<b>A step finds an edge that `mk p` created further from the start</b>, and which the step did not see then (4.1, rule 6).

- ge: [nor when the first command adds an edge beside one that a step of its own follows](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L696)
- ge: [mk b & c/\~c/b/@4 ; mk (b & c/\~c/b/@4)/b, in cli/docs/commands.md](../../cli/docs/commands.md#L643)

With `0 -c-> 0`, `mk */a & c/b` adds an `a` and a `b` edge, <b>after which the `*` of `mk (*/a & c/b)/d` has three</b>.

- ge: [nor when a \* finds the edges that the first command created](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L703)

The exception is inside the class: with `0 -x-> 0` and `0 -x-> 5`, <b>`mk (x & @)/i/(l & @)/@/b` decides alone, but asks after `mk (x & @)/i/(l & @)/@`</b>.

- ge: [with no union: 1 -x-\> 1, 1 -x-\> 5 and (x & @)/i/(l & @)/@/b](../../cli/src/Models/PathPattern/WalkSpec.hs#L472)

That is the whole of the exception: <b>`mk p/q` may ask, listing the way that `mk p/q` alone takes, and beside it only ways that alone are dropped</b>.

- ge: [leaves what mk p/q alone leaves, where no label is written twice, but for the exception](../../cli/src/Models/PathPattern/WalkSpec.hs#L439)

### [4.8 Paths that `mk` refuses for their shape](../../cli/docs/commands.md#48-paths-that-mk-refuses-for-their-shape)

It finds them in the path as written (the first) or in what the path compiles to (the other four), before it reads the graph: <b>a refused path is refused whatever the graph holds, also where it already holds, and nothing is changed</b>.

- ge: [a refused path is refused whatever the graph holds](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L910)
- ge: [but a refused path is refused also when it resolves: mk b + \*/\*](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L640)

<b>`tag` refuses the same paths</b>.

- ge: [cli/test/golden/ge/path/mk-refused-shapes.golden](../../cli/test/golden/ge/path/mk-refused-shapes.golden)

<b>Where several shapes are found, the message is about the first of them in the order below, in the first alternative that has one</b>.

- ge: [cli/test/golden/ge/path/mk-small-rules.golden](../../cli/test/golden/ge/path/mk-small-rules.golden)

An estimate, from the path as written, <b>of how many steps its walks have over all its alternatives is more than 256</b>. The estimate counts high: it counts a union that a fork copies as if each …

- ge: [refuses a path over the limit](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L487)
- ge: [does not refuse a path at the limit, though its edges to the target are more](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L481)
- ge: [cli/test/golden/ge/path/mk-refused-shapes.golden](../../cli/test/golden/ge/path/mk-refused-shapes.golden)

The estimate counts high: <b>it counts a union that a fork copies as if each copy took a side of its own, also a `+` or `++`</b>, whose copies all take the same side.

- ge: [cli/test/golden/ge/path/mk-refused-shapes.golden](../../cli/test/golden/ge/path/mk-refused-shapes.golden)
- ge: [cli/test/golden/ge/path/mk-refusal-as-typed.golden](../../cli/test/golden/ge/path/mk-refusal-as-typed.golden)

<b>A walk leaves a node that is not written and comes back to it</b>: in `a/@/(@ & a)/@` the walk `a/a` ends where it began, at the `a` target.

- ge: [cli/test/golden/ge/path/mk-refused-shapes.golden](../../cli/test/golden/ge/path/mk-refused-shapes.golden)

<b>A `*` or regex step is one of several steps into a node that is not written, as in `(* & a)/@`</b>.

- ge: [a \* is not one of several steps into an unnamed node: mk (\~\* & b)/@ is refused](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L599)
- ge: [cli/test/golden/ge/path/mk-refused-shapes.golden](../../cli/test/golden/ge/path/mk-refused-shapes.golden)

<b>An alternative has more than one `*` or regex step, counting each copy that a fork makes</b>: `*/a & */c`, and also `*/(a & b)`, which is `*/a & */b`.

- ge: [mk \*/(a & b), in cli/docs/commands.md](../../cli/docs/commands.md#L666)
- ge: [cli/test/golden/ge/path/mk-refused-shapes.golden](../../cli/test/golden/ge/path/mk-refused-shapes.golden)

<b>Steps might each create an edge that another of them could follow (4.1, rule 7), so there is no order to take them in</b>.

- ge: [cli/test/golden/ge/path/mk-refused-shapes.golden](../../cli/test/golden/ge/path/mk-refused-shapes.golden)
- ge: [cli/test/golden/ge/path/walk-circle.golden](../../cli/test/golden/ge/path/walk-circle.golden)

<b>A step and its reverse from one node: `mk a & ~a`</b> (`a` could follow the edge that `~a` creates, and the other way round).

- ge: [cli/test/golden/ge/path/mk-refused-shapes.golden](../../cli/test/golden/ge/path/mk-refused-shapes.golden)
- ge: [mk a/!{@0} & \~a/!{@0}, in cli/docs/commands.md](../../cli/docs/commands.md#L687)
- Not checked: The two commands, `mk a ; mk ~a`, are not run.

<b>A join and another conjunct with one of its labels</b>: `mk a/b & (a & c)/@`.

- ge: [a join and a step that could follow its edge: mk (a & b)/@ & a is refused](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L444)

<b>A step that a fork copies, where one copy has a test: `mk i/(!{@1} & f)`</b> is `i/!{@1} & i/f`, two `i` steps that might each follow the other's edge.

- ge: [is suggested where every copy comes the same way](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L612)
- ge: [mk i/@/(!{@1} & f), in cli/docs/commands.md](../../cli/docs/commands.md#L691)
- Not checked: The test has `p/b/(c & !{@0})`, which has a step before it.

The current node written by its id: <b>at node 0, `mk (a & b)/@ & @0/a` is refused as `mk (a & b)/@ & a` is, while run at another node it is built</b>.

- ge: [the current node is the same written by its id: mk (a & b)/@ & @0/a](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L415)
- ge: [at @2 mk (a & b)/@ & @0/a, in cli/docs/commands.md](../../cli/docs/commands.md#L695)

<b>A side of a union that has one of these shapes refuses the whole path, though the other sides could be built</b>: `mk (c ++ b) & ~b` is refused for the side `b`, where `mk c & ~b` is built.

- ge: [a side with such a shape refuses the path, though another could be built: mk (c ++ b) & \~b](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L412)

## [5. Settings and limits](../../cli/docs/commands.md#5-settings-and-limits)

### [5.1 What a path compiles to](../../cli/docs/commands.md#51-what-a-path-compiles-to)

… a fork copies into `n` walks has up to `k^n` alternatives (`ls (a | b | c)/(d & e & f & g & h & i & j)` has 2187), and <b>groups written one after the other multiply their walks</b>.

- ge: [cli/test/golden/ge/path/union-many-alternatives.golden](../../cli/test/golden/ge/path/union-many-alternatives.golden)
- Not checked: The test has one group after a union. No test counts the walks of several groups.

<b>It prints `^C`, and nothing else unless the line had changed the graph by then</b>.

- ge: [says nothing when at is interrupted before it has written anything](../../cli/src/Executable/GraphEditor.hs#L1452)
- ge: [says nothing when the first command of a line is interrupted before it writes](../../cli/src/Executable/GraphEditor.hs#L1480)
- Not checked: The printed `^C` is not checked.

<b>Then a note follows for each part of the line that wrote, as after a failure (section 6), saying what stays</b>.

- ge: [says how many commands of a line had run when it is interrupted](../../cli/src/Executable/GraphEditor.hs#L1467)
- ge: [says at which targets at had changed the graph when it is interrupted](../../cli/src/Executable/GraphEditor.hs#L1444)
- ge: [says that the interrupted command had written, also the first of a line](../../cli/src/Executable/GraphEditor.hs#L1474)

<a name="no-test-9"></a><b>An `ls` or `at` of a URL counts as writing, since it imports the URL</b> (2.7; an interrupted `ls` on a SQLite graph undoes its import with it), and so …

- **Nothing checks this.**
- Not checked: It needs a web server.

… <b>so does a data file that the editor of `vi` changed</b>.

- ge: [says that vi had changed the data file when the line is interrupted](../../cli/src/Executable/GraphEditor.hs#L1818)

The node files of one change, and the data that it replaces or deletes, <b>are written whole before the interrupt takes effect, never half</b>, so the prompt can take a moment to come back, and an interrupted command may have been applied.

- ge: [is written for all of them before an interrupt ends the change](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L542)
- ge: [of a swap, at the signals …](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1243)

<b>`at` leaves the REPL at the node it was at, also when it is interrupted</b>.

- ge: [leaves the REPL where it was when at is interrupted](../../cli/src/Executable/GraphEditor.hs#L1463)

<b>A Ctrl-C at a half-typed line, or while TAB completion works, gives a new prompt</b>; one right after Enter stops that line's command.

- ge: [passes an interrupt on without waiting for such work](../../cli/src/Executable/GraphEditor/Completion.hs#L658)
- ge: [takes ctrl-c in the thread that asks, not in the session](../../cli/src/Executable/GraphEditor.hs#L1169)
- Not checked: The tests are of the parts. None types half a line in a REPL and reads the next prompt.

<a name="no-test-10"></a>… <b>one right after Enter stops that line's command</b>.

- **Nothing checks this.**
- Not checked: Not tested: it depends on when the key is pressed.

`ge -e` <b>ends at an interrupt, by the signal, as an interrupted program does</b> (a shell shows exit status 130), and prints nothing of its own but the notes above, on stderr.

- ge: [ends by the signal and prints nothing](../../cli/src/Executable/GraphEditor.hs#L1638)

… <b>prints nothing of its own but the notes above, on stderr</b>.

- ge: [ends by the signal and prints nothing](../../cli/src/Executable/GraphEditor.hs#L1638)
- ge: [says what the line had changed, at SIGTERM and SIGHUP as at an interrupt](../../cli/src/Executable/GraphEditor.hs#L1663) – A ge that the test starts has at a signal what this process has as it starts it: one ignored here is ignored there, and one caught here is at its default there. The test runner (tasty) catches SIGTERM and SIGHUP, and the runtime SIGINT, also when the tests were started ignoring them (as SIGHUP under nohup), so each of them can be checked. One that this process ignores when the test runs could not be: the test fails then, and says so, after checking the others.

<b>A second interrupt ends it without the notes, though not in the middle of a change</b>.

- ge: [ends at the second Ctrl-C after what cleans up, also when it is stuck](../../cli/src/Executable/GraphEditor.hs#L1087)
- ge: [of a swap, at the signals …](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L1243)
- Not checked: That the notes are left out at the second interrupt is not checked.

SIGTERM, and SIGHUP (the terminal closed) <b>end `ge` as an interrupt does, with the notes and the damage warning on stderr</b>.

- ge: [says what the line had changed, at SIGTERM and SIGHUP as at an interrupt](../../cli/src/Executable/GraphEditor.hs#L1663)
- Not checked: The damage warning is checked for an interrupt only.

<b>It ends at once where the terminal takes its output, and otherwise within about half a second</b>, losing what it had not written by then (the history too, if it was held up writing).

- ge: [ends by SIGTERM in time when nothing takes what it has to say](../../cli/src/Executable/GraphEditor.hs#L1687)

<b>A second signal ends it without those waits</b>, though not in the middle of a change.

- ge: [ends at a second SIGTERM without waiting for what it has to say](../../cli/src/Executable/GraphEditor.hs#L1886)

<b>A signal that `ge` was started ignoring (SIGHUP under `nohup`) stays ignored</b>.

- ge: [stays when it gets a signal that it was started to ignore](../../cli/src/Executable/GraphEditor.hs#L1871)

Where `ge` leads its session (a terminal or a program started it directly, not through a shell) and the terminal takes no output, <b>what is queued for it is discarded, and the terminal is left discarding output</b> (its `FLUSHO` flag set, which Linux ignores).

- ge: [ends by SIGTERM in time while it writes when it leads its session and nobody reads](../../cli/src/Executable/GraphEditor.hs#L1972)
- Not checked: The test checks that `ge` ends in time, not the flag that the terminal is left with.

Either way, <b>damage that the line had read past by then is still warned of</b> (section 7).

- ge: [warns of the damage that the line had read past](../../cli/src/Executable/GraphEditor.hs#L1642)

### [5.2 Walks: `--max-repairs`](../../cli/docs/commands.md#52-walks---max-repairs)

… walk of it, in the sense of the introduction, at once), with one node taken wherever a step had edges to several: <b>`n` edges at each of `k` steps are `n^k` walks, and every one is walked before any is dropped</b> (4.2).

- ge: [cli/test/golden/ge/path/mk-limit-counts-walks.golden](../../cli/test/golden/ge/path/mk-limit-counts-walks.golden)
- ge: [walks that are not listed count](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1193)

`mk` counts the walks it makes, over all the alternatives of the path, and <b>stops with an error (`TooManyRepairs`), nothing changed, as soon as there are more than the limit</b>: 5000, unless the option `--max-repairs N`, given before the path, says …

- ge: [one under it is an error](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1190)
- ge: [stops a path with more walks at once](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1232)
- ge: [cli/test/golden/ge/path/spec-mk-too-many-repairs.golden](../../cli/test/golden/ge/path/spec-mk-too-many-repairs.golden)

… <b>5000, unless the option `--max-repairs N`, given before the path, says otherwise</b> …

- ge: [stops a path with more walks at once](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1232)
- ge: [cli/test/golden/ge/path/mk-limit-counts-walks.golden](../../cli/test/golden/ge/path/mk-limit-counts-walks.golden)
- Not checked: The tests take the default from the code (`defaultMaxRepairs`); none would fail if it were not 5000.

… <b>`N` a positive number, or `unlimited`</b>).

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/spec-mk-too-many-repairs.golden](../../cli/test/golden/ge/path/spec-mk-too-many-repairs.golden)
- other check: [repairs, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L74)
- other check: [unlimited, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L76)
- other check: [positive, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L77)

<b>A path that already holds is found to hold whatever the limit</b>.

- ge: [with more walks than the default](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1249)
- ge: [with a limit of one](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1261)

<b>Writing `@N` after a step leaves it one node to go to and divides the count</b>.

- ge: [cli/test/golden/ge/path/mk-limit-counts-walks.golden](../../cli/test/golden/ge/path/mk-limit-counts-walks.golden)

<b>Steps that have one edge to follow, or none, do not multiply anything</b>: ten existing conjuncts and a new one are one walk.

- ge: [a step with one edge to follow is one walk, however many there are](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1199)

<b>The count is of walks made, not of ways listed</b>: ways that create more than another are walked and then dropped.

- ge: [walks that are not listed count](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1193)
- ge: [cli/test/golden/ge/path/mk-limit-counts-walks.golden](../../cli/test/golden/ge/path/mk-limit-counts-walks.golden)

It is an option of `mk` and `tag` alone, since it limits what they do with the whole path; <b>another command reads it as a path and fails to parse</b>, and an `%override` that sets it is a parse error (path-language.md).

- ge: [cli/test/golden/ge/path/spec-mk-too-many-repairs.golden](../../cli/test/golden/ge/path/spec-mk-too-many-repairs.golden)
- Not checked: Shown for `ls`.

<b>The `use:` lines of an ambiguous `mk` are confirmed within the command's limit</b>, and repeat the option when it was given (4.3).

- ge: [walks each line within the command's limit](../../cli/src/Models/PathPattern/Suggest.hs#L427)

### [5.3 `%override({plus = …}, p)`](../../cli/docs/commands.md#53-overrideplus---p)

`plus = shared` reads every `+` in `p` as `++`, `plus = relational` as `|`, in any command; <b>the innermost override wins</b>, `|` and `++` written in `p` are unaffected, and a `+` inside a `%targets(…)` …

- ge: [the innermost override wins, and \| and ++ are unaffected](../../cli/src/Models/PathPattern/CompileSpec.hs#L1253)

… <b>`|` and `++` written in `p` are unaffected</b> …

- ge: [the innermost override wins, and \| and ++ are unaffected](../../cli/src/Models/PathPattern/CompileSpec.hs#L1253)
- Not checked: Only a `++` is in the test, no `|`.

### [5.4 `%override({label-texts = …}, p)`](../../cli/docs/commands.md#54-overridelabel-texts---p)

<b>With `label-texts = skip`, the default, it skips the label, and the command says how many labels were skipped (`label-text-missing`, or `label-text-not-readable` with what is wrong with each file)</b>.

- ge: [skips labels without their texts in a regex, or waits for the texts](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2919)
- ge: [goes on without a label text that it can't read, and says why](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2648)

<b>A command that changes the graph and needs one node or edge is refused if a regex skips a label in the path of it</b>, since the skipped label could match too (`label-skipped`).

- ge: [refuses to change the one place that a path leads to if a regex skipped a label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2783)

<b>Such paths are both paths of `rn` and `cl` (with `--all-parents` only the first), the last argument of `mv`, `cp` and `tag`, the path of `sd` and `swd`, an argument of `mg` with `--keep`, and the path of `mk` and the first of `tag`, outside a `%all(…)`</b>.

- ge: [refuses to change the one place that a path leads to if a regex skipped a label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2783)
- Not checked: `cl` is tested with the label in its first path only.

<b>Write the label by its id there, wait for the texts if they are only missing on this device, or write `label-texts = skip` around the regex to go on without the label</b>.

- ge: [refuses to change the one place that a path leads to if a regex skipped a label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2783)
- ge: [waits for the texts of the one place that a path leads to if it says so](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2853)

<b>What takes every match goes on with those it finds: `rm`, `rmnf`, `at`, the first argument of `mv` and `cp`, and the other arguments of `mg`. So does `cd`</b>, which changes nothing.

- ge: [refuses to change the one place that a path leads to if a regex skipped a label](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2783)

<b>With `label-texts = wait` the command has the sync service download the texts that the regexes in `p` need, and waits for them</b>, also for a regex inside a `%targets(…)` in `p`.

- ge: [skips labels without their texts in a regex, or waits for the texts](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2919)

<a name="no-test-11"></a>… <b>also for a regex inside a `%targets(…)` in `p`</b>.

- **Nothing checks this.**
- Not checked: The test has the override inside `%targets(…)`, not around it.

<b>Around the whole path of an `ls`, it also waits for the texts of the labels that are listed</b>.

- ge: [skips labels without their texts in a regex, or waits for the texts](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2919)

<b>If a text doesn't come within 30 seconds</b>, if the sync service isn't running, or if nothing can bring the text (its file …

- ge: [gives up after a while, but leaves the want](../../cli/src/DAL/Log/Wants.hs#L254)
- Not checked: The 30 seconds are not checked, nor a command that gives up.

… <b>if the sync service isn't running, or if nothing can bring the text (its file can't be read, or the graph isn't synced), the command fails and changes nothing</b>.

- ge: [waits for the texts of the one place that a path leads to if it says so](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2853)

<b>The innermost override wins</b>.

- ge: [skips labels without their texts in a regex, or waits for the texts](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2919)

<b>A text over 64 KiB is never read for a regex, so that label is skipped and counted too, also with `label-texts = wait`</b> (`label-text-too-long`).

- ge: [skips a label whose text is too long in a regex, and says so only there](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2707)

<b>The refusal above holds for it as well</b>.

- ge: [skips a label whose text is too long in a regex, and says so only there](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2707)

## [6. When a command fails](../../cli/docs/commands.md#6-when-a-command-fails)

A warning (`JoinDoesNothing`, damage that was only read) and the notice of an `rm`, `mv` or `cp` that matched nothing (3) <b>are not failures, nor is an `ls` that finds no targets</b>.

- ge: [cli/test/golden/ge/one-shot/warning.golden](../../cli/test/golden/ge/one-shot/warning.golden)
- ge: [is 0 for a command that only warns](../../cli/src/Executable/GraphEditor.hs#L1991)
- ge: [ls zz/@7, in cli/docs/commands.md](../../cli/docs/commands.md#L78)

In the REPL <b>the error is printed on stderr (a parse error on stdout) and the next line is read</b>.

- ge: [cli/test/golden/ge/path/spec-mk-too-many-repairs.golden](../../cli/test/golden/ge/path/spec-mk-too-many-repairs.golden)
- ge: [cli/test/golden/ge/mg/not-single-node.golden](../../cli/test/golden/ge/mg/not-single-node.golden)

`ge GRAPH -e 'line'` runs the one line and exits: <b>with 0 when every command ran, with 1 when one failed or the line does not parse</b>.

- ge: [cli/test/golden/ge/one-shot/success.golden](../../cli/test/golden/ge/one-shot/success.golden)
- ge: [cli/test/golden/ge/one-shot/error.golden](../../cli/test/golden/ge/one-shot/error.golden)
- ge: [cli/test/golden/ge/one-shot/parse-error.golden](../../cli/test/golden/ge/one-shot/parse-error.golden)

On a `;` line the commands run from left to right, and the line stops at the first that fails: <b>the commands after it are not run, and what the commands before it did stays, which a note after the error says</b>.

- ge: [cli/test/golden/ge/one-shot/seq-stops-at-error.golden](../../cli/test/golden/ge/one-shot/seq-stops-at-error.golden)
- ge: [ge -e 'mk q; cd zz; mk r', in cli/docs/commands.md](../../cli/docs/commands.md#L759)

<b>The same holds inside the braces of an `at` block</b>, and across the targets of an `at`, which stops at the first target where …

- ge: [ge -e 'at (a + c) {nid; cd \~a}', in cli/docs/commands.md](../../cli/docs/commands.md#L767)

… <b>`at` adds a note of its own that names those targets</b>.

- ge: [cli/test/golden/ge/damaged/one-shot-at-partly.golden](../../cli/test/golden/ge/damaged/one-shot-at-partly.golden)
- ge: [ge -e 'at (a + c) {nid; cd \~a}', in cli/docs/commands.md](../../cli/docs/commands.md#L767)

<b>They fail when they find or leave damage, which is for the exit code, and do not stop the line</b>: `ge -e 'fsck; fix'` lists the damage, repairs it, and exits with 1 because …

- ge: [cli/test/golden/ge/damaged/one-shot-fsck-then-fix.golden](../../cli/test/golden/ge/damaged/one-shot-fsck-then-fix.golden)
- ge: [cli/test/golden/ge/damaged/one-shot-fix-not-repaired.golden](../../cli/test/golden/ge/damaged/one-shot-fix-not-repaired.golden)

<b>On a SQLite graph `fsck` also fails if it couldn't check all</b>.

- ge: [a file that can't be read, in cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L897)

`ge --dry-run` (with `-e` or as a REPL) <b>prints the changes instead of writing them, and leaves the node files as they were</b>.

- ge: [says what a change would delete, then what it would write, by file name](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L651)
- Not checked: The tests use `-e`, not the REPL.

For each change <b>it prints a `would delete at path: …` line for each node file that it would delete, then a `would write: …` line for each that it would write, then a `delete data for …` line for the data of each node that would be deleted</b>.

- ge: [says what a change would delete, then what it would write, by file name](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L651)
- ge: [ge --dry-run -e 'rm a', in cli/docs/commands.md](../../cli/docs/commands.md#L776)

<b>`mk` says `would create …` instead of `created …`</b>.

- ge: [says what mk would create, and creates nothing](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L709)

<b>`fix --dry-run` lists the repairs and nothing more</b>; `fix` under `ge --dry-run` lists them and then `Would write node: …` lines, …

- ge: [cli/test/golden/ge/damaged/fix-dry-run.golden](../../cli/test/golden/ge/damaged/fix-dry-run.golden)

<a name="no-test-12"></a>… <b>`fix` under `ge --dry-run` lists them and then `Would write node: …` lines</b> …

- **Nothing checks this.**
- Not checked: No golden has fix under --dry-run.

Since the node files are not written, <b>a later command of the line sees the graph as it was and not as the earlier ones would have left it</b>, so a line in which one command builds on what another wrote can end …

- ge: [says what mk would create, and creates nothing](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L709)

`ge` <b>writes its standard output a line at a time, also into a pipe or a file</b>.

- ge: [has written what the line printed when SIGTERM ends it](../../cli/src/Executable/GraphEditor.hs#L1810)

When a line cannot be written, <b>`ge -e` fails (`output-failed`) with exit status 1, and runs nothing more of the line</b>; with standard error closed as well it says nothing.

- ge: [fails, and says why, when its output cannot be written](../../cli/src/Executable/GraphEditor.hs#L1709)
- ge: [does not go on with the line when what a command prints cannot be written](../../cli/src/Executable/GraphEditor.hs#L1787)

… <b>with standard error closed as well it says nothing</b>.

- ge: [fails at once when its standard output and error are both closed](../../cli/src/Executable/GraphEditor.hs#L1769)

<b>The REPL reports it as that command's error and reads the next line</b>.

- ge: [reports output that could not be written as what it is](../../cli/src/Executable/GraphEditor.hs#L879)
- Not checked: That the REPL reads the next line is not shown.

When the reader of its output has gone (`ge -e '…' | head`), <b>`ge` ends by SIGPIPE (exit status 141 to a shell), as such a program does, and says nothing; the REPL does the same</b>.

- ge: [ends by SIGPIPE, not with success, when the reader of its output has gone](../../cli/src/Executable/GraphEditor.hs#L1725)

<b>A standard input that is closed is the end of the input: the REPL says `Goodbye!` and ends</b>.

- ge: [cli/test/golden/ge/path/mk-small-rules.golden](../../cli/test/golden/ge/path/mk-small-rules.golden)
- Not checked: Every golden test of the REPL ends so at the end of its input; none has a standard input that is closed from the start.

## [7. Damaged graphs](../../cli/docs/commands.md#7-damaged-graphs)

A graph of node files is a directory of them, and <b>every edge is recorded in the file of each of its two nodes</b>.

- ge: [cli/test/golden/ge/hello-world.golden](../../cli/test/golden/ge/hello-world.golden)
- ge: [cli/test/golden/ge/damaged/fsck-every-kind.golden](../../cli/test/golden/ge/damaged/fsck-every-kind.golden)

<b>Files that contradict each other, are missing or cannot be read are \*damage\*</b>.

- ge: [cli/test/golden/ge/damaged/fsck-every-kind.golden](../../cli/test/golden/ge/damaged/fsck-every-kind.golden)

A command that changes something <b>is refused before it writes anything if the node files it read or would write are damaged (`damaged-graph`, with a line for each finding)</b>.

- ge: [cli/test/golden/ge/damaged/missing-file-rm.golden](../../cli/test/golden/ge/damaged/missing-file-rm.golden)
- ge: [cli/test/golden/ge/damaged/missing-file-cp.golden](../../cli/test/golden/ge/damaged/missing-file-cp.golden)
- ge: [cli/test/golden/ge/damaged/id-mismatch-mk.golden](../../cli/test/golden/ge/damaged/id-mismatch-mk.golden)

<b>What a command read in any of its steps counts for every change it then makes</b>, so an `mg`, an `at` or a `%targets(…)` that read past damage refuses the change it leads to.

- ge: [cli/test/golden/ge/damaged/one-decision-garbage.golden](../../cli/test/golden/ge/damaged/one-decision-garbage.golden)
- ge: [cli/test/golden/ge/damaged/one-shot-decision-mg-targets-missing.golden](../../cli/test/golden/ge/damaged/one-shot-decision-mg-targets-missing.golden)
- ge: [… writes nothing past …, also in a dry run](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L774)

<b>The refusal is of that change only, and what the command wrote before it stays, as on a `;` line</b>.

- ge: [cli/test/golden/ge/damaged/one-shot-at-partly.golden](../../cli/test/golden/ge/damaged/one-shot-at-partly.golden)
- ge: [cli/test/golden/ge/damaged/id-mismatch-seq.golden](../../cli/test/golden/ge/damaged/id-mismatch-seq.golden)

<b>A command that only reads goes on and warns (`damaged-graph` too) when the command line is done</b>, also when the line fails or is interrupted.

- ge: [cli/test/golden/ge/damaged/missing-file-ls.golden](../../cli/test/golden/ge/damaged/missing-file-ls.golden)
- ge: [cli/test/golden/ge/damaged/one-shot-decision-at-ls-lone-record.golden](../../cli/test/golden/ge/damaged/one-shot-decision-at-ls-lone-record.golden)

… <b>also when the line fails or is interrupted</b>.

- ge: [warns of the damage it read however the command line ends](../../cli/src/DAL/Interpreters/GraphEditingSpec.hs#L993)
- ge: [warns of the damage that the line had read past](../../cli/src/Executable/GraphEditor.hs#L1642)

<b>`fsck` reads every node file and lists all damage</b>; `fix` repairs what it can and says what it cannot.

- ge: [cli/test/golden/ge/damaged/fsck-every-kind.golden](../../cli/test/golden/ge/damaged/fsck-every-kind.golden)

… <b>`fix` repairs what it can and says what it cannot</b>.

- ge: [cli/test/golden/ge/damaged/fix-every-kind.golden](../../cli/test/golden/ge/damaged/fix-every-kind.golden)
- ge: [cli/test/golden/ge/damaged/fix-id-in-doubt.golden](../../cli/test/golden/ge/damaged/fix-id-in-doubt.golden)

<b>On a SQLite graph `fsck` checks the database, and says what helps; `fix` repairs nothing there</b> (sqlite-graphs.md).

- ge: [checks a graph with fsck, and says that fix is for node files](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L805)
- ge: [finds tables that aren't what the log gives:, in cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs](../../cli/src/Executable/GraphEditor/FsckSQLiteSpec.hs#L227)
