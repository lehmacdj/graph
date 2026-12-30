# The path language

[The document](../../cli/docs/path-language.md) · [All documents](README.md)

<details><summary>1 of 279 rules have no test</summary>

- What has happened by then stays: the directives of the path are expanded first, so a URL in it is imported already, and the commands before this one on a `;` line and the earlier targets of an … [↓](#no-test-1)

</details>

<details><summary>Sections</summary>

- [1. Syntax](#1-syntax)
  - [1.1 Labels, quoting and regexes](#11-labels-quoting-and-regexes)
  - [1.2 Labels that are nodes](#12-labels-that-are-nodes)
- [2. Meaning](#2-meaning)
  - [2.1 A walk](#21-a-walk)
  - [2.2 Reversal](#22-reversal)
  - [2.3 Forks](#23-forks)
  - [2.4 Sequencing a fork: the product rule](#24-sequencing-a-fork-the-product-rule)
  - [2.5 Joins](#25-joins)
  - [2.6 Fixed nodes](#26-fixed-nodes)
  - [2.7 Exclusion](#27-exclusion)
  - [2.8 Any label and regexes](#28-any-label-and-regexes)
  - [2.9 Unions](#29-unions)
  - [2.10 What a query adds](#210-what-a-query-adds)
  - [2.11 `%all(p)`: every match](#211-allp-every-match)
- [3. Refused and warned paths](#3-refused-and-warned-paths)
  - [3.1 A product may not copy a meeting point](#31-a-product-may-not-copy-a-meeting-point)
  - [3.2 A join that does nothing (warning)](#32-a-join-that-does-nothing-warning)
  - [3.3 Parse errors](#33-parse-errors)
  - [3.4 No limit on what a query comes to](#34-no-limit-on-what-a-query-comes-to)
- [4. Laws](#4-laws)
  - [4.1 Regrouping](#41-regrouping)
  - [4.2 Side order never matters; a side written twice is two sides](#42-side-order-never-matters-a-side-written-twice-is-two-sides)
  - [4.3 The empty side](#43-the-empty-side)
  - [4.4 Adding a side never removes a result](#44-adding-a-side-never-removes-a-result)
  - [4.5 `*` is the `|` of all labels](#45--is-the--of-all-labels)
  - [4.6 The product identity](#46-the-product-identity)
  - [4.7 Left distribution: holds without joins and `++`](#47-left-distribution-holds-without-joins-and-)
  - [4.8 Right distribution: holds for a prefix without joins](#48-right-distribution-holds-for-a-prefix-without-joins)
  - [4.9 Unions and sequencing](#49-unions-and-sequencing)
  - [4.10 A conjunct written twice](#410-a-conjunct-written-twice)
  - [4.11 `mk` makes the path hold](#411-mk-makes-the-path-hold)
  - [4.12 Reversal](#412-reversal)

</details>

## [1. Syntax](../../cli/docs/path-language.md#1-syntax)

<b>a step along an edge with this label, out of the node</b> (1.1)

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [matching agrees with brute force, in cli/src/Models/PathPattern/MatchSpec.hs](../../cli/src/Models/PathPattern/MatchSpec.hs#L115)
- other check: [label, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L137)

<b>a step along an edge whose label is this node</b> (1.2)

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [finds a label whose text hasn't arrived by its id, and by no text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2543)
- other check: [label by id, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L105)
- other check: [member, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L139)

<b>a step along any edge</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [matching agrees with brute force, in cli/src/Models/PathPattern/MatchSpec.hs](../../cli/src/Models/PathPattern/MatchSpec.hs#L115)
- other check: [any, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L106)

<b>a step along an edge whose label matches the regex</b> (1.1)

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/resolve.golden](../../cli/test/golden/ge/path/resolve.golden)
- other check: [regex, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L112)

<b>the node of the tag `t`: short for `@<tags>/t`, where `<tags>` is the node that holds the tags</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [\#foo, in cli/src/Models/Path/Parse.hs](../../cli/src/Models/Path/Parse.hs#L415)
- ge: [cli/test/golden/ge/directives/mk-tag-targets.golden](../../cli/test/golden/ge/directives/mk-tag-targets.golden)
- other check: [tagged node, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L103)

<b>stay: the node the walk is at; where several walks arrive, one node for all</b> (2.5)

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [a/@/(b & c) shares the joined prefix and its edge](../../cli/src/Models/PathPattern/CompileSpec.hs#L1505)
- other check: [stay, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L104)

<b>the node with NID `N`: a root at the start of a walk, a test of the node reached elsewhere</b> (2.6)

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [@N at the root is a fixed vertex and every @N is one vertex](../../cli/src/Models/PathPattern/CompileSpec.hs#L1568)
- ge: [joining current with @N tests current](../../cli/src/Models/PathPattern/CompileSpec.hs#L1574)
- other check: [node, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L102)

two nodes that every graph has: <b>short for `@000000000000`, the origin, and `@0daCJjMrQel8`, the root of the system nodes</b> (2.6)

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/directives/system-nodes.golden](../../cli/test/golden/ge/directives/system-nodes.golden)
- other check: [origin, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L108)
- other check: [system nodes, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L109)

<b>any node but these (a trailing comma is allowed, an empty list is not)</b> (2.7)

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [!{...} tests a variable](../../cli/src/Models/PathPattern/CompileSpec.hs#L1596)
- other check: [excluded, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L110)

<b>matches nothing</b> (2.9)

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [%never compiles to no alternatives](../../cli/src/Models/PathPattern/CompileSpec.hs#L1617)
- other check: [never, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L107)

<b>the reverse of `p`: every step against its edge, in the opposite order (binds tightest; `~~a` is a parse error)</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [\~(a/b) reverses the sequence and flips each step](../../cli/src/Models/PathPattern/CompileSpec.hs#L1611)
- other check: [reverse, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L97)

<b>sequence: `q` from where `p` ends (left associative)</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [matching agrees with brute force, in cli/src/Models/PathPattern/MatchSpec.hs](../../cli/src/Models/PathPattern/MatchSpec.hs#L115)
- other check: [steps, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L95)

<b>fork: both, from the same node (left associative; `(p & q) & r` is one fork of three)</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [nested conjunctions are one conjunction first](../../cli/src/Models/PathPattern/CompileSpec.hs#L2266)
- other check: [fork, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L94)

<b>union: every walk that goes through it takes one side, each on its own</b> (2.9)

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [(a \| b)/(c & d) chooses a side for each copy](../../cli/src/Models/PathPattern/CompileSpec.hs#L1495)
- other check: [either, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L91)

<b>union: one side is taken, the same for the whole path</b> (2.9)

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [(a ++ b ++ c ++ d)/(c & d)/@ chooses once, so reaches nothing](../../cli/src/Models/PathPattern/CompileSpec.hs#L170)
- other check: [shared, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L92)

<b>union, read as `|` or `++` by the command</b> (2.9)

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/union-query-per-copy.golden](../../cli/test/golden/ge/path/union-query-per-copy.golden)
- ge: [cli/test/golden/ge/path/union-mk-shared-default.golden](../../cli/test/golden/ge/path/union-mk-shared-default.golden)
- other check: [union, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L93)

<b>`(p)` · grouping</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [one, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L98)

So <b>`~a/b & c | d` is `((~a)/b & c) | d`</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [path, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L90)

<b>The three union operators have the lowest precedence</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [path, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L90)

<b>A chain of one of them associates to the left; two different ones cannot be mixed without parentheses</b> (`a + b | c` is a parse error, 3.3; write `(a + b) | c`).

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/union-mixed-operators.golden](../../cli/test/golden/ge/path/union-mixed-operators.golden)
- other check: [path, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L90)

<b>Spaces and tabs are allowed around every operator and inside `!{…}`</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [steps, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L95)
- other check: [excluded, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L110)

<b>A line break ends a command</b> (commands.md); the `[path|…|]` quasi-quoter in the Haskell code joins its lines into one.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [sequence, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L16)

… <b>the `[path|…|]` quasi-quoter in the Haskell code joins its lines into one</b>.

- ge: [a/(@1 \| @2)/(x & y) lets each copy choose its node](../../cli/src/Models/PathPattern/CompileSpec.hs#L231)
- Not checked: No test is about it: some tests write a path over several lines and would not compile otherwise.

<b>Two paths side by side (`ls a b`) are a parse error</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [path, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L90)

<b>Directives are expanded when the command runs, relative to the node and the history at that moment</b>:

- ge: [cli/test/golden/ge/directives/seq-expands-in-order.golden](../../cli/test/golden/ge/directives/seq-expands-in-order.golden)
- ge: [cli/test/golden/ge/directives/at-targets-per-target.golden](../../cli/test/golden/ge/directives/at-targets-per-target.golden)
- ge: [cli/test/golden/ge/directives/at-last-history.golden](../../cli/test/golden/ge/directives/at-last-history.golden)

<b>the nodes `ls p` finds, as a `+` union of `@N`</b> (`%never` when there are none; if the command then fails, its error says so).

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/directives/targets-many.golden](../../cli/test/golden/ge/directives/targets-many.golden)
- ge: [cli/test/golden/ge/directives/mk-targets.golden](../../cli/test/golden/ge/directives/mk-targets.golden)
- other check: [targets, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L117)

… <b>`%never` when there are none; if the command then fails, its error says so</b>).

- ge: [cli/test/golden/ge/directives/empty-targets-note.golden](../../cli/test/golden/ge/directives/empty-targets-note.golden)

<b>the fork of every match of `p` from the node the walk is at, each match written as a route with its nodes</b>: `l1/@N1 & l2/@N2 & …` (2.11).

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [is the fork of the matches at the start of a path](../../cli/src/Graph/PathPattern/AllOf.hs#L418)
- other check: [all, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L118)

<b>`p` with these settings changed inside it</b>: `plus = shared` or `plus = relational`, how `+` is read, and \`label-texts = …

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [the innermost override wins, and \| and ++ are unaffected](../../cli/src/Models/PathPattern/CompileSpec.hs#L1222)
- other check: [override, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L119)
- other check: [settings, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L120)

… <b>`plus = shared` or `plus = relational`, how `+` is read</b> …

- ge: [lowers + to \|](../../cli/src/Models/PathPattern/CompileSpec.hs#L1216)
- ge: [lowers + to ++](../../cli/src/Models/PathPattern/CompileSpec.hs#L1219)
- ge: [cli/test/golden/ge/path/union-query-per-copy.golden](../../cli/test/golden/ge/path/union-query-per-copy.golden)

… <b>`label-texts = wait` or `label-texts = skip`, what a regex does with a label whose text it can't read</b> …

- ge: [skips labels without their texts in a regex, or waits for the texts](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2585)

<b>`%override({}, p)` is `p`</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/small-rules.golden](../../cli/test/golden/ge/path/small-rules.golden)
- other check: [override, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L119)

<b>`@N` for the node `n` steps back in the history</b>; `%history(0)` is the current node, a negative `n` goes forward (after …

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/directives/cd-targets.golden](../../cli/test/golden/ge/directives/cd-targets.golden)
- ge: [cli/test/golden/ge/directives/tag-history.golden](../../cli/test/golden/ge/directives/tag-history.golden)
- other check: [history, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L115)

… <b>`%history(0)` is the current node, a negative `n` goes forward (after `back`), and an `n` beyond either end of the history gives the node at that end</b>

- ge: [backInTime, in cli/src/Models/HistorySpec.hs](../../cli/src/Models/HistorySpec.hs#L31)
- ge: [cli/test/golden/ge/directives/at-restores-history.golden](../../cli/test/golden/ge/directives/at-restores-history.golden)
- ge: [cd a; back 1; cd %history(-1); nid, in cli/docs/commands.md](../../cli/docs/commands.md#L211)
- ge: [cd a; cd %history(7); nid, in cli/docs/commands.md](../../cli/docs/commands.md#L209)

<b>`%last` · `%history(1)`</b>

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/directives/at-last-history.golden](../../cli/test/golden/ge/directives/at-last-history.golden)
- ge: [t %last %history(2), in cli/src/Models/Command/Parse.hs](../../cli/src/Models/Command/Parse.hs#L582)
- other check: [last, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L116)

<b>imports the resource and becomes its node</b>; a URL extends to the next space, `{`, `}` or `|` (commands.md)

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [fetches a URL and labels its edge exactly as it was typed, in both stores](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L835)
- other check: [url, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L127)

… <b>a URL extends to the next space, `{`, `}` or `|`</b> …

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [keeps the text of a URL, in cli/src/Models/Path/Parse.hs](../../cli/src/Models/Path/Parse.hs#L587)
- other check: [url, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L127)

<b>a splice; only in Haskell source, refused on the command line</b> (3.3)

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/preview-splice.golden](../../cli/test/golden/ge/path/preview-splice.golden)
- ge: [mk %{foo}, in cli/src/Models/Command/Parse.hs](../../cli/src/Models/Command/Parse.hs#L607) – splices can never work in the CLI: rejected before anything runs
- other check: [one, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L98)

### [1.1 Labels, quoting and regexes](../../cli/docs/path-language.md#11-labels-quoting-and-regexes)

<b>A label is written as a \*plain word\*: letters, digits and the characters `-`, `.`, `_` and `'`, with nothing else</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [word, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L140)

Only a `.` alone is something else (1.2): <b>the label `.` is written `"."`</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [string, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L142)
- other check: [member, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L139)

<b>Any other label is written between double quotes, where the escapes of a Haskell character literal are interpreted</b> (`"a\tb"` has a tab, `"\233"` is `é`).

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [string, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L142)
- other check: [escape, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L150)

<b>A string's `\&` is read only after a character, where it ends an escape before a digit</b> (`"\233\&1"` is `é1`).

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [string, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L142)

<b>A string's gaps are refused</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [string, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L142)

<b>`""` is the empty label</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [string, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L142)

<b>A regex is a Perl-compatible regex (PCRE), written `regex:"…"` or `regex:'…'`</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [regex, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L112)
- Not checked: The lines show the syntax. No test checks that it is PCRE beyond the anchors and (?m).

<b>Backslashes inside are kept for the regex</b>, and it cannot contain its own delimiter.

- ge: [regex:'\\\\.', in cli/src/Models/Path/Parse.hs](../../cli/src/Models/Path/Parse.hs#L486)
- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [pattern, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L113)

… <b>it cannot contain its own delimiter</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [pattern, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L113)

<b>It is searched for in the label</b>: `regex:"a"` matches every label with an `a` in it, and `regex:"^a$"` the label `a` alone.

- ge: [skips labels without their texts in a regex, or waits for the texts](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2585)
- ge: [$ is the very end of a label, not the place before a last newline, in cli/src/Executable/GraphEditor/GoldenSpec.hs](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L633)

<b>`$` is the very end of the label, also when that ends in a newline</b>; with `(?m)` in the regex, `^` and `$` are the start and end of each line.

- ge: [$ is the very end of a label, not the place before a last newline, in cli/src/Executable/GraphEditor/GoldenSpec.hs](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L633)
- ge: [takes $ for the very end of the text, also when a newline ends it](../../cli/src/MyPrelude/Regex.hs#L104)

… <b>with `(?m)` in the regex, `^` and `$` are the start and end of each line</b>.

- ge: [a regex that asks for lines itself gets them, in cli/src/Executable/GraphEditor/GoldenSpec.hs](../../cli/src/Executable/GraphEditor/GoldenSpec.hs#L645)

<b>The regex is matched against the bytes of the label in UTF-8, so `.` is one byte and does not match an `é`, which is two</b>; `(*UTF8)` at the start of the regex makes it match characters.

- ge: [ls regex:"^.$", in cli/docs/path-language.md](../../cli/docs/path-language.md#L81)

… <b>`(*UTF8)` at the start of the regex makes it match characters</b>.

- ge: [ls regex:"(\*UTF8)^.$", in cli/docs/path-language.md](../../cli/docs/path-language.md#L83)

The parser's messages for <b>a regex that does not compile and for an `@` followed by more than twelve base62 characters</b> are unhelpful:

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [ls regex:"\[", in cli/docs/path-language.md](../../cli/docs/path-language.md#L101)
- ge: [ls @abcdefghijklm, in cli/docs/path-language.md](../../cli/docs/path-language.md#L108)
- other check: [regex, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L112)
- other check: [node, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L102)

### [1.2 Labels that are nodes](../../cli/docs/path-language.md#12-labels-that-are-nodes)

<b>In a graph kept in a log (`DAL.Log`), the label of an edge is a node, and a text finds the plain labels with that text and the labels indexed under it</b>.

- ge: [finds both the plain label and what the index has under a text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2100)
- ge: [follows an edge with any label that the text finds](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L739)

<b>A new edge gets the one label found that isn't plain, or else the plain one; several that aren't plain are refused</b>.

- ge: [finds both the plain label and what the index has under a text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2100)
- ge: [prefers the one label that isn't plain](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L734)
- ge: [uses the plain label that there is](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L730)
- ge: [doesn't choose from several that aren't plain](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L736)

`text@N` <b>is the label `N`, which must have this text (as its text, as a name or as an index key); otherwise the path is refused</b>.

- ge: [refuses a text with the id of a label that doesn't have it](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2113)
- ge: [writes a label that a text doesn't find with its id, and takes it back](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2091)
- ge: [finds a label by its text and id also without the file of the text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2403)
- Not checked: An index key as the text is not checked.

`*@N` <b>is the label `N`, whatever its texts are</b>.

- ge: [finds a label whose text hasn't arrived by its id, and by no text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2543)

<b>`.` is the label of membership: `tag p q` creates a `.` edge from the node of `p`, the tag, to the node of `q`</b>.

- ge: [writes membership as .](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2870)
- ge: [cli/test/golden/ge/directives/mk-tag-targets.golden](../../cli/test/golden/ge/directives/mk-tag-targets.golden)

So <b>the nodes tagged `t` are `#t/.`, and `~.` leads from a node to its tags</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [tag \#todo a; ls \#todo; ls \#todo/., in cli/docs/path-language.md](../../cli/docs/path-language.md#L310)
- other check: [member, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L139)
- other check: [tagged node, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L103)
- Not checked: What `~.` finds is not checked.

<b>Nothing may stand between the text or `*` and the `@`: `a/@N` and `a @N` are not the label `N`</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [\* @000000000002, in cli/src/Models/Path/Parse.hs](../../cli/src/Models/Path/Parse.hs#L449)
- other check: [label by id, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L105)

<b>`ls` writes each label as typing it back needs: a text alone where it finds that label and no other label of the listing is shown by the same text, and `text@N` or `*@N` otherwise</b>.

- ge: [writes a label that a text doesn't find with its id, and takes it back](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2091)
- ge: [finds both the plain label and what the index has under a text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2100)
- ge: [finds a label whose text hasn't arrived by its id, and by no text](../../cli/src/Executable/GraphEditor/SQLiteGraphSpec.hs#L2543)

<b>In a graph of node files a label is a text, and `.` is the empty label, which is how those graphs store membership; `ls` shows it as `""`</b>.

- ge: [has a text for . and the other system labels](../../cli/src/Graph/TextLabels.hs#L139)
- ge: [cli/test/golden/ge/directives/all-tag.golden](../../cli/test/golden/ge/directives/all-tag.golden)

<b>A label written by the id of any other node is refused there</b>.

- ge: [refuses a node as a label](../../cli/src/Graph/TextLabels.hs#L134)
- Not checked: The test is of the store. No test runs a command with such a path.

## [2. Meaning](../../cli/docs/path-language.md#2-meaning)

### [2.1 A walk](../../cli/docs/path-language.md#21-a-walk)

<b>A query (`ls` and the other reading commands) finds every node such a walk can end at</b>.

- ge: [matching agrees with brute force, in cli/src/Models/PathPattern/MatchSpec.hs](../../cli/src/Models/PathPattern/MatchSpec.hs#L115)

<b>`ls` prints one line for each way to walk there: the labels and the node reached</b> (commands.md).

- ge: [cli/test/golden/ge/directives/all-tag.golden](../../cli/test/golden/ge/directives/all-tag.golden)
- ge: [ls a/c, in cli/docs/path-language.md](../../cli/docs/path-language.md#L147)

### [2.2 Reversal](../../cli/docs/path-language.md#22-reversal)

<b>`~a` walks an `a` edge backwards, from its target to its source</b>.

- ge: [(\~c & \~d)/(\~a \| \~b) from 3 reaches 0 along both](../../cli/src/Models/PathPattern/CompileSpec.hs#L172)
- ge: [\~(a/b) reverses the sequence and flips each step](../../cli/src/Models/PathPattern/CompileSpec.hs#L1611)

<b>`~` reverses a whole path: `~(a/b/c)` is `~c/~b/~a`, `~(p & q)` is `~p & ~q`, and `~(p | q)` is `~p | ~q`, for the other unions too</b>.

- ge: [\~(a/b) reverses the sequence and flips each step](../../cli/src/Models/PathPattern/CompileSpec.hs#L1611)
- ge: [\~((@ \| \~c)/@/(\~b & \~a))](../../cli/src/Models/PathPattern/CompileSpec.hs#L248)
- ge: [on random paths and graphs](../../cli/src/Models/PathPattern/CompileSpec.hs#L2363)
- ge: [at @9 ls \~(a/b/c), in cli/docs/path-language.md](../../cli/docs/path-language.md#L158)
- ge: [tag \~(\~g & \~h)/m/%all(\*) t, in cli/docs/path-language.md](../../cli/docs/path-language.md#L580)

<b>A node test (`@`, `@N`, `!{…}`) is not changed by `~`, but takes its place in the reversed sequence</b>: `~(a/@1/b)` is `~b/@1/~a`.

- ge: [\~ keeps node specs in place](../../cli/src/Models/PathPattern/CompileSpec.hs#L1614)

So <b>an `@N` that ended a path starts its reverse, where it is a root (2.6), and one that started a path ends its reverse, where it is a test</b>.

- ge: [nor for one that is relative only as written, before its \~ is applied](../../cli/src/Models/PathPattern/LawsSpec.hs#L2434)
- ge: [at @2 ls \~(@0/a/b), in cli/docs/path-language.md](../../cli/docs/path-language.md#L168)

### [2.3 Forks](../../cli/docs/path-language.md#23-forks)

<b>`a & b` is two walks from the same node: an `a` edge and a `b` edge</b>.

- ge: [matching agrees with brute force, in cli/src/Models/PathPattern/MatchSpec.hs](../../cli/src/Models/PathPattern/MatchSpec.hs#L115)

<b>A query needs all the walks of the path to end at one node; `mk` does not</b> (2.10).

- ge: [cli/test/golden/ge/path/preview-converges-output.golden](../../cli/test/golden/ge/path/preview-converges-output.golden)
- ge: [cli/test/golden/ge/path/independent-construction.golden](../../cli/test/golden/ge/path/independent-construction.golden)

`&` regroups: <b>`(a & b) & c`, `a & (b & c)` and `a & b & c` are one fork of three walks</b>, so a fork is a flat list of \*conjuncts\*, which this document calls a \*group\*.

- ge: [nested conjunctions are one conjunction first](../../cli/src/Models/PathPattern/CompileSpec.hs#L2266)

<b>The order of the conjuncts is the order of the walks</b>, and the first walk is the one the edge commands act on (commands.md).

- ge: [x/(@ & a)/@ copies x and keeps the zero-hop route first](../../cli/src/Models/PathPattern/CompileSpec.hs#L1531)
- ge: [x/(a & @)/@ puts the a route first](../../cli/src/Models/PathPattern/CompileSpec.hs#L1538)

… <b>the first walk is the one the edge commands act on</b> …

- ge: [cli/test/golden/ge/path/rename-first-a.golden](../../cli/test/golden/ge/path/rename-first-a.golden)
- ge: [cli/test/golden/ge/path/rename-first-b.golden](../../cli/test/golden/ge/path/rename-first-b.golden)

### [2.4 Sequencing a fork: the product rule](../../cli/docs/path-language.md#24-sequencing-a-fork-the-product-rule)

<b>When a fork is followed by more path, each of its walks continues separately: `(a & b)/c` is `a/c & b/c`, with a `c` of its own for each</b>.

- ge: [where A and B have no join of their chain, and C none and no ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L1954)
- ge: [cli/test/golden/ge/path/union-query-per-copy.golden](../../cli/test/golden/ge/path/union-query-per-copy.golden)

<b>`(a & b)/@/c` makes `a` and `b` meet before `c`</b> (2.5).

- ge: [not where C has a join of its chain](../../cli/src/Models/PathPattern/LawsSpec.hs#L1969)

<b>`(a & b)/(c & d)` is the four walks `a/c & a/d & b/c & b/d`</b>.

- ge: [(a & b)/(c & d) distributes prefix-major](../../cli/src/Models/PathPattern/CompileSpec.hs#L1512)

The one `a` that was written stands in two of them, and <b>each of the two is a \*copy\* of it, walked independently, so they may take different `a` edges</b>.

- ge: [a/(b & c) copies the unjoined prefix](../../cli/src/Models/PathPattern/CompileSpec.hs#L1488)
- ge: [a & a has independent occurrences](../../cli/src/Models/PathPattern/CompileSpec.hs#L1565)

This is the \*product rule\*: <b>a group followed by a group, with only steps between them, is every conjunct of the one continued by every conjunct of the other, each pair a separately written walk</b>.

- ge: [across steps and \| unions whose sides have no join, & or ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L1492)
- ge: [everywhere as the product written out](../../cli/src/Models/PathPattern/CompileSpec.hs#L2052)

<b>A `|` union between the two groups is copied into each walk as a step is, and each copy takes a side on its own</b>; 4.6 says when the walks are then still written apart.

- ge: [across steps and \| unions whose sides have no join, & or ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L1492)
- ge: [(a \| b)/(c & d) chooses a side for each copy](../../cli/src/Models/PathPattern/CompileSpec.hs#L1495)

<b>A fork inside a conjunct is multiplied out the same way when the conjunct has no `@`, `@N` or `!{…}` of its own</b>: `a/(b & c) & d` is `a/b & a/c & d`, with two independent `a`.

- ge: [nested conjunctions are one conjunction first](../../cli/src/Models/PathPattern/CompileSpec.hs#L2266)
- ge: [not for a conjunct that forks without a join, which is multiplied out first](../../cli/src/Models/PathPattern/LawsSpec.hs#L1549)

So, <b>without joins, a path is the list of walks it multiplies out to, each independent of the others</b>.

- ge: [everywhere as the product written out](../../cli/src/Models/PathPattern/CompileSpec.hs#L2052)

### [2.5 Joins](../../cli/docs/path-language.md#25-joins)

`@` is a \*join\*: <b>the walks that arrive at it along its sequence must be at one node there, and everything that follows leaves from that one node</b>.

- ge: [a/@/(b & c) shares the joined prefix and its edge](../../cli/src/Models/PathPattern/CompileSpec.hs#L1505)
- ge: [not where C has a join of its chain](../../cli/src/Models/PathPattern/LawsSpec.hs#L1969)
- ge: [matching agrees with brute force, in cli/src/Models/PathPattern/MatchSpec.hs](../../cli/src/Models/PathPattern/MatchSpec.hs#L115)

Its most common use is to pin a node for several continuations: <b>`x/@/(c & d)` is one `x` edge whose target has both a `c` and a `d`, where `x/(c & d)` is `x/c & x/d`, two `x` edges</b>.

- ge: [a/@/(b & c) shares the joined prefix and its edge](../../cli/src/Models/PathPattern/CompileSpec.hs#L1505)
- ge: [a/(b & c) copies the unjoined prefix](../../cli/src/Models/PathPattern/CompileSpec.hs#L1488)
- ge: [not where R has a join of its chain, at its end or earlier](../../cli/src/Models/PathPattern/LawsSpec.hs#L2006)

<b>A join governs the sequence it is written in.</b> Call a sequence at one level of nesting a \*chain\*: `x/@/w/(c & d)` is one …

- ge: [a join stops the copying of what is before it in its chain](../../cli/src/Models/PathPattern/CompileSpec.hs#L2749)
- ge: [a join in a conjunct merges only within that copy](../../cli/src/Models/PathPattern/CompileSpec.hs#L2866)

… is one chain of the segments `x`, `@`, `w` and the group `(c & d)`; each conjunct of a group is a chain of its own; <b>parentheses without `&` make no chain</b> (`a/(b/c)` is the chain `a/b/c`).

- ge: [union laws on random paths with joins](../../cli/src/Models/PathPattern/CompileSpec.hs#L1283)

<b>Forks multiply out within a stretch, and not across its ends</b>.

- ge: [not where R has a join of its chain, at its end or earlier](../../cli/src/Models/PathPattern/LawsSpec.hs#L2006)
- ge: [a join stops the copying of what is before it in its chain](../../cli/src/Models/PathPattern/CompileSpec.hs#L2749)

<b>After `x/@`, every continuation in the chain leaves from the one `x` target, however far away the fork is</b>.

- ge: [not where R has a join of its chain, at its end or earlier](../../cli/src/Models/PathPattern/LawsSpec.hs#L2006)

<b>`x/@/w/(c & d)` has one `x` and two `w`, since the `w` is after the join and the fork copies it</b>:

- ge: [what follows the join of a shared side is still copied](../../cli/src/Models/PathPattern/CompileSpec.hs#L2904)
- ge: [ls x/@/w/(c & d), in cli/docs/path-language.md](../../cli/docs/path-language.md#L238)

<b>The product rule copies the conjunct whole, with its join, so each copy has a join of its own</b>: `(p & q)/(x/@/w & y)` is `p/x/@/w & p/y & q/x/@/w & q/y`, with one `x` target …

- ge: [a join in a conjunct merges only within that copy](../../cli/src/Models/PathPattern/CompileSpec.hs#L2866)
- ge: [not where R has an & and P a join of its chain](../../cli/src/Models/PathPattern/LawsSpec.hs#L2032)

<b>In `(p & q)/x/@/w` the `x` is in the outer chain, and both must reach one `x` target</b>:

- ge: [not where C has a join of its chain](../../cli/src/Models/PathPattern/LawsSpec.hs#L1969)
- ge: [ls (p & q)/x/@/w, in cli/docs/path-language.md](../../cli/docs/path-language.md#L250)

So <b>a join in an earlier group does not stop the copying either</b>.

- ge: [a join in a conjunct of a left group does not stop its copying](../../cli/src/Models/PathPattern/CompileSpec.hs#L2883)
- ge: [the examples of the two classes](../../cli/src/Models/PathPattern/CompileSpec.hs#L2070)

<b>A join of the outer chain between the two groups, `(x/@/w & b)/@/(c & d)`, makes `x/@/w` and `b` meet first</b>.

- ge: [not with a join between the groups, at which the walks meet](../../cli/src/Models/PathPattern/LawsSpec.hs#L1580)
- ge: [runs a path with a join of the chain between the groups](../../cli/src/Models/PathPattern/CompileSpec.hs#L3454)

<b>Joins written one after another are one join.</b> `a/@/@` is `a/@`, `a/@/!{@N}` is one join that also excludes `N`, and `a/@/@N` …

- ge: [a join right after another join](../../cli/src/Models/PathPattern/CompileSpec.hs#L867)
- ge: [equivalent paths, in cli/src/Models/PathPattern/CompileSpec.hs](../../cli/src/Models/PathPattern/CompileSpec.hs#L120)

`a/@/@` is `a/@`, <b>`a/@/!{@N}` is one join that also excludes `N`</b>, and `a/@/@N` and `a/!{@M}/@N`, for `M` other than `N`, are one join that …

- ge: [a test repeated after an @ side](../../cli/src/Models/PathPattern/CompileSpec.hs#L313)
- ge: [exclusions meet](../../cli/src/Models/PathPattern/CompileSpec.hs#L1599)

… <b>`a/@/@N` and `a/!{@M}/@N`, for `M` other than `N`, are one join that tests for node `N`</b> …

- ge: [a test that an @N side already passes](../../cli/src/Models/PathPattern/CompileSpec.hs#L322)
- ge: [cli/test/golden/ge/path/small-rules.golden](../../cli/test/golden/ge/path/small-rules.golden)

<b>Tests that contradict each other let nothing pass: `a/!{@N}/@N` finds nothing, and as a side of a union it is no side</b> (4.3).

- ge: [contradictory fixed nodes drop the alternative](../../cli/src/Models/PathPattern/CompileSpec.hs#L1605)
- ge: [a fixed node that is excluded drops the alternative](../../cli/src/Models/PathPattern/CompileSpec.hs#L1608)
- ge: [joins that contradict each other where written leave no chain](../../cli/src/Models/PathPattern/CompileSpec.hs#L1204)

The product rule and joins together define what any path without unions means: <b>multiply out every group whose conjuncts have no join of their own, copy a conjunct with a join whole, and let every join hold together the walks of its chain that reach it</b>.

- ge: [everywhere as the product written out](../../cli/src/Models/PathPattern/CompileSpec.hs#L2052)

### [2.6 Fixed nodes](../../cli/docs/path-language.md#26-fixed-nodes)

<b>At the start of a walk it is a \*root\*: the walk starts there instead of at the current node</b>.

- ge: [@N at the root is a fixed vertex and every @N is one vertex](../../cli/src/Models/PathPattern/CompileSpec.hs#L1568)
- ge: [@N & a are independent roots](../../cli/src/Models/PathPattern/CompileSpec.hs#L1571)

<b>After a step it is a \*test\*: the walk must have reached that node</b>.

- ge: [(@ + b)/@2 does not reach 2 without a b edge](../../cli/src/Models/PathPattern/CompileSpec.hs#L137)
- ge: [(@ + a)/@2 reaches 2 along a](../../cli/src/Models/PathPattern/CompileSpec.hs#L139)

<b>`@1 & a` is a walk of no steps that starts at `1`, and an `a` walk from the current node</b>.

- ge: [@N & a are independent roots](../../cli/src/Models/PathPattern/CompileSpec.hs#L1571)

<b>`@/@1` tests that the node the walk is at is `1`</b>:

- ge: [joining current with @N tests current](../../cli/src/Models/PathPattern/CompileSpec.hs#L1574)
- ge: [but @/@N, which tests the current node, is not the root @N](../../cli/src/Models/PathPattern/CompileSpec.hs#L332)

<b>`(a & @)/(@7 & d)` is `a/@7 & a/d & @/@7 & @/d`, where `@/@7` tests the current node rather than jumping to `7`</b>, so from `0` it finds nothing.

- ge: [an @N after a conjunct that is only @ tests the current node](../../cli/src/Models/PathPattern/CompileSpec.hs#L2910)
- ge: [cli/test/golden/ge/path/chain-scoped-queries.golden](../../cli/test/golden/ge/path/chain-scoped-queries.golden)

<b>The `@` joins nothing here, but the path cannot be written without it, so no warning is given</b> (3.2).

- ge: [does not warn unless the @ can be left out whatever is around it](../../cli/src/Models/PathPattern/CompileSpec.hs#L3526)
- ge: [cli/test/golden/ge/path/chain-scoped-queries.golden](../../cli/test/golden/ge/path/chain-scoped-queries.golden)

<b>`@N` is a join like `@`: walks that arrive at it along its chain are at one node, `N`</b>.

- ge: [a route through a fixed node spans two components](../../cli/src/Models/PathPattern/MatchSpec.hs#L643)
- ge: [@N at the root is a fixed vertex and every @N is one vertex](../../cli/src/Models/PathPattern/CompileSpec.hs#L1568)

<b>`tag #t p` links that node to the target of `p`, which must be one node, with a membership edge</b> (1.2, commands.md), so the nodes tagged `t` are `#t/.`:

- ge: [cli/test/golden/ge/path/edge-command-errors.golden](../../cli/test/golden/ge/path/edge-command-errors.golden)
- ge: [cli/test/golden/ge/directives/mk-tag-targets.golden](../../cli/test/golden/ge/directives/mk-tag-targets.golden)
- ge: [tag \#todo a; ls \#todo; ls \#todo/., in cli/docs/path-language.md](../../cli/docs/path-language.md#L310)

<b>`%origin` and `%system-nodes` mean the same as the ids of these two nodes written with `@`, wherever a path can stand, and messages show them as those ids</b>.

- ge: [cli/test/golden/ge/directives/system-nodes.golden](../../cli/test/golden/ge/directives/system-nodes.golden)
- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)

<b>`!{…}` and `label@N` take ids, not paths, so the names can't be written there</b>.

- ge: [!{%origin}, in cli/src/Models/Path/Parse.hs](../../cli/src/Models/Path/Parse.hs#L424) – a path, where these take only ids
- ge: [a%origin, in cli/src/Models/Path/Parse.hs](../../cli/src/Models/Path/Parse.hs#L425)
- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- other check: [excluded, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L110)
- other check: [label by id, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L105)

### [2.7 Exclusion](../../cli/docs/path-language.md#27-exclusion)

<b>`!{@N, @M}` passes any node but those listed</b>.

- ge: [!{...} tests a variable](../../cli/src/Models/PathPattern/CompileSpec.hs#L1596)
- ge: [matching agrees with brute force, in cli/src/Models/PathPattern/MatchSpec.hs](../../cli/src/Models/PathPattern/MatchSpec.hs#L115)

On a single walk it is a filter; <b>at the start of a path it tests the current node</b>:

- ge: [ls !{@0}/a, in cli/docs/path-language.md](../../cli/docs/path-language.md#L335)

<b>Where several walks arrive at it along its chain it is a join with a test</b>: `(a & b)/!{@5}/c` needs `a` and `b` to meet, at a node other than `5`.

- ge: [nor one into a node that is placed from where the step goes: mk (a/x & a)/!{@5}](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L509)
- ge: [refuses a conjunct with a meeting point that a group copies](../../cli/src/Models/PathPattern/CompileSpec.hs#L3341)
- ge: [ls (a & b)/!{@5}/c, in cli/docs/path-language.md](../../cli/docs/path-language.md#L343)

### [2.8 Any label and regexes](../../cli/docs/path-language.md#28-any-label-and-regexes)

<b>`*` steps along an edge with any label and `regex:"…"` along one whose label matches</b> (1.1).

- ge: [cli/test/golden/ge/path/resolve.golden](../../cli/test/golden/ge/path/resolve.golden)
- ge: [\* is the union of the labels, in cli/src/Models/PathPattern/CompileSpec.hs](../../cli/src/Models/PathPattern/CompileSpec.hs#L1432)

<b>`ls` shows a label that is not a plain word between quotes</b>.

- ge: [cli/test/golden/ge/path/quoted-label-and-isolated-node.golden](../../cli/test/golden/ge/path/quoted-label-and-isolated-node.golden)
- ge: [quotes only a label that is not a plain word](../../cli/src/Models/Path/Parse.hs#L127)

<b>A fork copies such a step and each copy chooses its edge on its own</b>, so in a query `*` behaves as the `|` union of all labels (4.5).

- ge: [(\* & \*)/@ has two independent edges](../../cli/src/Models/PathPattern/CompileSpec.hs#L1555)
- ge: [(\* & \*)/@ chooses labels independently](../../cli/src/Models/PathPattern/MatchSpec.hs#L632)

### [2.9 Unions](../../cli/docs/path-language.md#29-unions)

In `(a | b)/(c & d)` the fork copies the union into the `c` walk and the `d` walk, and <b>each copy picks a side on its own</b>.

- ge: [(a \| b)/(c & d) chooses a side for each copy](../../cli/src/Models/PathPattern/CompileSpec.hs#L1495)
- ge: [each copy chooses its \| side, in cli/src/Models/PathPattern/CompileSpec.hs](../../cli/src/Models/PathPattern/CompileSpec.hs#L156)
- ge: [cli/test/golden/ge/path/union-query-per-copy.golden](../../cli/test/golden/ge/path/union-query-per-copy.golden)

Every way for the copies to pick is an \*alternative\* of the path, here `a/(c & d)`, `a/c & b/d`, `b/c & a/d` and `b/(c & d)`, and <b>a query finds what any alternative finds</b>.

- ge: [a union side never removes targets, in cli/src/Models/PathPattern/CompileSpec.hs](../../cli/src/Models/PathPattern/CompileSpec.hs#L1230)
- ge: [a union finds what its choices written out find, in cli/src/Models/PathPattern/CompileSpec.hs](../../cli/src/Models/PathPattern/CompileSpec.hs#L3134)

<b>`(a ++ b)/(c & d)` is `a/(c & d) ++ b/(c & d)`: both copies take the same side</b>.

- ge: [equivalent paths, in cli/src/Models/PathPattern/CompileSpec.hs](../../cli/src/Models/PathPattern/CompileSpec.hs#L120)
- ge: [(a ++ b ++ c ++ d)/(c & d)/@ chooses once, so reaches nothing](../../cli/src/Models/PathPattern/CompileSpec.hs#L170)
- ge: [cli/test/golden/ge/path/union-query-per-copy.golden](../../cli/test/golden/ge/path/union-query-per-copy.golden)

In a query (`ls`, `preview`, `cd`, `rm`, `rmnf`, `mv`, `cp`, `rn`, `cl`, `at`, `mg`, the target of `tag`, a `%targets(…)`) <b>it is `|`; in a construction (`mk`, the path `tag` builds) it is `++`</b>, so `mk (a + b)/(c & d)` offers one way of creating the path for each side, …

- ge: [cli/test/golden/ge/path/small-rules.golden](../../cli/test/golden/ge/path/small-rules.golden)
- ge: [cli/test/golden/ge/path/union-query-per-copy.golden](../../cli/test/golden/ge/path/union-query-per-copy.golden)
- ge: [cli/test/golden/ge/path/union-mk-shared-default.golden](../../cli/test/golden/ge/path/union-mk-shared-default.golden)
- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)
- ge: [cli/test/golden/ge/path/tag-several-matches.golden](../../cli/test/golden/ge/path/tag-several-matches.golden)
- Not checked: Checked for `ls`, `rm`, `cd`, `mk`, the path that `tag` builds and `%targets(…)`. The other commands of the list are not.

<b>`%override({plus = shared}, p)` reads every `+` in `p` as `++`, and `plus = relational` as `|`, in any command</b>.

- ge: [lowers + to \|](../../cli/src/Models/PathPattern/CompileSpec.hs#L1216)
- ge: [lowers + to ++](../../cli/src/Models/PathPattern/CompileSpec.hs#L1219)
- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)
- Not checked: Run with `ls` and `mk` only.

<b>The argument of a `%targets(…)` is a query of its own, in which `+` starts again as `|`</b>.

- ge: [says that a + is \| inside %targets(…), and advises nothing for it there](../../cli/src/Graph/Command.hs#L1313)
- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)

<b>An `%override` around the `%targets(…)` governs the union of nodes it becomes, not the `+` inside its argument; only an `%override` written inside the argument reaches that</b>:

- ge: [cli/test/golden/ge/directives/targets-many.golden](../../cli/test/golden/ge/directives/targets-many.golden)
- ge: [ls %override({plus = shared}, %targets((a + b)/(c & d))), in cli/docs/path-language.md](../../cli/docs/path-language.md#L390)
- ge: [ls %targets(%override({plus = shared}, (a + b)/(c & d))), in cli/docs/path-language.md](../../cli/docs/path-language.md#L392)

<b>A side's steps continue the chain the union is in, and a join in a side is a join of that chain</b>.

- ge: [not where R has a join of its chain, at its end or earlier](../../cli/src/Models/PathPattern/LawsSpec.hs#L2006)
- ge: [the copies of a union that choose a joined side share its walk](../../cli/src/Models/PathPattern/CompileSpec.hs#L2774)

A side with a fork is copied like any other side; <b>its conjuncts are multiplied out with the rest of the chain by the product rule, and a fork in a side can make the path refused</b> (3.1).

- ge: [not with an & in a side](../../cli/src/Models/PathPattern/LawsSpec.hs#L1512)
- ge: [writing out the conjunctions of random paths](../../cli/src/Models/PathPattern/CompileSpec.hs#L689)
- ge: [refuses when some way to take the sides of a \| copies one](../../cli/src/Models/PathPattern/CompileSpec.hs#L3397)

<b>Every side that is written is a side of its own, for `|` and for `++`</b>.

- ge: [routes that pick different sides share nothing of them](../../cli/src/Models/PathPattern/CompileSpec.hs#L4429)
- ge: [a side written twice is two sides, in cli/src/Models/PathPattern/CompileSpec.hs](../../cli/src/Models/PathPattern/CompileSpec.hs#L260)
- Not checked: The tests are about `|`. For `++` it makes no difference to what is found (4.2).

<b>A union written as a side is its sides</b>: `p | (q | r)` has three, and `a/@ | (a/@ ++ a/@)` two, one of them a `++` that is chosen once.

- ge: [a union written as a side is its sides, and %never is no side](../../cli/src/Models/PathPattern/CompileSpec.hs#L4462)
- ge: [the examples of the document](../../cli/src/Models/PathPattern/LawsSpec.hs#L1496)

<b>The copies that take the same side share that side's joins, as they would with the side written in place of the union, and copies that take different sides share nothing of them</b>.

- ge: [routes that pick the same side share its joins: n sides, at most n nodes](../../cli/src/Models/PathPattern/CompileSpec.hs#L4442)
- ge: [routes that pick different sides share nothing of them](../../cli/src/Models/PathPattern/CompileSpec.hs#L4429)

So <b>for a join written once in the own chain of each side, a `|` of `n` sides gives at most `n` nodes, however many copies of that union take them</b>, and writing a joined side once more is how to ask for one node more.

- ge: [in every alternative, however many routes take the sides](../../cli/src/Models/PathPattern/LawsSpec.hs#L2617)
- ge: [routes that pick the same side share its joins: n sides, at most n nodes](../../cli/src/Models/PathPattern/CompileSpec.hs#L4442)

<b>A `++` gives one, since the whole path takes one side</b>.

- ge: [the examples of the document](../../cli/src/Models/PathPattern/LawsSpec.hs#L1496)

(Two things are another matter: <b>a join inside a conjunct of a group in the side, which is copied with that conjunct</b>, as in `((a/@ & z) | (a/@ & z))/(d & e & f)`; and a union in a conjunct that a …

- ge: [not for a join inside a conjunct of a group in the side](../../cli/src/Models/PathPattern/LawsSpec.hs#L2655)

<b>A joined side holds together every copy that takes it, whatever those copies took before it, a side of another union or a conjunct of a fork</b>.

- ge: [a joined side is one walk, in cli/src/Models/PathPattern/CompileSpec.hs](../../cli/src/Models/PathPattern/CompileSpec.hs#L633)
- ge: [for copies made by two conjunctions](../../cli/src/Models/PathPattern/CompileSpec.hs#L639)
- ge: [for copies a union with a conjunction makes](../../cli/src/Models/PathPattern/CompileSpec.hs#L667)

<b>A group before or after the union in its stretch (2.5) copies it as it would copy a step written there</b>.

- ge: [(p & q)/r is p/r & q/r, and r/(p & q) is r/p & r/q](../../cli/src/Models/PathPattern/CompileSpec.hs#L2955)
- ge: [not where a fork stands in its stretch](../../cli/src/Models/PathPattern/LawsSpec.hs#L954)

A union in a conjunct is copied with the conjunct, like a join there (2.5), and <b>each copy of the conjunct then has a union of its own, as if the conjunct had been written once for each</b>: the copies of the one choose apart from those of the other, and two that take …

- ge: [the unions in the copies of a conjunct are different unions](../../cli/src/Models/PathPattern/CompileSpec.hs#L2255)
- ge: [nor over the copies of a conjunct that the union stands in](../../cli/src/Models/PathPattern/LawsSpec.hs#L2673)

So <b>`n` sides are at most `n` nodes in each copy of the conjunct, not in all of them together</b>.

- ge: [nor over the copies of a conjunct that the union stands in](../../cli/src/Models/PathPattern/LawsSpec.hs#L2673)

<b>\*Nothing copies\* a union when no fork stands in its stretch (no group, and no union with an `&` in a side), and no other fork stands in the stretch of a group or union that it is written inside</b>.

- ge: [p \| p finds what p finds where nothing copies the union](../../cli/src/Models/PathPattern/LawsSpec.hs#L922)
- ge: [not where a fork stands in its stretch](../../cli/src/Models/PathPattern/LawsSpec.hs#L954)
- ge: [nor where a product copies the conjunct the union stands in](../../cli/src/Models/PathPattern/LawsSpec.hs#L983)
- ge: [nor where a union with an & in a side is not taken for a fork](../../cli/src/Models/PathPattern/LawsSpec.hs#L993)

<b>A join in a side of a union ends that union's stretch for the walks that take the side</b> (section 4), so a union written in such a side after its join is past the forks before the join.

- ge: [also where a join in its side cuts the union off from a fork outside](../../cli/src/Models/PathPattern/LawsSpec.hs#L929)
- ge: [nor where a join in a side of another union is taken to end the stretch](../../cli/src/Models/PathPattern/LawsSpec.hs#L967)

<b>As a step it makes its whole walk fail, and with it every fork and sequence it is in: `a & %never`, `a/%never` and `%never/a` find nothing</b>.

- ge: [as a step, %never makes its walk fail](../../cli/src/Models/PathPattern/LawsSpec.hs#L1053)
- ge: [cli/test/golden/ge/path/small-rules.golden](../../cli/test/golden/ge/path/small-rules.golden)

<b>`%targets(p)` is a `+` union of nodes, and `%never` where `p` finds nothing</b>.

- ge: [cli/test/golden/ge/directives/targets-many.golden](../../cli/test/golden/ge/directives/targets-many.golden)
- ge: [cli/test/golden/ge/directives/empty-targets-note.golden](../../cli/test/golden/ge/directives/empty-targets-note.golden)

So <b>in a query each copy may pick a different target; with `%override({plus = shared}, …)` around it, and in `mk`, the whole path picks one</b>.

- ge: [cli/test/golden/ge/directives/targets-many.golden](../../cli/test/golden/ge/directives/targets-many.golden)
- ge: [cli/test/golden/ge/directives/mk-targets-shared.golden](../../cli/test/golden/ge/directives/mk-targets-shared.golden)

### [2.10 What a query adds](../../cli/docs/path-language.md#210-what-a-query-adds)

<b>A path is \*relative\* when every walk of it starts at the node the command runs at</b>: nothing that can start a walk elsewhere (`@N`, `%origin`, `%system-nodes`, …

- ge: [what is relative](../../cli/src/Models/PathPattern/LawsSpec.hs#L2420)
- ge: [ls a & @1/b, in cli/docs/path-language.md](../../cli/docs/path-language.md#L487)
- Not checked: Of the things that start a walk elsewhere only `@N` is tried, not the directives, `#t` or a URL.

<b>Where a walk starts is read with every `~` applied</b> (2.2): `~(a/@1)` is `@1/~a`, so it is not relative.

- ge: [nor for one that is relative only as written, before its \~ is applied](../../cli/src/Models/PathPattern/LawsSpec.hs#L2434)

<b>A relative path starts at the current node as if `@/` were written before it</b>; and a query appends `/@`, so that all the walks of the path end at one node, which is the target.

- ge: [ls P finds what ls @/P finds, for relative P with \~ and @N](../../cli/src/Models/PathPattern/LawsSpec.hs#L2406)

… <b>a query appends `/@`, so that all the walks of the path end at one node, which is the target</b>.

- ge: [cli/test/golden/ge/path/resolve.golden](../../cli/test/golden/ge/path/resolve.golden)
- ge: [cli/test/golden/ge/path/spec-query-join-all.golden](../../cli/test/golden/ge/path/spec-query-join-all.golden)
- ge: [cli/test/golden/ge/path/preview-converges-output.golden](../../cli/test/golden/ge/path/preview-converges-output.golden)

<b>For a path that is not relative, writing `@/` in front is not the same thing</b>: it turns an `@N` that starts a walk from a root into a test, where a query leaves it a root:

- ge: [not for a path that is not relative](../../cli/src/Models/PathPattern/LawsSpec.hs#L2427)

### [2.11 `%all(p)`: every match](../../cli/docs/path-language.md#211-allp-every-match)

`%all(p)` is for meaning all of them: <b>it is the fork of every match of the query `p`, from the node the walk is at</b>.

- ge: [cli/test/golden/ge/directives/all-tag.golden](../../cli/test/golden/ge/directives/all-tag.golden)
- ge: [is the fork of the matches at the start of a path](../../cli/src/Graph/PathPattern/AllOf.hs#L418)

<b>A `%all(p)` is expanded when the command runs, after the other directives of the path, from the graph as it is then</b>.

- ge: [cli/test/golden/ge/directives/all-tag.golden](../../cli/test/golden/ge/directives/all-tag.golden)
- ge: [cli/test/golden/ge/path/small-rules.golden](../../cli/test/golden/ge/path/small-rules.golden)

<b>The path with every `%all(…)` expanded is from then on the path that was typed, and a `use:` line is made of it</b>.

- ge: [cli/test/golden/ge/directives/all-ambiguous.golden](../../cli/test/golden/ge/directives/all-ambiguous.golden)

<b>Only a refusal quotes each `%all(…)` as it was typed</b>.

- ge: [cli/test/golden/ge/directives/all-ambiguous.golden](../../cli/test/golden/ge/directives/all-ambiguous.golden)
- ge: [quotes a marked step as the %all it stands for](../../cli/src/Graph/PathPattern/AllOf.hs#L478)

After a walk, `w/%all(p)` <b>is, for each node `N` that `w` ends at as a query, `w/@N/(r1 & r2 & …)`, where the `r` are the matches of `p` from `N`, each a route with the node after every step written</b>.

- ge: [pins the node the walk is at, and chooses among several](../../cli/src/Graph/PathPattern/AllOf.hs#L420)

With one such node that is the path; <b>with several it is the `++` of them, so a command that creates asks which</b>, as it does for any step with several edges to follow.

- ge: [pins the node the walk is at, and chooses among several](../../cli/src/Graph/PathPattern/AllOf.hs#L420)
- ge: [cli/test/golden/ge/directives/all-ambiguous.golden](../../cli/test/golden/ge/directives/all-ambiguous.golden)

<b>A node at which `p` matches nothing is left out</b>.

- ge: [pins the node the walk is at, and chooses among several](../../cli/src/Graph/PathPattern/AllOf.hs#L420)
- ge: [cli/test/golden/ge/directives/all-ambiguous.golden](../../cli/test/golden/ge/directives/all-ambiguous.golden)

<b>At the start of a path, of a conjunct or of a union side that stands there, `%all(p)` is the fork of the matches of `p` as `ls p` finds them, each from its own root</b>.

- ge: [is the fork of the matches at the start of a path](../../cli/src/Graph/PathPattern/AllOf.hs#L418)
- ge: [cli/test/golden/ge/directives/all-after-start.golden](../../cli/test/golden/ge/directives/all-after-start.golden)

<b>Where nothing matches at all, it is `%never`, and so is the alternative that the copy stands in; the other alternatives of the path are not touched by that</b>.

- ge: [notes a %all that matched nothing only if nothing of the path is left](../../cli/src/Graph/PathPattern/AllOf.hs#L457)
- ge: [cli/test/golden/ge/directives/all-note.golden](../../cli/test/golden/ge/directives/all-note.golden)

<b>If that leaves no alternative, and the command then fails, its error ends with a note naming each `%all(…)` that matched nothing</b>.

- ge: [cli/test/golden/ge/directives/all-note.golden](../../cli/test/golden/ge/directives/all-note.golden)

<b>If an alternative is left, there is no note</b>.

- ge: [notes a %all that matched nothing only if nothing of the path is left](../../cli/src/Graph/PathPattern/AllOf.hs#L457)
- ge: [cli/test/golden/ge/directives/all-note.golden](../../cli/test/golden/ge/directives/all-note.golden)

`p` is a query of its own, as the argument of a `%targets(…)` is: <b>a `+` in it is `|`, and a `%all(…)` in it is expanded from the node that `p` is matched from</b>.

- ge: [cli/test/golden/ge/directives/all-after-start.golden](../../cli/test/golden/ge/directives/all-after-start.golden)

<b>`a/%all(*)` is every edge of the one node that `a` ends at, and asks when `a` ends at two; `%all(a/*)` is every match of `a/*`, whatever nodes they pass through</b>:

- ge: [cli/test/golden/ge/directives/all-ambiguous.golden](../../cli/test/golden/ge/directives/all-ambiguous.golden)
- ge: [cli/test/golden/ge/directives/all-tag.golden](../../cli/test/golden/ge/directives/all-tag.golden)

<b>The product rule copies a `%all(…)` as it copies a step, and each copy is expanded for the walk it stands in.</b> `(g & h)/m/%all(*)` is `g/m/%all(*) & h/m/%all(*)`, each expanded at its own `m` node.

- ge: [expands for each walk of a fork before it](../../cli/src/Graph/PathPattern/AllOf.hs#L438)
- ge: [cli/test/golden/ge/directives/all-tag.golden](../../cli/test/golden/ge/directives/all-tag.golden)

<b>What follows a `%all(…)` continues every route of it, so in `a/%all(*)/b/%all(*)` the second is expanded once for each route of the first</b>; a walk at which it matches nothing makes its whole alternative `%never`.

- ge: [expands a second %all for each walk of the first](../../cli/src/Graph/PathPattern/AllOf.hs#L454)
- ge: [cli/test/golden/ge/directives/all-nested.golden](../../cli/test/golden/ge/directives/all-nested.golden)

<b>A fork whose walks meet before the `%all(…)` gives it one walk, and it is expanded for the node where they meet</b>: `(g & h)/m/@/%all(*)`.

- ge: [expands for the node where the walks of a fork meet](../../cli/src/Graph/PathPattern/AllOf.hs#L443)

<b>A union before it gives each alternative of the path a copy of its own</b>.

- ge: [expands for each side of a union before it, as an alternative of its own](../../cli/src/Graph/PathPattern/AllOf.hs#L446)

<b>A fork after it copies it, so where the walk before it ends at several nodes, each copy has a `++` of its own and chooses on its own</b>:

- ge: [ls a/%all(\*)/(c & d), in cli/docs/path-language.md](../../cli/docs/path-language.md#L553)

<b>In a query a `%all(…)` is a fork like any other, so all its routes have to end at one node</b> (2.10).

- ge: [cli/test/golden/ge/directives/all-tag.golden](../../cli/test/golden/ge/directives/all-tag.golden)

The path that a `%all(…)` leaves is \*written apart\*: <b>a `++` of the alternatives of the path as typed, each a path without unions with its walks written out as the product rule multiplies them, and in it each `%all(…)` expanded</b>.

- ge: [each alternative written apart, in cli/src/Models/PathPattern/CompileSpec.hs](../../cli/src/Models/PathPattern/CompileSpec.hs#L83)
- ge: [expands for each side of a union before it, as an alternative of its own](../../cli/src/Graph/PathPattern/AllOf.hs#L446)

<b>A path with a `%all(…)` is refused where the same path with a step in place of the `%all(…)` is refused (3.1), with the same message, and for `mk` and `tag` where that path is too large</b> (commands.md).

- ge: [cli/test/golden/ge/directives/all-ambiguous.golden](../../cli/test/golden/ge/directives/all-ambiguous.golden)
- ge: [quotes a marked step as the %all it stands for](../../cli/src/Graph/PathPattern/AllOf.hs#L478)
- Not checked: A path that is too large is not checked.

<b>A `%all(…)` under a `~` (`AllUnderReversal`)</b>, as in `~(g/%all(*))`: the `~` would make it the first step of the walk it ends.

- ge: [refuses a %all under a \~](../../cli/src/Graph/PathPattern/AllOf.hs#L473)

<b>A `~` around what stands before it is no hindrance</b>, as below.

- ge: [tag \~(\~g & \~h)/m/%all(\*) t, in cli/docs/path-language.md](../../cli/docs/path-language.md#L580)

<b>A path with an alternative that is no path without unions (`AllNotWrittenApart`), which then cannot be written apart</b>.

- ge: [refuses where an alternative is no path without unions](../../cli/src/Graph/PathPattern/AllOf.hs#L475)
- ge: [has nothing for an alternative that is no path without unions](../../cli/src/Models/PathPattern/CompileSpec.hs#L98)

## [3. Refused and warned paths](../../cli/docs/path-language.md#3-refused-and-warned-paths)

### [3.1 A product may not copy a meeting point](../../cli/docs/path-language.md#31-a-product-may-not-copy-a-meeting-point)

<b>Every command refuses the whole path before it reads or edits the graph for it (`CopiedMeetingPoint`), also when it is the argument of a `%targets(…)`</b>, and TAB completion offers nothing for it.

- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)
- Not checked: Checked for `ls`, `cd`, `mk`, `rm`, `mv`, `cp`, `rn`, `tag`, `at` and `mg`. That the graph isn't read before is not.

… <b>TAB completion offers nothing for it</b>.

- ge: [ls (a & b)/(((c & y) \| k)/@/e & d)/, in cli/src/Models/Completion.hs](../../cli/src/Models/Completion.hs#L548) – a prefix that no command runs: it would copy a meeting point

<a name="no-test-1"></a>What has happened by then stays: <b>the directives of the path are expanded first, so a URL in it is imported already</b>, and the commands before this one on a `;` line and the earlier targets of an …

- **Nothing checks this.**
- Not checked: No test has a URL in a path that is refused.

… <b>the commands before this one on a `;` line and the earlier targets of an `at` have run</b> …

- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)
- Not checked: The earlier targets of an `at` are not checked.

<b>Walks that an `@N` has already brought to one node count as one walk from there on</b>: in `(c & y)/@4/w/@/e` one walk comes into the `@` and one goes out.

- ge: [looks at where the walks are, not at how the conjunct is written](../../cli/src/Models/PathPattern/CompileSpec.hs#L3667)

<b>A path is \*refused\* when some `@` or `!{…}` that is written once has two copies or more and at least one of them is a meeting point</b>.

- ge: [is the hand rule, with every way to read the unions written out](../../cli/src/Models/PathPattern/CompileSpec.hs#L3592)
- ge: [refuses a conjunct with a meeting point that a group copies](../../cli/src/Models/PathPattern/CompileSpec.hs#L3341)
- ge: [no alternative of a path that is run has a join in two copies with a fork at one](../../cli/src/Models/PathPattern/CompileSpec.hs#L3750)

<b>An `@N` is never refused: all its copies are node `N`</b>.

- ge: [runs a join that is no meeting point, though copied](../../cli/src/Models/PathPattern/CompileSpec.hs#L3467)

<b>Nor is an `@` or a `!{…}` written right next to an `@N` (`@/@N`, `@N/@`, `!{@M}/@N`), which is one join with it</b> (2.5).

- ge: [is the hand rule, with every way to read the unions written out](../../cli/src/Models/PathPattern/CompileSpec.hs#L3592)
- ge: [ls (a & b)/((c & y)/@/@4/e & d), in cli/docs/path-language.md](../../cli/docs/path-language.md#L642)

What to write instead, as the error says: <b>a join between the two groups, if the walks of the first should meet before the second; or the copies written out, each conjunct for each conjunct of the other group, which is what the compiler makes of the refused path</b>.

- ge: [names the conjunct, the join, the copier and what to write](../../cli/src/Models/PathPattern/CompileSpec.hs#L3359)
- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)

<b>the mirror image: `w` and `v` leave the `@`, which is copied for `c` and for `d`</b>

- ge: [refuses a conjunct with a meeting point that a group copies](../../cli/src/Models/PathPattern/CompileSpec.hs#L3341)
- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)

<b>two walks leave the leading `@`</b>

- ge: [the leading @ of a conjunct that forks is refused where it is copied](../../cli/src/Models/PathPattern/CompileSpec.hs#L3479)
- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)

<b>a conjunct is copied with everything in it: the meeting point may lie past a join of that conjunct, and the `&` next to it in a side of a union</b>

- ge: [refuses a meeting point in a side of a union, and one deep in a copied conjunct](../../cli/src/Models/PathPattern/CompileSpec.hs#L3610)

<b>`x/@/w` is one walk, but `@1/(c & e)` holds two walks together and brings both along</b>: in its copy `c/x` and `e/x` meet at the `@`

- ge: [refuses a join that a neighbouring conjunct brings several walks to](../../cli/src/Models/PathPattern/CompileSpec.hs#L3617)
- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)

<b>a join of the chain stands between the groups: nothing is copied</b>

- ge: [runs a path with a join of the chain between the groups](../../cli/src/Models/PathPattern/CompileSpec.hs#L3454)
- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)

<b>one group: the meeting point is not copied</b>

- ge: [runs a meeting point that nothing copies](../../cli/src/Models/PathPattern/CompileSpec.hs#L3459)

<b>`x/@/w` is one walk: its `@` does nothing, and there are two `x`</b>

- ge: [runs a join that is no meeting point, though copied](../../cli/src/Models/PathPattern/CompileSpec.hs#L3467)
- ge: [a join in a conjunct of a left group does not stop its copying](../../cli/src/Models/PathPattern/CompileSpec.hs#L2883)

<b>a `!{…}` on one walk only filters; where walks meet at it, it is a meeting point like `@`</b>

- ge: [runs a join that is no meeting point, though copied](../../cli/src/Models/PathPattern/CompileSpec.hs#L3467)
- ge: [refuses a conjunct with a meeting point that a group copies](../../cli/src/Models/PathPattern/CompileSpec.hs#L3341)
- ge: [refuses a join that a neighbouring conjunct brings several walks to](../../cli/src/Models/PathPattern/CompileSpec.hs#L3617)

<b>A leading `@` keeps the conjunct it starts together: `q/(@/(a & b) & c)` is `q/@/(a & b) & q/c`, one `q` target for `a` and `b`</b>, where `q/(a & b & c)` has three independent `q`:

- ge: [a leading @ keeps its conjunct together, as the product written out](../../cli/src/Models/PathPattern/CompileSpec.hs#L2117)

<b>A `|` union is read as each of its sides in its place, and also as a single step</b>: two walks that take different sides of it pass it as a step would be passed, …

- ge: [refuses when some way to take the sides of a \| copies one](../../cli/src/Models/PathPattern/CompileSpec.hs#L3397)
- ge: [a \| keeps no two groups apart, whatever joins its sides have](../../cli/src/Models/PathPattern/CompileSpec.hs#L3428)
- ge: [reads a \| union as one step inside a conjunct too](../../cli/src/Models/PathPattern/CompileSpec.hs#L3678)

<b>The path is refused when any one of these readings is</b>.

- ge: [refuses when some way to take the sides of a \| copies one](../../cli/src/Models/PathPattern/CompileSpec.hs#L3397)
- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)

<b>Equal conjuncts are not merged</b>: `((a & a) | z)/((c & y)/@/e & d)` is refused too.

- ge: [refuses when some way to take the sides of a \| copies one](../../cli/src/Models/PathPattern/CompileSpec.hs#L3397)

<b>A side written twice is two sides here as everywhere</b> (2.9): `(a & b)/x/@/((c & y)/@/e & d)` runs, since the `x/@` is a join of the …

- ge: [a \| keeps no two groups apart, whatever joins its sides have](../../cli/src/Models/PathPattern/CompileSpec.hs#L3428)
- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)

<b>A `++` union is read as each of its choices; the path is refused when one choice is</b>, since otherwise that choice would vanish silently.

- ge: [a ++ is its choices: refused when one of them is](../../cli/src/Models/PathPattern/CompileSpec.hs#L3448)
- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)

<b>A `+` is read as what the command makes of it: as `|` in a query and as `++` in `mk`</b> (which may still refuse a path for its size, commands.md).

- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)

<b>A `%targets(…)` is such a `+` too</b> (section 5): there, put `%override({plus = shared}, …)` around it.

- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)

… & d)`, where no group stands next to the group with the meeting point; `((a & b)/@ \| z)/((c & y)/@/e & d)\`, where <b>the side's own join stands between its `&` and the group, so the side is one walk from its join on</b>; and `(p & q)/(x/@ | s)/(m/@/e & d)`, where `m/@/e` is one walk.

- ge: [the side with a join of its own is one walk, whatever is before the join](../../cli/src/Models/PathPattern/CompileSpec.hs#L3562)
- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)

### [3.2 A join that does nothing (warning)](../../cli/docs/path-language.md#32-a-join-that-does-nothing-warning)

<b>An `@` in a copied conjunct that is one walk is run and does nothing: each copy has its own walk through it</b>.

- ge: [an @ that is warned about does nothing: without it the path compiles the same](../../cli/src/Models/PathPattern/CompileSpec.hs#L3807)
- ge: [the examples of the two classes](../../cli/src/Models/PathPattern/CompileSpec.hs#L2070)

Since an `@` that begins or ends such a conjunct looks like the pin it is in `x/@/(c & d)` or `(a & b)/@/c`, <b>the command warns, on stderr, before it runs (`JoinDoesNothing`)</b>.

- ge: [cli/test/golden/ge/path/join-does-nothing.golden](../../cli/test/golden/ge/path/join-does-nothing.golden)
- Not checked: That it is before the command runs is not checked.

The warning says that the `@` can be left out, so <b>it is given only where that is certain whatever is written around the conjunct</b>: better no warning than one that could be false.

- ge: [does not warn unless the @ can be left out whatever is around it](../../cli/src/Models/PathPattern/CompileSpec.hs#L3526)

<b>The path is run, not refused (3.1)</b>.

- ge: [cli/test/golden/ge/path/copied-meeting-point.golden](../../cli/test/golden/ge/path/copied-meeting-point.golden)
- ge: [cli/test/golden/ge/path/join-warned-or-not.golden](../../cli/test/golden/ge/path/join-warned-or-not.golden)

<b>The `@` is the first or the last segment of a conjunct of a group, and that conjunct is a \*plain walk\*</b>: at its own level it has nothing but steps and `@`, and at least one step.

- ge: [warns of an @ at an end of a copied conjunct that is a plain walk](../../cli/src/Models/PathPattern/CompileSpec.hs#L3484)
- ge: [does not warn where the @ is inside, is not copied, or is a test](../../cli/src/Models/PathPattern/CompileSpec.hs#L3514)

<b>A product copies the conjunct: its group has another group, or a side of a union that is a group where it faces this one (3.1), next to it in the chain</b>, with only steps and unions between the two and no join of their chain, in …

- ge: [warns of an @ at an end of a copied conjunct that is a plain walk](../../cli/src/Models/PathPattern/CompileSpec.hs#L3484)
- ge: [does not warn where the @ is inside, is not copied, or is a test](../../cli/src/Models/PathPattern/CompileSpec.hs#L3514)

(<b>A group in a conjunct that has no join of its own counts as standing where that conjunct's group stands</b>, so the `@` of `(b & c)/(a/(@/x & b) & w)` is warned about.)

- ge: [warns of an @ at an end of a copied conjunct that is a plain walk](../../cli/src/Models/PathPattern/CompileSpec.hs#L3484)

<b>No `|` union anywhere in the path has a join (`@`, `@N` or `!{…}`) in a side</b>: written in the side's own chain, or in a side of a union, `|` or `++`, that …

- ge: [does not warn unless the @ can be left out whatever is around it](../../cli/src/Models/PathPattern/CompileSpec.hs#L3526)

<b>These are no obstacle: a join inside a conjunct of a group in the side (`((m & n/@) | k)`); a `++` union with a join in a side, when it stands in no side of a `|` (`(m/@ ++ n/@)`); and a `|` whose other sides are `%never`, which is no union</b> (4.3).

- ge: [warns of an @ at an end of a copied conjunct that is a plain walk](../../cli/src/Models/PathPattern/CompileSpec.hs#L3484)
- ge: [cli/test/golden/ge/path/join-warned-or-not.golden](../../cli/test/golden/ge/path/join-warned-or-not.golden)

<b>A `+` that the command reads as `|` counts, and so does a `%targets(…)` that finds two nodes or more in a query</b>.

- ge: [cli/test/golden/ge/path/join-warned-or-not.golden](../../cli/test/golden/ge/path/join-warned-or-not.golden)

<b>In a conjunct that is only `@` it cannot be left out</b> (`(a & @)/(@7 & d)`, 2.6).

- ge: [does not warn unless the @ can be left out whatever is around it](../../cli/src/Models/PathPattern/CompileSpec.hs#L3526)
- ge: [cli/test/golden/ge/path/chain-scoped-queries.golden](../../cli/test/golden/ge/path/chain-scoped-queries.golden)

<b>Every command gives the warning, and TAB completion does not</b>.

- ge: [cli/test/golden/ge/path/join-does-nothing.golden](../../cli/test/golden/ge/path/join-does-nothing.golden)
- ge: [cli/test/golden/ge/path/chain-scoped-rm.golden](../../cli/test/golden/ge/path/chain-scoped-rm.golden)
- Not checked: Checked for `ls`, `at`, `cd`, `mk`, `rm` and `%targets(…)`. The other commands and TAB completion are not.

<b>A command line prints each warning text once, however often the path is written or run</b>.

- ge: [cli/test/golden/ge/path/warning-once-same-path.golden](../../cli/test/golden/ge/path/warning-once-same-path.golden)
- ge: [cli/test/golden/ge/path/warning-once-same-text.golden](../../cli/test/golden/ge/path/warning-once-same-text.golden)
- ge: [cli/test/golden/ge/path/warning-twice-two-texts.golden](../../cli/test/golden/ge/path/warning-twice-two-texts.golden)

### [3.3 Parse errors](../../cli/docs/path-language.md#33-parse-errors)

<b>A command line that does not parse runs nothing</b>.

- ge: [cli/test/golden/ge/directives/mk-splice-error.golden](../../cli/test/golden/ge/directives/mk-splice-error.golden)

`MixedUnionOperators`: <b>two different union operators without parentheses</b>, as in `a + b | c` (section 1).

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [cli/test/golden/ge/path/union-mixed-operators.golden](../../cli/test/golden/ge/path/union-mixed-operators.golden)
- other check: [path, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L90)

`InvalidOverrideSetting`: <b>an `%override` with a setting or a value that does not exist, or with a setting given twice</b>.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [%override({plus = both}, a), in cli/src/Models/Path/Parse.hs](../../cli/src/Models/Path/Parse.hs#L602)
- ge: [%override({plus = shared, plus = shared}, a), in cli/src/Models/Path/Parse.hs](../../cli/src/Models/Path/Parse.hs#L604)
- other check: [settings, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L120)
- Not checked: The tests check that it is refused, not the name of the error.

<b>`max-repairs` is not a setting: it is an option of `mk` and `tag`</b> (commands.md).

- ge: [an option of mk and tag, in cli/src/Models/Path/Parse.hs](../../cli/src/Models/Path/Parse.hs#L612)
- ge: [cli/test/golden/ge/path/mk-max-repairs-is-the-commands.golden](../../cli/test/golden/ge/path/mk-max-repairs-is-the-commands.golden)

`SpliceInCommand`: <b>a `%{…}`, which only works in Haskell source</b>.

- ge: [mk %{foo}, in cli/src/Models/Command/Parse.hs](../../cli/src/Models/Command/Parse.hs#L607)
- ge: [cli/test/golden/ge/path/preview-splice.golden](../../cli/test/golden/ge/path/preview-splice.golden)

`IncompleteFullNID`: <b>an `@` followed by fewer than twelve base62 characters</b>, as in `@asdf`.

- ge: [reads as the grammar does: …](../../cli/src/Models/Command/SyntaxSpec.hs#L29)
- ge: [incomplete NID](../../cli/src/Utils/Parsing.hs#L139)
- other check: [node, in formalization/language/syntax.peg](../../formalization/language/syntax.peg#L102)

### [3.4 No limit on what a query comes to](../../cli/docs/path-language.md#34-no-limit-on-what-a-query-comes-to)

<b>No query refuses a path for being large</b>.

- ge: [cli/test/golden/ge/path/union-many-alternatives.golden](../../cli/test/golden/ge/path/union-many-alternatives.golden)
- Not checked: The test has one large path.

<b>A `|` union of `k` sides that a fork copies into `n` walks has up to `k^n` alternatives</b>, groups written one after the other multiply their walks, and a query compiles …

- ge: [a union before a join in a left conjunct chooses in every copy](../../cli/src/Models/PathPattern/CompileSpec.hs#L2920)

<b>`mk` and `tag` do have limits, on the estimated size of the path (`ExpansionTooLarge`</b>, commands.md) and on the number of ways to walk it (`TooManyRepairs`, commands.md).

- ge: [cli/test/golden/ge/path/mk-refused-shapes.golden](../../cli/test/golden/ge/path/mk-refused-shapes.golden)
- ge: [tag estimates the size of the path typed, as mk does, in cli/src/Graph/PathPattern/ExecutionSpec.hs](../../cli/src/Graph/PathPattern/ExecutionSpec.hs#L479)

… <b>on the number of ways to walk it (`TooManyRepairs`</b> …

- ge: [cli/test/golden/ge/path/spec-mk-too-many-repairs.golden](../../cli/test/golden/ge/path/spec-mk-too-many-repairs.golden)
- ge: [the limit on walks, in cli/src/Models/PathPattern/ResiduateSpec.hs](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L1164)
- Not checked: The tests are about `mk`.

## [4. Laws](../../cli/docs/path-language.md#4-laws)

<b>"Finds the same" means the same targets from every node of every graph</b>.

- ge: [p \| p finds what p finds where nothing copies the union](../../cli/src/Models/PathPattern/LawsSpec.hs#L922)
- Not checked: The tests of the laws try random small graphs, or all of a few.

<b>A path \*has a join of its own chain\* when an `@`, `@N` or `!{…}` is written in that chain itself, or in the top chain of a side of a union written there</b> (2.9).

- ge: [where A and B have no join of their chain, and C none and no ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L1954)
- ge: [not where C has a join of its chain](../../cli/src/Models/PathPattern/LawsSpec.hs#L1969)

<b>A join inside a conjunct of a group in it does not count</b>.

- ge: [where R has no join of its chain and no ++, and P and Q no join if R has an &](../../cli/src/Models/PathPattern/LawsSpec.hs#L1998)

A stretch (2.5) ends only at a join written in the chain itself: <b>a join in a side of a union ends it for the walks that take that side and not for the others</b>.

- ge: [also where a join in its side cuts the union off from a fork outside](../../cli/src/Models/PathPattern/LawsSpec.hs#L929)
- ge: [nor where a join in a side of another union is taken to end the stretch](../../cli/src/Models/PathPattern/LawsSpec.hs#L967)

### [4.1 Regrouping](../../cli/docs/path-language.md#41-regrouping)

<b>`(p/q)/r` and `p/(q/r)` are `p/q/r`, with no condition</b>.

- ge: [union laws on random paths with joins](../../cli/src/Models/PathPattern/CompileSpec.hs#L1283)

<b>`&` regroups the same way</b> (2.3).

- ge: [nested conjunctions are one conjunction first](../../cli/src/Models/PathPattern/CompileSpec.hs#L2266)

### [4.2 Side order never matters; a side written twice is two sides](../../cli/docs/path-language.md#42-side-order-never-matters-a-side-written-twice-is-two-sides)

<b>`p | q` is `q | p`, and `p | (q | r)` is `(p | q) | r`, in every context and for every command</b>: they compile to the same thing, so the same edge is acted on, and `mk` does the same.

- ge: [the order and the grouping of sides never matter](../../cli/src/Models/PathPattern/CompileSpec.hs#L4592)
- ge: [union laws on random paths with joins](../../cli/src/Models/PathPattern/CompileSpec.hs#L1283)
- ge: [hold on random paths and graphs that mk builds](../../cli/src/Models/PathPattern/WalkSpec.hs#L242)

<b>The same holds for `++`</b>.

- ge: [the order and the grouping of sides never matter](../../cli/src/Models/PathPattern/CompileSpec.hs#L4592)

<b>`p ++ p` is `p`, whatever `p` is</b>: the side is chosen once for the whole path.

- ge: [p ++ p compiles to what p compiles to, in every context](../../cli/src/Models/PathPattern/LawsSpec.hs#L1000)

(Only a warning tells the two apart: where an `@` of `p` is warned about, 3.2, <b>the warning of `p ++ p` counts the `@` of each side, and adds "The same holds for one more @ in this path"</b>.)

- ge: [cli/test/golden/ge/path/join-warned-or-not.golden](../../cli/test/golden/ge/path/join-warned-or-not.golden)

<b>`p | p` finds everything that `p` finds (4.4) and may find more</b>, since every written side is a side of its own (2.9):

- ge: [union laws on random paths with joins](../../cli/src/Models/PathPattern/CompileSpec.hs#L1283)
- ge: [a side written twice is two sides, in cli/src/Models/PathPattern/CompileSpec.hs](../../cli/src/Models/PathPattern/CompileSpec.hs#L260)

<b>\*Nothing copies the union.\* `p | p` finds what `p` finds, whatever `p` is</b> (not proved), as in `q/(a/@ | a/@)/c` and `(p & q)/@/(a/@ | a/@)/@/(d & e)`.

- ge: [p \| p finds what p finds where nothing copies the union](../../cli/src/Models/PathPattern/LawsSpec.hs#L922)

<b>Two unions look uncopied and are not</b>.

- ge: [nor where a join in a side of another union is taken to end the stretch](../../cli/src/Models/PathPattern/LawsSpec.hs#L967)
- ge: [nor where a product copies the conjunct the union stands in](../../cli/src/Models/PathPattern/LawsSpec.hs#L983)

<b>\*It is copied, and `p` has no join of its own chain and no `++`.\* No case is known in which the two find different targets</b> (not proved).

- ge: [p \| p is p where p has no join of its chain, or one route goes through](../../cli/src/Models/PathPattern/CompileSpec.hs#L4474)
- ge: [union laws on random paths with joins](../../cli/src/Models/PathPattern/CompileSpec.hs#L1283)

<b>\*It is copied, and `p` has a join of its own chain or a `++`.\* The two may differ</b>: the example above, and `((x ++ y) | (x ++ y))/(d & e)` against \`(x ++ y)/(d & …

- ge: [not where a fork stands in its stretch](../../cli/src/Models/PathPattern/LawsSpec.hs#L954)
- ge: [a side written twice is two sides, in cli/src/Models/PathPattern/CompileSpec.hs](../../cli/src/Models/PathPattern/CompileSpec.hs#L260)

<b>Sides that are one fixed node are that node whichever is taken</b>: `(@1 | @1)/(d & b)` is `@1/(d & b)`.

- ge: [a test that an @N side already passes](../../cli/src/Models/PathPattern/CompileSpec.hs#L322)

### [4.3 The empty side](../../cli/docs/path-language.md#43-the-empty-side)

<b>`p | %never` is `p`, and `p ++ %never` is `p`, with no condition</b>.

- ge: [p ++ %never, %never ++ p, p \| %never and %never \| p compile to what p compiles to](../../cli/src/Models/PathPattern/LawsSpec.hs#L1021)
- ge: [union laws on random paths with joins](../../cli/src/Models/PathPattern/CompileSpec.hs#L1283)

<b>A `%targets(…)` that finds nothing is `%never`, so a union with it is the other sides</b>.

- ge: [cli/test/golden/ge/directives/empty-targets-note.golden](../../cli/test/golden/ge/directives/empty-targets-note.golden)
- ge: [cli/test/golden/ge/path/small-rules.golden](../../cli/test/golden/ge/path/small-rules.golden)

### [4.4 Adding a side never removes a result](../../cli/docs/path-language.md#44-adding-a-side-never-removes-a-result)

<b>Everything that a path with a union `p | q` somewhere in it finds, it also finds with `p | q | r` there. The same holds for `++`</b>.

- ge: [a union side never removes targets, in cli/src/Models/PathPattern/CompileSpec.hs](../../cli/src/Models/PathPattern/CompileSpec.hs#L1230)
- ge: [union laws on random paths with joins](../../cli/src/Models/PathPattern/CompileSpec.hs#L1283)
- ge: [adding a \| side keeps results, in cli/src/Models/PathPattern/CompileSpec.hs](../../cli/src/Models/PathPattern/CompileSpec.hs#L185)

There is one exception: <b>the path with the added side can be refused, because it would copy a meeting point</b> (3.1).

- ge: [runs a meeting point that nothing copies](../../cli/src/Models/PathPattern/CompileSpec.hs#L3459)
- ge: [refuses when some way to take the sides of a \| copies one](../../cli/src/Models/PathPattern/CompileSpec.hs#L3397)

### [4.5 `*` is the `|` of all labels](../../cli/docs/path-language.md#45--is-the--of-all-labels)

<b>In a query, a `*` step finds what the `|` union of every label in the graph finds, in every context</b>, because each copy of a `*` chooses its edge on its own as each copy of a `|` chooses its side.

- ge: [a path with \* finds what it finds with the \| of the labels of the graph](../../cli/src/Models/PathPattern/LawsSpec.hs#L1106)

<b>It is not the `++` of the labels</b>: where `a` leads to a node with `c` and `b` to one with `d`, `*/(c & d)` and …

- ge: [and not what it finds with their ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L1110)

### [4.6 The product identity](../../cli/docs/path-language.md#46-the-product-identity)

Two groups with only steps between them are their product: <b>`(A & B)/(C & D)` is `A/C & A/D & B/C & B/D`, and `(A & B)/s/(C & D)` is `A/s/C & A/s/D & B/s/C & B/s/D`, anywhere in a path, for conjuncts with joins and `|` unions in them</b>.

- ge: [across steps and \| unions whose sides have no join, & or ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L1492)

<b>A conjunct that forks is copied whole only when a join holds every fork in it together (below). Otherwise it is multiplied out first</b>: `(x/@/w & b)/(c/(e & f) & d)` is `(x/@/w & b)/(c/e & c/f & d)`, with an `x` …

- ge: [not for a conjunct that forks without a join, which is multiplied out first](../../cli/src/Models/PathPattern/LawsSpec.hs#L1549)
- ge: [which forks need a join, and which joins hold a fork together](../../cli/src/Models/PathPattern/LawsSpec.hs#L1679)

<b>Every `++` is chosen before, so the identity does not hold across one</b>: `(a ++ b)/(c & d)` chooses once, and the two unions of `(a ++ b)/c & (a ++ b)/d` choose apart.

- ge: [not across a ++, which is chosen before](../../cli/src/Models/PathPattern/LawsSpec.hs#L1574)

<b>For a conjunct with a meeting point the left side is refused, and the identity says what the right side means, which the error tells to write</b>.

- ge: [names the conjunct, the join, the copier and what to write](../../cli/src/Models/PathPattern/CompileSpec.hs#L3359)

<b>A fork inside a conjunct of such a group does not count, since it is multiplied out inside that conjunct</b>.

- ge: [which forks need a join, and which joins hold a fork together](../../cli/src/Models/PathPattern/LawsSpec.hs#L1679)

<b>A join holds a fork together when it is written, before the fork or after it, in the chain that the fork is written in or in a chain around it, out to the conjunct's own chain</b>: the side, the chain that its union is written in, and so on.

- ge: [which forks need a join, and which joins hold a fork together](../../cli/src/Models/PathPattern/LawsSpec.hs#L1679)
- ge: [for a conjunct that forks in a side of a union, with its join in that side](../../cli/src/Models/PathPattern/LawsSpec.hs#L1588)

<b>A join in a side of a union holds no fork outside that side, not even when every side has one</b>.

- ge: [not where the join is in another side of the union than the fork](../../cli/src/Models/PathPattern/LawsSpec.hs#L1603)
- ge: [nor where the fork stands next to a union with a join in every side](../../cli/src/Models/PathPattern/LawsSpec.hs#L1649)

<b>With a `|` union between the two groups the identity holds when no side of that union has a join of its own chain, an `&` or a `++`</b> (not proved): `(A & B)/(x | y)/(C & D)` is \`A/(x \| y)/C & A/(x \| y)/D & B/(x \| …

- ge: [across steps and \| unions whose sides have no join, & or ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L1492)

<b>With a join in a side, as in `(a & b)/(x/@ | y)/(c & d)`, the copies of the union that take that side share its join</b> (2.9): the walks through `a` and through `b` must meet at one `x` target.

- ge: [not with a join in a side](../../cli/src/Models/PathPattern/LawsSpec.hs#L1504)

<b>With a `++` in a side, as in `(a & b)/((x ++ y) | z)/(c & d)`, all copies go through the one choice of `x ++ y`</b>.

- ge: [not with a ++ in a side](../../cli/src/Models/PathPattern/LawsSpec.hs#L1538)

<b>With an `&` in a side, that side is a group of the stretch for the walks that take it, and is multiplied out with the groups around it</b>.

- ge: [not with an & in a side](../../cli/src/Models/PathPattern/LawsSpec.hs#L1512)

### [4.7 Left distribution: holds without joins and `++`](../../cli/docs/path-language.md#47-left-distribution-holds-without-joins-and-)

<b>`(A & B)/C = A/C & B/C` holds when `A` and `B` have no join of their own chain, `C` has no join of the chain the fork is written in, and `C` has no `++`</b>: it is then the product identity (4.6).

- ge: [where A and B have no join of their chain, and C none and no ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L1954)

`A` has a join and `C` forks, as in `(x/@ & b)/(c & d)`: <b>on the left the join is copied with `x` and does nothing, and on the right it pins one `x` target for `c` and `d`</b>.

- ge: [not where A has a join and C forks](../../cli/src/Models/PathPattern/LawsSpec.hs#L1959)

`C` has a join of its chain, at its start or later, as in `(a & b)/@/c` and `(a & b)/c/@/d`: <b>on the left the walks of `a` and `b` meet at it, and on the right each copy of the join is on one walk</b>.

- ge: [not where C has a join of its chain](../../cli/src/Models/PathPattern/LawsSpec.hs#L1969)

`C` has a `++`, as in `(a & b)/(c ++ d)`: <b>it is chosen once on the left, and once for each copy on the right</b>.

- ge: [not where C has a ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L1988)

<b>A join in the top chain of a side of a union counts like any other</b>: `((x/@ | zz) & b)/(c & d)`, `(a & b)/(c/@/e | d)`.

- ge: [not where A has a join and C forks](../../cli/src/Models/PathPattern/LawsSpec.hs#L1959)
- ge: [not where C has a join of its chain](../../cli/src/Models/PathPattern/LawsSpec.hs#L1969)

### [4.8 Right distribution: holds for a prefix without joins](../../cli/docs/path-language.md#48-right-distribution-holds-for-a-prefix-without-joins)

<b>`R/(P & Q) = R/P & R/Q` holds when `R` has no join of its own chain and no `++`, and, if `R` has an `&` anywhere in it, `P` and `Q` have no join of their own chain either</b>: `R` is then copied into both walks (2.4).

- ge: [where R has no join of its chain and no ++, and P and Q no join if R has an &](../../cli/src/Models/PathPattern/LawsSpec.hs#L1998)

`R` has a join, at its end or earlier, as in `a/@/(b & c)` and `x/@/w/(c & d)`: <b>on the left everything after it leaves from one `a` or `x` target (2.5), and on the right there are two, each with a join that does nothing</b>.

- ge: [not where R has a join of its chain, at its end or earlier](../../cli/src/Models/PathPattern/LawsSpec.hs#L2006)

<b>`R` has a `++`, as in `(a ++ b)/(c & d)`: it is chosen once on the left</b> (4.6).

- ge: [not where R has a ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L2025)

`R` has an `&` and `P` a join, as in `(p & q)/(x/@/w & y)`: <b>on the left the product copies `P` whole, with its join, for each conjunct of `R`, and on the right all walks of `R` arrive at the one join</b>.

- ge: [not where R has an & and P a join of its chain](../../cli/src/Models/PathPattern/LawsSpec.hs#L2032)

### [4.9 Unions and sequencing](../../cli/docs/path-language.md#49-unions-and-sequencing)

<b>A `++` union distributes over `/` both ways, with no condition: `p/(q ++ r)` is `p/q ++ p/r`, and `(p ++ q)/r` is `p/r ++ q/r`</b>, since either way one side is chosen for the whole path.

- ge: [a ++ union distributes over / both ways, in every context](../../cli/src/Models/PathPattern/LawsSpec.hs#L2122)

<b>A `|` union does so only when nothing copies it</b>.

- ge: [a \| union does not](../../cli/src/Models/PathPattern/LawsSpec.hs#L2132)
- Not checked: The test has the paths that are copied. That it does so where nothing copies it follows from the two laws beside this one.

A union that nothing copies (2.9: no fork in its stretch, and no other fork in the stretch of a group or union it is written inside) <b>finds the same whether it is written `|`, `++` or `+` (not proved)</b>, as in `(a | b)/c`.

- ge: [a union that nothing copies finds the same written \| or ++](../../cli/src/Models/PathPattern/LawsSpec.hs#L2141)

<b>A union in a conjunct that a product copies is copied, though no fork stands in its own chain</b>: `((x | y) & z)/(c & d)` finds a node through `x/c & y/d`, and with `++` it does not.

- ge: [nor where a product copies the conjunct the union stands in](../../cli/src/Models/PathPattern/LawsSpec.hs#L983)

<b>`a | b` finds what `regex:"^(a|b)$"` finds, in every context</b> (4.5).

- ge: [4.9: a \| b finds what the regex of the two finds, in every context](../../cli/src/Models/PathPattern/LawsSpec.hs#L1118)

### [4.10 A conjunct written twice](../../cli/docs/path-language.md#410-a-conjunct-written-twice)

<b>For any relative `q` (2.10), `@/(q & q)/@` and `@/q/@` find the same as parts of any query, wherever both are run</b>.

- ge: [sealed, q & q finds what q finds in every context, where both are run](../../cli/src/Models/PathPattern/LawsSpec.hs#L2285)
- ge: [sealed, q & q finds what q finds, in every context](../../cli/src/Models/PathPattern/CompileSpec.hs#L2649)

A whole query is sealed already (2.10), so <b>`ls (q & q)` finds what `ls q` finds for every `q`</b>.

- ge: [a whole query is sealed: ls (q & q) finds what ls q finds, for every q](../../cli/src/Models/PathPattern/LawsSpec.hs#L2309)

<b>`q` is relative here because the seal changes what another `q` means</b>: after `@/`, an `@N` that starts a walk is a test that the current node is `@N` (2.10).

- ge: [sealed, a q that is not relative means something else](../../cli/src/Models/PathPattern/LawsSpec.hs#L2313)

<b>Without the seal the two can differ when `q` has a join of its own chain (an `@` or `!{…}`, not an `@N`) and a group stands next to it on either side</b>:

- ge: [not without the seal, next to a group](../../cli/src/Models/PathPattern/LawsSpec.hs#L2319)

As whole queries, <b>`ls P/(q & q)` finds what `ls P/q` finds when `q` has no such join, or when `P` ends in a join</b>, so that all its walks are at one node when `q` begins.

- ge: [P/(q & q) reaches what P/q reaches](../../cli/src/Models/PathPattern/CompileSpec.hs#L2640)
- ge: [but not when q joins the outputs of P](../../cli/src/Models/PathPattern/CompileSpec.hs#L2677)

<b>`(q & q)/S` copies `q` whole for each conjunct of `S`, and `q/S` lets all of `S` leave from `q`'s join</b>: `(a/@ & a/@)/(b & c)` against `a/@/(b & c)`.

- ge: [not without the seal, next to a group](../../cli/src/Models/PathPattern/LawsSpec.hs#L2319)

### [4.11 `mk` makes the path hold](../../cli/docs/path-language.md#411-mk-makes-the-path-hold)

After `mk p` succeeds, `p` holds from the node it ran at: <b>`mk p` run again at that node changes nothing</b>, and a query of `p` finds a node when the walks of `p` end at one node.

- ge: [hold on random paths and graphs that mk builds](../../cli/src/Models/PathPattern/WalkSpec.hs#L242)
- ge: [what mk creates, over the corpus, in cli/src/Models/PathPattern/ResiduateSpec.hs](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L94)
- ge: [cli/test/golden/ge/path/chain-scoped-mk-noop.golden](../../cli/test/golden/ge/path/chain-scoped-mk-noop.golden)

… <b>a query of `p` finds a node when the walks of `p` end at one node</b>.

- ge: [hold on random paths and graphs that mk builds](../../cli/src/Models/PathPattern/WalkSpec.hs#L242)
- ge: [mk a/b; ls a/b; mk a/b, in cli/docs/path-language.md](../../cli/docs/path-language.md#L851)

This holds for every path `mk` accepts: <b>a path with `%never` in a walk cannot be constructed</b>; a path that writes a node `@N` that does not exist is an error, since `mk` …

- ge: [cli/test/golden/ge/path/mk-cannot-be-constructed.golden](../../cli/test/golden/ge/path/mk-cannot-be-constructed.golden)

… <b>a path that writes a node `@N` that does not exist is an error, since `mk` creates no node with a written id</b> …

- ge: [mk a/@7 without node 7 is refused, and says which node](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L461)
- ge: [cli/test/golden/ge/path/spec-mk-written-node.golden](../../cli/test/golden/ge/path/spec-mk-written-node.golden)

… <b>`mk` refuses paths of five shapes, before it reads the graph</b> …

- ge: [cli/test/golden/ge/path/mk-refused-shapes.golden](../../cli/test/golden/ge/path/mk-refused-shapes.golden)
- ge: [a refused path is refused whatever the graph holds](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L910)
- Not checked: The tests show that the graph makes no difference, not that it isn't read.

<b>What `mk` creates, and whether it refuses the path, does not depend on the order in which the conjuncts of a group or the sides of a union are written</b>.

- ge: [hold on random paths and graphs that mk builds](../../cli/src/Models/PathPattern/WalkSpec.hs#L242)
- ge: [a path that mk builds is still one with the sides of & and of unions swapped](../../cli/src/Models/PathPattern/WalkSpec.hs#L263)
- ge: [on random routes: any order of the routes gives the same](../../cli/src/Models/PathPattern/WalkSpec.hs#L717)
- ge: [whichever route is written first: mk a/@2 & x/\~x/a](../../cli/src/Models/PathPattern/ResiduateSpec.hs#L488)

### [4.12 Reversal](../../cli/docs/path-language.md#412-reversal)

… it, nor anything that becomes one (`%origin`, `%system-nodes`, `#t`, a `%targets(…)`, `%history(n)`, `%last`, a URL): <b>node `t` is among the targets of `ls P` run at `c` exactly when `c` is among the targets of `ls ~P` run at `t`</b>.

- ge: [on random paths and graphs](../../cli/src/Models/PathPattern/CompileSpec.hs#L2363)
- ge: [the example that failed before chain-scoped joins](../../cli/src/Models/PathPattern/CompileSpec.hs#L2378)

<b>It does not hold with an `@N`, which is a root one way and a test the other</b> (2.2):

- ge: [ls @1, in cli/docs/path-language.md](../../cli/docs/path-language.md#L889)
- ge: [at @1 ls \~@1, in cli/docs/path-language.md](../../cli/docs/path-language.md#L891)

And <b>it is not a statement about pieces of a path with a leading `@` left out</b>: the reverse of `(a & b)/@`, a fork that then joins, is `@/(~a & ~b)`, a join …

- ge: [a conjunct that forks and joins, and its reverse, which starts with @](../../cli/src/Models/PathPattern/CompileSpec.hs#L2398)
- ge: [cli/test/golden/ge/path/small-rules.golden](../../cli/test/golden/ge/path/small-rules.golden)

<b>A path is refused (3.1) exactly when its reverse is</b>, so the law loses no path on one side only.

- ge: [is the same for a path and its reverse](../../cli/src/Models/PathPattern/CompileSpec.hs#L3585)
