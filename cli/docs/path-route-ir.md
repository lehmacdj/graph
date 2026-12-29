# Route patterns: how a path is compiled and run

A path compiles to **route patterns**, the one representation that resolution, construction (`mk`, `tag`) and edge selection (`rn`, `mv`, `cp`, `cl`, `preview`, tags) work on. This document is for people who change the compiler or the engine. It has what the code doesn't say: reasons, choices that no rule asks for, what is not known, and which test pins which law. How each part works is in the comments of its module.

What a path means is in [path-language.md](path-language.md), and what each command does with one in [commands.md](commands.md). Where this document differs from path-language.md, that one is meant to be right. The words *chain*, *stretch*, *copy* and *meeting point* are the ones of its sections 2.5 and 3.1.

## 1. Representation

The types are in `Models.PathPattern`. A route is one walk of the path with its products written out. That two routes meet is said by their going to the same `PVertex`, and by nothing else: a pattern has no tree of forks and joins.

## 2. Compilation (`Path` → `PathQuery`)

`Models.PathPattern.Compile` has the steps in its header. Directives are expanded before, also `+`, which becomes `|` or `++` by the command (`Graph.Command.expandWith`, `Graph.PathPattern.AllOf` for `%all(…)`), so the compiler sees none of them.

**Sequencing.** What `/`, `&` and the joins mean is in [path-language.md](path-language.md#24-sequencing-a-fork-the-product-rule) (2.4 to 2.6). `annotate` is the one place that says what sequencing makes routes share, and `sharedBy` says it for two routes that chose different sides of a union. Two steps are never one because they are written the same.

**Meeting points.** Which paths are refused for copying one, and which `@` is warned about, is in [path-language.md](path-language.md#3-refused-and-warned-paths) (3.1 and 3.2). `checkCopies` decides it. `compilePath` does not ask it and compiles every path, and that is what the laws below are about.

The check refuses some paths in which nothing would be copied ([path-language.md](path-language.md#5-known-rough-edges-and-what-may-change), 5). Two of these refusals can't simply be dropped:

- `(p & q)/((m & n)/(x/@1 | y/@2)/@ & d)` is refused because a `|` is also read as one step. That reading is needed: with a step after each `@N`, as in `(p & q)/((m & n)/(x/@1/w | y/@2/v)/@ & d)`, the path does copy a meeting point, and no side read in place shows it.
- `(p/@ & q)/(x/@ | w/@)/((c & y)/@1/e & f)` is refused, though in none of the 64 alternatives that the compiler lists for it (62 once equal ones are merged) is `p/@` two copies with a fork at one. It is reasoned, and not proved, that with only two sides the route through `f` has to share a side with the one through `c` or the one through `y`, which the `@1` holds together. With a third joined side the copy is there (729 alternatives listed).

An `@` at the edge of a conjunct that lies inside a copied conjunct, past a join of its own (`(p & q)/(m/@1/(x/@ & z) & y)`), gets no warning. That is a choice of the implementation, not a ruling.

**Unions.** What the operators mean and what each law keeps is in [path-language.md](path-language.md#29-unions) (2.9, and 4.2 to 4.9).

*Relational unions in detail.* A `|` is its sides read in place, route by route. In the compiler's terms (`resolve`, `sharedBy`, `sharing`):

1. A union has the copies that a step in its place would have, and each copy chooses a side on its own.
2. The routes that chose a side go through it as if it were written there. A join in the side's own chain is a join of the union's chain, one for all of them: `(x/@ | y)/(c & d)` has four alternatives, and in the one where both chose `x/@` there is one `x`. A join inside a conjunct of the side is copied with the conjunct.
3. For two routes that chose different sides, the union is a segment that neither chose: it cuts nothing, and they share around it what they would share around a step. So in `(x/@ | s)/((c & y)/@/e & d)` they meet at the join of the conjunct whichever side led there, and in `(a & c)/(a/@ | b/@)/(c/@/e & d)` the route through `a/@` and the one through `b/@` have a `c/@` each.
4. An alternative is a way for every route to choose in which no two go through one copy of a union with different sides. Each copy chooses in its own order, so `(p & q)/(k & y | m)/(d | (b & c))` has 8 × 8 alternatives. Two unions can't each be the other's only reason for two copies: in `(x & c)/k/@/(c/@ | d)/(b/@ | a)` the two routes are one after `k/@`, and can't choose `c/@` then `a` for one and `d` then `b/@` for the other.
5. A copy of a conjunct has unions of its own: `((x | y)/@ & z)/(c1 & … & cn)` has `2^n` alternatives, where `(x | y)/@/(c1 & … & cn)` has 2.
6. Every side that is written is a side of its own. Where `p` has no join of its chain and no `++`, one kind of case is known in which `p | p` compiles to more than `p`: `((a & b) | (a & b))/((c & y)/@1/e & d)` has 2 alternatives and `(a & b)/((c & y)/@1/e & d)` has 1. In the one more, the routes through `c` and `y` took different sides, and the `e` after `@1` is one step for the copy made for `a` and the one made for `b`. Whether it can find a node that the other doesn't, and whether there are other such cases, is not known. The ways to choose are listed before it is known which of them come to the same alternative, so sides written alike cost more than their alternatives suggest: `(x/@ | @/x/@)/` five times before `(a/@ | @/a/@)/(d & e)` has 7 alternatives.
7. The rules fix no order for routes that chose different sides. `together` lists them as a path without unions would, so that the alternative can be spelled as one: a choice of the implementation, for the sake of the `use:` lines of `mk`. Not every alternative is a path without unions: one in which a walk is used by a route inside a joined conjunct and by one outside it is none, as in rule 3. `compileAlternatives` finds a path for 132 of the 152 alternatives of `(c & d)/(x/@ | y)/(w/@ | z)/(a & b)`. How many of the rest are one with the routes in another order is not known. The alternatives themselves are a set, whose order means nothing (§4 has the order in which commands take them).

**Laws and the tests that pin them.** The laws are stated, each with its
condition and its counterexamples, in
[path-language.md](path-language.md#4-laws) (section 4). The tests are
about what `compilePath` makes, also of paths no command runs: where
one of the paths in a law is refused, the law says what its product
written out means. The table says for each law what its tests do, which
is often less than the law. To read it:

- The tests are in `Models.PathPattern.CompileSpec` unless the row
  names `LawsSpec`, which is `Models.PathPattern.LawsSpec`.
- *Random* is a fixed sample drawn from a seeded generator, the same
  paths at every run, less the paths that `fewAlternatives` finds too
  large (§6). There is no one generator, and what a test can find
  depends on what its generator makes, so the row names it:
  - `genPath` of `spec_compileUnionMonotoneRandom`: the steps `a`, `b`,
    `~a` and `*`, `@`, `@1`, `!{@1}`, with `/`, `&`, `|`, `++` and `~`
    of a sub-path.
  - `genPath` of `spec_compileRepeatedConjunct` and that of
    `spec_compileUnionIsItsChoices`: the same without `~` of a
    sub-path.
  - `genPath` of `spec_compileCopies`: the steps `a`, `b` and `c` with
    `/`, `&` and `|`; no join, no `@N`, no `++`, no `~`.
  - `genRelative` of `spec_compileReversal`: the steps `a`, `b`, `c`,
    `~a` and `*`, `@`, `!{@1}`, with `/`, `&`, `|`, `++` and `~` of a
    sub-path; no `@N`. `genJoined` there: two groups of two or three
    conjuncts from a fixed pool with `@` and forks, in five draws of
    eight with a step before or after them, `c/@` before, `@/c` after,
    or a `~` around them.
  - `genScoped`: every step has a label of its own (so no two sides of
    a union are alike) and is sometimes reversed; `@`, `!{@1}` and,
    with its argument, `@1`; groups and `|` and `++` unions of two or
    three; `~` of a chain; no `*`.
  - `genStretchy`: eight labels and, rarely, `*`; `@`, `@1` to `@3`,
    `!{@7}`; `~` of a step or of a group. Four draws in five (before a
    path of more than 16 steps and joins is drawn again) are two or
    three groups in one chain, each sometimes a side of a union.
    After each group may come a step (two times in five), then a
    union, `|` or `++` (one in five), then a join (about one in twelve), each
    drawn on its own; a join or a step may stand before the first
    group, and a step after the last. The fifth draw is a plain
    sequence of one to three segments, each a step, a join, a group or
    a union.
  - `genPlanted`: one of thirteen kernels, wrapped up to three times in
    a conjunct, a side of a union or a sequence, with a group next to
    it or not. Six kernels are one conjunct with a fork and an `@` or
    `!{@2}` in its chain (in two of them an `@1` stands between the
    two). Six are two neighbouring groups, a conjunct of one holding
    several walks together with an `@1` and a conjunct of the other
    having an `@` or `!{@2}` (in three of them in a group a level
    deeper). One is two neighbouring groups with an `@` or `!{@2}` on
    one walk and nothing held together, which is no meeting point.
  - `genPath` of `LawsSpec`: the steps `a`, `b`, `c` and their
    reverses, `*`, `@`, `@1`, `!{@1}`, with `/`, `&`, `|`, `++` and `~`
    of a sub-path. `genHoled` there is a *context*, a path with one
    place to write another path in: a random one (3 draws in 24), or
    that place in a chain (4), in a conjunct of a group (3), in a side
    of a `|` or `++` union (4), or in a conjunct of a group in such a
    side (2), or a small context made of steps in which just one thing
    copies the place (`genCopying`, 8). In the four kinds in the
    middle, next to the place on either side, in the chain all that
    stands in, is any of nothing, a step, a group, a step and then a
    group, a join and then a group, a union with a join in a side and
    then a group, a union with a group in a side, and a join and then
    such a union; and one time in six a `~` is written around the
    whole. In a side, between the place and each end of the side
    stands nothing, a step, a join, or a step and a join in either
    order: a join there cuts the place off from a fork outside the
    union on that end. A `genCopying` context has one of: a fork next
    to the place; a fork next to the group the place is in a conjunct
    of, or a step away from it; a union with a fork in a side next to
    the place, or a step away; and a fork beyond a union with a join
    in a side. `genFollowed` is the context of the properties of 4.6,
    4.7 and 4.8: nothing (1 draw in 8), a step behind the place (4),
    a fork of two steps behind it (1), or a random context (2).
- *Fixed* is examples written in the test. *Corpus* is the 107 queries
  and 265 graphs of `Models.PathPattern.TestCorpus`; those graphs have
  the nodes `1` and `2` and the labels `a` and `b` only.
- *Exact* compares what `compilePath` gives: the same alternatives,
  each with its routes in the same order. *Up to route order*
  disregards the order of the routes in an alternative. *Targets*
  compares only the nodes reached on some graphs.
- In `LawsSpec`, *targets* is the nodes `ls` finds for the two paths
  of a pair in two places. One is from every node of two random
  graphs on four nodes with the labels `a`, `b` and `c` (of sixty,
  with two to five tenths of the edges they can have); the test fails
  when fewer than the percentage named of these comparisons find a
  node on either side, and also when fewer than 95% of the comparisons
  of the other place do. The other is on the graphs that the two paths
  themselves describe (`modelOf`: a node for every vertex and an edge
  for every hop of an alternative, for up to four alternatives of
  each path, and for the first also with the current node or a
  variable made node `1`), from the node the path is run at there: an
  alternative finds a node on its own graph, and a second path that
  finds the same everywhere has to find it too. A comparison whose
  matches could be more than 8,000 is left out (`matchesBound`), and
  the test fails when those left out are more than a fifth of the
  comparisons that were made (a sixth of all that were tried).
- In `LawsSpec`, the condition of a law is read off the path as it is
  written (`written`, `uncopied`, `productWithin`, `heldTogether`,
  `leftWithin`, `rightWithin`, `relative`), by code of its own. Of the
  compiler it uses `pushBackwards`, which applies every `~`, so that a
  chain is read in the order it is walked; and where a test asks
  whether commands run a path it asks the compiler's check (`runs`,
  3.1). A property with a condition is a `Law`
  there: its cases are the first so many that a seeded generator gives
  within the condition. *Each clause dropped* names the clauses of the
  condition, and means this for every one of them: the same property
  is run with that one clause left out of the condition, on the cases
  the same generator and seed then give and as many of them, and it
  has to fail in the first half of the cases (`needsEveryClause`).
  What counts as failing is a pair of paths that commands run and for
  which `ls` finds different nodes on one of the graphs
  (`firstToldApart`), or, for the bound of 2.9, a path over the bound.
  A pair that only compiles to different routes does not count: a join
  that is one thing in one path and two in the other does not show at
  the very end of a query, where `ls` joins the walks anyway.
  The generators are aimed, so that without a clause some twenty
  cases of a sample fail (eight at the least, on eight seeds tried on
  2026-10-11). *Fixed* in those rows is the
  counterexamples of path-language.md, each on its graph, with what
  `ls` finds for both paths.
- "Not pinned" means no test was found that states the law; examples
  of it may still pass through other tests.

| law (path-language.md) | test | paths | compared |
|---|---|---|---|
| 4.1 `/` regroups: `p/(q/c)` is `(p/q)/c` | `spec_compileUnionMonotoneRandom` | random (its `genPath`), up to 400 triples, not placed in a context | exact |
| 4.2 the order and grouping of sides never matter | `spec_compileEverySide`: every union of the path, `\|` and `++`, reversed, rotated and regrouped. Random: 700 paths of `genScoped` with `@1` and 700 of `genStretchy`, each also with every label written `a` (a `*`, which `genStretchy` makes, stays a `*`); and the first 500 of those 1,400 as they were drawn, which are `genScoped` paths and not those copies, also with the first side of every union written again after the others. Of all these, the paths that have a union and are within the size limit are compared: over 600 together, over 100 of them paths with the side written again. And five fixed examples in every order and grouping. `spec_compileUnionMonotoneRandom`: five comparisons of one `\|` union, each of its 400 cases in one context drawn from seven (none, `x/c`, `c/x`, `x & c`, `c/x/d`, `(x & c)/d`, `c/(x & d)`, for two random paths `c` and `d`), with `other` the union `c \| d`: `p \| (other \| p)`, `(p \| p) \| other` and `(other \| p) \| p` against `(p \| other) \| p`; `other \| p` against `p \| other`; and `p \| p'` against `p \| p`, where `p'` is `p` with the two sides of every union in it, `\|` or `++`, swapped (random, its `genPath`). `spec_compileSubUnions`: the sides of one `\|` union reversed (random from fixed pools) | random; fixed | exact |
| 4.2 a side written twice is two sides | `spec_compileSameSides`, `spec_compileEverySide` (fixed examples: exact, and counts of alternatives, 2 against 1). `spec_compileEverySide` also writes a side of every union twice in over 100 random paths and requires that more than 20 of them compile to something else than without the twin | fixed; random | exact; a count of paths that differ |
| 4.2 `p \| p` is `p` where nothing copies the union | `spec_lawSideTwice` in `LawsSpec`: `C[p \| p]` against `C[p]` for 250 pairs, `C` a `genHoled` context in which nothing copies the union (`uncopied`) and `p` a random path, in three draws of five one that has a join of its own chain or a `++` (half of those a small one: a walk with a join, or two steps with `++`). In at least 20 of the 250 the union stands in a side of another union and only a join written in that side cuts it off from a fork outside (`cutOffInSide`). Each clause dropped, four: no fork in the union's stretch; no fork in the stretch of a group or union it is written inside; a union with an `&` in a side is a fork; a join in a side of another union does not end the stretch. Also `spec_compileEverySide`: four joined `p` in four contexts with one route through the union (*Relational unions in detail*, 6), exact | random; fixed (the document's counterexamples, and pairs for a join in the side the union stands in and for an `&` in a side of another union); the older test fixed only | targets, 40%; the older test exact |
| 4.2 `p \| p` is `p` where the union is copied and `p` has no join of its own chain and no `++` | `spec_compileUnionMonotoneRandom`: `C[p \| p]` against `C[p]` for those of its 400 cases in which `p` has no join of its own chain and no `++`, over 60, each in the one context it was drawn with (see the row above), so that something copies the union in some of them only; none is the known exception. The exception and its counts in `spec_compileEverySide` | random (its `genPath`); fixed | exact; targets on four graphs for the exception |
| 4.2 `p ++ p` is `p` | `spec_lawSideTwice` in `LawsSpec`: `C[p ++ p]` against `C[p]` for over 180 pairs, any `genHoled` context and random `p`; the same pairs written with `\|` have to differ within the first 40. `spec_compileEverySide`: `(a/@ ++ a/@)/(d & e)` against `a/@/(d & e)`, and `((x \| y)/@ ++ (x \| y)/@)/(d & e)` against `(x \| y)/@/(d & e)` | random; fixed, two examples | exact |
| 4.3 `p \| %never` is `p` | `spec_lawEmptySide` in `LawsSpec` (below); `spec_compileUnionMonotoneRandom` (both orders, each case in its one context), `spec_compileEverySide` | random (`genPath` of `LawsSpec` in `genHoled` contexts; the `genPath` of `spec_compileUnionMonotoneRandom`); fixed (`spec_compileEverySide`) | exact |
| 4.3 `p ++ %never` is `p` | `spec_lawEmptySide` in `LawsSpec`: `C[p ++ %never]`, `C[%never ++ p]`, `C[p \| %never]` and `C[%never \| p]` against `C[p]`, over 150 pairs in `genHoled` contexts; and `C[p ++ q]` against `C[p]` has to differ within the first 5, which shows that the comparison can fail (the law has no condition to drop) | random; fixed (the document's `(a \| b \| %never)/(c & d)` and `(a \| %never)/(c & d)` on its graph, and `%never` as a step) | exact; the fixed paths also targets |
| 4.4 adding a side never removes an alternative | `spec_compileUnionMonotoneRandom` (`\|` and `++`, over 400 pairs), `spec_compileSubUnions` (`\|`, sides and contexts from fixed pools), `spec_compileUnionMonotone` (`\|` and `++`) | random (the `genPath` of `spec_compileUnionMonotoneRandom`); random from fixed pools; corpus | up to route order, and targets on 10 graphs; up to route order; targets |
| 4.5 `*` is the `\|` of all labels | `spec_lawWild` in `LawsSpec`: 40 paths with a `*` or a `~*` written in a `genHoled` context (which may have more of them), against the same paths with every `*` written `a \| b \| c`, the labels of the graphs. The law has no condition; that the comparison can fail is shown by the same paths with `a ++ b ++ c`, of which a pair has to differ within the first 20. Older: `spec_compileWildIsUnion` (5 pairs on 128 graphs with the labels `a` to `d`), `spec_compilePerCopyChoice` (5 paths, one graph) | random; fixed (one graph); the older tests fixed | targets, 40%; the older tests the routes matched, and targets |
| 4.6 the product identity for two groups written next to each other | `spec_compileProduct` | random: conjuncts from fixed pools (with `@`, `@1`, `!{@1}`, `\|` and forks; no `++`), in one of 7 contexts (none, which is drawn twice as often as each of the six others), over 400 pairs | up to route order; exact where every conjunct is one route without a union |
| 4.6 with steps between the groups | `spec_lawProduct` in `LawsSpec` (next row): 80 of its pairs have one step or two between the groups and nothing else, and 80 nothing. `spec_compileUnionFree`: `(x/@/w & b)/k/(c & d)` against its four walks written out | random; fixed, one example | up to route order; exact |
| 4.6 with a `\|` union between the groups: that it holds without a join of its own chain, an `&` or a `++` in a side, and fails with one; and that it fails with a join between the groups | `spec_lawProduct` in `LawsSpec`: two groups and what is between them, against every conjunct of the one continued by every conjunct of the other, in a `genFollowed` context. 320 pairs within the condition (`productWithin`), each path within the size limit `fewAlternatives 100`: the first 160 drawn that have a `\|` union between the groups, the first 80 with steps only and the first 80 with nothing, the three kinds taking turns. Half the draws are groups of two or three conjuncts with joins and `\|` unions, and between them nothing or one or two of a step and a union of two or three sides. The other half are small: two groups of two conjuncts, each one or two steps, often with a join, and between them nothing, a step or a union of two sides. The small draws also make, mostly one at a time, what the clauses exclude: a join, an `&` or a `++` in a side, a conjunct `x/(y & z)` or `x ++ y`, a join or a `++` between the groups (the larger draws seldom fit the limit with these: the written-out path of the test's pair with a `++` in a side, `a/((x ++ y) \| z)/c & …`, has 81 alternatives). Within the condition a conjunct that forks has a join written in the chain the fork is written in (`heldTogether`, next row), and a side is a walk of steps and `*`, a `\|` union of such walks, or `%never`. Each clause dropped, six: no join of its own chain in a side; no `&` in a side; no `++` in a side; a conjunct that forks has a join; no `++` in a conjunct or between the groups; no join between the groups | random; fixed (the document's pairs for the identity and for each way it fails; and two pairs of the test's own, one with a `++` in a side, and `(a & b)/@/(c & d)` for a join between the groups) | up to route order; the fixed pairs targets |
| 4.6 for a conjunct that forks in a side of a union: that it holds where a join is written in the chain the fork is written in, and fails where the join is in another side, or the fork outside the union | `spec_lawProduct` in `LawsSpec`: 200 pairs of `genSidedProduct` (two groups with a step or nothing between them, in a `genFollowed` context) in which some conjunct forks and has no join written in its own chain (`forksInSide`), within the condition, each path within the size limit `fewAlternatives 60`. Half the draws have two or three conjuncts in a group, each a walk, a walk with a join, or a union in whose sides, or next to which, forks and joins stand. The other half are small: two conjuncts in a group, one a walk with or without a join, the other that again or, half the time, a union of two sides, one of them a fork of two steps, with a join in that side, in the other side, or nowhere. The condition is `heldTogether`: every fork written in the conjunct's own chain or in a side of a union there, however deep in sides, has a join written, before it or after it, in the chain the fork is written in or in a chain around that (for a fork in a side: the side, the chain its union is written in, and so on out to the conjunct's own chain); a fork inside a conjunct of a group does not count. Commands run both paths of at least 10 of the pairs; of the others they refuse the first (3.1). Each clause dropped, two: the join is written in the chain the fork is written in or in a chain around it (in its place: anywhere path-language.md, section 4, counts a join of the conjunct's own chain); a conjunct that forks has a join | random; fixed (`(x/@ & b)/(c & (e & f \| @))`; the pair the first review of these tests found, `(~c/@ & a)/(b/a & (b & c \| @))`, with and without what was around it; and five that commands refuse, so that it is what the compiler makes of them that is compared: `(x/@ & b)/(c & (e & f)/(g/@ \| h/@))`, `(x/@ & b)/(c & (e & f)/k/(g/@ \| h/@))`, `(x/@ & b)/(c & (g/@ \| h/@)/(e & f))` and `(x/@ & b)/(c & ((e & f)/@ \| (g & h)))`, which differ from their products, and `(x/@ & b)/(c & k/@/(m/(e & f) & z))`, which compiles as its product) | up to route order; the fixed pairs targets, the last one exact |
| 4.7 `(A & B)/C = A/C & B/C` under its condition, and each way it fails | `spec_lawLeftDistribution` in `LawsSpec`: 200 pairs within the condition (`leftWithin`: no join of its own chain in a conjunct, none in `C`, no `++` in `C`), two or three conjuncts and a `C` in a `genFollowed` context. Each of them is a random path or a small one (`genDistribution`): one or two steps, such a walk with a join, a union with that in a side, and, for `C`, also a fork of two walks, a union with such a fork in a side, or two walks with `++`. The property also compares 400 pairs within the condition with nothing aimed at a clause (`unaimedLeft`): every conjunct and `C` a random path, in no context (three draws in five) or in a random one; no clause is dropped on these. Each clause dropped, four: no join of its own chain in `A` and `B`; none in `C`; no `++` in `C`; a join in the top chain of a side of a union is a join of the chain | random; fixed (the document's pairs; `(a & b)/c/@/d` on another graph, since both paths find nothing on the document's) | up to route order; the fixed pairs targets |
| 4.8 `R/(P & Q) = R/P & R/Q` under its condition, and each way it fails | `spec_lawRightDistribution` in `LawsSpec`: 200 pairs within the condition (`rightWithin`: no join of its own chain and no `++` in `R`, and no join of their own chain in `P` and `Q` when `R` has an `&` anywhere), from the same generator, `R` drawn as `C` is; and 400 more with nothing aimed at a clause (`unaimedRight`), drawn as those of the row of 4.7, on which no clause is dropped. Each clause dropped, five: no join of its own chain in `R`; no `++` in `R`; no join of their own chain in `P` and `Q` when `R` has an `&`; an `&` in a side of a union of `R` is an `&` of `R`; a join in the top chain of a side of a union is a join of the chain | random; fixed (the document's pairs) | up to route order; the fixed pairs targets |
| 4.7, 4.8 older tests | `spec_compileCopies`: `(p & q)/r` is `p/r & q/r` and `r/(p & q)` is `r/p & r/q`, for the two steps `p` and `q` and a random `r` that has at least one `\|`. Single failures elsewhere: a join in a copied conjunct against the pin written out (`spec_compileChainScoped`, targets), `(a & b)/@/c` against `(a & b)/(@/c & @/c)` (`spec_compileRepeatedConjunct`, targets), a `++` chosen before the product (`spec_compileProduct`, exact) | random (`genPath` of `spec_compileCopies`), over 100 pairs; fixed | up to route order; targets; exact |
| 4.9 `++` distributes over `/` | `spec_lawUnionsAndSequencing` in `LawsSpec`: `C[p/(q ++ r)]` against `C[p/q ++ p/r]` and `C[(p ++ q)/r]` against `C[p/r ++ q/r]`, over 200 pairs of random `p`, `q`, `r` in no context or a `genHoled` one. The same pairs written with `\|` have to be told apart by `ls` within the first 40 | random; fixed (the document's two pairs, and its two for `\|`) | exact; the `\|` pairs targets |
| 4.9 a union that nothing copies finds the same written `\|` or `++` | `spec_lawUnionsAndSequencing` in `LawsSpec`: `C[p \| q]` against `C[p ++ q]` for 150 pairs, `C` a `genHoled` context in which nothing copies the union (`uncopied`; in at least 12 of them only because a join in the side the union stands in cuts it off, as in the row of 4.2), `p` and `q` random. Each clause dropped, the four of the row of 4.2. (`+` is lowered to one of the two before a path is compiled, so there is nothing to test for it here) | random; fixed (the document's pairs, and pairs for a join in the side the union stands in, for a join in a side of another union and for an `&` in a side of another union) | targets, 40% |
| 4.9 `a \| b` finds what `regex:"^(a\|b)$"` finds | `spec_lawWild` in `LawsSpec`: `a \| b` against the regex in 40 `genHoled` contexts, on graphs that have the label `c` too. The law has no condition; that the comparison can fail is shown by `a ++ b`, which has to differ from the regex within the first 40 | random; fixed (one graph) | targets, 40% |
| 4.10 a conjunct written twice, sealed (with `@/` before it and `/@` after it) | `spec_lawConjunctTwice` in `LawsSpec`: `C[@/(q & q)/@]` against `C[@/q/@]` for 150 pairs in which commands run both paths, `C` a `genHoled` context and `q` a relative path (`relative`): in half the draws a walk with a join, in one of fourteen two steps with `++`, in one of seven a random path that has a join of its own chain or a `++`, and in two of seven any random path. With them, 80 pairs with nothing aimed at the seal (`unaimedTwice`): `C` a context of the first five kinds of `genHoled` (3, 4, 3, 3 and 1 draws in 14) and `q` a random path, in three draws of five one that has a join of its own chain or a `++`. And `q & q` against `q` as whole queries for 60 random `q`. One clause dropped: the seal (`@/` before both paths and `/@` behind). The other two clauses of the condition are not dropped, because the property passes without either: the test requires instead that no pair is found to differ among 80 with a `q` that is not relative (`genEnded` paths in which an `@1` starts a walk) and 40 of which commands run one path and refuse the other (there it compares what the compiler makes of both). Older: `spec_compileRepeatedConjunct`, random `q` without `@N` (its `genPath`) in 7 contexts on 6 corpus graphs; five of the contexts have a `c` step, which no corpus graph has, so both sides are empty there | random; fixed (the document's three blocks, and one more graph for `(a & b)/(@/c & @/c)`) | targets, 35% for the sealed pairs (sealed, all the walks have to end at one node, and fewer comparisons find one) and 40% for the whole queries |
| 4.10 `ls P/(q & q)` finds what `ls P/q` finds | `spec_compileRepeatedConjunct`, only for the pairs in which `P` has no `&` anywhere (`oneOutput`) or `q` has no `@` and no `!{…}` in its own chain or in a union side there (`joinsItsChain`); its fixed counterexample outside that is `(a & b)/@/c` against `(a & b)/(@/c & @/c)` | random (its `genPath`), over 120 pairs, 8 corpus graphs | targets |
| 4.11 `mk` makes the path hold | `spec_residuationProperties` in `Models.PathPattern.ResiduateSpec`: after a possibility is created its own binding matches the pattern, `mk` again says the path resolves, and creating it twice changes nothing; `spec_walkLaws` in `Models.PathPattern.WalkSpec`: the same, and that the result does not depend on the order of conjuncts or union sides and that `mk` fails for a written node only when it does not exist. That a query of the path then finds a node is not tested | corpus, random paths and graphs | the pure walk, no command |
| 4.12 reversal | `spec_compileReversal` | random (`genRelative` and `genJoined`), relative, without `@N`: over 550 paths on graphs of three nodes | targets from every node to every node; the path is run exactly when its reverse is |
| 4.12 a path is refused exactly when its reverse is | `spec_compileCopiedMeetingPoints` | random (`genScoped` without `@1`), 3,000 paths | the verdict (refused, warned, quiet), both ways |
| 2.9 a union of `n` sides, each with a join in its own chain, is at most `n` nodes | `spec_lawSidesAndNodes` in `LawsSpec`. A union of two or three sides (half the time all written alike), each a walk, a join (`@` or `!{@1}`) and a step `m` after it, in a `genHoled` context or, one draw in three, in one with a fork of three steps next to the union or next to the group it is in a conjunct of. Within the condition the join is written in the own chain of every side (two unions in five are drawn with every side a group that has the join in a conjunct), and forks may copy the union but nothing copies a conjunct it stands in (`uncopied` without its first clause): in every alternative the `m` steps leave from at most `n` vertices (200 paths; in over 50 more routes go through the union than it has sides, and in over 70 the `n` vertices are reached). The same bound is required of 200 more unions with nothing aimed at a clause (`unaimedBounded`): the context is one of the first five kinds of `genHoled` (3, 4, 3, 3 and 1 draws in 14), and one side in four, each drawn by itself, is a group that has the join in a conjunct; no clause is dropped on these. Each clause dropped, two: the join of each side is written in the side's own chain; no product copies a conjunct that the union stands in. And `X/(S1/@ \| … \| Sn/@)/(c1 & … & ck)` against the `\|` of every way to give each continuation a side, those with the same side leaving from its one join (40 pairs); with the path added in which each continuation has a join to itself, `ls` has to tell the two apart within the first 40 | random; fixed (the document's examples, and one more pair for a join inside a conjunct of a side) | the number of vertices in what `compilePath` gives; up to route order; the fixed pairs targets |
| 2.10 a relative path starts as if `@/` were written before it | `spec_lawRelative` in `LawsSpec`: `P` against `@/P` for 200 relative paths (`relative`, which reads the path with every `~` applied), over 60 of them with an `@N` and a `~` around more than a step (`genEnded`: random paths, mostly with an `@1` at an end of a walk and often a `~` around it). Each clause dropped, two: `P` is relative; where a walk starts is read with every `~` applied (in its place: off the path as it is written) | random; fixed (`a & @1/b`, `~(a/@1)`, `~(b/@2)`, and what `relative` says of six paths) | targets, 30% |
| §4 the alternatives that match are gone through by their smallest witness | `spec_lawOrderOfAlternatives` in `LawsSpec`: for random paths on the random graphs, in over 600 cases with several alternatives that match, the resolutions are in the order of the smallest of all their witnesses (in over 70 that is not the order of the patterns); fixed: `b \| regex:"^a$"` on `0 -a-> 1`, `0 -b-> 2`, sides in either order, where the pattern with `b` sorts first and the alternative through `a` comes first. Golden `path/union-witness-order` (`ls` lists `a` first) | random; fixed; a golden | the order of `resolveQuery`'s resolutions; what `ge` prints and does |
| 3.1 the check agrees with the rule worked by writing the product out (`handRefuses`) | `spec_compileCopiedMeetingPoints` | random (`genScoped` with `@1`, 2,500 paths) and planted (`genPlanted`, 2,000) | the verdict, both ways |
| 3.1 the check agrees with the compiled routes (`copiedJoins`) | `spec_compileCopiedMeetingPoints`, in three parts. (a) 1,500 random paths with `@1` (`genScoped`) and 1,500 planted ones (`genPlanted`): no path that is run has, in any alternative, a written join that is two vertices with a fork at one (over 1,500 run and within the size limit). (b) 1,500 other random paths without `@N` and the same planted ones (over 2,400 within the limit; the source's condition is that no node tests contradict each other): the path has such a join, copies counted as written, exactly when it is refused. (c) the first 1,500 of (a), which are the random ones, less those over the size limit: what has such a join is refused | random and planted, 4,500 paths | (a) and (c) one way, so the check may refuse more there (*Meeting points*); (b) both ways |
| 3.2 a warned `@` can be left out | `spec_compileCopiedMeetingPoints` | random (`genStretchy`, `genScoped` with `@1`, `genPlanted` and `genIdle`), over 400 warned paths | exact, with and without the `@`. One way only: nothing says that an `@` that can be left out is warned about |
| 3.2 a command line prints each warning text once | goldens `path/warning-once-same-path` (the same path twice on one line: one warning), `path/warning-once-same-text` (two paths whose warnings read the same: one) and `path/warning-twice-two-texts` (two paths whose warnings differ: two); `path/join-does-nothing` has a path run at two nodes by `at` among its lines | fixed, each one `ge -e` line | what `ge` prints on stderr |

One law that the tests state has no number in path-language.md (2.9
has it in words: a query finds what any alternative finds):

- *A union is the choices of its routes* (`spec_compileUnionIsItsChoices`,
  random, over 300 cases, exact): the alternatives of `C[p | q]` in
  which no route took `q` are those of `C[p]`.
  `spec_compileGridOracle` (50 random shapes of two prefixes, a `|`
  union and two continuations, on three graphs each, targets) checks
  that such a path reaches what its alternatives, each written by hand
  as a path without unions, reach together.

Two more have no counterpart on the surface:

- *Conjunctions may be written out* (`spec_compileSharedWalks`):
  replacing adjacent segments without unions or joins by their product
  changes no alternative. `(x/*/@ | y)/(c & d)/(a & b)` is
  `(x/*/@ | y)/(c/a & c/b & d/a & d/b)`.
- *Prefixes that compile the same are the same prefix*
  (`spec_compileInterchangeablePrefixes`): two paths without unions that
  compile to the same pattern alone, before each side of the unions that
  follow, and before a continuation that forks and joins (`(m & n)/@`,
  `@/m & n`, `m/@ & n`), give the same alternatives before those unions,
  up to the order of their routes and with the same first routes:
  `(a & b) & c` and `a & (b & c)`, or `x/(a & b)` and `x/a & x/b`,
  before `(y | d/@)/e`. A leading `@` before a fork makes another prefix,
  and a conjunct it keeps together has its routes next to each other in
  every alternative, which is where the order can differ.

`CompileSpec` has a second compiler for paths without `|`, which
rewrites terms (`referenceCompile`). `spec_compileUnionFree` compares
with it: a path without `|` compiles to
what the reference makes of its product written out, and to exactly what
the reference makes of the path itself outside two classes (a join in a
conjunct of a group that a later group copies, and a conjunct that is
only `@` before an `@N`), in which route 0 still has the same steps.

**How many alternatives.** Alternatives multiply: a `k`-way `|` copied
into `n` conjuncts gives `k^n` alternatives (`(a | b | c)/(d & e & f & g)`
has 81), and a chain of unions multiplies too, with or without a
conjunction, and with `++` as with `|` (`k` unions of `n` sides are `n^k`
alternatives). Alternatives that glue to the same pattern are one, and
ways to choose that contradict each other are none:
`(@1 | … | @31)/(a & b)` has 961 alternatives and with 32 nodes 1024.

Not every count in this document is asserted by a test. `resolve p` in `ge` prints how many alternatives `p` has.

Ways to choose that contradict each other are dropped as they are made,
not listed and then counted: two routes at one joined node cannot choose
different `@N` there, so the second is not tried with a node the first
did not choose. This is what a `%targets(…)` after a join costs:
`x/@/(@1 | @2)/(a & … & j)` has 2 alternatives out of `2^10` ways to
choose, `(c & d)/@/(@1 | … | @k)/(a & b)` has `k`, and
`(a & b)/(@1 | … | @64)/@1` has 4096 ways and one alternative.

Nor is a route tried with others before it is known to have a way to
choose at all: a conjunct that cannot be satisfied, as `(@1 | @2)/@3`
or `@/(@1 & c)/@2`, makes the path compile to nothing at once wherever
it is written among 22 unions joined by `&`. And a side that some
route through a copy cannot choose is not tried for the other routes
of that copy (`narrowed`). These are tests,
`spec_compileContradictions`; with nothing limiting what a path may
compile to, they are what keeps such paths from taking as long as their
choices are many. One kind of dead end is known that they do not see:
two routes that must choose two unions alike by one of them and
differently by the other.

A join of the chain is gone through by every route, so the stretches
before and after it choose apart, and only the routes of one stretch
are compared two by two: `(a & b & c)/…/@/(x | y)/(a & b)` with seven
groups before the join has 4 alternatives of 4374 routes each. Unions
with joined sides in one chain have fewer alternatives than ways to
choose: `(p & q)/(x/@ | y)/(w/@ | z)/(u/@ | v)/(s/@ | t)` has 146, with
a fifth such union 454, and with a sixth 1394. A
union before a join in a conjunct of a group that a later group copies
chooses in every copy of the conjunct (*Relational unions in detail*,
5): `((x | y)/@ & z)/(c1 & … & c9)` has 512 alternatives, where
`(x | y)/@/(c1 & … & c10)`, or the same with `++`, has 2.

**No limit on what a query compiles to.** A query compiles its path however much that comes to, and some paths that are short to write do not finish. [path-cost-limits.md](path-cost-limits.md) says what was tried as a limit and why it went. `mk` and `tag` have two limits ([commands.md](commands.md#48-paths-that-mk-refuses-for-their-shape), 4.8 and 5.2).

## 3. Selection

| consumer | derived from |
|---|---|
| `rn`, `mv`, `cp`, `cl` target edge | last hop of route 0 |
| `preview` / leftmost path | all hops of route 0 |
| tags | last hop of each route |
| targets | route endpoints |

`Graph.PathPattern.Execution` holds what each command does with that ([commands.md](commands.md#3-the-edge-commands-rm-mv-cp-rn-cl) for the user). Queries append `/@` before compiling, so that every route ends at one vertex. Construction does not, and the engine never adds anything itself.

- The last hop of an `rn` or `cl` destination must be a literal: a `*` would take the label of some edge that is there, an arbitrary one.
- Which conjunct comes first decides the edge: `x/(@ & a)/@` has the routes `x` and `x/a`, so `rn` renames `x`, and with `x/(a & @)/@` it renames `a`. The `x` is two edges there, chosen apart; with `x/@/(@ & a)/@` it is one, and `a` is a loop on its target.

## 4. Resolution

`Graph.PathPattern.Resolve` reads the nodes and edges that a pattern can use, and `Models.PathPattern.Match` matches the pattern to them without effects. Two variables may be the same node.

**Which walks can be completed.** Commands mostly need only the walks of route 0. If the other routes only branch off from it and from each other and never meet again, each of its walks is part of a match, and nothing has to be searched. Otherwise, as in `(a & b)/@/(c & d)/@`, each walk is tried with the other routes until a match is found.

**Order.** The alternatives that match are ordered by their smallest match, compared by its concrete routes (`firstWitnessKey`). It is the one order in which commands go through them. It depends on the graph, not on how the sides of a union are written or on the order of the compiled patterns, so `p | q` and `q | p` do the same. `ls` lists the matches in it. `rm`, `mv` and `cp` take the last edges of all of them, and `rn` and `cl` need them to agree on one first walk: `rn (a | b)/c z` is refused also where `a` and `b` lead to the same node.

## 5. Construction: what `mk` creates

Which paths `mk` builds and refuses, what a step does and what is listed is in [commands.md](commands.md#4-mk) (4.1 to 4.8). How it is done is in the comments of the modules: `Models.PathPattern.Admit` refuses a path for its shape and puts the steps of every other path in order, `Models.PathPattern.Residuate` walks a path in that order and chooses among the walks, `Models.PathPattern.Suggest` writes the `use:` lines, and `Graph.PathPattern.Execution` applies or reports the result. ("Residuate" and "repair" are names left from a search that this replaced. Nothing in them searches.) `lawsHold` in `Models.PathPattern.WalkSpec` states the laws, and `spec_walkExamples` in `Models.PathPattern.ResiduateSpec` has examples of every rule.

A *walk* here takes every step of one alternative, with one node chosen where a step had several ([commands.md](commands.md#52-walks---max-repairs), 5.2). Each step is taken once and looks only at the node it stands on: nothing is decided from the far end of a step. A path whose steps have no order that allows this is refused, not searched.

**Staging is not a law.** `mk p` and then `mk p/q` can leave something else than `mk p/q` alone. For which paths it is the same, and an example of each way it fails, is in [commands.md](commands.md#47-one-command-after-another) (4.7); `spec_walkStaging` tests it. Among those paths one exception is known: after `mk p`, `mk p/q` may ask where alone it decides. It then lists ways that alone are dropped, because they contain a smaller one up to the naming of new nodes; the nodes that `mk p` created exist by then, and an existing node is never renamed. The designer has ruled (2026-10-15) that `mk` stays as it is and that this is an exception to the law, not a fault: to make the second command decide, either what is listed (4.2) or the choices of a join (4.1, rule 3) would have to change, and both are documented rules.

**Costs.** They are tested as counts (`spec_walkCostCounted`, `spec_walkCost`), not as times:

- Every walk is made before any is dropped, so `k` independent steps with `n` edges each are `n^k` walks.
- A plan (`planOf` in `Admit`) has at most as many batches as operations. Steps that follow each other's created edges in a row take one walk and three batches at every length tried (2 to 64).
- Each `use:` line costs one more walk, of a path in which every choice is written.

## 6. Testing

- **Oracle** (`spec_matchOracle`, `spec_compileOracle`). A brute-force
  matcher in the test suite enumerates every assignment of variables
  (and labels) over small graphs, for a corpus of surface queries
  (`Models.PathPattern.TestCorpus`). Targets, `selectedRoutes`,
  `routeLastEdges` and the set of witnesses are compared with it.
  `CompileSpec` also checks every corpus query on every corpus graph
  against a direct interpreter of the terms of the reference compiler
  (`referenceCompile`, §2), which shares no code with the compiler,
  gluing or matching. For a query with unions that is checked for each
  alternative that is a path without unions, through that path; an
  alternative that is none is not covered by it.
- **Laws of the compiler**: the table in §2.
- **Random paths.** The tests on random paths leave out those that are
  too large to compile in a test with `fewAlternatives` in
  `Models.PathPattern.TestCorpus`: a rough count read off the path,
  then a lazy count of the alternatives up to a bound. It reads no
  clock and is a filter for tests, not a bound on anything.
- **What `mk` creates** (`spec_residuationProperties`,
  `Models.PathPattern.WalkSpec`). For every possibility: creating it
  makes the path resolve, and `mk` again does nothing; `mk` does
  nothing iff the path already resolves; it asks iff at least two
  possibilities are left; neither the result nor whether the path is
  refused depends on the order of conjuncts or union sides;
  `MissingNodes` only for written nodes that do not exist; staging
  over its class, with its exception, which is pinned on the cases it
  was found on (`spec_walkStaging`); what walking
  takes, in counted walks and batches (`spec_walkCostCounted`); the
  examples of its rules (`spec_walkExamples`), and the designer's table of
  paths built and refused (`spec_designExamples`); that the steps are
  walked at the same pace. `select` is compared with `selectReference`
  (`spec_selectMatchesReference`), and every shown `use:` line creates
  exactly its possibility (`Models.PathPattern.SuggestSpec`). The
  messages of the refusals are a golden,
  `test/Graph/PathPattern/ExecutionSpec/refusal-messages`.
- **Goldens.** `test/golden/ge/path/` runs `ge` on small inline graphs
  ([Testing.md](Testing.md#cli-golden-tests) has the format):
  `chain-scoped-*.golden` for the product rule and joins,
  `copied-meeting-point.golden` and `join-does-nothing.golden` for the
  refusal and the warning, `union-*.golden` for unions, `spec-*.golden`
  for the command examples, `mk-*.golden` and `walk-*.golden` for
  `mk`; `test/golden/ge/no-match/` and
  `test/golden/ge/directives/` for those.
- Tests that guard against a search that does not end
  (`spec_compileContradictions` and others) have an allowance of a
  minute for work that takes a fraction of a second; the allowance
  measures nothing.
- Build and test: `stack test --fast` from `cli/`; [Testing.md](Testing.md#tasty)
  says how to give a `-p` pattern.

## 7. Deferred and out of scope

- **`%unanchored`.** What it would take: a `Var` root, root candidates
  from `nodeManifest` for the matcher, and for `mk` a first step that
  has no node to stand on until its root is chosen, and an isolated
  vertex binding to any node that passes its test. `%float` and
  `%unanchored` are not supported now.
- **Positive node predicates** (for example, "tagged `#foo`") on
  variables: `mk` would have to choose or create a node that passes
  them, which it never does now (a new node passes every test but that
  of being a given node).
- **Picking among the possibilities of an ambiguous `mk`** (`mk --choose N`).
- **Keeping independent choices of a walk apart**, as a product, instead
  of making `n^k` walks for them (§5, *Costs*). An idea that
  was neither built nor decided.
- **A label → edges index** for performance.
- **Warning about every `@` that does nothing**, and relaxing the
  refusals that go further than the rule needs
  ([path-language.md](path-language.md#5-known-rough-edges-and-what-may-change)).
