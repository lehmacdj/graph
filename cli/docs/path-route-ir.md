# Route patterns: how a path is compiled and run

A path compiles to **route patterns**, the one representation that resolution, construction (`mk`, `tag`) and edge selection (`rn`, `mv`, `cp`, `cl`, `preview`, tags) work on. This document is for people who change the compiler or the engine. It has what the code doesn't say: reasons, choices that no rule asks for, what is not known, and what the tests of the laws leave out. How each part works is in the comments of its module.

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

**Laws.** [path-language.md](path-language.md#4-laws) states them (section 4, and 2.9 and 2.10). The tests are about what `compilePath` makes, also of paths that no command runs: where a path in a law is refused, the law says what its product written out means. `Models.PathPattern.LawsSpec` has a test for each law with a condition, under its number, and runs it once without each clause of the condition, which has to fail. Two are tested without that: 4.10 for two of its clauses (`q` is relative, commands run both paths), since no pair is known that needs them, and 4.2 for a copied union, in `CompileSpec`. The laws of 4.1, 4.4 and 4.12 and the check of 3.1 and 3.2 are in `CompileSpec`, those of `mk` (4.11) in `WalkSpec` and `ResiduateSpec`.

Less is tested than stated:

- 4.1 is not tried inside a larger path, and 4.2 for a copied union only inside small ones.
- 4.10: that `ls P/(q & q)` finds what `ls P/q` finds is tried only on graphs with two nodes and two labels, and, where `q` has a join, only for a `P` without `&`.
- 4.11: that a query then finds a node is tried only by `test/fuzz/fuzz.py`, for paths without `&`.
- 3.1: the refusal is compared both ways with the rule worked by hand. Against the compiled routes, that nothing is refused but what copies a meeting point is tested only for paths in which no node tests contradict each other. For others only the reverse is.
- 3.2: that a warned `@` can be left out is tested. Not every `@` that does nothing is warned about.
- The interpreter that patterns are compared with (`spec_compileOracle`) reads paths without unions. An alternative that is no such path is compared with a result worked out by hand in one example.

**How many alternatives.** Alternatives multiply: a `k`-way `|` copied into `n` conjuncts gives `k^n` of them, and so do unions in one chain, `|` or `++`. `resolve p` in `ge` prints how many `p` has. Ways to choose that contradict each other are dropped as they are made, and nothing else keeps some paths from taking as long as their choices are many (`spec_compileContradictions`). One kind of dead end is known that this doesn't see: two routes that must choose two unions alike by one of them and differently by the other (section 6 has a path). Nothing limits what a query compiles to (section 6).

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

## 6. Limits on what a path costs

A query compiles its path and matches it however long that takes, and some paths that are short to write never finish: `(x | y)/(a & b & c)/…` with seven groups has `2^2187` ways to choose. Ctrl-C stops it ([commands.md](commands.md#51-what-a-path-compiles-to), 5.1). The language's designer decided this, until slow commands turn out to be a problem in practice.

**Why there is no limit.** One on the number of alternatives was tried, and failed for two reasons:

- *That number does not predict time.* Seven groups `(a & b & c)` in a row are one alternative and took two minutes, while the 2,187 alternatives of `(a | b | c)/(d & … & j)` took a second. What was slow were two mistakes in the matcher, which the limit had hidden.
- *Counting is compiling.* The check needed a budget for its own work: a model of the compiler's cost, kept by hand next to the compiler. Each of its repairs refused other cheap paths or passed other dear ones.

**What no number read off the path shows.** The steps of a path predict its time only without unions and `*`. Otherwise three costs don't show:

- The search among the choices of unions (`resolveStretch`), in the dead end of section 2. This path took 17 s to compile to nothing, with twenty sides `s0` to `s19` and eleven unions `(a0 | b0)` to `(a10 | b10)`: `z & (s0 | … | s19)/(!{@2, @4} | !{@1, @3})/(!{@2, @3} | !{@1, @4})/@/((@1 | @2) & (a0 | b0) & … & (a10 | b10) & (@3 | @4))`.
- Steps that match several edges. The matcher lists every way to walk route 0: twelve steps `a` in a row need more than 3 GB where every node has four `a` edges.
- The walks of `mk`, which multiply in the same way (section 5).

**If a limit is wanted again,** the best design known has two parts. It was tried for `ls` and `mk`:

1. *Size, before anything is compiled.* Read the routes and steps off the path, with the smaller side of each union, so that no alternative has fewer. Too many are refused at once.
2. *Work, while the command runs.* Do all that only reads (compiling, loading, matching, the planning of `mk`) once, within a budget of allocated bytes that the runtime counts (`enableAllocationLimit`). So no model is kept by hand, and allocation followed time within a factor of about four. The error can try the path with `++` for a `|`, and name it only if it finished.

Its weak points: some work allocates little, so a few refusals took over five seconds. The verdict depends on the build (optimized, a path costs half) and on the graph. A budget that keeps commands around a second also stops paths that one wants to run, such as `((x | y)/@ & z)/(c1 & … & c10)`. Work that is left lazy escapes it. The prototype hung once when its output went to `head`, which nobody looked into. No default was chosen.

Rejected: a fourth repair of the budget kept by hand; an exact count without a budget, which takes as long to refuse a path as to run it; a limit on size alone, which sees none of the three costs above and refuses large paths that a contradiction makes cheap; and a limit on time, whose verdict depends on the load of the machine (it could be a backstop to the budget).

**What is bounded.**

- `mk` and `tag` refuse a path whose size, estimated as it is written, is over `expansionLimit` (`Models.PathPattern.Admit`). The estimate is high on purpose.
- They stop after `defaultMaxRepairs` walks, or as many as `--max-repairs` says. This bounds a count and not time. The designer thought it probably a good idea to keep.
- TAB completion gives up after half a second (`completingWithin`), since it is only advice.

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
