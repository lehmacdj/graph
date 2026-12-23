# Decisions on the path language

Why the path language, `mk` and the commands around them are as they are: what was decided between 2026-10-06 and 2026-10-16, for what reason, and what was rejected. What the language and the commands do now is in [path-language.md](../path-language.md), [commands.md](../commands.md) and [path-route-ir.md](../path-route-ir.md); where this record and those differ, they are right. Why queries have no limit on what they compile to is in [path-cost-limits.md](../path-cost-limits.md).

Each decision says who made it: **owner** for a ruling of the project's owner (the "designer" of the other documents), **agent** for a choice made during the implementation that the owner did not rule on. The measurements were made with scratch tools that were not kept, on the builds of those days.

## Joins and the product rule

**A join governs the chain it is written in** (owner, 2026-10-06; kept after two reviews, one of which asked for a rejection and one for a second look). The reason is the literal product identity: `(a & b)/(c & d)` is its four terms, each conjunct copied whole with the joins in it. Given up for it, knowingly: `(A & B)/C = A/C & B/C` where `A` has a join and `C` forks ([4.7](../path-language.md#47-left-distribution-holds-without-joins-and-)). The two laws can't both hold.

**`@N` after a copied `@` is a test** (owner, 2026-10-06). In `(a & @)/(@N & d)` the term `@/@N` tests the current node. An earlier build jumped to `N` there, which was a bug.

**A leading `@` is never dropped** (owner, 2026-10-07). Leaving it out looks harmless and breaks reversal: on `0 -a-> 1, 0 -b-> 3, 1 -q-> 9, 3 -q-> 9, 0 -c-> 2, 2 -q-> 9`, `((a & b)/@ & c)/q` finds nothing, and its reverse from 9, `~q/(@/(~a & ~b) & ~c)`, would find 0 if its `@` were dropped. A conjunct that is only `@` is a join like any other for the same reason. A conjunct that forks without a join is flattened into its group.

## Refusing a copied meeting point

**A path in which the product would copy a meeting point is refused** (owner, 2026-10-07). The question was which copy of the `@` a walk through the side `z` belongs to in `((a & b) | z)/((c & y)/@/e & d)`. The build gave one answer for this shape and another for its mirror image. The candidates:

- *A copy of its own.* Then writing a conjunct twice loosens the path (`((a & a) | z)` finds more than `(a | z)`), and adding a conjunct can find more.
- *Every copy.* Both reviewers recommended it. It joins walks that nothing in the path joins.
- *One walk for each copy.* Not well defined.
- *One join for all copies.* Contradicts reading a side in the union's place.

The owner's reason: such a path has no clear intuitive meaning, so it should be an error that says what to write, and a meaning can still be given later. Leaving out only the unclear alternatives was rejected because the query would silently find less.

How much to refuse was measured on the paths of the tests and on random ones. Refusing only copied meeting points hit 2.7% of the test paths and 4.6 to 6.4% of random paths with unions; also refusing a join at the edge of a copied plain walk, 9.4%; allowing no join in a copied conjunct at all, 11.3%; allowing a conjunct with a join only when its group stands alone, 16.7% of the test paths and about half of the random ones. The narrowest was taken. The rule is stated on the written-out product, not as a list of shapes (owner, 2026-10-08). Accepted with it: adding a side to a union can make a path refused, and a `%targets(…)` can make the refusal depend on the graph.

**`+` does not fall back to `++`** where `|` is refused (owner). The fallback would lose results silently and make the meaning of `+` depend on the shape of the path. The note about `+` in the error gives advice only where the advice is known to work (owner, 2026-10-15), which leaves it out in 47 of 76 measured cases where it would have worked.

**A join that does nothing is warned about only where that is certain** (owner, 2026-10-08). Warning about everything in a path that has no effect is separate, later work.

## Unions

**Three operators, and `+` read by context** (owner). `|` chooses for each copy, `++` once for all copies, and `+` is `|` in a query and `++` in `mk`. Mixing them without parentheses is a parse error.

**Every written side is a side of its own, so `p | p` is not `p`** (owner, 2026-10-08, reversing 2026-10-07). The day before, two sides were one when they compiled to the same thing. That comparison had to be bounded, and results changed with the order and grouping of sides and with sides added elsewhere. Written sides also say something useful: `(a/@ | a/@)` allows two nodes at the join. Also rejected: comparing a syntactic normal form, repairing the compiled comparison, and merging only sides that are written the same.

**A conjunct written twice is a law only in the sealed form** (owner; [4.10](../path-language.md#410-a-conjunct-written-twice)). As written, 124 of 7,103 pairs differed; sealed, none. The law keeps the word "relative" (owner, 2026-10-16), though no pair was found that needs it.

## What `mk` builds

**`mk` walks from the left and follows what is there** (owner, 2026-10-08 and 2026-10-09). Before, it collected evidence from both ends of the path and guessed which new nodes might be existing ones, so `mk a/~a` was ambiguous on an empty graph and decided once the edge existed. Now the same step from the same node leads to the same node, an edge that the command creates is followed like one that was there, several edges are listed without a preference, and nothing is inferred from the right end. An exception for existing nodes at the right end was dropped for a simpler program. On 75,341 cases a prototype did the same as before in 64,203; 4,197 that had been ambiguous were decided, and 67 the other way round.

**A step follows a created edge only at the same pace** (owner, 2026-10-11): one created by a step no further from the start of its walk. Following a created edge whenever it appears needs waiting, replays and circles (294 walks for one result, in one case); building in rounds contradicted what the owner expected of an example. The cost, accepted: `mk a & b/~b/a/@2` also creates an `a` edge to a new node.

**No node is created with a written id** (owner, 2026-10-11). All new nodes have random ids, so that the guarantees of syncing hold. `--allow-orphans` went with it, since nothing can be left unattached any more.

**Some shapes are refused so that one walk is enough** (owner, 2026-10-11 and 2026-10-12; [4.8](../commands.md#48-paths-that-mk-refuses-for-their-shape)). The owner asked for bans that cost little expressiveness and keep the algorithm simple and fast. Of 20,000 random cases the bans let through 13,063, and the walk differed from the build of the time in none of the 13,062 that could be compared. They refused 39 of the 475 paths in the documents and tests. Rejected: literal labels only (89 refused), each label once in an alternative (242 refused, `a/a` among them), requiring intermediate nodes to be written, weaker bans with building in rounds (which created an edge that was not needed), and no bans.

- A refused path is refused whatever the graph holds (agent; the owner saw it and did not object).
- The bound of 256 route steps applies to an estimate from the written path (owner, 2026-10-13 and 2026-10-14; an agent had recommended otherwise). The estimate counts high: 184 of 206 paths it refused compile to 256 or fewer. The message says "estimated" instead of the estimate being refined.
- The refusal of circular paths stays as wide as it is built (owner, 2026-10-14, against an agent's advice to narrow it), and a refused side of a union refuses the whole path (owner, 2026-10-14).
- The checks stay checks, and were not turned into types that only an accepted path has (owner, 2026-10-14): too much work for what it gives.

**`--max-repairs` is an option of the command, not a setting of `%override`** (owner, 2026-10-14). An `%override` must mean something local wherever it is written, and this limit counts the walks of the whole path. Rejected: carrying settings beside the path, allowing the setting only around the whole path, and inventing a local meaning.

**A `use:` line is shown only if it is right** (owner, 2026-10-07 and 2026-10-08): no line is better than a wrong one. So lines are constructed and then checked, written in full, and not shortened by a search. Multiplying out forks to reach more possibilities was put off; it is the preferred way if more lines are wanted. The refusal of circular paths does not suggest a `!{@N}` (owner, 2026-10-14): finding one took up to 58 seconds, named nodes that the user had not written, and could lead to the same refusal again.

**`mk p` and then `mk p/q` has a documented exception** (owner, 2026-10-15; [4.7](../commands.md#47-one-command-after-another)). Narrowing the law did not work: leaving out unions is not enough, and leaving out labels that the product copies drops about half of the cases. Changing `mk` would have changed which possibilities are listed or how a join chooses, both documented rules.

## Interrupts

**No polling** (owner). An interrupt that arrived during a garbage collection was handled only at the next line. Waking up every 50 ms would have hidden that; the owner asked for the cause to be fixed by bracketing and masking. The cause was that the runtime blocks the signals it has handlers for while it collects, and `installHandlerUnheld` takes them out of that set. Starting `ge` with the runtime's own handlers off (`--install-signal-handlers=no`) was rejected (agent): `ge` did not start that way.

**What may be lost** (owner). An interrupt that can't be placed with certainty may be dropped, but it must never cancel something that the user did not mean. A missed SIGTERM or SIGHUP that a second one makes up for is acceptable. Beyond what haskeline does, signal handling is kept to a minimum, and nothing is done about a terminal stopped with Ctrl-S. The note after an interrupt goes by what was written, not by a list of commands that only read.

## Damaged graphs

**Edits next to damage are refused, and reads warn** (owner, 2026-10-08 and 2026-10-09). Rejected: treating an edge as there if either file records it and repairing it on the way, refusing only edits of the damaged edge itself, and running `fix` first. All but the second change a graph in ways that nobody asked for.

**`fix` adds the missing record of a one-sided edge** (owner). The files can't show whether an insertion or a deletion was cut short; adding loses nothing. Changes are not made more atomic, since the storage and sync redesign replaces the node files.

**`rmnf` does not look for one-sided edges to the node it deletes** (owner). Finding them takes reading every node file, about 2 ms each, and the graph is damaged already.

## Other rulings of the owner

- `at` runs its command as a change of its own at each target. Making a line or an `at` one change is later work.
- In a regex, `$` matches only at the very end of the label, which keeps `a | b` the same as `regex:"^(a|b)$"` where nothing copies the union.

## Known costs that were left

Both concern graphs of node files only, and the owner closed them because SQLite graphs are to replace those. Both are still in the code (2026-12-23).

- `createSystemNodes` reads the system nodes one by one at every start. Reading them in one coordinated batch took 3.1 ms instead of 7.3 ms, and 51 ms instead of 113 to 296 ms while the system's file coordination was busy.
- The check for damage compares the files that are new to a transaction with all that were read before, so `at p mk …` over the many children of one node costs the square of their number: with 3,000 children, 27.6 GB of allocation instead of 19.4 GB.
