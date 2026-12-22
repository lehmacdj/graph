#!/usr/bin/env python3
"""Pairs of commands that rearrange facts, run on two devices at once.

Rules: storage-sync-next/commands-that-rearrange-facts.md and
merge-semantics.md. Every small graph is tried with every pair of commands.
Each device runs one command on the same state, and then both apply both.
Edges are add-wins and data is a multi-value register, as in Tags.lean.

Node 0 is the origin, M labels merged-into edges. Node tags, times, label
texts, twins and system nodes are left out. rn covers a new source as well
as a new label, so mv is rn that keeps the label.

EXPLICIT names the commands that add a destination edge even if it exists.
The others write it only if it is missing.
"""

import itertools
import random
import unittest

ORIGIN, M = 0, "M"


class State:
    def __init__(self, edges, data):
        self.edges = {("i", i): e for i, e in enumerate(edges)}
        self.data = {("i", "d", n): (n, h) for n, h in data.items()}
        self.dead = set()

    def then(self, *changes):
        s = State((), {})
        s.edges, s.data = dict(self.edges), dict(self.data)
        s.dead = set(self.dead)
        for device, (adds, sets, kills) in changes:
            s.edges.update({(device, i): e for i, e in enumerate(adds)})
            s.data.update({(device, "d", i): v for i, v in enumerate(sets)})
            s.dead |= kills
        s.edges = {t: e for t, e in s.edges.items() if t not in s.dead}
        s.data = {t: v for t, v in s.data.items() if t not in s.dead}
        return s

    def visible(self):
        return set(self.edges.values())

    def tags(self, *edges):
        return {t for t, e in self.edges.items() if e in edges}

    def versions(self, node):
        return {t: h for t, (n, h) in self.data.items() if n == node}

    def contents(self, node):
        return set(self.versions(node).values())

    def survivors(self, node):
        """The node and everything its merged-into edges lead to."""
        found, todo = set(), [node]
        while todo:
            n = todo.pop()
            if n not in found:
                found.add(n)
                todo += [t for s, l, t in self.visible()
                         if s == n and l == M]
        return found

    def reachable(self):
        found, todo = set(), [ORIGIN]
        while todo:
            n = todo.pop()
            if n not in found:
                found.add(n)
                todo += [t for s, l, t in self.visible()
                         if s == n and l != M]
        return found

    def kept(self, node):
        """A user can walk to the node, or to what it was merged into."""
        return bool(self.survivors(node) & self.reachable())


def move(s, old, new, explicit):
    """rn, mv: take old away and put new there."""
    if old == new:
        return None
    adds = [new] if explicit or new not in s.visible() else []
    return adds, [], s.tags(old)


def dedup(s, source, label, explicit):
    targets = sorted(t for a, l, t in s.visible()
                     if (a, l) == (source, label))
    if len(targets) < 2:
        return None
    adds = [(source, label + str(i + 1), t) for i, t in enumerate(targets)]
    kills = s.tags(*((source, label, t) for t in targets))
    return ([e for e in adds if explicit or e not in s.visible()], [], kills)


def merge(s, a, b, keep=None):
    """mg a b, with b surviving. The caller sees to it that b has the
    smaller id. keep: the node that --keep names, whose data b gets."""
    held = {n: s.contents(n) - {None} for n in (a, b)}
    if a == b or a == ORIGIN or any(len(s.contents(n)) > 1 for n in (a, b)):
        return None
    if keep is not None and not may_keep(s, keep, b) or \
            keep is None and held[a] and held[b]:
        return None
    adds, sets, kills = [], [], set()
    for e in sorted(s.visible(), key=str):
        if a in e and not (e[1] == M and (e[0] == a or e == (b, M, a))):
            adds.append(tuple(b if n == a else n for n in e))
        if (a in e or (e[0] == b and e[1] == M)) and e != (a, M, b):
            kills |= s.tags(e)
    if (a, M, b) not in s.visible():
        adds.append((a, M, b))
    source = a if keep is None else keep
    if held[source]:
        sets.append((b, *held[source]))
        kills |= set(s.versions(b))
    if held[a]:
        sets.append((a, None))
        kills |= set(s.versions(a))
    return adds, sets, kills


def may_keep(s, keep, survivor):
    """--keep needs a node with data, and a system node keeps its own."""
    return bool(s.contents(keep) - {None}) and (
        survivor != ORIGIN or keep == survivor)


def merge_all(s, named, whole, keep=None, fresh=True):
    """mg with any number of nodes. The smallest id survives, and the origin
    has it. keep: the node that --keep names. fresh: merged-into edges that
    exist already are added again. whole says what happens to the nodes that
    a named one was already merged into:
      False     nothing. The redirect is lost, as the text says
      True      they join, all of them
      "join"    they join, unless the named one leads to another named
                node, which is how a fork is settled. It refuses if there
                are several to choose from, or if --keep would discard
                the data of one that joins
      "refuse"  it refuses in all these cases, until one is named"""
    if whole is True:
        named = set().union(*(s.survivors(n) for n in named))
    elif whole:
        joining = set()
        for n in named:
            others = s.survivors(n) - {n}
            if others and not others & set(named):
                end = resolve(s, n)
                if whole == "refuse" or end is None or \
                        keep is not None and s.contents(end) - {None}:
                    return None
                joining.add(end)
        named = set(named) | joining
    b = min(named)
    gone = set(named) - {b}
    data = [n for n in named if s.contents(n) - {None}]
    if not gone or any(len(s.contents(n)) > 1 for n in named) or \
            (len(data) > 1 if keep is None else not may_keep(s, keep, b)):
        return None
    adds, sets, kills = [], [], set()
    for e in sorted(s.visible(), key=str):
        out = e[0] in named and e[1] == M
        if out and e[2] != b or gone & set(e) and not out:
            kills |= s.tags(e)
        if gone & set(e) and not out:
            adds.append(tuple(b if n in gone else n for n in e))
    adds += [(a, M, b) for a in sorted(gone)
             if fresh or (a, M, b) not in s.visible()]
    for n in data:
        if n == keep or keep is None and n != b:
            sets.append((b, *s.contents(n)))
            kills |= set(s.versions(b))
        if n != b:
            sets.append((n, None))
            kills |= set(s.versions(n))
    return adds, sets, kills


def together(s, nodes):
    """merged-into edges connect the nodes, whatever their direction."""
    found, todo = set(), [min(nodes)]
    while todo:
        n = todo.pop()
        if n not in found:
            found.add(n)
            todo += [x for a, l, b in s.visible() if l == M and n in (a, b)
                     for x in (a, b)]
    return set(nodes) <= found


def resolve(s, node):
    """What a typed id means, or None if a fork or cycle is in the way."""
    ends = {n for n in s.survivors(node)
            if not any(a == n and l == M for a, l, b in s.visible())}
    return ends.pop() if len(ends) == 1 else None


def cycles(s):
    """The nodes whose merged-into edges lead back to them."""
    return {a for a, l, b in s.visible() if l == M and a in s.survivors(b)}


def split(s, node, new):
    """On a node without a conflict: a second node with copies."""
    if len(s.contents(node)) > 1:
        return None
    adds = [tuple(new if n == node and i != 1 else n
                  for i, n in enumerate(e))
            for e in sorted(s.visible(), key=str)
            if node in (e[0], e[2])]
    return adds, [(new, h) for h in s.contents(node) if h], set()


def remove(s, edge):
    return [], [], s.tags(edge)


def delete(s, node, mark=True):
    """rmnf. mark: write a deletion even if there is no data."""
    kills = {t for t, e in s.edges.items() if node in e}
    sets = [(node, None)] if mark or s.contents(node) - {None} else []
    return [], sets, kills | set(s.versions(node))


def write(s, node, value):
    return [], [(node, value)], set(s.versions(node))


def commands(s, nodes, labels, explicit, keep=False):
    """Every command here only rearranges. Nothing is meant to go away."""
    for old in sorted(s.visible()):
        for source, label in itertools.product(nodes, labels):
            kind = ("rn" if source == old[0] else
                    "mv" if label == old[1] else "rn+mv")
            yield (kind, old, (source, label, old[2])), move(
                s, old, (source, label, old[2]), "rn" in explicit)
    for source, label in itertools.product(nodes, labels):
        yield ("dd", source, label), dedup(s, source, label,
                                           "dd" in explicit)
    for b, a in itertools.combinations(nodes, 2):
        for kept in (None, a, b) if keep else (None,):
            yield ("mg", a, b, kept), merge(s, a, b, kept)
    for n in nodes[1:]:
        yield ("split", n), split(s, n, "new")


def graphs(nodes, labels, most):
    every = list(itertools.product(nodes, labels, nodes[1:]))
    for k in range(1, most + 1):
        for edges in itertools.combinations(every, k):
            yield edges


def losses(nodes, labels, most, explicit, data=None, keep=False):
    """{(command, command): the smallest state in which something that
    neither command loses alone is lost by both together}"""
    found = {}
    for edges in graphs(nodes, labels, most):
        s = State(edges, data or {})
        if s.reachable() != set(nodes):
            continue
        fine = []
        for name, change in commands(s, nodes, labels, explicit, keep):
            if change and whole(s, s.then(("a", change)), nodes, keep):
                fine.append((name, change))
        for (x, p), (y, q) in itertools.combinations_with_replacement(
                fine, 2):
            pair = tuple(sorted((x[0], y[0])))
            if pair in found:
                continue
            if not whole(s, s.then(("a", p), ("b", q)), nodes, keep):
                found[pair] = (edges, x, y)
    return found


def whole(before, after, nodes, keep):
    """Every node and content can still be walked to."""
    if not all(after.kept(n) for n in nodes):
        return False
    held = {h for n in after.reachable() for h in after.contents(n)}
    wanted = {h for n in nodes for h in before.contents(n)}
    return keep and bool(held - {None}) or wanted <= held


class Commands(unittest.TestCase):
    NODES, LABELS = (0, 1, 2), ("a", "b", "a1")

    def both(self, edges, p, q, data=None):
        """The state after two changes made at once. p and q read it."""
        s = State(edges, data or {})
        return s.then(("a", p(s)), ("b", q(s)))

    def pairs(self, explicit):
        return set(losses(self.NODES, self.LABELS, 3, explicit))

    def test_destination_edges(self):
        moves = {("mv", "mv"), ("mv", "rn+mv"), ("rn+mv", "rn+mv"),
                 ("mg", "mv"), ("mg", "rn+mv")}
        # Two renames alone lose a node unless both add their edge.
        self.assertLess({("rn", "rn"), ("dd", "rn")}, self.pairs(()))
        # With explicit adds, only moves under each other are left, and
        # moves under a node that is merged away.
        self.assertEqual(self.pairs(("rn", "dd")), moves)

    def test_opposite_renames(self):
        edges = (0, "a", 1), (0, "b", 1)
        for explicit in (False, True):
            s = self.both(edges, lambda s: move(s, *edges, explicit),
                          lambda s: move(s, *edges[::-1], explicit))
            self.assertEqual(s.visible(), set(edges) if explicit else set())

    def test_dedup_and_removal(self):
        edges = (0, "a", 1), (0, "a", 2), (0, "a1", 1)
        for explicit in (False, True):
            s = self.both(edges, lambda s: dedup(s, 0, "a", explicit),
                          lambda s: remove(s, edges[2]))
            self.assertEqual(s.kept(1), explicit)

    def test_moves_under_each_other(self):
        edges = (0, "a", 1), (0, "b", 2)
        s = self.both(edges,
                      lambda s: move(s, edges[0], (2, "a", 1), True),
                      lambda s: move(s, edges[1], (1, "b", 2), True))
        self.assertEqual(s.visible(), {(2, "a", 1), (1, "b", 2)})
        self.assertEqual(s.reachable(), {0})

    def test_rename_table(self):
        old, new, other = (0, "a", 1), (0, "b", 1), (0, "c", 1)
        rename = lambda s: move(s, old, new, True)
        for edges, change, result in (
                ((old,), lambda s: move(s, old, other, True), {new, other}),
                ((old,), lambda s: move(s, old, (2, "a", 1), True),
                 {new, (2, "a", 1)}),
                ((old,), lambda s: remove(s, old), {new}),
                ((old, new), lambda s: remove(s, new), {new}),
                ((old,), lambda s: ([old], [], set()), {old, new}),
                ((old,), lambda s: delete(s, 1), {new}),
                ((old,), lambda s: merge(s, 1, 2), {new, (0, "a", 2),
                                                    (1, M, 2)}),
                ((old,), rename, {new})):
            s = self.both(edges, rename, change)
            self.assertEqual(s.visible(), result)

    def test_merge_table(self):
        # 1 is merged into 2. Node 3 is another node.
        old, own, stub = (0, "a", 1), (0, "b", 2), (1, M, 2)
        copy = (0, "a", 2)
        for edges, change, result in (
                ((old, own), lambda s: remove(s, old), {copy, own, stub}),
                ((old, own), lambda s: delete(s, 1), {copy, own, stub}),
                ((old, copy), lambda s: remove(s, copy), {copy, stub}),
                ((old, own), lambda s: delete(s, 2), {copy, stub}),
                ((old, own), lambda s: ([(1, "c", 3)], [], set()),
                 {copy, own, stub, (1, "c", 3)}),
                ((old, own), lambda s: move(s, old, (0, "c", 1), True),
                 {copy, own, stub, (0, "c", 1)}),
                ((old, own), lambda s: merge(s, 1, 2), {copy, own, stub}),
                ((old, own), lambda s: merge(s, 2, 3),
                 {copy, (0, "b", 3), stub, (2, M, 3)}),
                ((old, own), lambda s: merge(s, 1, 3),
                 {copy, own, (0, "a", 3), stub, (1, M, 3)}),
                ((old, own, (0, "c", 3)), lambda s: merge(s, 3, 1),
                 {copy, own, stub, (0, "c", 1), (3, M, 1)})):
            s = self.both(edges, lambda s: merge(s, 1, 2), change)
            self.assertEqual(s.visible(), result)
            self.assertTrue(s.kept(1) and s.kept(2))

    def merges(self, seed, keep):
        """Three devices merge and sync at random."""
        rng = random.Random(seed)
        nodes = 1, 2, 3, 4
        start = State([(ORIGIN, "a", n) for n in nodes],
                      {1: "x", 2: "y", 3: "z"} if keep else {1: "x"})
        changes, known = [], [set(), set(), set()]
        for _ in range(12):
            mine = rng.choice(known)
            if rng.random() < 0.4:
                mine |= rng.choice(known)
                continue
            s = start.then(*(changes[i] for i in sorted(mine)))
            pair = [resolve(s, n) for n in rng.sample(nodes, 2)]
            if None in pair or pair[0] == pair[1]:
                continue
            change = merge(s, max(pair), min(pair),
                           rng.choice(pair) if keep else None)
            if change:
                mine.add(len(changes))
                changes.append((len(changes), change))
        return start.then(*changes)

    def test_merges_form_no_cycle(self):
        for seed in range(3000):
            for keep in (False, True):
                s = self.merges(seed, keep)
                self.assertEqual(cycles(s), set())
                self.assertTrue(all(s.kept(n) for n in (1, 2, 3, 4)))
                if not keep:
                    self.assertIn("x", {h for n in s.reachable()
                                        for h in s.contents(n)})

    def paths(self, seed, whole, keep=False, fresh=True):
        """Like merges, but any node can be named, stubs included, and
        devices add edges. Returns the end, and every merged group."""
        rng = random.Random(seed)
        nodes = 1, 2, 3, 4, 5
        start = State([(ORIGIN, "a", n) for n in nodes],
                      {1: "x", 2: "y", 4: "z"} if keep else {1: "x"})
        changes, known, groups = [], [set(), set(), set()], []
        self.counts = {"merges": 0, "refused": 0, "settled": 0, "unsaid": 0}
        for _ in range(14):
            mine, r = rng.choice(known), rng.random()
            if r < 0.4:
                mine |= rng.choice(known)
                continue
            s = start.then(*(changes[i] for i in sorted(mine)))
            named = rng.sample(nodes, rng.choice((2, 2, 3)))
            if r < 0.55:
                change = [(ORIGIN, "b", named[0])], [], set()
            elif keep and r < 0.7:
                kept = [n for n in named if may_keep(s, n, min(named))]
                change = kept and merge_all(s, named, whole, kept[0], fresh)
            else:
                change = merge_all(s, named, whole, None, fresh)
            if r >= 0.55:
                self.counts["merges" if change else "refused"] += 1
            if change:
                mine.add(len(changes))
                changes.append((len(changes), change))
                if r >= 0.55:
                    # Naming one of a fork's nodes gives up the others.
                    after = s.then(changes[-1])
                    lost = [g for g in groups if together(s, g) and
                            not together(after, g)]
                    settles = any(
                        (s.survivors(n) - {n}) & set(named) and
                        s.survivors(n) - after.survivors(n) - {n}
                        for n in named)
                    self.counts["settled" if settles else "unsaid"] += \
                        bool(lost)
                    if settles:
                        groups = [g for g in groups if g not in lost]
                    groups.append(named)
        return start.then(*changes), groups

    def test_stubs_bring_their_survivor(self):
        for keep in False, True:
            for seed in range(3000):
                s, groups = self.paths(seed, True, keep)
                self.assertEqual(cycles(s), set())
                self.assertTrue(all(s.kept(n) for n in (1, 2, 3, 4, 5)))
                self.assertTrue(all(together(s, g) for g in groups))
        split = [seed for seed in range(300)
                 for s, groups in [self.paths(seed, False)]
                 if not all(together(s, g) for g in groups)]
        self.assertTrue(split)

    def test_opposite_settlements(self):
        """Two devices settle a fork in opposite directions. Each removes
        the edge that the other one only leaves alone."""
        fork = State(((5, M, 1), (5, M, 4), (0, "a", 5)), {})
        for fresh in False, True:
            s = fork.then(*((n, merge_all(fork, [5, n], "refuse", None,
                                          fresh)) for n in (1, 4)))
            self.assertEqual(s.survivors(5), {5, 1, 4} if fresh else {5})

    def test_stubs_refuse(self):
        """mg refuses until a node that the stub leads to is named."""
        fork = State(((2, M, 1), (2, M, 4), (0, "a", 2)), {})
        for rule in "join", "refuse":
            self.assertIsNone(merge_all(fork, [2, 3], rule))
            # Naming 1 settles the fork, and 4 stays a node of its own.
            s = fork.then(("a", merge_all(fork, [2, 1], rule)))
            self.assertEqual(s.survivors(2), {2, 1})
        s = fork.then(("a", merge_all(fork, [2, 1], True)))
        self.assertEqual(s.survivors(4), {4, 1})
        for keep in False, True:
            for seed in range(3000):
                s, groups = self.paths(seed, "refuse", keep)
                self.assertEqual(self.counts["unsaid"], 0)
                self.assertTrue(all(s.kept(n) for n in (1, 2, 3, 4, 5)))
                self.assertTrue(all(together(s, g) for g in groups))

    def test_merging_a_stub(self):
        """5 was merged into 1. A path, unlike an id, still reaches 5."""
        edges = (0, "a", 1), (5, M, 1), (0, "b", 3)
        for extra in ((), ((0, "c", 5),)):
            s = State(edges + extra, {1: "x"})
            after = s.then(("a", merge(s, 5, 3)))
            # 5 no longer leads to 1, where its data went.
            self.assertEqual(after.survivors(5), {3, 5})
        s = State(((0, "a", 1), (2, M, 1), (3, M, 1)), {})
        after = s.then(("a", merge(s, 3, 2)))
        self.assertFalse(after.kept(2) or after.kept(3))

    def test_merge_and_edit(self):
        s = self.both(((0, "a", 1), (0, "b", 2)), lambda s: merge(s, 1, 2),
                      lambda s: write(s, 1, "new"), {1: "old"})
        self.assertEqual(s.contents(1), {None, "new"})
        self.assertEqual(s.contents(2), {"old"})

    def test_keeping_different_data(self):
        edges, data = ((0, "a", 1), (0, "b", 2)), {1: "x", 2: "y"}
        s = self.both(edges, lambda s: merge(s, 2, 1, 2),
                      lambda s: merge(s, 2, 1, 1), data)
        self.assertEqual(s.survivors(2), {1, 2})
        self.assertEqual((s.contents(1), s.contents(2)),
                         ({"x", "y"}, {None}))
        # What it costs: an edit of the survivor conflicts with the value
        # that the merge only kept.
        s = self.both(edges, lambda s: merge(s, 2, 1, 1),
                      lambda s: write(s, 1, "new"), data)
        self.assertEqual(s.contents(1), {"x", "new"})

    def test_data_that_a_merge_keeps(self):
        """Every pair of merges with --keep, on graphs with one content
        per node. The content that each kept still shows."""
        nodes = 0, 1, 2, 3
        s = State([(0, "a", n) for n in nodes[1:]], {1: "x", 2: "y", 3: "z"})
        every = [(named, keep, merge_all(s, named, False, keep))
                 for size in (2, 3)
                 for named in itertools.combinations(nodes, size)
                 for keep in named]
        every = [m for m in every if m[2]]
        for (n, k, p), (m, l, q) in itertools.product(every, every):
            after = s.then(("a", p), ("b", q))
            self.assertEqual(cycles(after), set())
            for named, keep in (n, k), (m, l):
                self.assertTrue(any(
                    s.contents(keep) <= after.contents(x)
                    for x in after.survivors(min(named))))

    def test_deletion_mark(self):
        # The second case has data that was deleted before.
        for data in ({}, {1: None}):
            for mark in (False, True):
                s = self.both(((0, "a", 1),), lambda s: delete(s, 1, mark),
                              lambda s: write(s, 1, "new"), data)
                self.assertFalse(s.kept(1))
                self.assertEqual(s.contents(1),
                                 {None, "new"} if mark else {"new"})


if __name__ == "__main__":
    unittest.main()
