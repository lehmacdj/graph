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


def merge(s, a, b, keep=False, rewrite=False):
    """mg a b, with b surviving. rewrite: --keep writes b's value again."""
    held = {n: s.contents(n) - {None} for n in (a, b)}
    if a == b or a == ORIGIN or any(len(s.contents(n)) > 1 for n in (a, b)):
        return None
    if held[a] and held[b] and not keep:
        return None
    adds, sets, kills = [], [], set()
    for e in sorted(s.visible(), key=str):
        if a in e and not (e[1] == M and (e[0] == a or e == (b, M, a))):
            adds.append(tuple(b if n == a else n for n in e))
        if (a in e or (e[0] == b and e[1] == M)) and e != (a, M, b):
            kills |= s.tags(e)
    if (a, M, b) not in s.visible():
        adds.append((a, M, b))
    if held[a]:
        if not keep:
            sets.append((b, *held[a]))
            kills |= set(s.versions(b))
        sets.append((a, None))
        kills |= set(s.versions(a))
    if keep and rewrite and held[b]:
        sets.append((b, *held[b]))
        kills |= set(s.versions(b))
    return adds, sets, kills


def survivor(s, *nodes):
    """Without --keep: the origin, or else the smallest id. A node that was
    already merged into another of the nodes is passed over."""
    if ORIGIN in nodes:
        return ORIGIN
    left = [n for n in nodes
            if not (s.survivors(n) - {n}) & set(nodes)]
    return min(left) if left else None


def merge_all(s, named, whole, keep=None, fresh=True):
    """mg with any number of nodes, and the one that --keep names. whole: a
    node that a named one was already merged into joins the merge. fresh:
    merged-into edges that exist already are added again."""
    if whole:
        named = set().union(*(s.survivors(n) for n in named))
    b = keep or survivor(s, *named)
    gone = set(named) - {b}
    data = [n for n in named if s.contents(n) - {None}]
    if b is None or not gone or len(data) > 1 and not keep or \
            any(len(s.contents(n)) > 1 for n in named):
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
        sets += [(n, None)] if n != b else []
        if n == b if keep else n != b:
            sets.append((b, *s.contents(n)))
            kills |= set(s.versions(b))
        if n != b:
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


def commands(s, nodes, labels, explicit, keep=False, rewrite=False):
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
    for a, b in itertools.permutations(nodes, 2):
        # --keep can name either node.
        if keep or b == survivor(s, a, b):
            yield ("mg", a, b), merge(s, a, b, keep, rewrite)
    for n in nodes[1:]:
        yield ("split", n), split(s, n, "new")


def graphs(nodes, labels, most):
    every = list(itertools.product(nodes, labels, nodes[1:]))
    for k in range(1, most + 1):
        for edges in itertools.combinations(every, k):
            yield edges


def losses(nodes, labels, most, explicit, data=None, keep=False,
           rewrite=False):
    """{(command, command): the smallest state in which something that
    neither command loses alone is lost by both together}"""
    found = {}
    for edges in graphs(nodes, labels, most):
        s = State(edges, data or {})
        if s.reachable() != set(nodes):
            continue
        fine = []
        for name, change in commands(s, nodes, labels, explicit, keep,
                                     rewrite):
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
                ((old, own), lambda s: merge(s, 2, 1),
                 {copy, (0, "b", 1), stub, (2, M, 1)}),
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
        """Three devices merge and sync at random. Do cycles appear?"""
        rng = random.Random(seed)
        nodes = 1, 2, 3, 4
        start = State([(ORIGIN, "a", n) for n in nodes], {1: "x"})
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
            a, b = pair
            if not (keep and rng.random() < 0.3):
                b = survivor(s, *pair)
                a = sum(pair) - b if b else b
            change = b and merge(s, a, b, keep)
            if change:
                mine.add(len(changes))
                changes.append((len(changes), change))
        s = start.then(*changes)
        return s, cycles(s)

    def test_default_survivor(self):
        for seed in range(3000):
            s, found = self.merges(seed, False)
            self.assertEqual(found, set())
            self.assertTrue(all(s.kept(n) for n in (1, 2, 3, 4)))
            self.assertIn("x", {h for n in s.reachable()
                                for h in s.contents(n)})
        self.assertTrue(any(self.merges(seed, True)[1]
                            for seed in range(300)))

    def paths(self, seed, whole, keep=False, fresh=True):
        """Like merges, but any node can be named, stubs included, and
        devices add edges. Returns the end, and every merged group."""
        rng = random.Random(seed)
        nodes = 1, 2, 3, 4, 5
        start = State([(ORIGIN, "a", n) for n in nodes], {1: "x"})
        changes, known, groups = [], [set(), set(), set()], []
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
                change = merge_all(s, named, whole, named[0], fresh)
            else:
                change = merge_all(s, named, whole, None, fresh)
            if change:
                mine.add(len(changes))
                changes.append((len(changes), change))
                if r >= 0.55:
                    groups.append(named)
        return start.then(*changes), groups

    def test_stubs_bring_their_survivor(self):
        for seed in range(3000):
            s, groups = self.paths(seed, True)
            self.assertEqual(cycles(s), set())
            self.assertTrue(all(s.kept(n) for n in (1, 2, 3, 4, 5)))
            self.assertTrue(all(together(s, g) for g in groups))
            s, groups = self.paths(seed, True, True)
            self.assertTrue(all(together(s, g) for g in groups))
        # Two devices settle a fork in opposite directions. Each removes
        # the edge that the other one only leaves alone.
        s, groups = self.paths(3821, True, True, False)
        self.assertFalse(all(together(s, g) for g in groups))
        split = [seed for seed in range(300)
                 for s, groups in [self.paths(seed, False)]
                 if not all(together(s, g) for g in groups)]
        self.assertTrue(split)

    def test_merging_a_stub(self):
        """2 was merged into 1. A path, unlike an id, still reaches 2."""
        edges = (0, "a", 1), (2, M, 1), (0, "b", 3)
        for extra in ((), ((0, "c", 2),)):
            s = State(edges + extra, {1: "x"})
            self.assertEqual(survivor(s, 2, 3), 2)
            after = s.then(("a", merge(s, 3, 2)))
            # 2 no longer leads to 1, where its data went.
            self.assertEqual(after.survivors(2), {2})
            self.assertEqual(after.survivors(3), {2, 3})
        s = State(((0, "a", 1), (2, M, 1), (3, M, 1)), {})
        after = s.then(("a", merge(s, 3, 2)))
        self.assertFalse(after.kept(2) or after.kept(3))

    def test_merge_and_edit(self):
        s = self.both(((0, "a", 1), (0, "b", 2)), lambda s: merge(s, 1, 2),
                      lambda s: write(s, 1, "new"), {1: "old"})
        self.assertEqual(s.contents(1), {None, "new"})
        self.assertEqual(s.contents(2), {"old"})

    def test_opposite_merges_keeping_data(self):
        edges, data = ((0, "a", 1), (0, "b", 2)), {1: "x", 2: "y"}
        for rewrite in (False, True):
            s = self.both(edges, lambda s: merge(s, 1, 2, True, rewrite),
                          lambda s: merge(s, 2, 1, True, rewrite), data)
            self.assertEqual((s.contents(1), s.contents(2)),
                             ({None, "x"}, {None, "y"}) if rewrite else
                             ({None}, {None}))
        # What the rewrite costs: an edit of the survivor conflicts with
        # the value that the merge only kept.
        for rewrite in (False, True):
            s = self.both(edges, lambda s: merge(s, 1, 2, True, rewrite),
                          lambda s: write(s, 2, "new"), data)
            self.assertEqual(s.contents(2),
                             {"y", "new"} if rewrite else {"new"})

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
