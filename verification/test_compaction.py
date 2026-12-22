#!/usr/bin/env python3
"""Random interleavings of compaction passes under the byte-equality rule.

Rules: storage-sync-next/compaction-and-snapshots.md, Merging segments.
Compaction.lean proves that a deletion keeps every operation covered. It
says nothing about building blocks, partial passes or whether passes ever
stop. This runs whole passes instead, with the fan-in scaled down to 2 or 4.

One device, seqs 1..N. Its original writer uploads and raises the head. A
copy that no marker caught uploads other operations from some seq on, and
never raises the head. So a merged block, which must be announced, should
only ever hold the writer's operations. An interrupted upload of history writes segments
that can end above the head. Up to three passes run beside them, one
request at a time, and each can stop anywhere.

PAGES says how a pass lists. "atomic" sees one moment. "names" goes on
after the last name, one name per page, and can miss a segment replaced by
one that sorts earlier. "groups" reads all names with one end at a time.

A segment is its start and one operation per seq, 0 for the writer's and 1
for the copy's. It is also the name, since names depend on content. All
segments open. Sizes, snapshots, readers and a falling head are left out.
A pass deletes by the deletion rule alone, so it may delete an input of a
block that it refused to build, by a witness from another block.

SKIP names the rules a run leaves out. The controls show which rules a
test here would miss.
"""

import random
import unittest

N = 16


class Seg(tuple):
    """(start, operations)"""

    @property
    def lo(self):
        return self[0]

    @property
    def hi(self):
        return self[0] + len(self[1]) - 1

    @property
    def span(self):
        return len(self[1])

    def ops(self):
        return {(self.lo + i, v) for i, v in enumerate(self[1])}

    def overlaps(self, lo, hi):
        return self.lo <= hi and self.hi >= lo


def segment(lo, hi, fork=None):
    """The writer's segment, or the copy's, which differs from fork on."""
    return Seg((lo, tuple(int(fork is not None and s >= fork)
                          for s in range(lo, hi + 1))))


class Lost(Exception):
    pass


class World:
    def __init__(self):
        self.live, self.head = set(), 0
        self.ever, self.readable = set(), set()
        self.blocks, self.trace = set(), []

    def note(self, *event):
        self.trace.append(event)
        held = set().union(*(x.ops() for x in self.live))
        below = set().union(*(x.ops() for x in self.live
                              if x.hi <= self.head))
        if not self.ever <= held:
            raise Lost("operation", self.ever - held, self.trace)
        if not self.readable <= below:
            raise Lost("below the head", self.readable - below, self.trace)
        self.readable = below

    def put(self, x):
        self.live.add(x)
        self.ever |= x.ops()
        self.note("put", x)

    def delete(self, x):
        self.live.discard(x)
        self.note("delete", x)

    def raise_head(self, h):
        self.head = max(self.head, h)
        self.note("head", h)


def build(lo, hi, known, opened, head, skip):
    """The merged segment of a block, or None (Building a block)."""
    if hi > head and "announced" not in skip:
        return None
    inputs = [x for x in known if x.overlaps(lo, hi)]
    if any(x.span > hi - lo + 1 for x in inputs):
        if "larger inputs" not in skip:
            return None
        inputs = [x for x in inputs if x.span <= hi - lo + 1]
    if not set(inputs) <= opened:
        return None
    held = {}
    for x in sorted(inputs):
        for s, v in x.ops():
            if held.setdefault(s, v) != v and "agree" not in skip:
                return None
    if not all(s in held for s in range(lo, hi + 1)):
        return None
    block = Seg((lo, tuple(held[s] for s in range(lo, hi + 1))))
    if "new" not in skip and any(x.span >= block.span for x in inputs):
        return None
    return block


def deletable(x, witnesses, head, skip):
    """Deleting segments, all four conditions."""
    def stands_in(y, op):
        held = op in y.ops() or ("bytes" in skip and y.lo <= op[0] <= y.hi)
        return (held and y != x and (y.hi <= head or "head" in skip)
                and (y.span > x.span or "rank" in skip))
    return all(any(stands_in(y, op) for y in witnesses) for op in x.ops())


def listing(w, pages):
    """Names in listing order: by end, then by start."""
    def key(x):
        return (x.hi, x if pages == "names" else ())
    if pages == "atomic":
        return sorted(w.live)
    seen, after = [], (0, ())
    while True:
        rest = [x for x in w.live if key(x) > after]
        if not rest:
            return seen
        after = min(map(key, rest))
        seen += sorted(x for x in rest if key(x) == after)
        yield


def compaction(w, rng, fanin, skip=(), ends=False, pages="atomic"):
    """One pass. Yields between requests. Deletes in any order."""
    head = w.head
    yield
    listed = yield from listing(w, pages)
    opened = set()
    for x in listed:
        yield
        if x in w.live:
            opened.add(x)
    written = set()
    span = fanin
    while span <= N:
        for lo in range(1, N + 1, span):
            block = build(lo, lo + span - 1, set(listed) | written,
                          opened | written, head, skip)
            if block and block not in written:
                yield
                w.blocks.add(block)
                w.put(block)
                written.add(block)
        span *= fanin
    known = opened | written
    for x in rng.sample(sorted(known), len(known)):
        witnesses = {y for y in known if y.hi >= x.hi} if ends else known
        if deletable(x, witnesses, head, skip):
            yield
            if x in w.live:
                w.delete(x)


def uploads(w, rng, fork=None):
    """Cuts never cross a block of 4, like the 16-aligned cuts."""
    done = 0
    while done < N:
        cut = min(N, done + rng.randint(1, 5))
        while done < cut:
            end = min(cut, done + rng.randint(1, 4), (done // 4 + 1) * 4)
            w.put(segment(done + 1, end, fork))
            done = end
            yield
        if fork is None:
            w.raise_head(done)
            yield


def history(w, rng):
    """Full blocks from a device that already holds later operations."""
    for lo in range(1, N + 1, 8):
        if rng.random() < 0.5:
            w.put(segment(lo, lo + 7))
            yield


def run(seed, skip=(), ends=False, pages="atomic"):
    """Returns (whether the copies differ, passes until nothing changes)."""
    rng = random.Random(seed)
    w = World()
    fork = rng.choice([None, rng.randint(1, N)])
    work = [uploads(w, rng)]
    if fork:
        work.append(uploads(w, rng, fork))
    if rng.random() < 0.5:
        work.append(history(w, rng))
    writers, passes = list(work), []
    fanins = [rng.choice([2, 4]) for _ in range(3)]
    budget = rng.randint(20, 400)
    while writers and budget:
        budget -= 1
        if len(passes) < 3 and rng.random() < 0.2:
            passes.append(compaction(w, rng, rng.choice(fanins), skip, ends,
                                     pages))
        job = rng.choice(writers + passes)
        if job in passes and rng.random() < 0.03:
            passes.remove(job)
            continue
        try:
            next(job)
        except StopIteration:
            (writers if job in writers else passes).remove(job)
    for job in rng.sample(passes, len(passes)):
        for _ in job:
            pass
    quiet = 0
    for i in range(40):
        before = len(w.trace)
        for _ in compaction(w, rng, fanins[i % 3], skip, ends, pages):
            pass
        quiet = quiet + 1 if len(w.trace) == before else 0
        if quiet == 3:
            return w, i - 2
    return w, None


class Compaction(unittest.TestCase):
    def outcomes(self, skip=(), ends=False, pages="atomic", runs=1500):
        """(kinds of loss, runs that never settle, worlds)"""
        lost, unsettled, worlds = {}, 0, []
        for seed in range(runs):
            try:
                w, passes = run(seed, skip, ends, pages)
            except Lost as e:
                lost.setdefault(e.args[0], (seed, e.args))
                continue
            worlds.append(w)
            unsettled += passes is None or passes > 3
        return lost, unsettled, worlds

    def foreign(self, worlds):
        """Runs in which a merged block holds one of the copy's operations."""
        return sum(any(1 in x[1] for x in w.blocks) for w in worlds)

    def test_rules(self):
        # ends: a witness must also end at or after the segment it
        # replaces, as the candidate grouped-end scan needs.
        for ends, pages in ((False, "atomic"), (True, "atomic"),
                            (True, "groups")):
            lost, unsettled, worlds = self.outcomes((), ends, pages)
            self.assertEqual((lost, unsettled), ({}, 0))
            self.assertEqual(self.foreign(worlds), 0)
            conflicts = 0
            for w in worlds:
                ops = {op for x in w.live if x.hi <= w.head
                       for op in x.ops()}
                if not any(v for _, v in w.ever) and w.head == N:
                    self.assertEqual(w.live, {segment(1, N)})
                conflicts += any((s, 1 - v) in ops for s, v in ops)
            self.assertGreater(conflicts, len(worlds) // 4)

    def test_controls(self):
        for rule, kind in (("bytes", "operation"),
                           ("head", "below the head"),
                           ("rank", "operation")):
            self.assertIn(kind, self.outcomes({rule})[0], rule)
        self.assertGreater(self.outcomes({"new"}, runs=100)[1], 0)
        # These lose nothing, but the copy's operations spread.
        for rule in "announced", "larger inputs", "agree":
            lost, _, worlds = self.outcomes({rule})
            self.assertEqual(lost, {}, rule)
            self.assertGreater(self.foreign(worlds), 0, rule)

    def test_paged_listing(self):
        """A pass that lists by name can write the copy's operations."""
        class InOrder:
            sample = staticmethod(lambda xs, k: xs[::-1])

        for pages, foreign in (("names", True), ("groups", False)):
            w = World()
            w.put(segment(1, 2))
            w.put(segment(3, 4))
            w.raise_head(4)
            first = compaction(w, InOrder, 4, ends=True)
            next(first)
            next(first)  # It has listed 1-2 and 3-4.
            w.put(segment(2, 4, fork=3))
            second = compaction(w, InOrder, 4, ends=True, pages=pages)
            next(second)
            next(second)
            if pages == "names":
                next(second)  # It has seen the copy's 2-4, not 3-4.
            while segment(3, 4) in w.live:
                next(first)  # It writes 1-4 and deletes 3-4 by it.
            for _ in second:
                pass
            self.assertEqual(self.foreign([w]) == 1, foreign)
            self.assertIn(segment(1, 4), w.live)


if __name__ == "__main__":
    unittest.main()
