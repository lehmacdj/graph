#!/usr/bin/env python3
"""Whole engines while one graph is merged into another.

Uses the engines of test_protocol.py on two buckets. The source graph is
local, or synced with its own bucket. One of its devices merges its log
into the target graph and goes on as a device of the target. The rules are
in rebuilding-and-recovery.md under Merging graphs.

At the end every device of the target must show the facts that the source's
device knew when it merged, and everything done in the target, without
what was removed. What other devices of the source knew doesn't count.

Faults, besides those of test_protocol.py: "move" for moving the merging
database to another disk or phone, which gives it a new id. "copy" does
the same to a second database and keeps the first. "leave" retires the
merging device in the source just before it merges.

  bookkeeping  what the merge does with the rows about the old statuses
    clear      forgets them
    keep       keeps them
    delete     forgets those of other devices when its upload has ended

  order        what the merging device uploads first
    own        its own changes
    blocked    a control: its own changes first, and nothing else until
               all of them could go up
    others     the history and statuses of others. Its own changes come
               last, and it downloads nothing before all are announced
  heads        what the statuses count that it writes for others
    log        its own rows that the bucket holds
    bucket     all that the bucket holds

  empty        whether the merge forgets the changes that were waiting
  retired      a source's device whose id is retired there
    refuse     can't merge
    keep       goes on under that id, live in the target
    new id     rejoins as part of the merge

Left out: a second merge from the same source, and retiring the device
before its merge has finished, which RetiredMerge.tla and BlockedMerge.tla
cover. "held" keeps
the merging device from ever uploading some of its own changes, with
"wait" and unread="wait". "loss" makes the target's bucket lose segments that its first
device holds, or any status. The source's bucket loses nothing.
"""

import copy
import random
import unittest

from test_protocol import (
    OPTIONS, Broken, Device, Run, World, build, compact, engine, held_back,
    publish, retire, send, shown, survey, upload)


class Member(Device):
    def __init__(self, world, full):
        super().__init__(world, full)
        self.union = None  # The rows to upload as history, while merging.

    def rename(self, moved):
        super().rename(moved)
        if self.union:
            self.union = {moved.get(t, t) for t in self.union}

    def new_identity(self, boundary, retire_old=False, differs=None):
        if self.world.local:
            # Copies of a local graph
            self.copied = False
            self.id, self.last = self.world.new_id(), 0
            return
        super().new_identity(boundary, retire_old, differs)


class Graph(World):
    def __init__(self, rng, options, first=None):
        super().__init__(rng, options)
        self.local = False
        self.first = first or self  # Counts the ids and facts of both.
        self.seen, self.trace = self.first.seen, self.first.trace

    def new_id(self):
        self.first.ids += 1
        return self.first.ids

    def log_only(self, d):
        return d.union is not None and self.options["order"] == "others"

    def history(self, d):
        if d.union is None:
            return False
        yield from publish(self, d)
        yield from (union if self.options["order"] == "own" else
                    others_first)(self, d)
        return d.union is not None


def ready(d, target):
    return d.complete() and not (d.retire_old or d.copied) and (
        not d.retired or target.options["retired"] != "refuse")


def merge(d, target):
    """Steps 1 and 2: the checks and the local step"""
    yield
    if not ready(d, target):
        return
    for dev in sorted({dev for dev, _ in d.op}):
        yield
        if d.id in target.bucket.status:
            return
        for seg in target.bucket.list(dev):
            for s, op in seg.items():
                if d.op.get((dev, s), op) != op:
                    return
    yield
    if not ready(d, target):
        return
    if d.retired:
        target.seen["retired sources"] += 1
        if target.options["retired"] == "new id":
            head = d.table[d.id].head
            d.new_identity(max(d.uploaded, head))
    facts = {op.fact for op in d.op.values()} - {None}
    gone = {d.op[t].fact for op in d.op.values() for t in op.kills
            if t in d.op}
    target.added |= facts
    target.removed |= gone
    d.world, d.union = target, set(d.op)
    d.uploaded, d.seen = 0, None
    if target.options["empty"]:
        d.deferred = {}
    d.rejoin = d.restore = d.gap = d.retired = d.repaired = False
    if target.options["bookkeeping"] == "clear":
        d.table = {}
    target.seen["graphs merged"] += 1


def union(w, d):
    """Steps 3 and 4"""
    b = w.bucket
    ids = sorted({dev for dev, _ in d.union} - {d.id} - set(d.owed))
    for dev in [d.id] + ids:
        yield
        held = {s for seg in b.list(dev) for s, _ in seg.items()}
        yield from send(w, d, dev, d.op, sorted(
            s for k, s in d.union if k == dev and s not in held), True)
    own = max((s for dev, s in d.union if dev == d.id), default=0)
    if own > d.uploaded:
        yield
        d.seen = w.request(b.put_status, d.id, own, False, d.seen)
        yield
        d.record(own)
    for dev in ids:
        yield
        held = {s for seg in b.list(dev) for s, _ in seg.items()}
        head = 0
        while (dev, head + 1) in d.union and head + 1 in held:
            head += 1
        yield
        status = b.status.get(dev)
        if not status or status.head < head:
            yield
            w.request(b.put_status, dev, head,
                      status.retired if status else True,
                      status.version if status else None)
    yield
    d.union = None


def others_first(w, d):
    """Steps 3 to 5 as the text has them. The rows say what is left."""
    b = w.bucket
    ids = sorted({dev for dev, _ in d.op} - {d.id} - set(d.owed))
    if w.options["order"] == "blocked":
        yield from upload(w, d)
        pending = d.own(d.uploaded)
        if len(held_back(w, d, d.id, pending)) < len(pending):
            return
    for dev in ids:
        yield
        held = {s for seg in b.list(dev) for s, _ in seg.items()}
        yield from send(w, d, dev, d.op, sorted(
            s for k, s in d.op if k == dev and s not in held), True)
    for dev in ids:
        yield
        there = {}
        for seg in b.list(dev):
            for s, op in seg.items():
                if w.options["heads"] == "bucket" or (dev, s) in d.op:
                    there.setdefault(s, set()).add(op)
        head = 0
        while len(there.get(head + 1, ())) == 1:
            head += 1
        yield
        status = b.status.get(dev)
        if not status or status.head < head:
            yield
            w.request(b.put_status, dev, head,
                      status.retired if status else True,
                      status.version if status else None)
    yield from upload(w, d)
    pending = d.own(d.uploaded)
    if len(held_back(w, d, d.id, pending)) < len(pending):
        w.seen["merges that wait"] += 1
        return
    if d.seen is None:
        yield
        d.seen = w.request(b.put_status, d.id, 0, False, None)
    yield
    if w.options["bookkeeping"] == "delete":
        for rows in d.table, d.heads:
            for dev in set(rows) - {d.id}:
                del rows[dev]
    d.union = None
    w.seen["merges finished"] += 1


class Merge(Run):
    def __init__(self, seed, faults=(), **options):
        self.rng = rng = random.Random(seed)
        options = {**OPTIONS, "rejoin": "head", "bookkeeping": "clear",
                   "retired": "refuse", "empty": True,
                   "order": "own", "heads": "log",
                   "faults": faults, **options}
        self.faults = faults
        self.w = self.target = target = Graph(rng, options)
        self.source = source = Graph(rng, options, target)
        source.local = rng.random() < 0.3
        self.members = {
            target: [Member(target, i == 0 or rng.random() < 0.3)
                     for i in range(rng.randint(1, 3))],
            source: [Member(source, i == 0 or rng.random() < 0.3)
                     for i in range(1 if source.local else
                                    rng.randint(1, 3))]}
        if source.local:
            self.members[source][0].rebuilding = False
        self.engines, self.jobs, self.merger = {}, [], None

    @property
    def devices(self):
        return [d for ds in self.members.values() for d in ds]

    def step(self, d):
        if d.world.local:
            return "idle"
        if d not in self.engines:
            self.engines[d] = engine(d.world, d)
        try:
            return next(self.engines[d])
        except StopIteration:
            del self.engines[d]

    def random_step(self):
        rng, d = self.rng, self.rng.choice(self.devices)
        r, w = rng.random(), d.world
        if r < 0.10:
            # Facts are numbered across both graphs.
            w.facts = self.target.facts = max(w.facts, self.target.facts)
            d.edit(rng)
            self.target.facts = max(w.facts, self.target.facts)
        elif r < 0.12:
            self.engines.pop(d, None)
        elif r < 0.14 and w.late:
            w.land()
        elif r < 0.16 and w.bucket.status and len(self.jobs) < 3:
            self.jobs.append(compact(w, rng.choice(
                sorted(w.bucket.status))))
        elif r < 0.1605 and "rebuild" in self.faults and \
                not w.local and (d.union is None or
                                 w.options["order"] == "others"):
            self.engines.pop(d, None)
            d.rebuilding = True
        elif r < 0.162 and len(self.jobs) < 3 and not w.local:
            self.jobs.append(build(w, d))
        elif r < 0.165 and "retire" in self.faults and not w.local \
                and d.union is None and d.full < 2:
            if d is not self.members[self.target][0]:
                self.jobs.append(retire(w, d.id))
        elif r < 0.172:
            d.rejoin = d.retired
        elif r < 0.18 and "copy" in self.faults and \
                len(self.devices) < 9:
            self.copy(d)
        elif r < 0.184 and "move" in self.faults and not d.rebuilding:
            self.engines.pop(d, None)
            d.copied = True
        elif r < 0.187 and "wait" in self.faults:
            d.behind = not d.behind
        elif r < 0.1885 and "loss" in self.faults:
            self.lose()
        elif r < 0.19 and not self.merger:
            self.start_merge(self.members[self.source][0])
        elif r < 0.30 and self.jobs:
            self.run_job(rng.choice(self.jobs))
        else:
            self.step(d)

    def lose(self):
        w, keeper = self.target, self.members[self.target][0]
        segs = [s for v in w.bucket.segs.values() for s in v
                if all((s.dev, q) in keeper.op for q, _ in s.items())]
        if self.rng.random() < 0.5 and segs:
            w.bucket.delete(self.rng.choice(sorted(segs, key=repr)))
        elif w.bucket.status:
            del w.bucket.status[self.rng.choice(sorted(w.bucket.status))]
        w.seen["losses"] += 1
        keeper.restore = True

    def start_merge(self, d):
        if "leave" in self.faults and d.world.bucket.status.get(d.id):
            # Someone retires the device in the source just before.
            for _ in retire(d.world, d.id):
                pass
            for _ in range(200):
                if not d.retired:
                    self.step(d)
        self.engines.pop(d, None)
        self.merger = d
        for _ in merge(d, self.target):
            # Others act meanwhile. The source's engine is stopped.
            for other in self.members[self.target]:
                for _ in range(self.rng.randint(0, 3)):
                    self.step(other)
        if d.world is self.target:
            self.members[self.source].remove(d)
            self.members[self.target].append(d)
        else:
            self.merger = None

    def copy(self, d):
        if d.rebuilding or d.copied:
            return
        twin = copy.copy(d)
        vars(twin).update(d.state())
        twin.world = d.world
        d.before = twin.before = None
        twin.copied, twin.rejoin = True, False
        self.members[d.world].append(twin)
        d.world.seen["copies"] += 1

    def settle(self, devices):
        for turn in range(12):
            for d in devices:
                d.rejoin = d.retired
                for _ in range(600):
                    if self.step(d) == "idle" and not d.retired:
                        break

    def finish(self):
        for w in (self.source, self.target):
            while w.late:
                w.land()
        for job in list(self.jobs):
            for _ in range(500):
                if job in self.jobs:
                    self.run_job(job)
        self.source.calm = self.target.calm = True
        self.engines.clear()
        for d in self.devices:
            d.behind = "held" in self.faults and d is self.merger
        if not self.source.local:
            self.settle(self.members[self.source])
        if not self.merger and self.members[self.source]:
            self.start_merge(self.members[self.source][0])
        self.members[self.target].append(Member(self.target, True))
        self.members[self.target][-1].behind = False
        if "loss" in self.faults:
            for d in self.members[self.target]:
                d.restore = d.full or self.target.options["partial"]
        self.settle(self.members[self.target])
        if not self.source.local:
            self.settle(self.members[self.source])
            views = {frozenset(shown(d)) for d in
                     self.members[self.source]}
            if len(views) > 1:
                raise Broken("the source differs", "missing", views,
                             "extra", ())
        if "held" in self.faults and self.merger and self.merger.behind:
            return self.check_the_others()
        want = self.target.added - self.target.removed
        for i, d in enumerate(self.members[self.target]):
            if shown(d) != want:
                raise Broken("device %d differs" % i, "missing",
                             want - shown(d), "extra", shown(d) - want)
            if d.own(d.uploaded) or d.union is not None:
                raise Broken("device %d is stuck" % i, "missing", (),
                             "extra", ())


    def check_the_others(self):
        """The merging device can't upload some of its changes. All that
        it held of others is announced, and the others miss nothing."""
        b, d = self.target.bucket, self.merger
        ops = {(dev, s): op for dev, status in b.status.items()
               for seg in b.list(dev) for s, op in seg.items()
               if s <= status.head}
        lacks = {k for k in d.op if k not in ops and
                 k[0] != d.id and k[0] not in d.owed}
        if lacks:
            raise Broken("history is missing", "missing", lacks, "extra", ())
        want = {op.fact for op in ops.values()} - {None} - {
            op.gone for op in ops.values()}
        for i, other in enumerate(self.members[self.target]):
            if other is not d and shown(other) != want:
                raise Broken("device %d differs" % i, "missing",
                             want - shown(other), "extra",
                             shown(other) - want)


class Merging(unittest.TestCase):
    def failures(self, *faults, runs=400, **options):
        failed, seen = survey(runs, faults, Merge, **options)
        self.assertGreater(seen["graphs merged"], runs * 0.95)
        return failed

    def test_merging(self):
        self.assertEqual(self.failures("rebuild", rejoin="uploaded"), [])
        self.assertEqual(self.failures("rebuild", "retire"), [])

    def test_old_statuses(self):
        """Old rows about statuses do no harm if nothing is lost."""
        self.assertEqual(self.failures(
            "rebuild", "retire", "move", rejoin="keep",
            bookkeeping="keep"), [])

    def test_waiting(self):
        """Changes that wait at the merge belong to the old graph."""
        self.assertEqual(self.failures("wait", "rebuild"), [])
        self.assertGreater(len(self.failures("wait", "rebuild",
                                             empty=False)), 1)

    def test_retired_source(self):
        """It may keep its id in the target, or take a new one."""
        for retired in "keep", "new id":
            failed, seen = survey(400, ("leave", "rebuild"), Merge,
                                  retired=retired)
            self.assertEqual(failed, [])
            self.assertGreater(seen["retired sources"], 100)

    def test_loss(self):
        """With the three rules, losses do no harm either."""
        rules = dict(rejoin="keep", patient=True, flush="edits",
                     known="all", partial=True)
        faults = "move", "copy", "retire", "rebuild", "wait", "loss"
        self.assertEqual(self.failures(*faults, runs=800, **rules), [])
        self.assertGreater(len(survey(
            1000, ("loss", "move"), Merge, **{
                **rules, "known": False, "partial": False})[0]), 0)

    def test_new_ids(self):
        """Renumbering duplicates edits. Keeping the ids doesn't."""
        self.assertGreater(len(self.failures("move")), 5)
        self.assertGreater(len(self.failures("copy")), 50)
        self.assertEqual(self.failures(
            "move", "copy", "retire", "rebuild", runs=800,
            rejoin="keep"), [])


if __name__ == "__main__":
    unittest.main()
