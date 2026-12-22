#!/usr/bin/env python3
"""Whole engines against one bucket, in random interleavings.

The other checks isolate one rule. This runs the rules together, to find
what they do to each other: uploads, discovery, the own-remote check, new
identities, retiring, rejoining, compaction and restores. Rules are in
storage-sync-next/, under the chapter names given at each function.

Every engine is a generator that yields at each request and each local
transaction. The scheduler interleaves them, stops engines anywhere and
starts them again from their database. A request can fail, lose its reply
or land after the engine has given up on it. No file is ever copied, so
nothing here may take a device for a copy.

An edit adds a fact or removes the facts that its writer sees. At the end
every device, and one that joins last, must show exactly the facts that
were added and not removed.

Two options are rules that this found the need for.

  rejoin  where a device that takes a new id splits its operations
    uploaded  after `uploaded_seq`, as the text says
    head      after the retired head, if that is higher. A device that
              lost own operations it no longer holds retires its id
              first, so that no late write of its own raises the head
    raise     also, it first raises its retired head to `uploaded_seq`
  known   a restore's head also counts operations in the bucket through
          the last head that the restorer read

Faults: "retire" for retiring any device but the first, "loss" for the
bucket losing segments and statuses that the first device knows, and
"fall" for losing statuses whose head it doesn't know yet. The user then
restores from the first device. Every device restarts before the end.

Left out: snapshots,
blobs, clocks, invalid and unknown operations, merges of graphs, keys,
the directory, and sizes. Blocks are powers of 4.
"""

import random
import unittest
from collections import namedtuple

BLOCK = 4
Op = namedtuple("Op", "fact kills")  # fact is None for a removal
Status = namedtuple("Status", "head retired version")


class Seg(namedtuple("Seg", "dev lo ops")):
    @property
    def hi(self):
        return self.lo + len(self.ops) - 1

    def items(self):
        return [(self.lo + i, op) for i, op in enumerate(self.ops)]

    def covers(self, seq):
        return self.lo <= seq <= self.hi


class Ambiguous(Exception):
    """No reply. The request may have landed, or may land later."""


class Refused(Exception):
    """412"""


class Broken(AssertionError):
    pass


class Bucket:
    def __init__(self):
        self.segs, self.status, self.version = {}, {}, 0

    def list(self, dev, after=0):
        found = [s for s in self.segs.get(dev, ()) if s.hi > after]
        return sorted(found, key=lambda s: (s.hi, s.lo))

    def put(self, seg):
        self.segs.setdefault(seg.dev, set()).add(seg)

    def delete(self, seg):
        self.segs[seg.dev].discard(seg)

    def put_status(self, dev, head, retired, expect):
        """expect: the version read, or None for If-None-Match: *"""
        old = self.status.get(dev)
        if (old.version if old else None) != expect:
            raise Refused
        if old and (head < old.head or old.retired and not retired):
            raise Broken("a status went back", dev, old, head, retired)
        self.version += 1
        self.status[dev] = Status(head, retired, self.version)
        return self.version


class Device:
    """What survives a crash."""

    def __init__(self, world, full):
        self.world, self.full = world, full
        self.op, self.vv, self.facts, self.dead = {}, {}, {}, set()
        self.uploaded, self.seen = 0, None
        self.retired = self.repaired = False
        self.rejoin = self.restore = False
        self.retire_old = None
        self.table = {}  # The last status read of every device.
        self.id = world.new_id()

    def next(self):
        return self.vv.get(self.id, 0) + 1

    def own(self, above=0):
        return sorted(s for d, s in self.op if d == self.id and s > above)

    def edit(self, rng):
        visible = set(self.facts.values())
        if visible and rng.random() < 0.3:
            fact = rng.choice(sorted(visible))
            kills = frozenset(t for t, f in self.facts.items() if f == fact)
            self.world.removed.add(fact)
            op = Op(None, kills)
        else:
            self.world.facts += 1
            self.world.added.add(self.world.facts)
            op = Op(self.world.facts, frozenset())
        self.op[self.id, self.next()] = op
        self.apply(self.id, self.next(), op)

    def apply(self, dev, seq, op):
        if seq != self.vv.get(dev, 0) + 1:
            raise Broken("applied out of order", dev, seq)
        for t in op.kills:
            self.dead.add(t)
            self.facts.pop(t, None)
        if op.fact is not None and (dev, seq) not in self.dead:
            self.facts[dev, seq] = op.fact
        self.vv[dev] = seq

    def record(self, seq):
        """Upload, step 4"""
        self.uploaded = max(self.uploaded, seq)
        if not self.full:
            for s in self.own():
                if s <= self.uploaded:
                    del self.op[self.id, s]

    def new_identity(self, boundary, retire_old=False):
        """Taking a new identity"""
        self.world.seen["new ids"] += 1
        old, new = self.id, self.world.new_id()
        moved = {(old, s): (new, i + 1)
                 for i, s in enumerate(self.own(boundary))}
        fix = lambda ts: frozenset(moved.get(t, t) for t in ts)
        self.op = {moved.get(k, k): Op(o.fact, fix(o.kills))
                   if k in moved else o for k, o in self.op.items()}
        self.facts = {moved.get(t, t): f for t, f in self.facts.items()}
        self.dead = set(fix(self.dead))
        self.vv[old] = boundary
        if moved:
            self.vv[new] = len(moved)
        self.id, self.uploaded, self.seen = new, 0, None
        self.retired = self.repaired = self.rejoin = False
        if retire_old:
            self.retire_old = old


class World:
    def __init__(self, rng, options):
        self.rng, self.options = rng, options
        self.bucket, self.late, self.ids = Bucket(), [], 0
        self.facts, self.added, self.removed = 0, set(), set()
        self.calm, self.trace = False, []
        self.seen = {"new ids": 0, "restores": 0, "merges": 0}

    def new_id(self):
        self.ids += 1
        return self.ids

    def request(self, write, *args):
        """One request. Writes can fail in every way a client can see."""
        r = self.rng.random()
        if not self.calm and write in (self.bucket.put,
                                       self.bucket.put_status):
            if r < 0.04:
                raise Ambiguous
            if r < 0.08:
                self.late.append((write, args))
                raise Ambiguous
            result = write(*args)
            self.trace.append((write.__name__, args))
            if r < 0.12:
                raise Ambiguous
            return result
        result = write(*args)
        if write.__name__ in ("put", "put_status", "delete"):
            self.trace.append((write.__name__, args))
        return result

    def land(self):
        write, args = self.late.pop(self.rng.randrange(len(self.late)))
        try:
            write(*args)
            self.trace.append(("late " + write.__name__, args))
        except Refused:
            pass


def cuts(seqs, rng, history=False):
    """Runs of seqs as segments that never cross a block (Upload)."""
    run = []
    for s in seqs:
        most = BLOCK if history else rng.randint(1, BLOCK)
        if run and (s != run[-1] + 1 or run[-1] % BLOCK == 0 or
                    len(run) >= most):
            yield run
            run = []
        run.append(s)
    if run:
        yield run


def send(w, dev, log, seqs, history=False):
    for run in cuts(seqs, w.rng, history):
        yield
        w.request(w.bucket.put,
                  Seg(dev, run[0], tuple(log[dev, s] for s in run)))


def own_check(w, d):
    """The own-remote check, lost own operations, and what follows a
    refused status write. Returns False if the device is retired."""
    b = w.bucket
    yield
    status = b.status.get(d.id)
    if status and status.retired:
        d.retired = True
        d.table[d.id] = status
        return False
    yield
    segs = b.list(d.id, 0 if d.full else max(d.uploaded - 1, 0))
    held = {}
    for seg in segs:
        for s, op in seg.items():
            if held.setdefault(s, op) != op:
                raise Broken("two operations", d.id, s)
    for s, op in held.items():
        mine = d.op.get((d.id, s))
        if s > d.uploaded and mine != op or mine and mine != op:
            raise Broken("took itself for a copy", d.id, s)
    if status and status.head >= d.next():
        raise Broken("took itself for a copy", d.id, status)
    need = range(1, d.uploaded + 1) if d.full else \
        [d.uploaded] if d.uploaded else []
    top = max(status.head if status else 0, d.uploaded)
    lost = [s for s in need if s not in held]
    lost += [s for s in range(d.uploaded + 1, top + 1) if s not in held]
    if any((d.id, s) not in d.op for s in lost):
        if w.options["rejoin"] != "uploaded" and status:
            # Retiring the old id first keeps its head from rising later.
            yield
            d.rejoin = True
            yield
            w.request(b.put_status, d.id, status.head, True,
                      status.version)
            raise Refused  # Checks again, and finds itself retired.
        yield
        d.new_identity(d.uploaded, retire_old=status is not None)
        return True
    if d.rejoin:
        yield
        d.rejoin = False
    yield from send(w, d.id, d.op, lost, history=True)
    while top + 1 in held:
        top += 1
    if d.uploaded or status or top:
        if status is None or status.head < top or lost:
            yield
            d.seen = w.request(b.put_status, d.id, top, False,
                               status.version if status else None)
        else:
            d.seen = status.version
        yield
        d.record(top)
    else:
        d.seen = None
    return True


def upload(w, d):
    """Upload"""
    pending = d.own(d.uploaded)
    if not pending:
        return
    if d.seen is None:
        yield
        d.seen = w.request(w.bucket.put_status, d.id, 0, False, None)
    end = pending[-1]
    yield from send(w, d.id, d.op, pending)
    yield
    d.seen = w.request(w.bucket.put_status, d.id, end, False, d.seen)
    yield
    d.record(end)


def discover(w, d):
    """Discovery. Returns False if the own status changed."""
    b = w.bucket
    yield
    statuses = dict(b.status)
    mine = statuses.get(d.id)
    if (mine.version if mine else None) != d.seen:
        return False
    d.table.update(statuses)
    for dev, status in sorted(statuses.items()):
        if dev == d.id:
            continue
        for _ in range(20):
            v = d.vv.get(dev, 0)
            if v >= status.head:
                break
            yield
            listed = b.list(dev, v)
            use = [s for s in listed if s.hi <= status.head]
            if not use:
                yield
                again = b.status.get(dev)
                if again == status or again is None:
                    break
                status = again
                continue
            for seg in use:
                yield
                if seg not in b.segs[dev]:
                    break  # 404
                yield
                for s, op in seg.items():
                    if d.vv.get(dev, 0) < s <= status.head:
                        if s != d.vv.get(dev, 0) + 1:
                            break
                        if d.full:
                            d.op[dev, s] = op
                        d.apply(dev, s, op)
    return True


def retire(w, dev):
    """Retiring another device"""
    while True:
        yield
        status = w.bucket.status.get(dev)
        if not status or status.retired:
            return
        yield
        try:
            w.request(w.bucket.put_status, dev, status.head, True,
                      status.version)
            return
        except (Refused, Ambiguous):
            pass


def compact(w, dev):
    """Merging segments"""
    b = w.bucket
    yield
    status = b.status.get(dev)
    if not status:
        return
    yield
    listed = b.list(dev)
    opened = []
    for seg in listed:
        yield
        if seg in b.segs[dev]:
            opened.append(seg)
    known, span = list(listed), BLOCK
    while span <= status.head:
        for lo in range(1, status.head - span + 2, span):
            hi = lo + span - 1
            inputs = [s for s in known if s.lo <= hi and s.hi >= lo]
            if any(len(s.ops) >= span or s not in opened for s in inputs):
                continue
            held = {q: op for s in inputs for q, op in s.items()}
            if all(q in held for q in range(lo, hi + 1)):
                block = Seg(dev, lo, tuple(held[q]
                                           for q in range(lo, hi + 1)))
                yield
                w.request(b.put, block)
                w.seen["merges"] += 1
                known.append(block)
                opened.append(block)
        span *= BLOCK
    for x in opened:
        if all(any(y.covers(q) and len(y.ops) > len(x.ops) and
                   y.hi <= status.head for y in opened)
               for q, _ in x.items()):
            yield
            w.request(b.delete, x)


def restore(w, d):
    """Restoring a remote, on a device with the full log"""
    b = w.bucket
    for dev in sorted({k[0] for k in d.op} | set(d.table)):
        if dev == d.id:
            continue  # The own-remote check repairs these.
        yield
        held = {s for seg in b.list(dev) for s, _ in seg.items()}
        seqs = sorted(s for k, s in d.op if k == dev)
        yield from send(w, dev, d.op,
                        [s for s in seqs if s not in held], history=True)
        # What the last status it read had announced may count too.
        known = d.table[dev].head if dev in d.table and \
            w.options["known"] else 0
        head = 0
        while (dev, head + 1) in d.op or \
                head + 1 <= known and head + 1 in held:
            head += 1
        while True:
            yield
            status = b.status.get(dev)
            known = d.table.get(dev)
            retired = bool(status and status.retired or
                           known and known.retired)
            if status and status.head >= head and \
                    status.retired == retired:
                break
            yield
            try:
                w.request(b.put_status, dev,
                          max(head, status.head if status else 0),
                          retired, status.version if status else None)
                break
            except (Refused, Ambiguous):
                pass


def engine(w, d):
    """Runs until it is stopped or retired."""
    yield
    if d.retired:
        yield from after_retirement(w, d)
        return
    checked = False
    while True:
        try:
            if d.retire_old:
                yield from retire(w, d.retire_old)
                yield
                d.retire_old = None
            if not checked:
                if not (yield from own_check(w, d)):
                    yield from after_retirement(w, d)
                    return
                checked = True
            if d.restore:
                yield from restore(w, d)
                yield
                d.restore = False
                w.seen["restores"] += 1
            checked = yield from discover(w, d)
            if checked:
                yield from upload(w, d)
        except (Refused, Ambiguous):
            checked = False
        yield "idle"


def after_retirement(w, d):
    """A retired device, and Rejoining"""
    while not d.repaired:
        try:
            yield
            status = w.bucket.status.get(d.id)
            head = status.head if status else d.table[d.id].head
            if w.options["rejoin"] == "raise":
                head = max(head, d.uploaded)
            yield
            held = {s for seg in w.bucket.list(d.id) if seg.hi <= head
                    for s, _ in seg.items()}
            yield from send(w, d.id, d.op, [
                s for s in d.own() if s <= head and s not in held], True)
            if status and status.head < head:
                yield
                held = {s for seg in w.bucket.list(d.id)
                        for s, _ in seg.items()}
                if all(s in held for s in range(1, head + 1)):
                    yield
                    w.request(w.bucket.put_status, d.id, head, True,
                              status.version)
            yield
            d.repaired = True
        except (Refused, Ambiguous):
            pass
    while not d.rejoin:
        yield "idle"
    boundary = d.uploaded
    if w.options["rejoin"] != "uploaded":
        yield
        status = w.bucket.status.get(d.id)
        # The status may be lost by now. Its row in `device` is not.
        for known in (status, d.table.get(d.id)):
            boundary = max(boundary, known.head if known else 0)
    yield
    d.new_identity(boundary)


def shown(d):
    return set(d.facts.values())


class Run:
    def __init__(self, seed, faults=(), **options):
        self.rng = rng = random.Random(seed)
        self.w = w = World(rng, {"rejoin": "uploaded", "known": False,
                                 **options})
        self.faults = faults
        # The first keeps the full log.
        self.devices = [Device(w, i == 0 or rng.random() < 0.3)
                        for i in range(rng.randint(2, 4))]
        self.engines = {}
        self.jobs = []

    def step(self, d):
        if d not in self.engines:
            self.engines[d] = engine(self.w, d)
        try:
            return next(self.engines[d])
        except StopIteration:
            del self.engines[d]

    def random_step(self):
        rng, w = self.rng, self.w
        r, d = rng.random(), rng.choice(self.devices)
        if r < 0.10:
            d.edit(rng)
        elif r < 0.12:
            self.engines.pop(d, None)
        elif r < 0.14 and w.late:
            w.land()
        elif r < 0.16 and w.bucket.status and len(self.jobs) < 2:
            self.jobs.append(compact(w, rng.choice(
                sorted(w.bucket.status))))
        elif r < 0.163 and "retire" in self.faults:
            self.jobs.append(retire(w, rng.choice(self.devices[1:]).id))
        elif r < 0.17:
            d.rejoin = d.retired
        elif r < 0.175 and "loss" in self.faults:
            self.lose()
        elif r < 0.30 and self.jobs:
            self.run_job(rng.choice(self.jobs))
        else:
            self.step(d)

    def run_job(self, job):
        try:
            next(job)
        except (StopIteration, Ambiguous):
            self.jobs.remove(job)

    def lose(self):
        """The bucket loses something that the first device holds."""
        w, keeper = self.w, self.devices[0]
        segs = [s for v in w.bucket.segs.values() for s in v
                if all((s.dev, q) in keeper.op for q, _ in s.items())]
        dev = self.rng.choice(sorted(w.bucket.status) or [0])
        if self.rng.random() < 0.5 and segs:
            seg = self.rng.choice(sorted(segs, key=repr))
            w.bucket.delete(seg)
            w.trace.append(("lost", seg))
        elif dev in w.bucket.status and dev in keeper.table and \
                (keeper.table[dev] == w.bucket.status[dev] or
                 "fall" in self.faults and
                 not w.bucket.status[dev].retired) and \
                (w.bucket.status[dev].head <= keeper.vv.get(dev, 0) or
                 "fall" in self.faults):
            del w.bucket.status[dev]
            w.trace.append(("lost status", dev))
        keeper.restore = True

    def finish(self):
        w = self.w
        while w.late:
            w.land()
        for job in list(self.jobs):
            for _ in range(500):
                if job in self.jobs:
                    self.run_job(job)
        w.calm = True
        # A device repairs its own lost operations when it next starts.
        self.engines.clear()
        self.devices.append(Device(w, True))
        if "loss" in self.faults:
            self.devices[0].restore = True
        for turn in range(12):
            for d in self.devices:
                d.rejoin = d.retired
                for _ in range(600):
                    if self.step(d) == "idle" and not d.retired:
                        break
        want = w.added - w.removed
        for i, d in enumerate(self.devices):
            if shown(d) != want:
                raise Broken("device %d differs" % i, "missing",
                             want - shown(d), "extra", shown(d) - want)
            if d.own(d.uploaded):
                raise Broken("device %d is stuck" % i)

    def go(self):
        for _ in range(self.rng.randint(50, 900)):
            self.random_step()
        self.finish()
        return self


def survey(runs, faults=(), **options):
    """Failing seeds, shortest run first, and how often things happened."""
    failed, seen = [], {"new ids": 0, "restores": 0, "merges": 0}
    for seed in range(runs):
        run = Run(seed, faults, **options)
        try:
            run.go()
        except Broken as e:
            failed.append((len(run.w.trace), seed, e.args))
        for name, count in run.w.seen.items():
            seen[name] += count
    return sorted(failed, key=lambda f: f[:2]), seen


ALL = ("retire", "loss", "fall")


class Protocol(unittest.TestCase):
    def holds(self, *faults, runs=400, **options):
        failed, seen = survey(runs, faults, **options)
        self.assertEqual(failed[:1], [])
        return seen

    def fails(self, seed, kind, *faults, **options):
        with self.assertRaises(Broken) as caught:
            Run(seed, faults, **options).go()
        message, _, missing, _, extra = caught.exception.args
        self.assertIn("differs", message)
        self.assertTrue({"missing": missing, "extra": extra}[kind])

    def test_one_writer_each(self):
        """Crashes, lost replies, late writes and compaction."""
        seen = self.holds()
        self.assertGreater(seen["merges"], 100)
        self.assertEqual(seen["new ids"], 0)

    def test_loss(self):
        """The bucket loses objects, and the first device restores."""
        seen = self.holds("loss", rejoin="raise", known=True)
        self.assertGreater(seen["new ids"], 3)
        self.assertGreater(seen["restores"], 100)

    def test_retirement(self):
        seen = self.holds("retire", rejoin="head")
        self.assertGreater(seen["new ids"], 100)

    def test_everything(self):
        self.holds(*ALL, runs=800, rejoin="raise", known=True)

    def test_controls(self):
        self.fails(3919, "extra", "retire")
        self.fails(456, "extra", "loss")
        self.fails(3325, "missing", *ALL, rejoin="head", known=True)
        self.fails(3234, "missing", *ALL, rejoin="raise")


if __name__ == "__main__":
    unittest.main()
