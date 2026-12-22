#!/usr/bin/env python3
"""Whole engines against one bucket, in random interleavings.

The other checks isolate one rule. This runs the rules together, to find
what they do to each other: uploads, discovery, the own-remote check, new
identities, retiring, rejoining, compaction, restores, snapshots,
rebuilds and backfill. Rules are in docs/storage-sync-next/, under the
headings given at each function.

Every engine is a generator that yields at each request and each local
transaction. The scheduler interleaves them, stops engines anywhere and
starts them again from their database. A request can fail, lose its reply
or land after the engine has given up on it. Unless files are copied,
no device may take itself for a copy.

An edit adds a fact or removes the facts that its writer sees. At the end
every device, and one that joins last, must show exactly the facts that
were added and not removed.

Two options are rules that this found the need for. `tombstones` off is
a control, a snapshot without its uncovered tombstones.

  rejoin  where a device that takes a new id splits its operations
    uploaded  after `uploaded_seq`, as the text says
    split     after the head of the old id, if that is higher
    head      also, a device that lost own operations it no longer holds
              retires its id first, so that no late write of its own
              raises the head after the split
    raise     also, it first raises its retired head to `uploaded_seq`
    keep      a new id splits nothing. The device publishes its pending
              operations under the old id, as a restore does, and writes
              new ones under the new id. Two exceptions renumber. One is
              a device that lacks own operations that were lost, which
              does what `raise` does. The other is a difference in the
              bucket, from which on it renumbers
  captured  some removals name the tags that the user saw earlier, even
          if the database has taken a new id since
  ends    a restore makes a segment end at the head that it writes, since
          readers skip one that crosses it
  fence   a device that retires its id first creates a retired status with
          head 0 if the status is missing
  flush   when commits reach stable storage
    cut       before an upload, as the text says
    edits     also after every edit
    never
  known   a restore's head also counts operations in the bucket through
          the last head that the restorer read

Faults: "retire" for retiring any device but the first, "loss" for the
bucket losing segments and statuses that the first device knows, and
"fall" for losing statuses whose head it doesn't know yet. After those
the user restores from the first device, and at the end from every device
that keeps the full log. "rebuild" is for the user
rebuilding any device. "copy" is for copying a database file, which the
copy marker always catches. "power" makes the original of such a copy
lose an edit that the copy holds. "outage" is a power failure, which
undoes the commits of one device since its last flush, or some of them.
"wait" makes some changes wait on some devices, for the clock or an upgrade, until the end or an earlier moment.
Every device restarts before the end.

Choices where the text is open: the own-remote check comes before a
rebuild, a rebuild doesn't use rows it kept of other devices, and a
retired device finishes its rebuild before it rejoins.

Left out: blobs, timestamps, invalid operations, keys, the directory,
paging, and sizes. test_merging.py merges graphs. Blocks are powers of 4.
"""

import copy
import random
import unittest
from collections import Counter, namedtuple

BLOCK = 4
# fact is None for a removal. Some readers can't apply an `ahead` one yet.
# gone is for the test only: the fact that a removal was meant to remove.
Op = namedtuple("Op", "fact kills ahead gone", defaults=(False, None))
Status = namedtuple("Status", "head retired version")
Snapshot = namedtuple("Snapshot", "vector facts dead")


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
        self.snapshots = set()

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
        self.last = 0  # `next_seq` - 1, which a rebuild keeps.
        self.rebuilding = True  # A new device starts from a snapshot.
        self.uploaded, self.seen = 0, None
        self.retired = self.repaired = False
        self.rejoin = self.restore = False
        self.retire_old = None
        self.gap = False  # It lacks own operations that were lost.
        self.copied = False  # The copy marker doesn't match.
        self.captured = None  # What a user saw before acting on it.
        self.before = None  # The state without an edit not yet durable.
        # States that a power failure can bring back, oldest first.
        self.journal = []
        self.owed = {}  # Old id: the last seq to publish as history.
        self.table = {}  # The last status read of every device.
        self.deferred = {}
        # Its clock is slow, or its program is old.
        self.behind = "wait" in world.options["faults"] and \
            world.rng.random() < 0.5
        self.id = world.new_id()

    def next(self):
        return self.last + 1

    def own(self, above=0):
        return sorted(s for d, s in self.op if d == self.id and s > above)

    def state(self):
        return {name: copy.copy(value) for name, value in
                vars(self).items()
                if name not in ("world", "before", "journal")}

    def commit(self):
        """A commit isn't in stable storage until the next flush."""
        if "outage" in self.world.options["faults"]:
            self.journal = self.journal[-40:] + [self.state()]

    def durable(self, name="op"):
        return self.journal[0][name] if self.journal else \
            getattr(self, name)

    def flush(self):
        """Durability. The engine does it when it records a cut."""
        self.before = None
        if self.world.options["flush"] == "never":
            return
        self.journal = []
        self.commit()

    def split(self, old, seq):
        """Moves what follows under an id it gave up to its own id."""
        moved = {}
        for s in sorted(s for dev, s in self.op
                        if dev == old and seq <= s <= self.owed[old]):
            self.last += 1
            moved[old, s] = self.id, self.last
        self.rename(moved)
        self.owed[old] = self.vv[old] = seq - 1
        self.vv[self.id] = self.last
        self.world.seen["splits"] += 1

    def rename(self, moved):
        fix = lambda ts: frozenset(moved.get(t, t) for t in ts)
        self.op = {moved.get(k, k): o._replace(kills=fix(o.kills))
                   if k in moved else o for k, o in self.op.items()}
        self.facts = {moved.get(t, t): f for t, f in self.facts.items()}
        self.dead = set(fix(self.dead))

    def complete(self):
        return self.full and not self.rebuilding and all(
            (dev, s) in self.op
            for dev, v in self.vv.items() for s in range(1, v + 1))

    def edit(self, rng):
        if self.rebuilding:
            return
        if self.copied:
            self.new_identity(self.uploaded)
        self.before = self.state()
        visible = set(self.facts.values())
        if self.captured:
            # It names the tags as they were when the user looked.
            fact, kills = self.captured
            self.captured = None
            self.world.removed.add(fact)
            op = Op(None, kills, gone=fact)
        elif visible and rng.random() < 0.3:
            fact = rng.choice(sorted(visible))
            kills = frozenset(t for t, f in self.facts.items() if f == fact)
            if self.world.options["captured"] and rng.random() < 0.5:
                self.captured = fact, kills
                return
            self.world.removed.add(fact)
            op = Op(None, kills, gone=fact)
        else:
            self.world.facts += 1
            self.world.added.add(self.world.facts)
            op = Op(self.world.facts, frozenset())
        if "wait" in self.world.options["faults"] and rng.random() < 0.2:
            op = op._replace(ahead=True)
        self.last += 1
        self.op[self.id, self.last] = op
        self.apply(self.id, self.last, op)

    def apply(self, dev, seq, op):
        if seq != self.vv.get(dev, 0) + 1:
            raise Broken("applied out of order", dev, seq)
        for t in op.kills:
            self.dead.add(t)
            self.facts.pop(t, None)
        if op.fact is not None and (dev, seq) not in self.dead:
            self.facts[dev, seq] = op.fact
        self.vv[dev] = seq
        self.deferred.pop((dev, seq), None)

    def receive(self, dev, seq, op):
        """Applying a change, from another device or its own segments"""
        v = self.vv.get(dev, 0)
        if seq <= v:
            return
        if seq > v + 1 or op.ahead and self.behind and dev != self.id:
            if (dev, seq) not in self.deferred:
                self.world.seen["deferred"] += 1
            self.deferred[dev, seq] = op
            return
        if self.full:
            self.op[dev, seq] = op
        self.apply(dev, seq, op)

    def retry(self):
        if not self.deferred:
            return
        for dev, seq in sorted(self.deferred):
            op = self.deferred[dev, seq]
            if seq <= self.vv.get(dev, 0):
                del self.deferred[dev, seq]
            elif seq == self.vv.get(dev, 0) + 1:
                self.receive(dev, seq, op)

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
        self.before = None
        old, new = self.id, self.world.new_id()
        if self.world.options["rejoin"] == "keep" and not self.gap:
            if self.last:
                self.owed[old] = self.last
            boundary = max(self.last, self.vv.get(old, 0))
            retire_old = False
        self.copied = self.gap = False
        moved = {(old, s): (new, i + 1)
                 for i, s in enumerate(self.own(boundary))}
        self.rename(moved)
        self.vv[old] = boundary
        if moved:
            self.vv[new] = len(moved)
        self.last = len(moved)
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
        self.seen = Counter()

    def new_id(self):
        self.ids += 1
        return self.ids

    def shared_ids(self):
        """Can two databases write one id, or one write a seq again?"""
        return "power" in self.options["faults"] or \
            {"copy", "outage"} <= set(self.options["faults"])

    def shuffled(self, things):
        return self.rng.sample(sorted(things), len(things))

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
                if not w.shared_ids():
                    raise Broken("two operations", d.id, s)
                yield
                d.new_identity(d.uploaded)
                return True
    for s, op in held.items():
        mine = d.op.get((d.id, s))
        if s > d.uploaded and mine != op or mine and mine != op:
            if not w.shared_ids():
                raise Broken("took itself for a copy", d.id, s)
            yield
            d.new_identity(d.uploaded)
            return True
    if status and status.head >= d.next():
        if not w.shared_ids():
            raise Broken("took itself for a copy", d.id, status)
        yield
        d.new_identity(d.uploaded)
        return True
    need = range(1, d.uploaded + 1) if d.full else \
        [d.uploaded] if d.uploaded else []
    top = max(status.head if status else 0, d.uploaded)
    lost = [s for s in need if s not in held]
    lost += [s for s in range(d.uploaded + 1, top + 1) if s not in held]
    if any((d.id, s) not in d.op for s in lost):
        boundary = d.uploaded
        if w.options["rejoin"] != "uploaded" and status:
            boundary = top
        if w.options["rejoin"] in ("head", "raise", "keep") and (
                status or w.options["fence"]):
            # Retiring the old id first keeps its head from rising later.
            yield
            d.rejoin = d.gap = True
            yield
            w.request(b.put_status, d.id, status.head if status else 0,
                      True, status.version if status else None)
            raise Refused  # Checks again, and finds itself retired.
        yield
        d.gap = True
        d.new_identity(boundary, retire_old=status is not None)
        return True
    if d.rejoin:
        yield
        d.rejoin = d.gap = False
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
    d.flush()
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
    statuses = {}
    for dev in w.shuffled(b.status):
        yield
        if dev in b.status:
            statuses[dev] = b.status[dev]
    mine = statuses.get(d.id)
    if (mine.version if mine else None) != d.seen:
        return False
    d.table.update(statuses)
    yield
    d.retry()
    for dev, status in statuses.items():
        if dev != d.id:
            yield from fetch(w, d, dev, status)
    if d.full:
        yield from backfill(w, d)
    return True


def fetch(w, d, dev, status):
    """Applies what the segments of a device hold, through its head."""
    b = w.bucket
    for _ in range(20):
        v = d.vv.get(dev, 0)
        if v >= status.head:
            break
        yield
        listed = b.list(dev, v)
        use = [s for s in listed if s.hi <= status.head]
        if use and all((dev, q) in d.deferred or q <= v
                       for s in use for q, _ in s.items()):
            yield
            d.retry()
            break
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
                d.receive(dev, s, op)
            d.retry()


def rebuild(w, d):
    """Starting from a snapshot. A restart begins again from step 1."""
    b = w.bucket
    yield
    d.facts, d.dead, d.vv = {}, set(), {}
    yield
    d.table.update(b.status)
    yield
    usable = [s for s in b.snapshots if all(
        dev in d.table and v <= d.table[dev].head for dev, v in s.vector)]
    if usable:
        best = max(usable, key=lambda s: sum(v for _, v in s.vector))
        for _ in range(2):  # Tombstones and rows, then the rest.
            yield
            d.facts, d.dead = dict(best.facts), set(best.dead)
        d.vv = dict(best.vector)
        d.deferred = {k: op for k, op in d.deferred.items()
                      if k[1] > d.vv.get(k[0], 0)}
        d.last = max(d.last, d.vv.get(d.id, 0))
        w.seen["loads"] += 1
        if not d.full:
            for dev, s in list(d.op):
                if s <= d.vv.get(dev, 0):
                    del d.op[dev, s]
    for dev, status in w.shuffled(d.table.items()):
        yield from fetch(w, d, dev, status)
    while d.vv.get(d.id, 0) < d.uploaded:
        s = d.vv.get(d.id, 0) + 1
        if (d.id, s) not in d.op:
            raise Refused  # It waits for a restore.
        yield
        d.apply(d.id, s, d.op[d.id, s])
    for dev, s in sorted(d.op):
        if dev in d.owed and s == d.vv.get(dev, 0) + 1:
            d.apply(dev, s, d.op[dev, s])
    yield
    for s in d.own(d.vv.get(d.id, 0)):
        d.apply(d.id, s, d.op[d.id, s])
    d.rebuilding = False
    d.retry()
    w.seen["rebuilds"] += 1


def backfill(w, d):
    """Backfill"""
    for dev, v in sorted(d.vv.items()):
        lacks = {s for s in range(1, v + 1) if (dev, s) not in d.op}
        if lacks:
            yield
            for seg in w.bucket.list(dev):
                for s, op in seg.items():
                    if s in lacks and s <= d.vv.get(dev, 0):
                        d.op[dev, s] = op


def build(w, d):
    """Building a snapshot, from an empty scratch database"""
    yield
    if not d.complete() or d.retired:
        return
    vector, facts, dead = {}, {}, set()
    for dev, v in d.vv.items():
        head = d.uploaded if dev == d.id else \
            d.table[dev].head if dev in d.table else 0
        if min(v, head):
            vector[dev] = min(v, head)
    ops = [(dev, s, d.op[dev, s])
           for dev, v in vector.items() for s in range(1, v + 1)]
    for _, _, op in ops:
        dead |= op.kills
    for dev, s, op in ops:
        if op.fact is not None and (dev, s) not in dead:
            facts[dev, s] = op.fact
    yield
    snapshots = w.bucket.snapshots
    snapshots.add(Snapshot(
        tuple(sorted(vector.items())), tuple(sorted(facts.items())),
        tuple(sorted(t for t in dead if t[1] > vector.get(t[0], 0)
                     and w.options["tombstones"]))))
    yield
    total = lambda s: sum(v for _, v in s.vector)
    for old in sorted(snapshots, key=total)[:-2]:
        snapshots.discard(old)


def publish(w, d):
    """Sends the pending operations of the ids that a device gave up,
    under those ids, and raises their heads as a restore does."""
    b = w.bucket
    for old, last in sorted(d.owed.items()):
        yield
        status = b.status.get(old)
        there = [item for seg in b.list(old) for item in seg.items()]
        differ = [s for s, op in there
                  if s <= last and d.op.get((old, s), op) != op]
        if differ:
            d.split(old, min(differ))
            continue
        held = {s for seg in b.list(old) if seg.hi <= last
                for s, _ in seg.items()}
        d.flush()
        yield from send(w, old, d.op, sorted(
            s for dev, s in d.op
            if dev == old and s <= last and s not in held), True)
        yield
        there = [item for seg in b.list(old) for item in seg.items()]
        if any(d.op.get((old, s), op) != op for s, op in there if s <= last):
            continue  # Another copy uploaded meanwhile. It checks again.
        # Readers skip a segment that ends above the head.
        held = {s for seg in b.list(old) if seg.hi <= last
                for s, _ in seg.items()}
        if not all(s in held for s in range(1, last + 1)):
            continue  # A gap. It waits for a restore.
        if not status or status.head < last:
            known = d.table.get(old)
            yield
            w.request(b.put_status, old, last,
                      bool((status or known) and
                           (status or known).retired),
                      status.version if status else None)
        yield
        del d.owed[old]
        if not d.full:
            for dev, s in list(d.op):
                if dev == old:
                    del d.op[dev, s]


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
        segs = b.list(dev)
        seqs = sorted(s for k, s in d.op if k == dev)
        own = 0  # The last seq that it holds without a gap.
        while (dev, own + 1) in d.op:
            own += 1
        ends = w.options["ends"]
        held = {s for seg in segs for s, _ in seg.items()
                if not ends or seg.hi <= own or s > own}
        yield from send(w, dev, d.op,
                        [s for s in seqs if s not in held], history=True)
        # What the last status it read had announced may count too.
        known = d.table[dev].head if dev in d.table and \
            w.options["known"] else 0
        head = 0
        while (dev, head + 1) in d.op or \
                head + 1 <= known and head + 1 in held:
            head += 1
        if ends and head > own:
            # Readers skip a segment that ends above the head.
            head = max([own] + [
                seg.hi for seg in segs if own < seg.hi <= head])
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
    if d.copied:
        d.new_identity(d.uploaded)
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
            if d.rebuilding:
                yield from rebuild(w, d)
                checked = False
                continue
            if d.restore and d.complete():
                yield from restore(w, d)
                yield
                d.restore = False
                w.seen["restores"] += 1
            checked = yield from discover(w, d)
            if checked:
                yield from publish(w, d)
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
            if w.options["rejoin"] in ("raise", "keep"):
                head = max(head, d.uploaded)
            yield
            held = {s for seg in w.bucket.list(d.id) if seg.hi <= head
                    for s, _ in seg.items()}
            yield from send(w, d.id, d.op, [
                s for s in d.own() if s <= head and s not in held], True)
            if status and status.head < head:
                yield
                segs, top = w.bucket.list(d.id), status.head
                # Operations may be missing. Then it stops before them,
                # at the end of a segment.
                for end in range(status.head + 1, head + 1):
                    held = {s for seg in segs if seg.hi <= end
                            for s, _ in seg.items()}
                    if held.issuperset(range(1, end + 1)):
                        top = end
                if top > status.head:
                    yield
                    w.request(w.bucket.put_status, d.id, top, True,
                              status.version)
            yield
            d.repaired = True
        except (Refused, Ambiguous):
            pass
    while not d.rejoin:
        yield "idle"
    while d.rebuilding:
        try:
            yield from rebuild(w, d)
        except Refused:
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
        options["faults"] = faults
        self.w = w = World(rng, {"rejoin": "uploaded", "known": False,
                                 "tombstones": True, "captured": False,
                                 "flush": "cut", "ends": False, "fence": False,
                                 "faults": (), **options})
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
        finally:
            d.commit()

    def random_step(self):
        rng, w = self.rng, self.w
        r, d = rng.random(), rng.choice(self.devices)
        if "outage" in self.faults and rng.random() < 0.004:
            self.outage(d)
        elif r < 0.10:
            d.edit(rng)
            d.commit()
            if self.w.options["flush"] == "edits":
                d.flush()
        elif r < 0.12:
            self.engines.pop(d, None)
        elif r < 0.14 and w.late:
            w.land()
        elif r < 0.16 and w.bucket.status and len(self.jobs) < 2:
            self.jobs.append(compact(w, rng.choice(
                sorted(w.bucket.status))))
        elif r < 0.1605 and "rebuild" in self.faults:
            self.engines.pop(d, None)
            d.rebuilding = True
        elif r < 0.162 and len(self.jobs) < 3:
            self.jobs.append(build(w, d))
        elif r < 0.165 and "retire" in self.faults:
            self.jobs.append(retire(w, rng.choice(self.devices[1:]).id))
        elif r < 0.172:
            d.rejoin = d.retired
        elif r < 0.1735 and "copy" in self.faults and \
                len(self.devices) < 7:
            self.copy(d)
        elif r < 0.1745 and "wait" in self.faults:
            d.behind = not d.behind
        elif r < 0.177 and "loss" in self.faults:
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

    def outage(self, d):
        """The power fails, and the last commits are gone."""
        if d.journal:
            state = self.rng.choice(d.journal)
            self.engines.pop(d, None)
            vars(d).update({k: copy.copy(v) for k, v in state.items()})
            d.journal, d.before = [d.state()], None
            self.w.seen["outages"] += 1

    def copy(self, d):
        """The user copies a database, or restores a backup of it."""
        if d.rebuilding or d.copied:
            return
        twin = copy.copy(d)
        vars(twin).update(d.state())
        if "power" in self.faults and d.before:
            # The copy holds an edit that the original then loses.
            self.engines.pop(d, None)
            vars(d).update(d.before)
            self.w.seen["rollbacks"] += 1
        self.w.seen["copies"] += 1
        d.before = twin.before = None
        d.journal, twin.journal = list(d.journal), []
        twin.copied, twin.rejoin, twin.restore = True, False, False
        self.devices.append(twin)

    def lose(self):
        """The bucket loses something that the first device holds."""
        w, keeper = self.w, self.devices[0]
        # What a power failure can still undo doesn't count.
        table, vv = keeper.durable("table"), keeper.durable("vv")
        segs = [s for v in w.bucket.segs.values() for s in v
                if any(all((s.dev, q) in d.durable() for q, _ in s.items())
                       for d in self.devices
                       if d is keeper or d.full and d.id == s.dev)]
        dev = self.rng.choice(sorted(w.bucket.status) or [0])
        if self.rng.random() < 0.5 and segs:
            seg = self.rng.choice(sorted(segs, key=repr))
            w.bucket.delete(seg)
            w.trace.append(("lost", seg))
        elif dev in w.bucket.status and dev in table and \
                (table[dev] == w.bucket.status[dev] or
                 "fall" in self.faults and
                 not w.bucket.status[dev].retired) and \
                (w.bucket.status[dev].head <= vv.get(dev, 0) or
                 "fall" in self.faults):
            del w.bucket.status[dev]
            w.trace.append(("lost status", dev))
        keeper.restore = True

    def kept(self):
        """What must show if the edits that a power failure undid, and
        that nobody else had received, don't count"""
        ops = {op for d in self.devices for op in d.op.values()} | {
            op for segs in self.w.bucket.segs.values()
            for seg in segs for op in seg.ops}
        return {op.fact for op in ops} - {op.gone for op in ops} - {None}

    def finish(self):
        w = self.w
        while w.late:
            w.land()
        kept = self.kept()
        for job in list(self.jobs):
            for _ in range(500):
                if job in self.jobs:
                    self.run_job(job)
        w.calm = True
        # A device repairs its own lost operations when it next starts.
        self.engines.clear()
        self.devices.append(Device(w, True))
        for d in self.devices:
            d.behind = False
        if "loss" in self.faults:
            for d in self.devices:
                d.restore = d.full
        for turn in range(12):
            for d in self.devices:
                d.rejoin = d.retired
                for _ in range(600):
                    if self.step(d) == "idle" and not d.retired:
                        break
        want = w.added - w.removed
        if "outage" in self.faults:
            want = kept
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


def survey(runs, faults=(), kind=Run, **options):
    """Failing seeds, shortest run first, and how often things happened."""
    failed, seen = [], Counter()
    for seed in range(runs):
        run = kind(seed, faults, **options)
        try:
            run.go()
        except Broken as e:
            failed.append((len(run.w.trace), seed, e.args))
        seen.update(run.w.seen)
    return sorted(failed, key=lambda f: f[:2]), seen


ALL = ("retire", "loss", "fall", "rebuild")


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
        """Crashes, lost replies, late writes, compaction, rebuilds."""
        seen = self.holds("rebuild")
        self.assertGreater(seen["merges"], 100)
        self.assertGreater(seen["loads"], 100)
        self.assertEqual(seen["new ids"], 0)

    def test_waiting(self):
        """Changes that wait for the clock or an upgrade"""
        seen = self.holds("wait", "rebuild", "retire", rejoin="head")
        self.assertGreater(seen["deferred"], 1000)
        self.holds("wait", "copy", "rebuild", rejoin="keep")

    def test_loss(self):
        """The bucket loses objects, and the first device restores."""
        seen = self.holds("loss", rejoin="raise", known=True)
        self.assertGreater(seen["new ids"], 3)
        self.assertGreater(seen["restores"], 100)

    def test_retirement(self):
        seen = self.holds("retire", "rebuild", rejoin="head")
        self.assertGreater(seen["new ids"], 100)

    def test_everything(self):
        self.holds(*ALL, runs=800, rejoin="raise", known=True)

    def test_retired_device_repairs(self):
        """Nobody restores, and only the retired device has the edit."""
        run = Run(1)
        w, d = run.w, Device(run.w, True)
        w.calm, run.devices = True, [d]

        def settle(device):
            for _ in range(200):
                run.step(device)

        settle(d)  # A new device joins before it takes edits.
        d.edit(w.rng)
        settle(d)
        seg, = w.bucket.list(d.id)
        job = retire(w, d.id)
        for _ in job:
            pass
        w.bucket.delete(seg)
        run.engines.clear()
        settle(d)
        self.assertTrue(d.retired and d.repaired)
        reader = Device(w, False)
        settle(reader)
        self.assertEqual(shown(reader), w.added)

    def test_captured_tags(self):
        """A removal names tags that were read under the old id."""
        faults = "retire", "rebuild"
        self.fails(12447, "extra", *faults, rejoin="head", captured=True)
        self.holds(*faults, rejoin="head")
        self.holds(*faults, rejoin="keep", captured=True)

    def test_copies(self):
        """A copied database that keeps the ids of pending operations."""
        seen = self.holds("copy", rejoin="keep")
        self.assertGreater(seen["new ids"], 100)
        self.holds("copy", "retire", "rebuild", rejoin="keep")
        self.holds(*ALL, runs=800, rejoin="keep", known=True)

    def test_copies_that_renumber(self):
        failed, _ = survey(400, ("copy",), rejoin="raise", known=True)
        self.assertGreater(len(failed), 20)

    def test_copy_of_a_lost_edit(self):
        """Keeping ids needs an original that loses nothing it shared."""
        failed, _ = survey(400, ("copy", "power"), rejoin="keep")
        self.assertGreater(len(failed), 5)

    def test_rare_restores(self):
        """A head inside a segment, and a late write of a lost status"""
        rules = dict(rejoin="raise", known=True)
        self.fails(315464, "missing", *ALL, **rules)
        self.fails(336658, "extra", *ALL, ends=True, **rules)
        Run(315464, ALL, ends=True, **rules).go()
        Run(336658, ALL, fence=True, **rules).go()
        self.holds(*ALL, "wait", ends=True, fence=True, **rules)

    def test_power_failures(self):
        """One database, whose last commits can be undone"""
        self.holds("outage", "rebuild", "retire", rejoin="keep")
        self.holds(*ALL, "outage", rejoin="raise", known=True)
        failed, _ = survey(100, ("outage",), flush="never")
        self.assertGreater(len(failed), 10)

    def test_controls(self):
        self.fails(9205, "extra", "retire")
        self.fails(20180, "extra", "loss")
        self.fails(5652, "extra", "loss", rejoin="split")
        self.fails(1411, "missing", *ALL, rejoin="head", known=True)
        self.fails(17773, "missing", *ALL, rejoin="raise")
        self.fails(4240, "extra", *ALL, rejoin="raise", known=True,
                   tombstones=False)


if __name__ == "__main__":
    unittest.main()
