#!/usr/bin/env python3
"""Whole engines with blobs, in random interleavings.

Adds blobs to the engines of test_protocol.py. The rules are in
docs/storage-sync-next/blobs.md. About half of the facts are versions
without inline content, which name a blob. A device may name a hash if it
holds the blob or if the hash is current there. The blobs of a segment go
up before it. One that is missing here and in the bucket holds nothing
back. Devices fetch what they show, some always and some now and then,
and may evict what they hold.

At the end the first device restores if the bucket can have lost
anything. Then every version that a device shows must have its blob in the
bucket. "gone" means that nobody holds the bytes any more. "missing"
means that only a device does.

  adopt   whether a device checks the blobs of its own operations also
          when it finds their segments in the bucket already. "read" makes
          every device check the blobs of all that it receives, and
          upload those that it holds
  evict   what a device may evict
    text    a blob that no own operation yet to be uploaded names. That
            means operations under its present id
    pending the same for the ids that it gave up
    head    also, only if the bucket has the blob
    never   as in version 1, which evicts nothing
  repair  who uploads blobs that the bucket lacks after a restore: the
          device that restored ("here"), or "everyone". "regular" makes
          every device do it now and then, whether or not anyone restored
  names   which blobs a repair looks at: those of "current" versions, or
          of "all" that the device has a record of, or every blob that is
          "held"
  collect what `ge blob gc` waits for, beside that the first device has
          applied all that is announced and shows no use of the blob
    stated  every live status covers a change that ended each use
    own     also, it has applied what each status counts as its own
    keep    also, it then keeps the bytes and writes one more change, and
            drops them when that is covered the same way. If a use has
            turned up it uploads the blob again
  early   a new device writes a status before it starts to download. With
          "directory" it only adds its id to the directory by then, and
          the collector waits for the status of every id there
  bare    a copy of a database comes without the blobs beside it
  vector  the version vector of a status that a restore creates: "empty",
          or the "last" one that the restorer read

  unknown what an older program does about the blobs of own changes that it
          can't read since a downgrade: "known" is a control in which it
          can tell them, with "none" it uploads none, and with "held" it
          first uploads every blob that it holds and the bucket lacks

Faults, beside those of test_protocol.py: "gc" for collecting blobs,
"join" for devices that join on the way, and "blobs", with "loss", for a
bucket that also loses blobs that some device holds then.

Left out: junk, sizes, wants, files that can't be read, local crashes
between a blob and its operation, and copies of the bucket.
"""

import random
import unittest
from collections import Counter

import test_protocol
from test_protocol import Broken, Bucket, Device, Op, Run, World, shown

OPTIONS = {"adopt": False, "evict": "text", "repair": "here",
           "names": "all", "collect": "stated", "early": False,
           "bare": False, "vector": "last", "unknown": "known"}


class BlobBucket(Bucket):
    def __init__(self):
        super().__init__()
        self.blobs, self.vectors = set(), {}

    def put_blob(self, blob):
        self.blobs.add(blob)

    def delete_blob(self, blob):
        self.blobs.discard(blob)

    def put_status(self, dev, head, retired, expect, vector=None):
        version = super().put_status(dev, head, retired, expect)
        # Who writes the status of another device keeps its vector.
        if expect is None or vector is not None:
            self.vectors[dev] = vector or {}
        return version


class BlobWorld(World):
    bucket_kind = BlobBucket

    def __init__(self, rng, options):
        super().__init__(rng, {**OPTIONS, **options})
        self.blob_of = {}
        self.acting = None
        self.directory = set()  # Ids that began to sync
        self.asked = 0  # Restores that asked for a repair by everyone.

    def request(self, write, *args):
        if write.__name__ == "put_status":
            d, dev = self.acting, args[0]
            vector = None
            if d and d.id == dev:
                vector = dict(d.vv)
            elif d and args[3] is None and self.options["vector"] == "last":
                vector = dict(d.vectors.get(dev, {}))
            args += vector,
        return super().request(write, *args)

    def named(self, ops):
        return sorted({self.blob_of[op.fact] for op in ops
                       if op.fact in self.blob_of and not op.bad})

    def readable(self, d, ops):
        """Leaves out the changes whose blobs the program can't tell."""
        hidden = [op for op in ops if op.ahead and d.behind]
        if self.options["unknown"] == "known" or not hidden:
            return ops
        self.seen["uploads of unknown changes"] += 1
        if self.options["unknown"] == "held":
            yield from self.upload_blobs(d, sorted(d.blobs))
        return [op for op in ops if op not in hidden]

    def upload_blobs(self, d, blobs):
        b = self.bucket
        for blob in blobs:
            yield
            if blob in b.blobs:
                continue
            if blob in d.blobs or blob in d.kept:
                yield
                self.request(b.put_blob, blob)
            else:
                self.seen["uploaded without its blob"] += 1

    def before_segment(self, d, ops):
        ops = yield from self.readable(d, ops)
        yield from self.upload_blobs(d, self.named(ops))

    def before_counting(self, d, ops):
        self.directory.add(d.id)
        if self.options["early"] is True and \
                d.id not in self.bucket.status and not d.uploaded:
            yield
            self.request(self.bucket.put_status, d.id, 0, False, None)
        if self.options["adopt"]:
            ops = yield from self.readable(d, ops)
            yield from self.upload_blobs(d, self.named(ops))

    def after_sync(self, d):
        b = self.bucket
        yield
        d.vectors.update(b.vectors)
        if self.options["repair"] == "regular":
            d.blob_repair |= self.calm or self.rng.random() < 0.05
        elif self.options["repair"] == "everyone":
            if d.blob_repair:
                self.asked += 1
            d.blob_repair = d.answered < self.asked
            d.answered = self.asked
        if d.blob_repair:
            names = {self.blob_of[f] for f in shown(d)
                     if f in self.blob_of}
            if self.options["names"] == "all":
                names |= set(self.named(d.op.values()))
            elif self.options["names"] == "held":
                names |= d.blobs
            yield
            for blob in sorted((names & d.blobs) - b.blobs):
                yield
                self.request(b.put_blob, blob)
                self.seen["repaired blobs"] += 1
            d.blob_repair = False
        elif self.options["adopt"] == "read":
            current = {self.blob_of[f] for f in shown(d)
                       if f in self.blob_of}
            for blob in sorted((current & d.blobs) - d.checked):
                yield from self.upload_blobs(d, [blob])
                d.checked.add(blob)
        for fact in sorted(shown(d)):
            blob = self.blob_of.get(fact)
            if blob and blob not in d.blobs and (
                    d.pins or self.rng.random() < 0.1):
                yield
                if blob in b.blobs:
                    d.blobs.add(blob)
                else:
                    self.seen["reads that found no blob"] += 1
        if "gc" in self.options["faults"]:
            yield from collected(self, d)
            # It states what it has applied.
            yield
            status = b.status.get(d.id)
            if status and b.vectors.get(d.id) != d.vv:
                yield
                d.seen = self.request(b.put_status, d.id, status.head,
                                      status.retired, d.seen)


class BlobDevice(Device):
    def __init__(self, world, full):
        super().__init__(world, full)
        self.blobs, self.kept, self.vectors = set(), {}, {}
        self.checked = set()
        self.pins = world.rng.random() < 0.3
        self.answered = 0

    def edit(self, rng):
        w, before = self.world, self.world.facts
        # What the command could name when it ran
        known = set(self.blobs) | {
            w.blob_of[f] for f in shown(self) if f in w.blob_of}
        super().edit(rng)
        if w.facts == before or rng.random() < 0.4:
            return
        if known and rng.random() < 0.5:
            blob = rng.choice(sorted(known))
            w.seen["copies by hash"] += 1
        else:
            blob = w.facts
            self.blobs.add(blob)
        w.blob_of[w.facts] = blob

    def pending(self):
        """Blobs of own operations that have yet to be uploaded"""
        return set(self.world.named(
            op for (dev, s), op in self.op.items()
            if dev == self.id and s > self.uploaded or
            self.world.options["evict"] != "text" and
            s <= self.owed.get(dev, 0)))


def evict(w, d, blob):
    yield
    if w.options["evict"] == "head" and blob not in w.bucket.blobs:
        return
    if blob in d.blobs and blob not in d.pending():
        d.blobs.discard(blob)
        w.seen["evicted"] += 1


def covered(w, d, statuses, tags):
    """Has every live device applied these, and has d applied all that
    those devices had written then?"""
    b = w.bucket
    if any(dev not in statuses and not status.retired
           for dev, status in d.table.items()):
        return False  # A status was lost.
    if w.options["early"] == "directory" and w.directory - set(statuses):
        return False
    for dev, status in statuses.items():
        if status.retired or dev == d.id:
            continue
        vector = b.vectors.get(dev, {})
        if any(not any(vector.get(k, 0) >= s for k, s in ends)
               for ends in tags):
            return False
        if w.options["collect"] != "stated" and \
                vector.get(dev, 0) > d.vv.get(dev, 0):
            return False
    return True


def ends_of_uses(w, d, blob):
    """For each use, the changes that ended it. None if one is current."""
    uses = [t for t, op in d.op.items()
            if w.blob_of.get(op.fact) == blob and not op.bad]
    if any(t in d.facts for t in uses) or \
            any(w.blob_of.get(f) == blob for f in shown(d)):
        return None
    ends = [[k for k, op in d.op.items() if t in op.kills and not op.bad]
            for t in uses]
    return ends if all(ends) else None


def ready(w, d):
    return d.complete() and not d.retired and not d.copied and \
        not d.owed and all(
            s.head <= d.vv.get(dev, 0) for dev, s in w.bucket.status.items())


def collect(w, d):
    """`ge blob gc`"""
    b = w.bucket
    for blob in sorted(b.blobs):
        yield
        if not ready(w, d) or blob in d.kept:
            continue
        ends = ends_of_uses(w, d, blob)
        if ends is None or not covered(w, d, b.status, ends):
            continue
        if w.options["collect"] == "keep":
            d.last += 1
            d.op[d.id, d.last] = Op(None, frozenset())
            d.apply(d.id, d.last, d.op[d.id, d.last])
            d.kept[blob] = d.id, d.last
            d.flush()
        yield
        if ends_of_uses(w, d, blob) is not None:
            w.request(b.delete_blob, blob)
            w.seen["collected"] += 1


def collected(w, d):
    """The second half of "keep\""""
    for blob, tag in sorted(d.kept.items()):
        yield
        if not ready(w, d):
            return
        ends = ends_of_uses(w, d, blob)
        if ends is None:
            yield
            w.request(w.bucket.put_blob, blob)
            w.seen["put back"] += 1
        elif not covered(w, d, w.bucket.status, ends + [[tag]]):
            continue
        else:
            w.seen["collected for good"] += 1
        d.kept.pop(blob, None)


class BlobRun(Run):
    world, device = BlobWorld, BlobDevice
    operations = None  # What test_protocol.py would report

    def step(self, d):
        self.w.acting = d
        try:
            return super().step(d)
        finally:
            self.w.acting = None

    def random_step(self):
        rng, w, r = self.rng, self.w, self.rng.random()
        if r < 0.03:
            d = rng.choice(self.devices)
            if d.blobs and w.options["evict"] != "never":
                self.jobs.append(evict(w, d, rng.choice(sorted(d.blobs))))
        elif r < 0.05 and "gc" in self.faults and len(self.jobs) < 4:
            self.jobs.append(collect(w, self.devices[0]))
        elif r < 0.054 and "join" in self.faults and \
                len(self.devices) < 6:
            self.devices.append(BlobDevice(w, rng.random() < 0.3))
        else:
            super().random_step()

    def outage(self, d):
        # Blob files are flushed before an operation names them.
        blobs = d.blobs
        super().outage(d)
        d.blobs = blobs

    def copy(self, d):
        count = len(self.devices)
        super().copy(d)
        if len(self.devices) > count and self.w.options["bare"]:
            self.devices[-1].blobs = set()
            self.w.seen["bare copies"] += 1

    def lose(self):
        w = self.w
        there = sorted(b for b in w.bucket.blobs
                       if any(b in d.blobs for d in self.devices))
        if "blobs" in self.faults and there and self.rng.random() < 0.5:
            w.bucket.delete_blob(self.rng.choice(there))
            w.seen["lost blobs"] += 1
            self.devices[0].restore = True
        else:
            super().lose()

    def finish(self):
        w = self.w
        try:
            super().finish()
        except Broken as e:
            self.operations = e.args  # Its blobs count all the same.
        self.settle(3)
        current = {w.blob_of[f] for d in self.devices for f in shown(d)
                   if f in w.blob_of}
        held = set().union(*(d.blobs | set(d.kept) for d in self.devices))
        lacks = current - w.bucket.blobs
        if lacks - held:
            raise Broken("gone", lacks - held)
        if lacks:
            raise Broken("missing", lacks)


def count(runs, faults, start=0, **options):
    """How runs end, and how often things happened"""
    ends, seen, first = Counter(), Counter(), {}
    for seed in range(start, start + runs):
        run = BlobRun(seed, faults, **options)
        try:
            run.go()
        except Broken as e:
            ends[e.args[0]] += 1
            first.setdefault(e.args[0], seed)
        if run.operations:
            ends["operations"] += 1
            first.setdefault("operations", seed)
        seen.update(run.w.seen)
    return ends, seen, first


# Pending changes keep their id, every edit is flushed, a restore counts
# what the bucket holds, and only the first device restores at the end.
RULES = dict(rejoin="keep", compare=True, flush="edits", known="all",
             partial=True, live=True, restores="first")
OLD = "copy", "retire", "rebuild"


class Blobs(unittest.TestCase):
    def holds(self, *faults, runs=400, **options):
        ends, seen, _ = count(runs, faults, **{**RULES, **options})
        self.assertEqual(ends, {})
        return seen

    def fails(self, seed, how, *faults, **options):
        ends, _, _ = count(1, faults, seed, **{**RULES, **options})
        self.assertEqual(ends[how], 1)

    def test_copies(self):
        """A copy without the blobs uploads a change of the original."""
        self.holds(*OLD, evict="never")
        self.fails(5, "missing", *OLD, evict="never", bare=True)
        self.holds(*OLD, evict="never", bare=True, adopt=True)

    def test_exports(self):
        """A restore from an export, which has no blobs"""
        faults = *OLD, "export"
        self.fails(37, "missing", *faults, evict="never", pending=True)
        self.holds(*faults, evict="never", pending=True, adopt=True)

    def test_blobs_of_unknown_changes(self):
        """An older program can't tell which blobs a change names."""
        rules = dict(adopt=True, evict="never", rebuild="catch up")
        self.holds("wait", *OLD, unknown="held", **rules)
        ends, _, _ = count(100, ("wait",), unknown="none", **RULES, **rules)
        self.assertGreater(ends["missing"], 5)

    def test_losses(self):
        """Another device than the restorer may hold a lost blob."""
        rules = dict(evict="never", adopt=True)
        self.fails(19, "missing", "loss", "blobs", **rules)
        self.fails(315, "missing", "loss", "blobs", repair="everyone",
                   **rules)
        seen = self.holds("loss", "blobs", repair="everyone", names="held",
                          **rules)
        self.assertGreater(seen["repaired blobs"], 100)
        # Repairing now and then needs no request, and only named blobs.
        ends, _, _ = count(400, ("loss", "blobs"), repair="regular",
                           names="current", **RULES, **rules)
        self.assertEqual(ends["missing"] + ends["gone"], 0)

    def test_eviction(self):
        self.fails(18, "gone", *OLD, adopt=True)
        self.holds(*OLD, adopt=True, evict="pending")
        rules = dict(adopt=True, repair="everyone", names="held")
        self.fails(7, "gone", *OLD, "loss", "blobs", evict="pending",
                   **rules)
        self.holds(*OLD, "loss", "blobs", evict="head", **rules)

    def test_collection(self):
        rules = dict(adopt=True, evict="head")
        self.fails(512, "gone", "gc", **rules)
        self.fails(8880, "gone", "gc", collect="own", **rules)
        # A device that has no status yet still shows an old version.
        self.fails(8432, "missing", "gc", collect="keep", **rules)
        for early in True, "directory":
            self.holds("gc", "join", "copy", "wait", collect="keep",
                       early=early, **rules)
            seen = self.holds("gc", collect="keep", early=early, **rules)
            self.assertGreater(seen["collected for good"], 0)
        # A retired device comes back with a copy by hash.
        self.fails(138, "gone", "gc", "retire", "rebuild", collect="keep",
                   early=True, **rules)

    def test_collection_and_a_slow_clock(self):
        """A device joins after the collection. Its clock holds back the
        change that replaced the version, so the version is current."""
        w = BlobWorld(random.Random(0), {
            **test_protocol.OPTIONS, **RULES, "adopt": True,
            "early": True, "collect": "keep", "faults": ("gc", "wait")})
        w.calm = True

        def sync(*devices):
            for _ in range(8):
                for d in devices:
                    w.acting = d
                    for step in test_protocol.engine(w, d):
                        if step == "idle":
                            break
                    w.acting = None

        def write(d, op):
            d.last += 1
            d.op[d.id, d.last] = op
            d.apply(d.id, d.last, op)
            return d.id, d.last

        mac = BlobDevice(w, True)
        mac.behind = mac.pins = False
        sync(mac)
        w.blob_of[1] = 1
        mac.blobs.add(1)
        old = write(mac, Op(1, frozenset()))
        sync(mac)
        write(mac, Op(None, frozenset({old}), True, 1))
        sync(mac)
        for _ in collect(w, mac):
            pass
        sync(mac)
        mac.blobs.clear()
        self.assertEqual((w.bucket.blobs, mac.kept), (set(), {}))
        phone = BlobDevice(w, False)
        phone.behind = True
        sync(phone)
        self.assertEqual(shown(phone), {1})
        # The hash is current here, so a command may copy it.
        w.blob_of[2] = 1
        write(phone, Op(2, frozenset()))
        phone.behind = False
        sync(phone, mac)
        self.assertEqual(shown(mac), {2})
        self.assertEqual(w.bucket.blobs | mac.blobs | phone.blobs, set())


if __name__ == "__main__":
    unittest.main()
