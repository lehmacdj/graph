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
  patient with "keep", a device that lacks own operations that were lost
          renumbers nothing either. Its later operations wait until
          someone restores what is missing
  watch   with "keep", a device goes on repairing the statuses of the
          ids that it gave up, or that were retired
  pending a log export holds the device's own pending operations too
  flush   when commits reach stable storage
    cut       before an upload, as the text says
    edits     also after every edit
    never
  known   a restore's head also counts operations in the bucket through
          the last head that the restorer read, or the "highest" one.
          With "all" it counts whatever the bucket holds without a gap,
          also of ids that the restorer doesn't know
  partial a device without a complete log can restore too
  prune   which tombstones a device forgets once the add can't come again
    own       all but those of its own pending operations, as the text says
    kept      it also keeps those of pending operations under earlier ids
    all       a control. None is a control that forgets nothing
  live    a restore publishes an id that it doesn't know as live, and
          not as retired
  waiting a restore also uploads and counts the changes that wait on the
          restoring device
  compare when it takes a new id, a device renumbers at once from the
          first difference between its changes and the bucket on.
          "patient" includes this
  clean   a device that lacks own operations that were lost deletes its
          segments above the head of the old id before it renumbers
  invalid what a device does with an own operation that it finds invalid
          before it uploads it
    send      it uploads it as it is, and rebuilds its own tables without
              the effect. Every reader applies it as nothing
    renumber  it drops it, and what follows goes to a new id
    stop      it uploads nothing from there on
  unread  whether a device uploads own operations that its program can't
          read since a downgrade ("send"), or stops before them ("wait")
  restores  who restores at the end after losses: "all", "first" or "none"
  rebuild "catch up" is the rebuild of the text. It goes back to an
          earlier point and catches up by the ordinary rules, from the rows
          that the device kept and from the bucket. An interrupted one goes
          on. It refuses, or asks, if the bucket went back. "again" is the
          older rule that most of the counts were made with. It uses no
          rows of other devices, and begins again after an interruption
  limited a control for "catch up": the rebuild reads the device's own
          changes only through the head of its status, like any others
  give    how the command that gives up on lost changes renumbers what
          waits behind them, for the fault "give up"
    moved     only the renumbered changes are rewritten. Each removes
              what it made under the old id, and its own new tag if the
              old one is dead here
    half      as "moved", but the new tag stays
    plain     as "moved", but nothing removes the old tag
    stay      as "moved", but the old id stays among those that wait
  histories  readers and compaction stop where two segments disagree, and
          a device whose announced changes differ from the bucket keeps
          its id
  first   while changes wait under an earlier id, the device compares them
          with the bucket before it applies any change of that id
  needed  a device that renumbers a change that is dead there rebuilds
    kept      the mark survives a crash, and only the start of a later
              rebuild deletes it, as the text says
    memory    a control: a crash forgets the mark
    end       a control: the end of a rebuild deletes it too
  own     a restore covers the device's own changes through
          `uploaded_seq` too
  beside  a device can restore from an export while its rebuild waits
          for own changes that were lost
  drop    with "keep" and without "patient", a change that is renumbered
          behind a lost one also removes itself under the old id.

Faults: "damage" is for a bug that damages the tables before each rebuild
that the user starts, with the rule "catch up". "retire" is for retiring any device but the first, "loss" for the
bucket losing segments and statuses that the first device knows, and
"fall" for losing statuses whose head it doesn't know yet. After those
the user restores from the first device, and at the end from every device
that keeps the full log. "rebuild" is for the user rebuilding any device.
"copy" is for copying a database file, which the copy marker always
catches, except with "unnoticed", where it never does. "power" makes the
original of such a copy lose an edit that the copy holds. "disk" is for
restoring a whole disk from a backup, which takes a device back to an
older state without a copy, and the marker still matches. "outage" is a
power failure, which undoes the commits of one device since its last
flush, or some of them. "prune" is for devices that forget old
tombstones. "data" makes some removals add something too, as a new
version of a node's data does. "invalid" makes programs write
invalid operations. "wait" makes some changes wait on some devices, for the clock or an upgrade, until the end or an earlier moment.
"give up" is for the user having waiting changes sent under the
current id, on a device that found a gap before them.
"export" is for exporting logs, and for restoring the bucket from an
export on any device. "backup" is for copying the bucket's objects, and
for copying them back over newer ones later. With "gone", some devices
never come back at the end. The others must then agree, and show all that
was ever announced.
Every device restarts before the end.

Choices where the text is open: a retired device finishes its rebuild
before it rejoins.

Left out: timestamps, keys, the directory, paging, and sizes.
test_merging.py merges graphs, test_blobs.py adds blobs, and
test_without_restores.py looks before anyone restores. Blocks are powers of 4.
"""

import copy
import random
import unittest
from collections import Counter, namedtuple

BLOCK = 4
OPTIONS = {"rejoin": "uploaded", "known": False, "tombstones": True,
           "captured": False, "flush": "cut", "ends": False, "fence": False,
           "drop": False, "give": "moved", "live": False, "compare": False,
           "waiting": False, "restores": "all", "invalid": "send",
           "unread": "send", "clean": False,
           "prune": "own", "rebuild": "again", "limited": False,
           "pending": False, "patient": False, "watch": False, "partial": False,
           "histories": False, "first": False, "needed": None, "own": False,
           "beside": False,
           "faults": ()}
# fact is None for a removal. Some readers can't apply an `ahead` one yet.
# gone is for the test only: the fact that a removal was meant to remove.
# A program with a bug wrote a `bad` one. It applies as nothing.
# n tells two edits apart, as their timestamps do.
Op = namedtuple("Op", "fact kills ahead gone bad n",
                defaults=(False, None, False, 0))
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
        self.announced = {}  # Everything that readers could ever get.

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
        self.announced.update({
            (dev, s): op for seg in self.segs.get(dev, ())
            if seg.hi <= head for s, op in seg.items()})
        return self.version


def conflict(segs, after=0):
    """The first seq to which two segments give different operations"""
    held, bad = {}, []
    for seg in segs:
        for s, op in seg.items():
            if s > after and held.setdefault(s, op) != op:
                bad.append(s)
    return min(bad, default=None)


class Device:
    """What survives a crash."""

    def __init__(self, world, full):
        self.world, self.full = world, full
        self.op, self.vv, self.facts, self.dead = {}, {}, {}, set()
        self.last = 0  # `next_seq` - 1, which a rebuild keeps.
        self.rebuilding = True  # A new device starts from a snapshot.
        # The source once the tables are empty, and `rebuild_ready`
        self.rebuild_source, self.ready = None, False
        self.redo = False  # A rebuild that the engine wants.
        self.needed = False  # `rebuild_needed`
        self.uploaded, self.seen = 0, None
        self.retired = self.repaired = False
        self.rejoin = self.restore = False
        self.source = None  # The export to restore from.
        self.retire_old = None
        self.gap = False  # It lacks own operations that were lost.
        self.copied = False  # The copy marker doesn't match.
        self.captured = None  # What a user saw before acting on it.
        self.blob_repair = False  # It uploads blobs that the bucket lacks.
        self.invalid = set()  # Own operations that it found invalid.
        self.before = None  # The state without an edit not yet durable.
        # States that a power failure can bring back, oldest first.
        self.journal = []
        self.owed = {}  # Old id: the last seq to publish as history.
        self.announced = {}  # Old id: `uploaded_seq` when it was given up.
        self.stuck = set()  # Old ids whose changes wait behind a gap.
        self.give_up = False  # The user sends them under the current id.
        self.sent = {}  # Old id: the last seq that it announced.
        self.table = {}  # The last status read of every device.
        self.heads = {}  # The highest head read of every device.
        self.deferred = {}
        # Its clock is slow, or its program is old.
        self.behind = "wait" in world.options["faults"] and \
            world.rng.random() < 0.5
        self.id = world.new_id()

    def read(self, statuses):
        self.table.update(statuses)
        for dev, status in statuses.items():
            self.heads[dev] = max(status.head, self.heads.get(dev, 0))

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
        self.owed[old] = seq - 1
        if self.world.options["needed"] and any(
                k in self.dead and self.op[k].fact is not None
                for k in moved.values()):
            self.needed = True
            self.world.seen["rebuilds needed"] += 1
        if self.rebuilding and self.catches_up():
            # The new id has nothing yet, and what is applied comes first.
            applied = self.vv.get(old, 0)
            self.vv[old] = min(applied, seq - 1)
            self.vv[self.id] = sum(s <= applied for _, s in moved)
        else:
            self.vv[old] = seq - 1
            self.vv[self.id] = self.last
        self.world.seen["splits"] += 1

    def renumber(self, old, missing, head):
        """The user gives up on a lost change. What waits behind it goes
        to the current id. What was announced keeps its id."""
        how, last = self.world.options["give"], self.owed[old]
        floor = max(head, self.announced.get(old, 0), self.heads.get(old, 0))
        waits = [s for dev, s in sorted(self.op)
                 if dev == old and floor < s <= last]
        behind = [s for s in waits if s > missing]
        moved = {(old, s): (self.id, self.last + i + 1)
                 for i, s in enumerate(behind)}
        if how == "stay":
            self.owed[old] = min(behind, default=last + 1) - 1
        elif any(s < missing for s in waits):
            self.owed[old] = missing - 1
        else:
            del self.owed[old]
        if not moved:
            return
        fix = lambda ts: frozenset(moved.get(t, t) for t in ts)
        self.op = {moved.get(k, k): o._replace(kills=fix(o.kills))
                   if k in moved else o for k, o in self.op.items()}
        self.facts = {moved.get(t, t): f for t, f in self.facts.items()}
        self.dead = set(fix(self.dead))
        for t, k in moved.items():
            if how != "plain":
                own = {t, k} if k in self.dead and how != "half" else {t}
                self.dead.add(t)
                self.op[k] = self.op[k]._replace(
                    kills=self.op[k].kills | own)
        self.last += len(moved)
        self.vv[old] = min(behind) - 1
        self.vv[self.id] = self.last
        self.world.seen["gave up"] += len(moved)

    def rename(self, moved):
        if self.behind and any(self.op[k].ahead for k in moved):
            self.world.seen["rewrote what it can't read"] += 1
        # Only a change that adds something creates a tag. Another device's
        # change may have the tag that a renumbered removal would have.
        tags = {k: n for k, n in moved.items()
                if self.op[k].fact is not None}
        fix = lambda ts: frozenset(tags.get(t, t) for t in ts)
        self.op = {moved.get(k, k): o._replace(kills=fix(o.kills))
                   if k in moved else o for k, o in self.op.items()}
        self.facts = {tags.get(t, t): f for t, f in self.facts.items()}
        self.dead = set(fix(self.dead))

    def prune(self):
        """Forgets the tombstones of changes that can't be applied again.
        It keeps those that a new id may still renumber."""
        def pending(dev, s):
            if self.world.options["prune"] == "all":
                return False
            if self.world.options["prune"] == "own":
                return dev == self.id and s > self.uploaded
            return dev == self.id and s > self.uploaded or \
                s <= self.owed.get(dev, 0) and (dev, s) in self.op
        before = len(self.dead)
        self.dead = {(dev, s) for dev, s in self.dead
                     if s > self.vv.get(dev, 0) or pending(dev, s)}
        self.world.seen["pruned"] += before - len(self.dead)

    def has_log(self):
        return self.full and all(
            (dev, s) in self.op
            for dev, v in self.vv.items() for s in range(1, v + 1))

    def complete(self):
        return self.has_log() and not self.rebuilding

    def catches_up(self):
        return self.world.options["rebuild"] == "catch up"

    def mine(self):
        """The ids whose changes this device sends, and their last seqs"""
        return {**self.owed, self.id: self.last}

    def advance(self, dev):
        """Applies the changes that the device holds, in `op` or in
        `deferred`, and may apply."""
        mine = self.mine()
        while True:
            s = self.vv.get(dev, 0) + 1
            op = self.op.get((dev, s), self.deferred.get((dev, s)))
            head = self.table[dev].head if dev in self.table else 0
            if op is None or s > max(head, mine.get(dev, 0)):
                return
            if op.ahead and self.behind:
                return
            if self.rebuilding and (dev, s) in self.op and \
                    dev not in mine:
                self.world.seen["applied kept rows"] += 1
            if self.full:
                self.op[dev, s] = op
            self.apply(dev, s, op)
            if not self.full and dev == self.id and s <= self.uploaded:
                self.op.pop((dev, s), None)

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
            if "data" in self.world.options["faults"] and \
                    rng.random() < 0.6:
                # A new version of a node's data replaces the last one.
                self.world.facts += 1
                self.world.added.add(self.world.facts)
                op = op._replace(fact=self.world.facts)
        else:
            self.world.facts += 1
            self.world.added.add(self.world.facts)
            op = Op(self.world.facts, frozenset())
        if "wait" in self.world.options["faults"] and rng.random() < 0.2:
            op = op._replace(ahead=True)
        self.world.edits += 1
        op = op._replace(n=self.world.edits)
        self.last += 1
        # The program that writes an invalid operation doesn't notice.
        self.apply(self.id, self.last, op)
        if "invalid" in self.world.options["faults"] and rng.random() < 0.05:
            op = op._replace(bad=True)
        self.op[self.id, self.last] = op

    def apply(self, dev, seq, op):
        if seq != self.vv.get(dev, 0) + 1:
            raise Broken("applied out of order", dev, seq)
        if op.bad:
            op = Op(None, frozenset())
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
        if self.catches_up():
            # A held row comes first, and no unreadable change applies.
            if (dev, seq) in self.op:
                if seq == v + 1:
                    self.advance(dev)
                return
            op = self.deferred.get((dev, seq), op)
        if seq > v + 1 or op.ahead and self.behind and (
                dev != self.id or self.catches_up()):
            if (dev, seq) not in self.deferred:
                self.world.seen["deferred"] += 1
            self.deferred[dev, seq] = op
            return
        if self.full:
            self.op[dev, seq] = op
        self.apply(dev, seq, op)

    def retry(self):
        if self.catches_up():
            self.deferred = {k: op for k, op in self.deferred.items()
                             if k[1] > self.vv.get(k[0], 0)}
            for dev in sorted({*self.table, *self.owed, self.id}):
                self.advance(dev)
            return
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

    def new_identity(self, boundary, retire_old=False, differs=None):
        """Taking a new identity"""
        self.world.seen["new ids"] += 1
        self.before = None
        old, new = self.id, self.world.new_id()
        applied = self.vv.get(old, 0) if self.rebuilding and \
            self.catches_up() else None
        if applied is not None:
            self.world.seen["new ids during a rebuild"] += 1
        if self.world.options["rejoin"] == "keep" and (
                not self.gap or self.world.options["patient"]):
            if self.last:
                self.owed[old] = self.last
                self.announced[old] = self.uploaded
            boundary = max(self.last, self.vv.get(old, 0))
            retire_old = False
        self.copied = self.gap = False
        moved = {(old, s): (new, i + 1)
                 for i, s in enumerate(self.own(boundary))}
        self.rename(moved)
        if self.world.options["drop"]:
            # A renumbered change also removes itself under the old id.
            # From a conflict on, that id belongs to another change.
            for t, k in moved.items():
                if differs is None or t[1] < differs:
                    # What is gone here has to go everywhere.
                    own = {t, k} if k in self.dead else {t}
                    self.dead.add(t)
                    self.op[k] = self.op[k]._replace(
                        kills=self.op[k].kills | own)
        self.vv[old] = boundary
        if moved:
            self.vv[new] = len(moved)
        if applied is not None:
            self.vv[old] = min(boundary, applied)
            self.vv[new] = sum(s <= applied for _, s in moved)
        self.last = len(moved)
        self.id, self.uploaded, self.seen = new, 0, None
        self.retired = self.repaired = self.rejoin = False
        if retire_old:
            self.retire_old = old


class World:
    bucket_kind = Bucket

    def __init__(self, rng, options):
        self.rng, self.options = rng, options
        self.bucket, self.late, self.ids = self.bucket_kind(), [], 0
        self.facts, self.added, self.removed = 0, set(), set()
        self.calm, self.trace = False, []
        self.lost_retired = set()
        self.seen = Counter()

    edits = 0  # Every edit is an operation of its own.

    def new_id(self):
        self.ids += 1
        return self.ids

    # What test_blobs.py adds to the engines
    def before_segment(self, d, ops):
        yield from ()

    def before_counting(self, d, ops):
        """Before a device counts operations as announced"""
        yield from ()

    def history(self, d):
        """An upload of history. True if discovery has to wait for it."""
        return False
        yield

    def log_only(self, d):
        """Whether a rebuild may use nothing but the device's own log"""
        return False

    def after_sync(self, d):
        yield from ()

    def shared_ids(self):
        """Can two databases write one id, or one write a seq again?"""
        return "power" in self.options["faults"] or bool(
            {"unnoticed", "disk"} & set(self.options["faults"])) or \
            {"copy", "outage"} <= set(self.options["faults"])

    def shuffled(self, things):
        return self.rng.sample(sorted(things), len(things))

    def request(self, write, *args):
        """One request. Writes can fail in every way a client can see."""
        r = self.rng.random()
        if not self.calm and write.__name__ in ("put", "put_status",
                                                "put_blob"):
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


def send(w, d, dev, log, seqs, history=False):
    for run in cuts(seqs, w.rng, history):
        ops = tuple(log[dev, s] for s in run)
        yield from w.before_segment(d, ops)
        yield
        w.request(w.bucket.put, Seg(dev, run[0], ops))


def held_back(w, d, dev, seqs):
    """The own operations that may go up. Under "stop", an invalid one
    stops its device. Under "wait", so does one that the program can't
    read since a downgrade."""
    for i, s in enumerate(seqs):
        op = d.op[dev, s]
        if op.bad and (dev, s) not in d.invalid or \
                op.ahead and d.behind and w.options["unread"] == "wait":
            return seqs[:i]
    return seqs


def handle_invalid(w, d):
    """Unknown and invalid operations: checks before uploading. "send"
    uploads an invalid own operation as it is, since every reader applies
    it as nothing, and rebuilds the tables of its writer. "renumber"
    drops it and gives what follows to a new id. This comes before the
    own-remote check, which may count what a copy has uploaded."""
    if w.options["invalid"] == "stop":
        return False
    for (dev, s), op in sorted(d.op.items(), key=lambda i: i[0]):
        if not op.bad or (dev, s) in d.invalid or not (
                dev == d.id and s > d.uploaded or
                s <= d.owed.get(dev, 0)):
            continue
        yield
        w.seen["invalid"] += 1
        if w.options["invalid"] == "send":
            d.invalid.add((dev, s))
        else:
            if dev == d.id:
                d.new_identity(d.uploaded)
                if (dev, s) not in d.op:
                    return True  # It was renumbered, and comes up again.
            del d.op[dev, s]
            d.split(dev, s)
        if d.catches_up():
            d.redo = True
        else:
            d.rebuilding = True
        return True
    return False


def leave(w, d, boundary):
    """Takes a new id. If nothing but a conflict renumbers, it compares
    what it holds with the bucket in the same transaction, and what
    follows the first difference goes to the new id at once."""
    segs, old = w.bucket.list(d.id), d.id
    if d.gap and w.options["clean"]:
        for seg in segs:
            if seg.lo > boundary:
                yield
                w.request(w.bucket.delete, seg)
    yield
    differ = [s for seg in segs for s, op in seg.items()
              if d.op.get((old, s), op) != op]
    d.new_identity(boundary, differs=min(differ, default=None))
    if differ and old in d.owed and (
            w.options["patient"] or w.options["compare"]):
        d.split(old, min(differ))


def own_check(w, d):
    """The own-remote check, lost own operations, and what follows a
    refused status write. Returns False if the device is retired."""
    b = w.bucket
    yield
    status = b.status.get(d.id)
    if status and status.retired:
        d.retired = True
        d.read({d.id: status})
        return False
    yield
    segs = b.list(d.id, 0 if d.full else max(d.uploaded - 1, 0))
    if w.options["patient"] or w.options["compare"]:
        # A conflict renumbers what follows before anything is applied.
        differ = [s for seg in segs for s, op in seg.items()
                  if (s > d.uploaded or not w.options["histories"]) and
                  d.op.get((d.id, s), op) != op]
        if differ:
            if not w.shared_ids() and not d.copied:
                raise Broken("a conflict", d.id, min(differ))
            yield from leave(w, d, d.uploaded)
            return True
    held = {}
    for seg in segs:
        for s, op in seg.items():
            if held.setdefault(s, op) != op and (
                    s > d.uploaded or not w.options["histories"]):
                if not w.shared_ids() and not d.copied:
                    raise Broken("two operations", d.id, s)
                yield
                d.new_identity(d.uploaded)
                return True
    for s, op in held.items():
        mine = d.op.get((d.id, s))
        if mine != op and (s > d.uploaded or
                           mine and not w.options["histories"]):
            if not w.shared_ids() and not d.copied:
                raise Broken("took itself for a copy", d.id, s)
            yield from leave(w, d, d.uploaded)
            return True
    if status and status.head >= d.next():
        if not w.shared_ids() and not d.copied:
            raise Broken("took itself for a copy", d.id, status)
        yield from leave(w, d, d.uploaded)
        return True
    if d.rebuilding and d.catches_up():
        return True  # Then it only looks for a copy.
    need = range(1, d.uploaded + 1) if d.full else \
        [d.uploaded] if d.uploaded else []
    top = max(status.head if status else 0, d.uploaded)
    lost = [s for s in need if s not in held]
    lost += [s for s in range(d.uploaded + 1, top + 1) if s not in held]
    if any((d.id, s) not in d.op for s in lost):
        boundary = d.uploaded
        if w.options["rejoin"] != "uploaded" and status:
            boundary = top
        if w.options["patient"]:
            yield from leave(w, d, boundary)
            return True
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
    yield from send(w, d, d.id, d.op, lost, history=True)
    d.blob_repair |= bool(lost)
    while top + 1 in held:
        top += 1
    yield from w.before_counting(d, [
        d.op[d.id, s] for s in d.own(d.uploaded) if s <= top])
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
    pending = held_back(w, d, d.id, d.own(d.uploaded))
    if not pending:
        return
    d.flush()
    if d.seen is None:
        yield
        d.seen = w.request(w.bucket.put_status, d.id, 0, False, None)
    end = pending[-1]
    yield from send(w, d, d.id, d.op, pending)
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
    d.read(statuses)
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
        if d.vv.get(dev, 0) >= status.head:
            break
        yield
        if w.options["first"] and dev in d.owed:
            differ = [s for seg in b.list(dev) for s, op in seg.items()
                      if s <= d.owed[dev] and d.op.get((dev, s), op) != op]
            if differ:
                w.seen["compared first"] += 1
                d.split(dev, min(differ))
        v = d.vv.get(dev, 0)
        listed = b.list(dev, v)
        use = [s for s in listed if s.hi <= status.head]
        stop = conflict(use, v) if w.options["histories"] else None
        if stop:
            w.seen["readers that stopped"] += 1
            if stop == v + 1:
                break
        if use and all((dev, q) in d.deferred or q <= v or
                       d.catches_up() and (dev, q) in d.op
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
            if d.catches_up():
                d.read({dev: again})
            continue
        for seg in use:
            yield
            if seg not in b.segs[dev]:
                break  # 404
            yield
            for s, op in seg.items():
                if not stop or s < stop:
                    d.receive(dev, s, op)
            d.retry()


def may_rebuild(w, d):
    """What a rebuild asks before it empties the tables. `source` is the
    device's own log, a snapshot, or the remote's segments alone."""
    own = d.mine()
    if not d.vv and not d.last:
        return "snapshot"  # A new device
    only = w.log_only(d)
    if d.has_log() and (only or not (d.vv and w.rng.random() < 0.2)):
        # The heads last read count, so it needs no network.
        if any(op.ahead and d.behind for op in d.op.values()) or any(
                v > (d.table[dev].head if dev in d.table else 0)
                for dev, v in d.vv.items() if dev not in own):
            return None
        return "log"
    if only:
        return None
    if d.vv:
        head = w.bucket.status[d.id].head if d.id in w.bucket.status else 0
        if head < d.uploaded and not all(
                (d.id, s) in d.op for s in range(head + 1, d.uploaded + 1)):
            return None  # It couldn't finish.
        if any(v > (w.bucket.status[dev].head
                    if dev in w.bucket.status else 0)
               for dev, v in d.vv.items() if dev not in own):
            if w.rng.random() < 0.5:
                return None
            w.seen["confirmed rebuilds"] += 1
        if w.rng.random() < 0.3:
            return "remote"
    return "snapshot"


def catch_up(w, d):
    """Rebuilding: ordinary catching up from an earlier point"""
    b = w.bucket
    yield
    if not d.rebuild_source:
        source = may_rebuild(w, d)
        if not source:
            w.seen["refused rebuilds"] += 1
            d.rebuilding = False
            return
        d.rebuild_source = source
        d.needed = False
        d.facts, d.dead, d.vv = {}, set(), {}
        d.ready = source == "log"
        w.seen["rebuilds from the " + source] += 1
    elif d.ready:
        w.seen["resumed rebuilds"] += 1
    if d.rebuild_source != "log":
        yield
        d.read(b.status)
    if not d.ready:
        yield
        d.facts, d.dead, d.vv = {}, set(), {}
        yield
        usable = [s for s in b.snapshots if all(
            dev in d.table and v <= d.table[dev].head for dev, v in s.vector)]
        if d.rebuild_source == "remote":
            for dev, status in w.shuffled(d.table.items()):
                if dev in d.mine():
                    continue
                yield
                for seg in b.list(dev):
                    for s, op in seg.items() if seg.hi <= status.head else ():
                        for rows in d.op, d.deferred:
                            if rows.get((dev, s), op) != op:
                                rows[dev, s] = op
                                w.seen["replaced rows"] += 1
        elif usable:
            best = max(usable, key=lambda s: sum(v for _, v in s.vector))
            for _ in range(2):  # Tombstones and rows, then the rest.
                yield
                d.facts, d.dead = dict(best.facts), set(best.dead)
            d.vv = dict(best.vector)
            covered = lambda k: k[1] <= d.vv.get(k[0], 0)
            if d.full:
                d.op = {**{k: op for k, op in d.deferred.items()
                           if covered(k)}, **d.op}
            else:
                d.op = {k: op for k, op in d.op.items()
                        if not covered(k) or k[0] in d.owed or
                        k[0] == d.id and k[1] > d.uploaded}
            d.last = max(d.last, d.vv.get(d.id, 0))
            w.seen["loads"] += 1
        d.ready = True
    yield
    d.retry()
    if d.rebuild_source != "log":
        for dev, last in sorted(d.mine().items()):
            # No head limits its own changes. A restored one can be too low
            # to reach them, and a rebuilding device can't raise it.
            yield
            mine = b.list(dev, d.vv.get(dev, 0))
            stop = conflict(mine, d.vv.get(dev, 0)) \
                if w.options["histories"] else None
            for seg in mine:
                for s, op in seg.items():
                    if stop and s >= stop:
                        continue
                    if s <= (d.uploaded if dev == d.id else last) and \
                            not w.options["limited"]:
                        d.receive(dev, s, op)
        for dev, status in w.shuffled(d.table.items()):
            if dev == d.id and not w.options["limited"]:
                continue  # A copy may have raised its head.
            yield from fetch(w, d, dev, status)
    yield
    d.retry()
    if any(d.vv.get(dev, 0) < last for dev, last in d.mine().items()):
        w.seen["rebuilds that wait"] += 1
        raise Refused  # For a restore, or an upgrade.
    d.rebuilding = d.ready = d.redo = False
    if w.options["needed"] == "end":
        d.needed = False
    d.rebuild_source = None
    w.seen["rebuilds"] += 1


def rebuild(w, d):
    """Starting from a snapshot. A restart begins again from step 1."""
    if d.catches_up():
        yield from catch_up(w, d)
        return
    b = w.bucket
    yield
    d.facts, d.dead, d.vv = {}, set(), {}
    yield
    d.read(b.status)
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
            covered = sorted(k for k in d.op if k[1] <= d.vv.get(k[0], 0))
            yield from w.before_counting(d, [d.op[k] for k in covered])
            for k in covered:
                d.op.pop(k, None)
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
           for dev, v in vector.items() for s in range(1, v + 1)
           if not d.op[dev, s].bad]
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
    for old, last in sorted(d.sent.items()):
        yield
        status = b.status.get(old)
        if not status or status.head < last:
            # The bucket lost what was announced.
            d.owed[old] = last
            del d.sent[old]
    for old, last in sorted(d.owed.items()):
        yield
        status = b.status.get(old)
        there = [item for seg in b.list(old) for item in seg.items()]
        differ = [s for s, op in there
                  if s <= last and d.op.get((old, s), op) != op]
        if differ:
            d.split(old, min(differ))
            continue
        # A merged block may go on beyond `last`, up to the head.
        through = max(last, status.head if status else 0)
        held = {s for seg in b.list(old) if seg.hi <= through
                for s, _ in seg.items()}
        d.flush()
        yield from send(w, d, old, d.op, held_back(w, d, old, sorted(
            s for dev, s in d.op
            if dev == old and s <= last and s not in held)), True)
        yield
        there = [item for seg in b.list(old) for item in seg.items()]
        if any(d.op.get((old, s), op) != op for s, op in there if s <= last):
            continue  # Another copy uploaded meanwhile. It checks again.
        # Readers skip a segment that ends above the head.
        held = {s for seg in b.list(old) if seg.hi <= through
                for s, _ in seg.items()}
        lacks = [s for s in range(1, last + 1) if s not in held]
        if lacks:
            # A gap. It waits for a restore, or for the user to give up.
            d.stuck.add(old)
            if d.give_up and not (d.rebuilding or d.redo):
                yield
                d.renumber(old, lacks[0], status.head if status else 0)
                d.flush()
                d.give_up = False
                d.stuck.discard(old)
            continue
        d.stuck.discard(old)
        yield from w.before_counting(d, [
            op for (dev, s), op in d.op.items() if dev == old and s <= last])
        if not status or status.head < last:
            known = d.table.get(old)
            yield
            w.request(b.put_status, old, last,
                      bool((status or known) and
                           (status or known).retired),
                      status.version if status else None)
        yield
        del d.owed[old]
        if w.options["watch"]:
            d.sent[old] = last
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
    if w.options["histories"] and conflict(opened):
        return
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
    """Restoring a remote, from the full log or from a log export"""
    b, source = w.bucket, d.source or {}
    log = {**source, **d.op}
    if w.options["waiting"]:
        log = {**d.deferred, **log}
    devs = {k[0] for k in log} | set(d.table)
    if w.options["known"] == "all":
        devs |= {dev for dev in b.segs if b.segs[dev]}
    for dev in sorted(devs):
        if dev == d.id and not w.options["own"]:
            continue  # The own-remote check repairs these.
        yield
        segs = b.list(dev)
        if any(log.get((dev, s), op) != op or
               source.get((dev, s), op) != op or
               d.op.get((dev, s), op) != op
               for seg in segs for s, op in seg.items()) or \
                any(d.op.get(k, op) != op for k, op in source.items()):
            if not w.shared_ids():
                raise Broken("a restore refuses", dev)
            w.seen["refused restores"] += 1
            return
        seqs = sorted(s for k, s in log if k == dev)
        if dev == d.id:
            # The own-remote check and ordinary upload do the rest.
            held = {s for seg in segs for s, _ in seg.items()}
            lost = [s for s in seqs if s <= d.uploaded and s not in held]
            w.seen["own changes restored"] += len(lost)
            yield from send(w, d, dev, log, lost, history=True)
            continue
        own = 0  # The last seq that it holds without a gap.
        while (dev, own + 1) in log:
            own += 1
        ends = w.options["ends"]
        held = {s for seg in segs for s, _ in seg.items()
                if not ends or seg.hi <= own or s > own}
        yield from send(w, d, dev, log,
                        [s for s in seqs if s not in held], history=True)
        # What the last status it read had announced may count too.
        known = 0
        if w.options["known"] == "all":
            known = 10 ** 9
        elif dev in d.table and w.options["known"]:
            known = d.heads[dev] if w.options["known"] == "highest" \
                else d.table[dev].head
        head = 0
        while (dev, head + 1) in log or \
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
            if w.options["known"] == "all":
                # Another restore may have uploaded meanwhile. What two
                # uploads disagree on doesn't count.
                yield
                there = {}
                for s, op in [*((s, op) for (k, s), op in log.items()
                                if k == dev),
                              *(i for g in b.list(dev) for i in g.items())]:
                    there.setdefault(s, set()).add(op)
                head = 0
                while len(there.get(head + 1, ())) == 1:
                    head += 1
            # An export doesn't say whether an id was retired.
            retired = bool(status and status.retired or
                           known and known.retired or
                           (d.source or w.options["known"] == "all") and
                           not status and not known and
                           not w.options["live"])
            if status and status.head >= head and \
                    status.retired == retired:
                break
            yield
            try:
                w.request(b.put_status, dev,
                          max(head, status.head if status else 0),
                          retired, status.version if status else None)
                w.seen["unknown ids"] += not status and not known
                break
            except (Refused, Ambiguous):
                pass


def engine(w, d):
    """Runs until it is stopped or retired."""
    yield
    if d.copied and not (d.rebuilding and d.catches_up()):
        d.new_identity(d.uploaded)
    if d.retired:
        yield from after_retirement(w, d)
        return
    checked = False
    while True:
        try:
            if d.copied and not d.rebuilding:
                # The copy marker is checked once `maintenance` is clear.
                d.new_identity(d.uploaded)
                checked = False
            if d.retire_old:
                yield from retire(w, d.retire_old)
                yield
                d.retire_old = None
            if (yield from handle_invalid(w, d)):
                checked = False
            if not checked:
                if not (yield from own_check(w, d)):
                    yield from after_retirement(w, d)
                    return
                checked = True
            d.rebuilding |= d.redo or d.needed
            if d.rebuilding:
                if d.restore and d.source and w.options["beside"]:
                    yield from restore(w, d)
                    yield
                    d.restore, d.source = False, None
                    w.seen["restores beside a rebuild"] += 1
                yield from rebuild(w, d)
                checked = False
                if d.copied or not (d.redo or d.needed):
                    continue
                # The bucket went back. Discovery goes on, since this waits
                # for a higher head.
            if (yield from w.history(d)):
                yield "idle"
                continue
            if d.restore and (d.source or d.complete() or
                              w.options["partial"]):
                yield from restore(w, d)
                yield
                w.seen["restores from exports"] += bool(d.source)
                d.restore, d.source = False, None
                d.blob_repair = True
                w.seen["restores"] += 1
            checked = yield from discover(w, d)
            if checked:
                yield from publish(w, d)
                yield from upload(w, d)
                yield from w.after_sync(d)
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
            yield from send(w, d, d.id, d.op, [
                s for s in d.own() if s <= head and s not in held], True)
            low = status.head if status else -1
            if low < head and (status or w.options["watch"]):
                yield
                segs, top = w.bucket.list(d.id), max(low, 0)
                # Operations may be missing. Then it stops before them,
                # at the end of a segment.
                for end in range(top + 1, head + 1):
                    held = {s for seg in segs if seg.hi <= end
                            for s, _ in seg.items()}
                    if held.issuperset(range(1, end + 1)):
                        top = end
                if top > low:
                    yield
                    w.request(w.bucket.put_status, d.id, top, True,
                              status.version if status else None)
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
            if w.options["watch"]:
                d.repaired = False
                yield from after_retirement(w, d)
                return
    boundary = d.uploaded
    if w.options["rejoin"] != "uploaded":
        yield
        status = w.bucket.status.get(d.id)
        # The status may be lost by now. Its row in `device` is not.
        for known in (status, d.table.get(d.id)):
            boundary = max(boundary, known.head if known else 0)
    yield from leave(w, d, boundary)


def shown(d):
    return set(d.facts.values())


class Run:
    world, device = World, Device

    def __init__(self, seed, faults=(), **options):
        self.rng = rng = random.Random(seed)
        options["faults"] = faults
        self.w = w = self.world(rng, {**OPTIONS, **options})
        self.faults = faults
        # The first keeps the full log.
        self.devices = [self.device(w, i == 0 or rng.random() < 0.3)
                        for i in range(rng.randint(2, 4))]
        self.engines = {}
        self.jobs, self.exports, self.backups = [], [], []
        self.disks = {}

    def step(self, d):
        if d not in self.engines:
            self.engines[d] = engine(self.w, d)
            if self.w.options["needed"] == "memory":
                d.needed = False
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
        elif "disk" in self.faults and rng.random() < 0.006:
            self.whole_disk(d)
        elif "prune" in self.faults and rng.random() < 0.03:
            if not d.rebuilding and self.w.options["prune"]:
                d.prune()
        elif "give up" in self.faults and d.stuck and rng.random() < 0.1:
            d.give_up = True
        elif "export" in self.faults and rng.random() < 0.012:
            self.export(d)
        elif "backup" in self.faults and rng.random() < 0.006:
            self.copy_back()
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
            if "damage" in self.faults and d.facts and not d.ready:
                # Only a rebuild that ends repairs the tables.
                del d.facts[rng.choice(sorted(d.facts))]
                d.redo = True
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

    def export(self, d):
        """The user exports a log, or restores the bucket from one. A
        restore may also follow the loss of all that the first device
        holds."""
        w, rng = self.w, self.rng
        if rng.random() < 0.5:
            if d.full and d.complete() and not d.rebuilding:
                # Pending changes stay out.
                self.exports.append({
                    (dev, s): op for (dev, s), op in d.op.items()
                    if dev != d.id or s <= d.uploaded or
                    w.options["pending"]})
                w.seen["exports"] += 1
        elif self.exports and not (d.retired or d.rebuilding or d.copied):
            if "loss" in self.faults and rng.random() < 0.3:
                for _ in range(20):
                    self.lose()
            if any(dev in d.table and not d.table[dev].retired
                   for dev in w.lost_retired):
                return
            d.restore, d.source = True, rng.choice(self.exports)

    def whole_disk(self, d):
        if self.rng.random() < 0.6:
            self.disks[id(d)] = d.state()
        elif id(d) in self.disks:
            # Requests of the old state have ended by then.
            while self.w.late:
                self.w.land()
            self.engines.pop(d, None)
            vars(d).update({k: copy.copy(v) for k, v in
                            self.disks[id(d)].items()})
            d.before = None
            d.flush()
            self.w.seen["disks"] += 1

    def copy_back(self):
        """The user copies the objects of the bucket, or copies such a
        copy back over newer objects."""
        b = self.w.bucket
        if self.rng.random() < 0.5:
            self.backups.append((
                {dev: list(v) for dev, v in b.segs.items()},
                dict(b.status)))
        elif self.backups:
            segs, statuses = self.rng.choice(self.backups)
            for seg in [s for v in segs.values() for s in v]:
                b.put(seg)
            # An ETag follows from the content, so the old one is back too.
            b.status.update(statuses)
            self.w.trace.append(("copied back", statuses))
            self.w.seen["copies put back"] += 1
            self.devices[0].restore = self.w.options["restores"] != "none"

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
        if d.copied or d.rebuilding and not d.catches_up():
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
        # Without the marker only the own-remote check can notice.
        twin.copied = "unnoticed" not in self.faults
        twin.rejoin = twin.restore = False
        self.devices.append(twin)

    def lose(self):
        """The bucket loses something that the first device holds."""
        w, keeper = self.w, self.devices[0]
        # What a power failure can still undo doesn't count.
        table, vv = keeper.durable("table"), keeper.durable("vv")
        segs = [s for v in w.bucket.segs.values() for s in v
                if any(all((s.dev, q) in d.durable() for q, _ in s.items())
                       for d in self.devices
                       if d is keeper or d.full and d.id == s.dev and
                       "gone" not in self.faults)]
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
            if w.bucket.status[dev].retired:
                w.lost_retired.add(dev)
            del w.bucket.status[dev]
            w.trace.append(("lost status", dev))
        if w.options["restores"] == "none" or \
                "give up" in self.faults and self.rng.random() < 0.9:
            return  # Nobody restores yet, so changes wait behind gaps.
        keeper.restore = True
        if w.options["partial"]:
            self.rng.choice(self.devices).restore = True

    def kept(self):
        """What must show if the edits that a power failure undid, and
        that nobody else had received, don't count"""
        ops = {op for d in self.devices for op in d.op.values()} | {
            op for segs in self.w.bucket.segs.values()
            for seg in segs for op in seg.ops}
        ops = {op for op in ops if not op.bad}
        return {op.fact for op in ops} - {op.gone for op in ops} - {None}

    def calm_down(self):
        """All faults and commands end, and every device restarts."""
        w = self.w
        while w.late:
            w.land()
        kept = self.kept()
        for job in list(self.jobs):
            for _ in range(500):
                if job in self.jobs:
                    self.run_job(job)
        w.calm = True
        if "gone" in self.faults:
            self.devices = [d for i, d in enumerate(self.devices)
                            if not i or self.rng.random() < 0.6]
            w.seen["gone"] += 1
        # A device repairs its own lost operations when it next starts.
        self.engines.clear()
        self.devices.append(self.device(w, True))
        for d in self.devices:
            d.behind = False
        return kept

    def settle(self, turns=12):
        for turn in range(turns):
            for d in self.devices:
                d.rejoin = d.retired
                for _ in range(600):
                    if self.step(d) == "idle" and not d.retired:
                        break

    def finish(self):
        w = self.w
        kept = self.calm_down()
        if "loss" in self.faults or "backup" in self.faults:
            for i, d in enumerate(self.devices):
                d.restore = w.options["restores"] == "all" and (
                    d.full or w.options["partial"]) or \
                    w.options["restores"] == "first" and not i
        self.settle()
        want = w.added - w.removed
        if {"gone", "disk"} & set(self.faults):
            return self.check_the_rest()
        if {"outage", "invalid"} & set(self.faults):
            want = kept
        for i, d in enumerate(self.devices):
            if shown(d) != want:
                raise Broken("device %d differs" % i, "missing",
                             want - shown(d), "extra", shown(d) - want)
            if d.own(d.uploaded):
                raise Broken("device %d is stuck" % i)

    def check_the_rest(self):
        """For edits that may be gone with a device or its disk. All
        devices that are left must agree, and show the effect of every
        change that was ever announced."""
        ops = set(self.w.bucket.announced.values())
        first = shown(self.devices[0])
        for i, d in enumerate(self.devices):
            if shown(d) != first:
                raise Broken("device %d differs from the first" % i,
                             "missing", first - shown(d),
                             "extra", shown(d) - first)
        gone = {op.gone for op in ops}
        perhaps = {op.gone for d in self.devices for op in d.op.values()}
        want = {op.fact for op in ops} - gone - perhaps - {None}
        if want - first or first & gone:
            raise Broken("the announced part differs", "missing",
                         want - first, "extra", first & gone)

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

    def test_exports(self):
        """Restores from log exports, on any device"""
        self.assertGreater(self.holds("export")["restores from exports"], 0)
        self.fails(145, "extra", "export", "retire")
        self.holds("export", "retire", "rebuild", rejoin="split")
        self.fails(3554, "missing", "export", "retire", "rebuild",
                   rejoin="split", pending=True)
        self.holds("export", "copy", "retire", "rebuild", rejoin="keep",
                   pending=True)

    def test_old_copies_of_the_bucket(self):
        """A copy of the bucket, copied back over newer objects"""
        self.holds("backup", "rebuild")
        self.fails(4306, "missing", "backup", "retire")
        self.fails(10598, "missing", "backup", "retire", rejoin="raise",
                   known=True)
        self.holds("backup", "retire", rejoin="keep", patient=True,
                   watch=True)

    def test_giving_up_on_lost_changes(self):
        """Nobody has the lost change any more, and the user lets the
        device renumber the one behind it, which was removed since."""
        for again in (False, True):
            run = Run(1)
            w = run.w
            w.options.update(rejoin="keep", patient=True)
            w.calm, run.devices = True, []
            d, reader = Device(w, False), Device(w, True)

            def settle(*devices):
                for _ in range(100):
                    for device in devices:
                        run.step(device)

            def write(op):
                d.last += 1
                d.op[d.id, d.last] = op
                d.apply(d.id, d.last, op)

            settle(d)
            write(Op(1, frozenset()))
            settle(d)
            for seg in w.bucket.list(d.id):
                w.bucket.delete(seg)
            run.engines.clear()
            old = d.id
            write(Op(2, frozenset()))
            settle(d)
            self.assertNotEqual(d.id, old)
            self.assertEqual(d.owed, {old: 2})
            write(Op(None, frozenset({(old, 2)}), gone=2))
            settle(d, reader)
            self.assertEqual(shown(reader), set())
            gone = d.id, d.last + 1
            d.split(old, 2)
            if again:
                self.assertIn(gone, d.dead)
                write(Op(None, frozenset({gone}), gone=2))
            settle(d, reader)
            self.assertEqual(d.owed, {old: 1})
            self.assertEqual(shown(reader), set() if again else {2})
            self.assertEqual(shown(d), {1})

    def test_sending_what_waits(self):
        """The command that gives up on lost changes. The old names must
        go, and so must a new one whose edit is already removed here."""
        rules = dict(rejoin="keep", patient=True, flush="edits",
                     known="all", pending=True, live=True, partial=True,
                     rebuild="catch up")
        seen = self.holds("loss", "give up", runs=1500, **rules)
        self.assertGreater(seen["gave up"], 30)
        self.holds(*ALL, "outage", "export", "wait", "give up", runs=800,
                   **rules)
        for how in "half", "plain":
            self.fails(255, "extra", "loss", "give up", give=how, **rules)
        # Someone removed the edit under its old name, after a restore had
        # brought that back and before the new name arrived.
        self.fails(10140, "extra", "loss", "give up", **rules)

    def test_phone_rebuilds_after_giving_up(self):
        """Nobody has the lost change. The old id must stop waiting, or
        the phone's next rebuild waits for good."""
        for how in "moved", "stay":
            w = self.small_world(patient=True, give=how, partial=False,
                                 rebuild="catch up")
            phone, mac = Device(w, False), Device(w, True)
            self.settled(w, phone)
            self.write(phone, 1)
            self.settled(w, phone)
            for seg in w.bucket.list(phone.id):
                w.bucket.delete(seg)
            old = phone.id
            self.write(phone, 2)
            self.settled(w, phone, mac)
            self.assertEqual(phone.stuck, {old})
            phone.give_up = True
            self.settled(w, phone, mac)
            self.assertEqual(shown(mac), {2})
            phone.rebuilding = True
            self.settled(w, phone, mac)
            self.assertEqual(phone.rebuilding, how == "stay")

    def settled(self, w, *devices):
        """Runs the engines in turn, without faults."""
        for _ in range(8):
            for d in devices:
                for step in engine(w, d):
                    if step == "idle":
                        break

    def small_world(self, **options):
        w = World(random.Random(0), {
            **OPTIONS, "rejoin": "keep", "known": "all", "partial": True,
            "flush": "edits", **options})
        w.calm = True
        return w

    def write(self, d, fact, *kills):
        d.last += 1
        d.op[d.id, d.last] = Op(fact, frozenset(kills))
        d.apply(d.id, d.last, d.op[d.id, d.last])
        return d.id, d.last

    def test_waiting_phone_is_lost(self):
        """What waits behind a lost change is lost with its device."""
        for patient in (True, False):
            w = self.small_world(patient=patient, drop=not patient)
            phone, mac = Device(w, False), Device(w, True)
            self.settled(w, phone, mac)
            self.write(phone, 1)
            self.settled(w, phone)
            for seg in w.bucket.list(phone.id):
                w.bucket.delete(seg)
            self.write(phone, 2)
            self.settled(w, phone, mac)
            mac.restore = True
            self.settled(w, mac)
            self.assertEqual(shown(mac), set() if patient else {2})

    def test_unknown_ids_stay_live(self):
        """A restorer that never saw a device's status"""
        for live in (False, True):
            w = self.small_world(live=live)
            phone, mac = Device(w, False), Device(w, True)
            self.settled(w, phone)
            self.write(phone, 1)
            self.settled(w, phone)
            del w.bucket.status[phone.id]
            mac.rebuilding = False
            mac.restore = True
            self.settled(w, mac)
            self.write(phone, 2)
            self.settled(w, phone, mac)
            self.assertEqual(phone.retired, not live)
            self.assertEqual(shown(mac), {1, 2} if live else {1})

    def test_two_restores_at_once(self):
        """Each has half of what the bucket lost."""
        w = self.small_world(live=True)
        phone = Device(w, True)
        self.settled(w, phone)
        self.write(phone, 1)
        self.write(phone, 2)
        self.settled(w, phone)
        first, second = Device(w, True), Device(w, True)
        self.settled(w, first, second)
        del first.op[phone.id, 2], second.op[phone.id, 1]
        for seg in w.bucket.list(phone.id):
            w.bucket.delete(seg)
        del w.bucket.status[phone.id]
        jobs = [restore(w, first), restore(w, second)]
        while jobs:
            for job in list(jobs):
                if next(job, "done") == "done":
                    jobs.remove(job)
        self.assertEqual(w.bucket.status[phone.id].head, 2)

    def test_whole_disks(self):
        """A device goes back to an older state, and nothing notices but
        the own-remote check."""
        rules = dict(rejoin="keep", patient=True, flush="edits",
                     known="all", partial=True)
        self.holds("disk", runs=1500, **rules)
        self.fails(6715, "extra", "disk")

    def test_no_renumbering(self):
        """Every fault at once, with three rules: only a conflict
        renumbers, every edit is flushed, and a restore counts all that
        the bucket holds, so any device can run it."""
        faults = ALL + ("copy", "export", "wait", "outage", "backup")
        rules = dict(rejoin="keep", patient=True, flush="edits",
                     known="all", partial=True, captured=True, pending=True,
                     live=True)
        self.holds(*faults, runs=800, **rules)
        self.holds(*faults, "gone", runs=800, **rules)
        self.holds(*faults, "data", runs=800, **rules)
        self.fails(13729, "extra", *faults, **{
            **rules, "patient": False, "drop": True, "compare": True})
        self.fails(10558, "extra", *faults, **{
            **rules, "patient": False, "compare": True})
        self.fails(8001164, "missing", *faults, "gone", **{
            **rules, "known": True, "partial": False})
        # The rule for restores needs the one for ids.
        self.fails(6173, "extra", *ALL, rejoin="raise", known="all")

    def test_invalid_operations(self):
        """A program with a bug wrote an own operation."""
        rules = dict(rejoin="keep", compare=True, flush="edits",
                     known="all", partial=True, live=True)
        faults = "invalid", "copy", "retire", "rebuild"
        seen = self.holds(*faults, **rules)
        self.assertGreater(seen["invalid"], 100)
        self.fails(449, "extra", *faults, invalid="renumber", **rules)
        failed, _ = survey(100, faults, invalid="stop", **rules)
        self.assertGreater(len(failed), 20)

    def test_operations_after_a_downgrade(self):
        """Its own program can't read some of its pending operations."""
        rules = dict(rejoin="keep", compare=True, flush="edits",
                     known="all", partial=True, live=True)
        faults = "wait", "copy", "retire", "rebuild"
        for unread in "send", "wait":
            seen = self.holds(*faults, unread=unread, **rules)
            self.assertEqual(seen["rewrote what it can't read"], 0)
        _, seen = survey(400, faults)
        self.assertGreater(seen["rewrote what it can't read"], 10)

    def test_pruning(self):
        """Forgetting old tombstones changes nothing."""
        seen = self.holds("prune", "retire", "rebuild", rejoin="head")
        self.assertGreater(seen["pruned"], 1000)
        self.holds(*ALL, "prune", "copy", rejoin="keep", patient=True,
                   known="all", partial=True, live=True)

    def test_rebuilds_that_catch_up(self):
        """The rebuild of the text, with every fault at once"""
        rules = dict(rejoin="keep", patient=True, flush="edits",
                     known="all", partial=True, pending=True, live=True,
                     rebuild="catch up")
        self.holds("rebuild", "copy", "wait", "retire", **rules)
        faults = ALL + ("copy", "export", "wait", "outage", "backup",
                        "damage")
        seen = self.holds(*faults, runs=800, **rules)
        for event in ("applied kept rows", "resumed rebuilds",
                      "new ids during a rebuild", "refused rebuilds",
                      "confirmed rebuilds", "rebuilds that wait"):
            self.assertGreater(seen[event], 0, event)
        self.holds(*faults, "gone", runs=800, **rules)
        self.holds("invalid", "copy", "retire", "rebuild", **{
            **rules, "patient": False, "compare": True})

    def test_rebuild_reads_past_its_own_head(self):
        """A restore writes a phone's head too low while the phone rebuilds.
        Its own announced changes are in the bucket above that head."""
        for limited in (True, False):
            w = self.small_world(rebuild="catch up", limited=limited)
            phone = Device(w, False)
            self.settled(w, phone)
            self.write(phone, 1)
            self.settled(w, phone)
            self.write(phone, 2)
            self.settled(w, phone)
            old = w.bucket.status[phone.id]
            w.bucket.status[phone.id] = old._replace(
                head=1, version=old.version + 1)
            w.bucket.version += 1
            phone.rebuilding, phone.rebuild_source = True, "snapshot"
            self.settled(w, phone)
            self.assertEqual(phone.rebuilding, limited)
            self.assertEqual(w.bucket.status[phone.id].head,
                             1 if limited else 2)
            self.assertEqual(shown(phone), {1} if limited else {1, 2})

    def test_rebuild_beside_a_copy(self):
        """A copy announces a change while the original rebuilds. The
        rebuild applies its own changes only through uploaded_seq. Reading
        through the head gave it the copy's change at its next seq."""
        for seed in 1282, 1474, 5793:
            run = Run(seed, ("copy", "unnoticed"), rejoin="keep",
                      patient=True, flush="edits", known="all", live=True,
                      rebuild="catch up")
            for _ in range(run.rng.randint(50, 900)):
                run.random_step()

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
