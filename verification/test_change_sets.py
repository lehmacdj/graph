#!/usr/bin/env python3
"""A log is a set of changes, named by their hashes.

The results are in docs/storage-sync-verification.md (Changes named by their
hashes).

- A change is named by the hash of its bytes: the device id, the change that
  its database wrote before it, its time, the edit, and random bytes. Here
  the name is a number of its own. A removal names changes.
- A device keeps the set of changes that it has applied, and every change's
  bytes. Nothing is ever renumbered.
- A new device writes nothing, neither edits nor a status, before it has read
  everything that a complete listing shows.
- A change is applied when it arrives, whatever its time. A time that is far
  ahead of the device's clock doesn't move its clock state, and nor does an
  invalid change.
- A segment's name says which positions of its log it fills, and a hash of
  its content. The status says how many positions are announced. Positions
  only serve to find segments. Two segments can fill the same one.
- A device uploads a segment, then writes its status on the condition that
  it hasn't changed. If that is refused, it sends the changes again at the
  next positions. Two databases can share an id for good.
- A reader lists from the position that it has reached. Once a day it lists
  all names, and reads each segment that it hasn't read.
- Merging writes the union of all segments that it opened in a block. It
  deletes one only if another one that is still there holds all of it.
- Each change names the one that its database wrote before it, and the
  status names the last ones of all that its device holds and knows to be
  sent. They only serve to notice what is missing.
- A reader takes each change of a segment that has a name, and skips others.
- Repair, on request: a device uploads every change that it holds and that
  a complete listing lacks, and then writes its status in any case.
Version 1 merges nothing and has no snapshots.

Every job is a generator that yields between requests and transactions. The
scheduler interleaves them, and stops them anywhere. A write can fail, land
late or land without an answer. Listings have two pages.

Options
  random    a change holds random bytes. Off: equal edits have one name
  alone     a reader skips only the change that has no name. Off: it skips
            the whole segment
  all_held  a status names the last of all sent changes that its device
            holds. Off: of those that it sent itself
  merge     devices merge segments
  daily     the daily listing of all names
  contents  merging deletes by contents. Off: by the range of positions
  delete    merging deletes at all
  patient   merging deletes only after each listing has ended that was under
            way when the merged segment was there. Off: at once
  past      merging takes segments above the count too, which a refused
            upload leaves behind
  above     a discovery also reads the listed segments that end above the
            count. Off: it skips them
  snapshots devices can join from a snapshot, and read the log afterwards
  tombstones  a snapshot holds the tombstones of changes that it lacks
  sent      only a device that has sent all its changes builds a snapshot
  quiet     a device that merged its graph into this one sends nothing, and
            writes no status, before its repair knows what the bucket lacks
  holds     a merged segment lists the names of all segments whose changes
            it holds. A reader starts with the largest segments, and counts
            the listed ones as read. Nothing merges a block in which one
            segment holds all the others
  flush     edits are flushed before an upload. Off: never, so that a power
            failure can also undo what was sent, and what came after it
  formats   no device reports a loss while a segment is listed whose format
            it doesn't know
  previous  changes and statuses name what comes before. Off: a joining
            device notices a loss by missing positions alone
  restore   a device writes its status again at once if it is missing. Off:
            with its next changes
  onward    the count of a status written again goes on from the last
            position in a listing of the device's own log, which it reads
            first. Off: from 0
  known     that count is at least the last one that the device has known
            for its own log
  waits     a new device doesn't edit before it has read everything
  opened    only the segments that the device has read count for the last
            position. Off: every name does

Faults
  copy    a copy of a database that nothing notices
  disk    a device goes back to an older state of itself
  power   a copy holds an edit that a power failure then undoes
  segment, status   the bucket loses one
  log     the bucket loses a status and the end of its log
  plant   somebody without the key puts junk under the highest position of a
          log, and deletes its status
  fetch   a segment can't be fetched for the moment
  bucket  an older copy of the bucket replaces it
  wipe    the bucket is empty
  gone    a device disappears for good
  union   a device that synced another graph merges it into this one
  junk    a segment also holds something that has no name
  format  devices with the newer program may write segments of a newer
          format, which the others can't read

Repeat the counts with: python3 verification/test_change_sets.py RUNS
"""
import random
import sys
import unittest
from collections import Counter, namedtuple
from multiprocessing import Pool

Change = namedtuple("Change", "id adds removes previous version blob invalid "
                              "clock")
Segment = namedtuple("Segment", "log first last ids holds junk",
                     defaults=(frozenset(), False))
Status = namedtuple("Status", "version last_ids retired count")
Snapshot = namedtuple("Snapshot", "version applied facts dead missing")
OPTIONS = dict(daily=True, random=True, alone=True, all_held=True,
               previous=True, quiet=True, flush=True, formats=True,
               merge=False, holds=False, delete=True, contents=True,
               patient=False, past=False, above=False,
               snapshots=False, tombstones=True, sent=True, restore=True,
               onward=True, known=True, opened=True, waits=True)
TRUSTED = "copy", "disk", "power", "junk", "union"
LOSSES = "segment", "status", "bucket", "wipe", "gone"


NEWER = 2       # As the junk of a segment: it has a newer format
PLANTED = 3     # Or: it doesn't open with the graph's key
HIGHEST = 2 ** 63 - 1
DRIFT = 5       # A time that is further ahead of a clock is far ahead
YEAR = 10 ** 6  # How far a clock can be wrong


class Device:
    def __init__(self, id, version=2):
        self.id, self.version, self.wrong = id, version, 0
        self.log = {}           # Every change whose bytes it holds
        self.applied, self.facts, self.dead = set(), set(), set()
        self.unsent, self.blobs = set(), set()
        self.previous = None    # The last change that this database wrote
        self.status = None      # Its own, as it last read or wrote it
        self.position, self.read = {}, set()
        self.count = {}         # The last count known of its own log
        self.missing = set()    # Named by others, and never received
        self.gap, self.must_repair = False, False
        self.joining = False    # It hasn't read everything once
        self.clock = 0, 0       # A time, and a counter within it

    def become(self, other):
        for name, value in vars(other).items():
            setattr(self, name, type(value)(value)
                    if isinstance(value, (set, dict)) else value)

    def copy(self):
        twin = Device(None)
        twin.become(self)
        return twin

    def refer(self, ids):
        self.missing |= {i for i in ids if i and i not in self.log and
                         i not in self.applied}

    def reads(self, segment):
        return segment.junk != PLANTED and (
            segment.junk != NEWER or self.version == 2)

    def waits(self, change):
        return change.version > self.version

    def tick(self, now, received=None):
        """The next state of the clock, at a local event or for a time that
        is received"""
        states = [(now, 0)]
        if self.clock[0] <= now + DRIFT:
            states.append((self.clock[0], self.clock[1] + 1))
        if received and received[0] <= now + DRIFT:
            states.append((received[0], received[1] + 1))
        self.clock = max(states)

    def receive(self, change, now, previous=True, own=False):
        self.log[change.id] = change
        self.missing.discard(change.id)
        if previous:
            self.refer([change.previous])
        if change.id in self.applied or self.waits(change):
            return
        self.applied.add(change.id)
        if not change.invalid:
            if not own:
                self.tick(now, change.clock)
            # A tombstone is kept only for what isn't applied yet.
            self.dead |= set(change.removes) - self.applied
            self.facts -= set(change.removes)
            if change.adds and change.id not in self.dead:
                self.facts.add(change.id)
        self.dead.discard(change.id)

    def retry(self, now):
        for i in sorted(set(self.log) - self.applied):
            self.receive(self.log[i], now, False)


class Run:
    def __init__(self, seed, faults=(), **options):
        self.rng, self.faults = random.Random(seed), sorted(faults)
        self.options = {**OPTIONS, **options}
        self.devices = [Device(1), Device(2), Device(3), Device(4, 1)]
        self.ids, self.versions, self.changes = 4, 0, {}
        self.segments, self.statuses, self.blobs = set(), {}, set()
        self.snapshots, self.jobs, self.late, self.calm = [], [], [], False
        self.disks, self.backup = [], None
        self.before = {}        # Devices before an edit that isn't sent yet
        self.destroyed, self.names, self.time = set(), {}, 0
        self.bad = set()
        self.listings = set()   # Those under way
        self.announced = []     # A log, a count, and a change that it covers
        self.seen = Counter()

    def bucket(self):
        return {i for s in self.segments for i in s.ids}

    def held(self):
        return self.bucket().union(*[d.log for d in self.devices])

    def write(self, land):
        """One write: its result, or None without an answer"""
        r = 1 if self.calm else self.rng.random()
        if r < 0.02:
            return None
        if r < 0.04:
            self.late.append(land)
            self.seen["late writes"] += 1
            return None
        result = land()
        return None if r < 0.06 else result

    def fails(self):
        if self.calm or "fetch" not in self.faults or \
                self.rng.random() > 0.1:
            return False
        self.seen["failed fetches"] += 1
        return True

    def name(self, segment):
        """The real name holds a hash of the content."""
        return hash(segment)

    def put(self, segment):
        self.segments.add(segment)
        return True

    def put_status(self, log, status, expected):
        now = self.statuses.get(log)
        if now != expected or now and now.retired:
            return False
        self.statuses[log] = status
        return True

    # What a device does

    def now(self, d):
        return self.time + d.wrong

    def edit(self, d):
        rng = self.rng
        if d.joining and self.options["waits"]:
            return
        if self.options["flush"] or d not in self.before or \
                rng.random() < 0.3:
            self.before[d] = d.copy()
        self.seen["edits while joining"] += d.joining
        removes = tuple(i for i in sorted(d.facts) if rng.random() < 0.3)[:2] \
            if rng.random() < 0.5 else ()
        self.make(d, not removes or rng.random() < 0.4, removes,
                  2 if d.version == 2 and rng.random() < 0.3 else 1,
                  rng.random() < 0.3, rng.random() < 0.05)

    def make(self, d, adds, removes=(), version=1, blob=False,
             invalid=False):
        d.tick(self.now(d))
        edit = d.id, d.previous, d.clock, adds, removes, version, blob, \
            invalid
        i = len(self.changes) + 1
        if not self.options["random"]:
            i = self.names.setdefault(edit, i)
        self.changes[i] = change = Change(
            i, adds, removes, d.previous, version,
            i if blob else None, invalid, d.clock)
        d.receive(change, self.now(d), False, True)
        d.unsent.add(i)
        d.previous = i
        if blob:
            d.blobs.add(i)

    def last_ids(self, d, ids):
        """What the next status names. Never a change that isn't sent."""
        named = set(d.status.last_ids) if d.status else set()
        named |= ids
        if self.options["all_held"]:
            named |= set(d.log) - d.unsent
        return frozenset(named - {self.changes[i].previous for i in named
                                  if i in d.log})

    def read_own(self, d):
        """Reads the own log to its end, before the status is written again.
        Returns its last position, or None if something couldn't be read."""
        if not self.options["onward"]:
            return 0
        names = yield from self.listing(d.id)
        for s in self.in_order(names):
            yield
            if self.name(s) in d.read or not d.reads(s):
                continue
            if s not in self.segments or self.fails():
                return None
            for i in sorted(s.ids):
                d.receive(self.changes[i], self.now(d))
            d.read |= {self.name(s)} | s.holds
        self.seen["own logs read again"] += bool(names)
        return max([s.last for s in names if self.name(s) in d.read or
                    not self.options["opened"]] + [
            d.count.get(d.id, 0) if self.options["known"] else 0])

    def restore(self, d):
        """Writes the own status again if it is missing."""
        if not self.options["restore"] or d.id in self.statuses or (
                d.joining and self.options["waits"]):
            return
        d.status, log = None, d.id
        yield
        count = yield from self.read_own(d)
        if count is None:
            return
        yield
        self.versions += 1
        new = Status(self.versions, self.last_ids(d, set()), False, count)
        done = self.write(lambda: self.put_status(log, new, None))
        yield
        if done:
            d.status, d.position[log], d.count[log] = new, count, count
            self.seen["statuses written again"] += bool(count)

    def upload(self, d):
        for _ in range(4):
            if not d.unsent:
                return
            send = sorted(d.unsent)     # As they were written
            ids = frozenset(send[:self.rng.randint(1, len(send))])
            if self.options["flush"]:
                self.before.pop(d, None)
            self.blobs |= {self.changes[i].blob for i in ids} & d.blobs
            yield
            status, log = d.status, d.id
            count = status.count if status else (yield from self.read_own(d))
            if count is None:
                return
            first = count + 1
            if count + len(ids) > HIGHEST:
                self.bad.add("a device can't upload any more")
                d.unsent = set()
                return
            last = first + len(ids) - 1
            segment = Segment(log, first, last, ids, junk="junk" in
                              self.faults and self.rng.random() < 0.04)
            if "format" in self.faults and d.version == 2 and \
                    self.rng.random() < 0.4:
                segment = segment._replace(junk=NEWER)
            if self.write(lambda: self.put(segment)) is None:
                return
            yield
            self.versions += 1
            new = Status(self.versions, self.last_ids(d, ids), False, last)
            done = self.write(lambda: self.put_status(log, new, status))
            yield
            if done is None:
                return
            if done:
                d.status = new
                d.count[log] = last
                self.announced += [(log, last, i) for i in ids]
                d.unsent -= ids
                d.read.add(self.name(segment))
                if not status or d.position.get(log, 0) == first - 1:
                    d.position[log] = last
                return
            self.seen["refused statuses"] += 1
            d.status = self.statuses.get(log)
            if d.status and d.status.retired:
                self.ids += 1
                d.id, d.status = self.ids, None
            elif d.status:
                d.refer(d.status.last_ids)
            yield

    def listing(self, log, after=0):
        """Two pages. Segments can come and go between them."""
        def page(k):
            return [s for s in self.segments if s.log == log and
                    s.last > after and hash(s) % 2 == k]
        this = object()
        self.listings.add(this)
        try:
            names = page(0)
            yield
            return names + page(1)
        finally:                # Also if the program stops
            self.listings.discard(this)

    def in_order(self, segments):
        return sorted(segments, key=lambda s: (
            s[:3], sorted(s.ids), len(s.holds), hash(s)))

    def discover(self, d, everything=False):
        """Returns whether it could read all that it listed."""
        everything |= d.joining and self.options["waits"]
        statuses, whole, unread = dict(self.statuses), True, set()
        yield
        logs = set(statuses)
        if everything:
            logs |= {s.log for s in self.segments}
        for log in self.rng.sample(sorted(logs), len(logs)):
            status = statuses.get(log)
            count = status.count if status else 0
            if status:
                d.refer(status.last_ids)
            if log == d.id and status:
                d.count[log] = count
            if count < d.position.get(log, 0):
                d.position[log] = 0
            start = 0 if everything else d.position.get(log, 0)
            if start >= count and not everything:
                continue
            got = []
            names = self.in_order((yield from self.listing(log, start)))
            names = self.rng.sample(names, len(names))
            if self.options["holds"]:
                names.sort(key=lambda s: s.first - s.last)
            for s in names:
                yield
                if s.last > count and not everything and \
                        not self.options["above"]:
                    continue
                if s not in self.segments or self.name(s) not in d.read \
                        and self.fails():
                    whole = False
                    continue
                got.append(s)
                if not d.reads(s):
                    unread |= s.ids
                    self.seen["segments of an unknown format"] += 1
                    continue
                if s.junk == 1 and not self.options["alone"]:
                    continue
                if self.name(s) not in d.read:
                    for i in sorted(s.ids):
                        d.receive(self.changes[i], self.now(d))
                    d.read |= {self.name(s)} | s.holds
                    self.seen["segments fetched"] += 1
            reached = start
            for s in self.in_order(got):
                if s.first <= reached + 1 and s.last <= count:
                    reached = max(reached, s.last)
            d.gap |= reached < count
            if whole:               # Everything that was listed is read.
                d.position[log] = max(d.position.get(log, 0), count)
                self.seen["counts that pass an unread change"] += any(
                    i not in d.log for l, n, i in self.announced
                    if l == log and n <= count)
            yield
        d.joining &= not (everything and whole)
        losses = {*LOSSES, "log", "plant"}
        if everything and whole and not set(self.faults) & losses and \
                not (unread and self.options["formats"]) and \
                d.missing - (self.bucket() - unread):
            self.bad.add("a false report of a loss")
        return whole

    def repair(self, d):
        """Returns whether it saw a complete listing."""
        if not (yield from self.discover(d, True)):
            return False
        there = set()
        for log in {s.log for s in self.segments}:
            one = yield from self.listing(log)
            yield
            two = yield from self.listing(log)
            if set(one) != set(two) or not {
                    self.name(s) for s in one if d.reads(s)} <= d.read:
                return False
            for s in filter(d.reads, one):
                there |= s.ids
        lacks = set(d.log) - there
        self.seen["repairs"] += bool(lacks - d.unsent)
        d.unsent |= lacks
        self.blobs |= d.blobs
        yield
        d.blobs |= self.blobs & {c.blob for c in d.log.values()}
        return True

    def merge(self):
        if not self.statuses:
            return
        log = self.rng.choice(sorted(self.statuses))
        count = self.statuses[log].count
        yield
        names = yield from self.listing(log)
        if self.options["past"]:
            count = max([count] + [s.last for s in names])
        span = 2 ** self.rng.randint(1, 2)
        if count < span:
            return
        first = self.rng.randrange(0, count - span + 1, span) + 1
        last = first + span - 1
        inputs = [s for s in names if s.first <= last and s.last >= first]
        if len(inputs) < 2 or any(
                s.first < first or s.last > last for s in inputs):
            return
        opened = []
        for s in self.in_order(inputs):
            yield
            if s in self.segments:
                opened.append(s)
        if any(s.junk for s in opened):
            return
        if {p for s in opened for p in range(s.first, s.last + 1)} != set(
                range(first, last + 1)):
            return
        names = frozenset(map(self.name, opened))
        new = Segment(log, first, last,
                      frozenset().union(*[s.ids for s in opened]),
                      names.union(*[s.holds for s in opened])
                      if self.options["holds"] else frozenset())
        if new in opened or any(
                names <= s.holds | {self.name(s)} for s in opened):
            return
        yield
        if self.write(lambda: self.put(new)) is None:
            return
        self.seen["merges"] += 1
        before = set(self.listings) if self.options["patient"] else set()

        def rank(s):
            return len(s.ids), s.first, s.last, sorted(s.ids), len(s.holds)
        while before & self.listings:
            yield
        for s in opened if self.options["delete"] else ():
            yield
            there = [t for t in opened + [new] if t in self.segments]
            yield
            if any(rank(s) < rank(t) and
                   (s.ids <= t.ids or not self.options["contents"])
                   for t in there):
                self.segments.discard(s)

    def snapshot(self, d):
        yield
        # It covers only what is in the bucket: a device can lose its own.
        if self.options["snapshots"] and set(d.log) <= d.applied and (
                not d.unsent or not self.options["sent"]):
            self.snapshots.append(Snapshot(
                max([c.version for c in d.log.values()], default=1),
                frozenset(d.applied), frozenset(d.facts),
                frozenset(d.dead - d.applied if self.options["tombstones"]
                          else ()), frozenset(d.missing)))

    def recover(self, d):
        while d.must_repair:
            d.must_repair = not (yield from self.repair(d))
            yield
        yield from self.upload(d)

    def sync(self, d):
        yield from self.discover(d, self.options["daily"] and
                                 self.rng.random() < 0.1)
        yield from self.restore(d)
        yield from self.upload(d)

    # What happens to it

    def event(self):
        kind = self.rng.choice(("upgrade", "clock", "retire", "join", "id"))
        d = self.rng.choice(self.devices)
        if kind == "upgrade":
            d.version = 2
            d.retry(self.now(d))
        elif kind == "clock":
            d.wrong = 0 if d.wrong else self.rng.choice((-YEAR, YEAR))
        elif kind == "retire" and self.statuses:
            log = self.rng.choice(sorted(self.statuses))
            self.versions += 1
            self.statuses[log] = self.statuses[log]._replace(
                version=self.versions, retired=True)
        elif kind == "join" and len(self.devices) < 12:
            self.ids += 1
            new = Device(self.ids, self.rng.randint(1, 2))
            fit = [s for s in self.snapshots if s.version <= new.version]
            if fit:
                # It shows the snapshot, and reads the whole log from now on.
                s = self.rng.choice(fit[-2:])
                new.applied, new.facts = set(s.applied), set(s.facts)
                new.dead, new.missing = set(s.dead), set(s.missing)
                self.seen["joined from a snapshot"] += 1
            new.joining = True
            self.devices.append(new)
        elif kind == "id":
            self.stop(d)
            self.ids += 1
            d.id, d.status = self.ids, None

    def stop(self, d):
        self.jobs = [job for job in self.jobs if job[0] is not d]

    def fault(self):
        rng, kind = self.rng, self.rng.choice(self.faults)
        d = rng.choice(self.devices)
        if kind == "copy" and len(self.devices) < 8:
            self.devices.append(d.copy())
        elif kind == "power" and d in self.before and len(self.devices) < 8:
            if self.options["flush"] or rng.random() < 0.5:
                self.devices.append(d.copy())
            self.stop(d)
            old = self.before.pop(d)
            self.seen["edits undone after they were sent"] += bool(
                (set(d.log) - set(old.log)) & self.bucket())
            d.become(old)
            self.seen["edits undone that a copy holds"] += 1
        elif kind == "disk":
            self.stop(d)
            self.before.pop(d, None)
            if self.disks and rng.random() < 0.6:
                d.become(rng.choice(self.disks))
            else:
                self.disks.append(d.copy())
        elif kind == "segment" and self.segments:
            self.segments.discard(rng.choice(self.in_order(self.segments)))
        elif kind == "status" and self.statuses:
            del self.statuses[rng.choice(sorted(self.statuses))]
        elif kind == "plant" and self.statuses:
            log = rng.choice(sorted(self.statuses))
            del self.statuses[log]
            self.segments.add(Segment(log, HIGHEST, HIGHEST, frozenset(),
                                      junk=PLANTED))
        elif kind == "log" and self.statuses:
            log = rng.choice(sorted(self.statuses))
            del self.statuses[log]
            names = [s for s in self.in_order(self.segments) if s.log == log]
            self.segments -= set(names[rng.randint(0, len(names)):])
        elif kind == "bucket":
            if self.backup and rng.random() < 0.4:
                self.segments, self.statuses = (type(x)(x)
                                                for x in self.backup)
            else:
                self.backup = set(self.segments), dict(self.statuses)
        elif kind == "wipe" and rng.random() < 0.15:
            self.segments, self.statuses = set(), {}
        elif kind == "union" and len(self.devices) < 8 and \
                rng.random() < 0.3:
            self.ids += 2
            new = Device(self.ids - 1)
            for _ in range(rng.randint(1, 4)):
                self.edit(new)
            self.before.pop(new)
            new.id, new.unsent, new.must_repair = self.ids, set(), True
            self.devices.append(new)
            self.seen["graphs that merge"] += 1
        elif kind == "gone" and len(self.devices) > 3:
            self.stop(d)
            self.devices.remove(d)
            self.seen["devices that disappear"] += 1

    def step(self, job):
        """Runs a part of a job. A step of a program must never destroy the
        last copy of a change."""
        before = self.held()
        try:
            for _ in range(self.rng.randint(1, 4)):
                next(job[1])
        except StopIteration:
            self.jobs.remove(job)
        self.destroyed |= before - self.held()

    def interleave(self, steps):
        rng = self.rng
        for _ in range(steps):
            r, d = rng.random(), rng.choice(self.devices)
            self.time += rng.random() < 0.3
            if self.jobs and r < 0.62:
                job = rng.choice(self.jobs)
                if rng.random() < 0.02:
                    self.jobs.remove(job)
                else:
                    self.step(job)
            elif self.faults and r < 0.66:
                self.fault()
            elif self.late and r < 0.67:
                self.late.pop(rng.randrange(len(self.late)))()
            elif r < 0.68:
                self.event()
            elif rng.random() < 0.35:
                self.edit(d)
            elif all(job[0] is not d for job in self.jobs):
                kind = rng.choice(
                    (self.sync,) * 5 + (self.snapshot,) +
                    (self.merge,) * (4 if self.options["merge"] else 0))
                if d.must_repair and (self.options["quiet"] or
                                      rng.random() < 0.3):
                    kind = self.recover
                self.jobs.append((d, kind() if kind == self.merge else
                                  kind(d)))

    def finish(self, job):
        for _ in job:
            pass

    def calm_down(self):
        while self.late:
            self.late.pop()()
        self.jobs, self.calm = [], True
        for d in self.devices:
            d.version = 2
            d.retry(self.now(d))

    def go(self):
        """With a bucket that keeps everything"""
        self.interleave(170)
        self.calm_down()
        for d in self.devices:
            self.finish(self.recover(d))
        held = self.held()
        had = self.blobs.union(*[d.blobs for d in self.devices])
        for _ in range(4):
            for d in self.devices:
                while d.unsent:
                    self.finish(self.upload(d))
                self.finish(self.restore(d))
                self.finish(self.discover(d))
                if self.options["daily"]:
                    self.finish(self.discover(d, True))
        # A log that nobody writes to any more gets no new status.
        live = {d.id for d in self.devices}
        for what, logs in ("", {s.log for s in self.segments}), (
                " of a live log", live):
            there = {i for s in self.segments if s.log in logs for i in s.ids}
            self.seen["runs that miss a change" + what] += any(
                there - set(d.log) for d in self.devices)
        return self.check(held, had)

    def check(self, held, had=frozenset()):
        bad = set(self.bad)
        if self.destroyed:
            bad.add("a step destroyed the last copy")
        valid = [c for c in self.changes.values() if not c.invalid]
        for d in self.devices:
            if d.applied != held:
                bad.add("devices differ")
            want = {c.id for c in valid if c.adds and c.id in d.applied} - {
                i for c in valid if c.id in d.applied for i in c.removes}
            if d.facts != want:
                bad.add("wrong facts")
        # A disk that went back can take the only copy with it.
        if had & {self.changes[i].blob for i in held} - self.blobs:
            bad.add("a blob isn't in the bucket")
        return bad

    def go_and_repair(self):
        """With losses, and then one repair by each device, and by each
        backup of a database that someone opens again. Meanwhile devices
        write, merge and repair, and writes land late."""
        self.interleave(170)
        self.devices += [d.copy() for d in self.disks]
        self.calm_down()
        for d in self.devices:
            self.finish(self.discover(d))
        held = set().union(*[d.log for d in self.devices])
        new = Device(0)
        self.finish(self.discover(new, True))
        if set().union(*[set(d.log) - d.unsent for d in self.devices]) - \
                new.applied:
            self.seen["joins that lack something"] += 1
            if not (new.missing if self.options["previous"] else new.gap):
                self.seen["and don't notice"] += 1
        self.calm = False

        def once(d):
            while not (yield from self.repair(d)):
                yield
            while d.unsent:
                yield from self.upload(d)
                yield
            while True:
                old = d.status = self.statuses.get(d.id)
                if old and old.retired:
                    return
                count = old.count if old else (yield from self.read_own(d))
                if count is None:
                    yield
                    continue
                self.versions += 1
                new = Status(self.versions, self.last_ids(d, set()), False,
                             count)
                yield
                if self.write(lambda: self.put_status(d.id, new, old)):
                    d.status = new
                    return
                yield
        repairs = [(d, once(d)) for d in self.devices]
        self.jobs = list(repairs)
        while any(job in repairs for job in self.jobs):
            r = self.rng.random()
            if r < 0.05:
                self.edit(self.rng.choice(self.devices))
            elif r < 0.1 and self.options["merge"]:
                self.jobs.append((None, self.merge()))
            elif r < 0.14 and self.late:
                self.late.pop(self.rng.randrange(len(self.late)))()
            else:
                self.step(self.rng.choice(self.jobs))
        self.calm_down()
        bad = set()
        if held - self.bucket():
            bad.add("the round left something out")
        self.devices.append(new)
        for d in self.devices:
            while d.unsent:
                self.finish(self.upload(d))
        for d in self.devices:
            self.finish(self.discover(d, True))
        return bad | self.check(self.held())


def one(job):
    seed, faults, repair, options = job
    run = Run(seed, faults, **options)
    return run.go_and_repair() if repair else run.go(), run.seen


def survey(runs, faults=(), repair=False, **options):
    """Failures by kind, the first failing seeds, and what was reached"""
    jobs = [(seed, faults, repair, options) for seed in range(runs)]
    if runs < 1000:
        results = map(one, jobs)
    else:
        with Pool(6) as pool:
            results = pool.map(one, jobs, chunksize=50)
    kinds, first, seen = Counter(), [], Counter()
    for seed, (bad, reached) in enumerate(results):
        kinds.update(bad)
        seen.update(reached)
        if bad:
            first.append(seed)
    return len(first), kinds, first[:4], seen


REPAIR, MERGE = dict(repair=True), dict(merge=True)
CASES = [
    ("no faults", (), {}),
    ("bucket keeps everything", TRUSTED, {}),
    ("CONTROL no daily listing", TRUSTED, dict(daily=False)),
    ("edits while joining", TRUSTED, dict(waits=False)),
    # A device that merges would repeat its repair for ever here.
    ("CONTROL a segment is read whole or not at all",
     ("copy", "disk", "power", "junk"), dict(alone=False)),
    ("CONTROL a merge syncs before its repair", TRUSTED, dict(quiet=False)),
    ("no flush before an upload", TRUSTED, dict(flush=False)),
    ("no flush before an upload, power failures alone", ("power",),
     dict(flush=False)),
    ("segments of a newer format", TRUSTED + ("format",), {}),
    ("CONTROL losses reported in spite of them", TRUSTED + ("format",),
     dict(formats=False)),
    ("repair, everything, with segments of a newer format",
     TRUSTED + LOSSES + ("format",), REPAIR),
    ("repair, lost segments", ("segment", "gone"), REPAIR),
    ("repair, lost segments and copies", ("segment", "gone", "copy"), REPAIR),
    ("repair, the same, statuses name what the device sent",
     ("segment", "gone", "copy"), dict(REPAIR, all_held=False)),
    ("repair, the same, without previous ids", ("segment", "gone", "copy"),
     dict(REPAIR, previous=False)),
    ("repair, lost statuses", ("status",), REPAIR),
    ("repair, older buckets", ("bucket",), REPAIR),
    ("repair, empty bucket", ("wipe",), REPAIR),
    ("repair, everything", TRUSTED + LOSSES, REPAIR),
] + [
    # What counts here is how many runs miss a change of a live log.
    ("no daily listing, %s, a new status %s" % (name, how), faults,
     dict(options, daily=False))
    for name, faults in (
        ("lost statuses", ("status",)),
        ("the same with copies", ("status", "copy")),
        ("lost ends of logs", ("log",)),
        ("the same with copies", ("log", "copy")),
        ("an empty bucket and copies", ("wipe", "copy")),
        ("older buckets and copies", ("bucket", "copy")))
    for how, options in (
        ("from 0", dict(onward=False, known=False)),
        ("from the listing", dict(known=False)), ("from both", {}))
] + [
    ("lost statuses", TRUSTED + ("status",), {}),
    ("lost statuses, failed fetches, a newer format", TRUSTED + (
        "status", "fetch", "format"), {}),
    ("planted names", TRUSTED + ("plant", "fetch"), {}),
    ("CONTROL planted names count", TRUSTED + ("plant", "fetch"),
     dict(opened=False)),
    ("repair, everything, with planted names",
     TRUSTED + LOSSES + ("log", "plant", "fetch", "format"), REPAIR),
    ("repair, everything, with lost ends of logs",
     TRUSTED + LOSSES + ("log",), REPAIR),
    ("LATER merging that deletes", TRUSTED, MERGE),
    ("LATER merging that deletes nothing", TRUSTED,
     dict(MERGE, delete=False, holds=True)),
] + [
    # Here no daily listing finds what a discovery has passed.
    ("%s merging that waits, no daily listing, %s, %s" % (
        "LATER" if above else "CONTROL",
        "also above the count" if past else "up to the count",
        "all is read" if above else "read up to the count"), ("fetch",),
     dict(MERGE, daily=False, patient=True, past=past, above=above))
    for past in (False, True) for above in (False, True)
] + [
    ("LATER repair, merging that deletes", TRUSTED + LOSSES,
     dict(REPAIR, **MERGE)),
    ("LATER repair, merging that deletes nothing", TRUSTED + LOSSES,
     dict(REPAIR, **MERGE, delete=False, holds=True)),
    ("LATER snapshots", TRUSTED, dict(snapshots=True)),
    ("CONTROL snapshots of unsent changes", TRUSTED,
     dict(snapshots=True, sent=False)),
    ("CONTROL snapshots without tombstones", TRUSTED,
     dict(snapshots=True, tombstones=False)),
    ("CONTROL repair, everything, with snapshots", TRUSTED + LOSSES,
     dict(REPAIR, snapshots=True)),
]


class ChangeSets(unittest.TestCase):
    def test_a_bucket_that_keeps_everything(self):
        failed, kinds, first, seen = survey(400, TRUSTED)
        self.assertEqual((failed, first), (0, []), kinds)
        self.assertEqual(survey(400, TRUSTED, flush=False)[0], 0)
        for reached in "late writes", "refused statuses", \
                "edits undone that a copy holds":
            self.assertGreater(seen[reached], 0, reached)
        # Editing while joining would lose nothing either.
        failed, kinds, first, seen = survey(400, TRUSTED, waits=False)
        self.assertEqual((failed, first), (0, []), kinds)
        self.assertGreater(seen["edits while joining"], 0)

    def test_one_round_of_repairs(self):
        failed, kinds, first, seen = survey(400, TRUSTED + LOSSES, **REPAIR)
        self.assertEqual((failed, first), (0, []), kinds)
        self.assertGreater(seen["joins that lack something"], 0)

    def test_a_merged_segment_that_ends_above_the_count(self):
        """A discovery that skips it passes the changes in it, although the
        merging waits, and only a daily listing would find them."""
        for above in False, True:
            failed, kinds, first, seen = survey(
                400, ("fetch",), merge=True, patient=True, past=True,
                daily=False, above=above)
            passed = seen["counts that pass an unread change"]
            if above:
                self.assertEqual((failed, passed), (0, 0), kinds)
            else:
                self.assertGreater(min(failed, passed), 0)

    def test_joining_devices_notice_lost_segments(self):
        seen = survey(400, ("segment", "copy"), **REPAIR)[3]
        self.assertGreater(seen["joins that lack something"], 0)

    def test_the_same_edit_again_after_a_restored_disk(self):
        """The device's clock state is ahead, so the time of its next edit
        doesn't depend on when it is made."""
        for bytes in True, False:
            run = Run(0, random=bytes)
            run.calm = True
            a, b = run.devices[:2]
            a.clock = DRIFT, 0
            old = a.copy()
            run.make(a, True)
            run.finish(run.upload(a))
            run.finish(run.discover(b))
            run.make(b, False, tuple(b.facts))
            run.finish(run.upload(b))
            a.become(old)
            run.time = DRIFT
            run.make(a, True)
            for d in a, b, a:
                run.finish(run.upload(d))
                run.finish(run.discover(d, True))
            self.assertEqual((len(a.facts), len(b.facts)),
                             (1, 1) if bytes else (0, 0))


if __name__ == "__main__":
    if len(sys.argv) == 2 and sys.argv[1].isdigit():
        for name, faults, options in CASES:
            failed, kinds, first, seen = survey(
                int(sys.argv[1]), faults, **options)
            print(name, "|", failed, dict(kinds), first, dict(seen),
                  flush=True)
    else:
        unittest.main()
