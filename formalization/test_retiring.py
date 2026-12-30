#!/usr/bin/env python3
"""Devices are retired and rejoin while they upload, repair and are copied.

The rules are those of docs/storage-sync-next/retiring-pausing-and-rejoining.md
and, for uploads, statuses and the first-sync check, of the chapters that it
names. A database edits, uploads, is copied, loses its original (so the copy
is a disk that went back), is asked to repair, to retire itself and to rejoin.
Another device retires any id that has a status. Each request to the bucket is
a step. A status write can fail, lose its answer or land late, and engines
stop at any step. The bucket can lose a segment, a file or a status.

This visits every state. It fails if
- a status that says retired is replaced by a live one, or a database that
  knows that its id is retired writes a live status under it
- a change that a database counts as sent was never in the bucket
- a device retires itself without --force although the bucket lacks a change
  or file that it held at the request (unless the bucket lost it, and nobody
  has asked for a repair since)
- a refused first sync is the device's own (see the option `checked`)
- from some state no steps without faults lead to one in which the bucket has
  every change and file that a database holds

Options, off in the controls
  reread    a refused or unanswered write reads the status again. Off: it only
            takes the new ETag, and sends what it had prepared
  final     a database keeps in its row that its id is retired
  new_id    rejoining draws a new id. Off: it goes on with the old one
  marked    a retirement, with or without --force, leaves the marks of what
            isn't sent. Off: they are cleared
  repaired  a device retires itself only when no repair is asked for or under
            way. Off: only when no change is marked as not sent
  checked   a request to rejoin waits until the first-sync check is done
"""
import unittest
from collections import deque, namedtuple

# A change is a number. Every one names a file of its own, which has the same
# number.
Status = namedtuple("Status", "version retired")
# want: a request to retire this device, None, "retire" or "force". held: what
# it held then. asked: what the bucket had lost at the request for a repair.
# at: the engine's next step. seen: the status it goes by. batch: what it is
# sending. joining: it hasn't read the whole history yet.
Database = namedtuple("Database", "id known held unsent repair lacking "
                      "asked pending joining want due rejoin at seen batch")
# statuses: (id, Status) pairs. late: writes that may still land.
# other: what the device that retires others has read.
World = namedtuple("World", "databases segments files directory statuses "
                   "late other gone ids edits faults")

NOTHING = frozenset()


def database(id, held, pending):
    return Database(id, False, held, held, 1 if pending else 0, NOTHING,
                    NOTHING, pending, False, None, NOTHING, False, "start",
                    None, NOTHING)


class Model:
    def __init__(self, edits=1, faults=1, ids=3, pending=False,
                 losses=("segment", "file", "status"), late=True, copies=True,
                 other=True, coarse=False, asks=False, joining=False,
                 **off):
        self.rules = dict(reread=True, final=True, new_id=True, marked=True,
                          repaired=True, checked=True)
        assert set(off) <= set(self.rules), off
        self.rules.update(off)
        self.max_ids, self.losses, self.late = ids, losses, late
        self.copies, self.other = copies, other
        # Uploading files, a segment and the directory entry, which only add
        # something, is then one step.
        self.coarse = coarse
        # Copying, erasing and each request costs one of the edits, except
        # those that the end needs.
        self.asks = asks
        self.start = World((database(1, frozenset([1]), pending),), NOTHING,
                           NOTHING, NOTHING, NOTHING, NOTHING, None, NOTHING,
                           1, edits, faults)
        if joining:
            # Another device syncs already, and this one joins.
            one = frozenset([1])
            first = database(1, one, False)._replace(unsent=NOTHING)
            joins = database(2, NOTHING, False)._replace(joining=True)
            self.start = self.start._replace(
                databases=(first, joins), segments=one, files=one,
                directory=one, statuses=frozenset([(1, Status(1, False))]),
                ids=2)

    # Statuses

    def write(self, w, id, expected, retired, why):
        """The world after a conditional write, or None if it is refused"""
        now = dict(w.statuses).get(id)
        if (now.version if now else 0) != expected:
            return None
        if now and now.retired and not retired:
            raise AssertionError("a retired id is live again: " + why)
        # Of an ETag, it only matters whether it is still the current one: 1
        # if so, -1 if not, and 0 stands for no status.
        new = dict(w.statuses)
        new[id] = Status(1, retired)
        return self.outdated(w, id)._replace(statuses=frozenset(new.items()))

    def outdated(self, w, id):
        """Whoever has read this status has an old ETag now."""
        return w._replace(
            databases=tuple(d._replace(seen=-1) if d.id == id and d.seen == 1
                            else d for d in w.databases),
            late=frozenset((x, -1 if x == id and v == 1 else v, r)
                           for x, v, r in w.late),
            other=(id, -1) if w.other == (id, 1) else w.other)

    # Steps. Each gives (name, whether it is a fault, world).

    def steps(self, w):
        for i, d in enumerate(w.databases):
            for name, fault, after in self.engine(w, i, d):
                yield "%d: %s" % (i, name), fault, after
            for name, fault, after in self.user(w, i, d):
                yield "%d: %s" % (i, name), fault, after
        if self.other:
            yield from self.retirer(w)
        for write in w.late:
            rest = w._replace(late=w.late - {write})
            yield "a late write is dropped", False, rest
            after = self.write(rest, *write, "a late write")
            if after:
                yield "a late write lands", False, after
        if w.faults:
            def less(kind, c, **changes):
                # Whoever asked for a repair before has to ask again.
                return w._replace(
                    faults=w.faults - 1, gone=w.gone | {(kind, c)},
                    databases=tuple(d._replace(asked=d.asked - {(kind, c)})
                                    for d in w.databases), **changes)

            if "segment" in self.losses:
                for c in w.segments:
                    yield "loses change %d" % c, True, less(
                        "c", c, segments=w.segments - {c})
            if "file" in self.losses:
                for c in w.files:
                    yield "loses file %d" % c, True, less(
                        "f", c, files=w.files - {c})
            if "status" in self.losses:
                for id, status in w.statuses:
                    # Then nothing says that the id was retired. The spec
                    # accepts that a device which hasn't read it goes on.
                    yield "loses status %d" % id, True, self.outdated(
                        w, id)._replace(
                            statuses=w.statuses - {(id, status)},
                            faults=w.faults - 1)

    def user(self, w, i, d):
        def put(world=w, **changes):
            new = list(world.databases)
            new[i] = d._replace(**changes)
            return world._replace(databases=tuple(new))

        full = w
        if d.repair != 1 and not d.known and not d.joining and (
                w.gone - d.asked):
            yield "is asked to repair", False, put(
                repair=1, lacking=NOTHING, asked=w.gone)
        if self.asks and not w.edits:
            if d.known and not d.rejoin and w.ids < self.max_ids:
                yield "is asked to rejoin", False, put(rejoin=True)
            return
        if w.edits and not d.joining:
            c = max(max(x.held, default=0) for x in w.databases) + 1
            yield "edits", True, put(w._replace(edits=w.edits - 1),
                                     held=d.held | {c}, unsent=d.unsent | {c})
        if self.asks:
            w = w._replace(edits=w.edits - 1)
        if not d.known and not d.want and not d.pending:
            for want in "retire", "force":
                yield "is asked to " + want, True, put(
                    w, want=want, due=d.held)
        if not d.rejoin and w.ids < self.max_ids:
            # Without a retirement it is no step that the end needs.
            yield "is asked to rejoin", not d.known, put(
                full if d.known else w, rejoin=True)
        if self.copies and len(w.databases) == 1:
            twin = d._replace(at="start", seen=None, batch=NOTHING)
            yield "is copied", True, w._replace(
                databases=w.databases + (twin,))
        if len(w.databases) == 2:
            yield "is erased", True, w._replace(databases=(
                w.databases[1 - i],))

    def retirer(self, w):
        """Another device, which retires an id"""
        if w.other is None:
            for id, status in w.statuses:
                if not status.retired:
                    yield "the other reads %d" % id, True, w._replace(
                        other=(id, status.version))
            return
        done = w._replace(other=None)
        yield "the other gives up", False, done
        after = self.write(done, *w.other, True, "retiring another")
        if after:
            yield "the other retires %d" % w.other[0], True, after
        if self.late and not w.late:
            yield "the other's write is late", True, done._replace(
                late=w.late | {(*w.other, True)})

    def engine(self, w, i, d):
        def put(world=w, **changes):
            new = list(world.databases)
            new[i] = d._replace(**changes)
            return world._replace(databases=tuple(new))

        again = dict(at="start", seen=None, batch=NOTHING)
        if d.at != "start":
            yield "stops", True, put(**again)
        if d.at == "start":
            if d.rejoin and not (self.rules["checked"] and d.pending):
                if self.rules["new_id"]:
                    yield "takes a new id", False, put(
                        w._replace(ids=w.ids + 1), id=w.ids + 1, known=False,
                        rejoin=False, want=None, due=NOTHING)
                else:
                    yield "goes on with its id", False, put(
                        known=False, rejoin=False, want=None, due=NOTHING,
                        at="revive")
                return
            if d.known is True:
                if not self.rules["final"] and d.id not in dict(w.statuses):
                    yield "forgets that it is retired", False, put(
                        known="forgotten")
                return
            if d.pending:
                if not w.directory:
                    new = w._replace(directory=frozenset([d.id]))
                    yield "creates the directory", False, put(
                        new, pending=False)
                    yield "creates it, no answer", True, put(new)
                elif d.id in w.directory:
                    yield "finds its directory", False, put(pending=False)
                elif not any(x.id in w.directory for x in w.databases
                             if x is not d) and not w.statuses:
                    raise AssertionError("its own first sync is refused")
                return
            if d.repair == 1:
                yield "marks what is lacking", False, put(
                    repair=2, unsent=d.held - w.segments,
                    lacking=d.held - w.files)
                return
            if d.joining and not d.want:
                lacks = w.segments - d.held
                for c in lacks:
                    yield "reads change %d" % c, False, put(
                        held=d.held | {c})
                if not lacks:
                    yield "has read the history", False, put(joining=False)
                return
            if not (dict(w.statuses).get(d.id) == Status(1, False)
                    and d.id in w.directory and not d.unsent
                    and not d.repair and not d.want):
                yield "reads its status", False, self.read(w, i, d)
        elif d.at == "revive":
            status = dict(w.statuses).get(d.id)
            after = self.write(w, d.id, status.version if status else 0,
                               False, "rejoining")
            yield "writes its old status", False, put(after, **again)
        elif d.at in ("files", "directory") and self.coarse:
            yield "uploads", False, put(
                w._replace(files=w.files | d.batch | (
                               d.lacking if d.at == "files" else NOTHING),
                           segments=w.segments | d.batch,
                           directory=w.directory | {d.id}),
                lacking=NOTHING if d.at == "files" else d.lacking,
                at="status")
        elif d.at == "files":
            yield "uploads files", False, put(
                w._replace(files=w.files | d.batch | d.lacking),
                lacking=NOTHING, at="segment")
        elif d.at == "segment":
            yield "uploads a segment", False, put(
                w._replace(segments=w.segments | d.batch), at="directory")
        elif d.at == "directory":
            yield "is in the directory", False, put(
                w._replace(directory=w.directory | {d.id}), at="status")
        elif d.at == "status":
            yield from self.announce(w, i, d, put, again)

    def read(self, w, i, d):
        status = dict(w.statuses).get(d.id)
        new = list(w.databases)
        if status and status.retired:
            new[i] = d._replace(known=True, want=None, due=NOTHING,
                                at="start", seen=None, batch=NOTHING,
                                unsent=d.unsent
                                if self.rules["marked"] else NOTHING)
        else:
            batch = NOTHING if d.want == "force" else d.unsent
            # The files of a repair are uploaded beside other work, so they
            # hold up a retirement only by the rule for it.
            beside = d.want == "force" or (
                d.want == "retire" and not self.rules["repaired"])
            new[i] = d._replace(
                at="files" if batch or d.lacking and not beside
                else "directory", seen=status.version if status else 0,
                batch=batch)
        return w._replace(databases=tuple(new))

    def announce(self, w, i, d, put, again):
        """The write of the own status, live or retired"""
        if d.repair == 1:
            # Asked for meanwhile: no status is written now.
            yield "starts the repair", False, put(**again)
            return
        ready = d.want == "force" or d.want == "retire" and not (
            d.unsent - d.batch) and not d.batch and (
                not self.rules["repaired"] or not d.repair)
        if d.joining and not ready:
            raise AssertionError("a live status while it is joining")
        if d.known and not ready and d.id not in dict(w.statuses):
            raise AssertionError("it knows that it is retired")
        after = self.write(w, d.id, d.seen, ready, "its own write")
        if after:
            if ready and d.want == "retire":
                self.check(w, d)
            sent = d.unsent - d.batch
            done = dict(again, unsent=sent)
            if ready:
                done.update(known=True, want=None, due=NOTHING, unsent=sent
                            if self.rules["marked"] else NOTHING)
            elif d.repair == 2 and not sent and not d.lacking:
                done.update(repair=0)
            yield "writes its status", False, put(after, **done)
            yield "writes it, no answer", True, self.unanswered(after, i, d)
        else:
            yield "is refused", False, self.unanswered(w, i, d)
        if self.late and not w.late:
            yield "its write is late", True, self.unanswered(w._replace(
                late=w.late | {(d.id, d.seen, ready)}), i, d)

    def unanswered(self, w, i, d):
        new = list(w.databases)
        status = dict(w.statuses).get(d.id)
        if self.rules["reread"]:
            new[i] = d._replace(at="start", seen=None, batch=NOTHING)
        else:
            new[i] = d._replace(seen=status.version if status else 0)
        return w._replace(databases=tuple(new))

    def check(self, w, d):
        for kind, there in ("c", w.segments), ("f", w.files):
            for c in d.due - there:
                if (kind, c) not in w.gone - d.asked:
                    raise AssertionError(
                        "retired itself although the bucket lacks %s%d"
                        % (kind, c))

    def invariant(self, w):
        for d in w.databases:
            if d.pending or d.repair == 1:
                continue
            for c in d.held - d.unsent - w.segments:
                assert ("c", c) in w.gone, "change %d was never sent" % c

    def goal(self, w):
        """Every change and file that a database holds is in the bucket. One
        that can't rejoin any more, for the bound on ids, doesn't count."""
        return all(
            d.known and w.ids >= self.max_ids or
            not d.joining and d.held <= w.segments and d.held <= w.files
            for d in w.databases)


def explore(model, most=6_000_000):
    """Returns how many states there are, or raises with the steps."""
    came = {model.start: None}
    back = {}
    queue = deque([model.start])

    def path(w):
        steps = []
        while came[w]:
            w, name = came[w]
            steps.append(name)
        return "\n  ".join(reversed(steps))

    while queue:
        w = queue.popleft()
        try:
            model.invariant(w)
            for name, fault, after in model.steps(w):
                if len(after.databases) == 2:
                    # Which is which doesn't matter.
                    after = after._replace(databases=tuple(
                        sorted(after.databases, key=repr)))
                if not fault:
                    back.setdefault(after, []).append(w)
                if after not in came:
                    came[after] = w, name
                    queue.append(after)
        except AssertionError as e:
            raise AssertionError("%s, after\n  %s" % (e, path(w))) from None
        if len(came) > most:
            raise RuntimeError("more than %d states" % most)
    good = deque(w for w in came if model.goal(w))
    seen = set(good)
    while good:
        for w in back.get(good.popleft(), ()):
            if w not in seen:
                seen.add(w)
                good.append(w)
    for w in came:
        if w not in seen:
            raise AssertionError("stuck, after\n  %s\n%s" % (path(w), w))
    return len(came)


ALONE = dict(copies=False, late=False)
COPIES = dict(copies=True, late=False, coarse=True, asks=True)


class Test(unittest.TestCase):
    def fails(self, why, **options):
        with self.assertRaisesRegex(AssertionError, why):
            explore(Model(**options))

    def test_one_device(self):
        explore(Model(edits=1, faults=0, **ALONE))
        explore(Model(edits=0, faults=1, **ALONE))

    def test_late_writes(self):
        explore(Model(edits=0, faults=0, copies=False))

    def test_first_sync(self):
        explore(Model(edits=1, faults=0, pending=True, **ALONE))

    def test_copies(self):
        explore(Model(edits=3, faults=0, other=False, **COPIES))
        explore(Model(edits=2, faults=1, other=False, **COPIES))
        explore(Model(edits=2, faults=0, **COPIES))

    def test_joining(self):
        options = dict(COPIES, copies=False, joining=True, ids=4)
        explore(Model(edits=1, faults=1, other=False, **options))
        explore(Model(edits=2, faults=0, other=False, **options))
        explore(Model(edits=1, faults=0, **options))

    def test_controls(self):
        alone = dict(edits=0, faults=0, **ALONE)
        self.fails("live again: its own write", reread=False, **alone)
        self.fails("live again: rejoining", new_id=False, **alone)
        self.fails("never sent", marked=False, **alone)
        self.fails("own first sync", checked=False, pending=True, **alone)
        lossy = dict(alone, faults=1)
        self.fails("knows that it is retired", final=False, **lossy)
        self.fails("retired itself although", repaired=False, **lossy)


if __name__ == "__main__":
    unittest.main()
