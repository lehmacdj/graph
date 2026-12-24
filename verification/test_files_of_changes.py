#!/usr/bin/env python3
"""Can a change reach a bucket while its file is nowhere, and nobody says so?

One change names one file (a blob). Its author A and a second device B hold
the change, share the bucket "old", and can move to "new", as in a merge. The
rules are those of docs/storage-sync-next/blobs.md (Uploading, Collection and
eviction) and rebuilding-and-recovery.md (The repair, Before a graph leaves a
bucket). Every state is visited. Each request is a step, so that devices and
faults come between a question to the bucket and what follows from it.

Faults, at most two of them in one history
  file     a device's file disappears
  blob     a bucket loses the file
  segment  a bucket loses the change
  bare     B is a copy of A's database without its files
  blocked  a file can't be read for a while. That loses nothing

This fails if
- "silent": a device sends the change, holds no file, was told that the
  bucket has none, and doesn't say so
- "gone": no fault destroyed anything, but the file is nowhere
- "evicted": a device evicts the last copy of the file, which the bucket
  didn't have when the device decided to
- "left behind": no fault destroyed anything, but in the new bucket the
  change lacks its file, only the old bucket has it, and nobody said so
  before the device left
- "repair": every device in a bucket has run the repair there and nothing was
  lost since, but the bucket lacks a file that one of them holds, or lacks a
  file that nobody holds and no device says so

Options
  tell    whose change makes a device say that the file is lost: "own" those
          that carry its present device id, "any" all that it sends
  look    a device that leaves a bucket first fetches the files it lacks
  ask     a device evicts a file only if the bucket has it
  spare   it evicts no file that a change marked as not sent names. Whoever
          asks doesn't need this rule
  hold    a file that can't be read holds its change back
"""
import unittest
from collections import deque, namedtuple

# file: "ok", "blocked" or None. told: "before" if the device said so before it
# left the old bucket, and the user went on. does: what a request in progress
# will do.
Device = namedtuple("Device", "at knows unsent file own told does repaired")
Bucket = namedtuple("Bucket", "change blob")
State = namedtuple("State", "a b old new faults silent destroyed evicted")
NONE = Bucket(False, False)


def start(b):
    return State(Device("old", True, True, "ok", True, False, None, False),
                 b, NONE, NONE, 2, False, False, False)


READER = Device("old", False, False, None, False, False, None, False)
# A copy of the database: it draws a new id when it syncs.
COPY = Device("old", True, True, "ok", False, False, None, False)


def steps(s, faults, tell="own", look=True, ask=True, spare=True, hold=True,
          evicts=True):
    def spoil(**more):
        new = s._replace(faults=s.faults - 1, destroyed=True, **more)
        return new._replace(a=new.a._replace(repaired=False),
                            b=new.b._replace(repaired=False))

    if s.faults:
        for name in "old", "new":
            bucket = getattr(s, name)
            if "blob" in faults and bucket.blob:
                yield f"{name} loses the file", spoil(
                    **{name: bucket._replace(blob=False)})
            if "segment" in faults and bucket.change:
                yield f"{name} loses the change", spoil(
                    **{name: bucket._replace(change=False)})
    for name in "a", "b":
        d = getattr(s, name)
        bucket = getattr(s, d.at)

        def put(says, bucket=bucket, d=d, name=name, silent=False, **changes):
            return f"{name} {says}", s._replace(**{
                name: d._replace(**changes), d.at: bucket,
                "silent": s.silent or silent})

        if s.faults and d.file and "file" in faults:
            yield f"{name}'s file disappears", spoil(
                **{name: d._replace(file=None)})
        if s.faults and d.file == "ok" and "blocked" in faults:
            yield f"{name}'s file can't be read", s._replace(
                faults=s.faults - 1, **{name: d._replace(file="blocked")})
        if d.file == "blocked":
            yield put("can read its file again", file="ok")
        if d.does:
            yield put("crashes", does=None)

        # Uploading: the file, then the change, then the mark
        if d.unsent and d.does is None:
            if bucket.blob:
                yield put("finds the file in the bucket", does="send")
            elif d.file == "ok":
                yield put("sends the file", does="send",
                          bucket=bucket._replace(blob=True))
            elif d.file == "blocked":
                if not hold:
                    yield put("goes on without a file it can't read",
                              does="send", silent=True)
            else:
                says = d.own or tell == "any"
                yield put("finds the file nowhere", does="send",
                          told=d.told or says, silent=not says)
        if d.does == "send":
            yield put("sends the change", does="mark",
                      bucket=bucket._replace(change=True))
        if d.does == "mark":
            yield put("marks the change as sent", does=None, unsent=False)

        # Reading
        if bucket.change and not d.knows:
            yield put("reads the change", knows=True)
        if d.knows and bucket.blob and not d.file and d.does is None:
            yield put("fetches the file", file="ok")

        # Evicting
        if evicts and d.file == "ok" and d.does is None and (
                bucket.blob or not ask):
            yield put("may evict the file",
                      does="evict" if bucket.blob else "evict unasked")
        if d.does in ("evict", "evict unasked") and not (spare and d.unsent):
            says, new = put("evicts the file", does=None, file=None)
            last = not (s.old.blob or s.new.blob or new.a.file or new.b.file)
            yield says, new._replace(
                evicted=last and d.does == "evict unasked")

        # The repair: the marks, then the files that the listing lacks
        if d.knows and d.does is None and not d.repaired:
            yield put("repairs: marks", does="files",
                      unsent=not bucket.change)
        if d.does == "files" and d.file != "blocked":
            lacks = not bucket.blob and not d.file
            yield put("repairs: files", does=None, told=d.told or lacks,
                      bucket=bucket._replace(
                          blob=bucket.blob or d.file == "ok"),
                      repaired=True)

        # Leaving for another bucket. The look comes before anything changes.
        if d.at == "old" and d.knows and d.does is None and not d.unsent:
            if not look or d.file:
                yield put("moves", at="new", unsent=True, own=False,
                          repaired=False, bucket=bucket)
            elif not bucket.blob:
                yield put("is told that the file is lost, and moves",
                          at="new", unsent=True, own=False, told="before",
                          repaired=False, bucket=bucket)


def problem(s):
    devices = s.a, s.b
    if s.silent:
        return "silent"
    if s.evicted:
        return "evicted"
    held = any(d.file for d in devices) or s.old.blob or s.new.blob
    if not held and not s.destroyed:
        return "gone"
    if s.new.change and not s.new.blob and s.old.blob and \
            not s.destroyed and not any(
                d.file or d.told == "before" for d in devices):
        return "left behind"
    for name in "old", "new":
        here = [d for d in devices if d.at == name and d.knows]
        bucket = getattr(s, name)
        if here and bucket.change and not bucket.blob and all(
                d.repaired and not d.unsent and not d.does for d in here):
            if any(d.file == "ok" for d in here) or \
                    not held and not any(d.told for d in devices):
                return "repair"
    return None


def explore(b, faults=(), **options):
    """The number of states, and the problems with the shortest way to each"""
    if "bare" in faults:
        b = b._replace(file=None)
    first = start(b)
    came, todo, found = {first: None}, deque([first]), {}
    while todo:
        s = todo.popleft()
        bad = problem(s)
        if bad:
            if bad not in found:
                way, at = [], s
                while came[at]:
                    name, at = came[at]
                    way.append(name)
                found[bad] = way[::-1]
            continue
        for name, new in steps(s, faults, **options):
            if new not in came:
                came[new] = name, s
                todo.append(new)
    return len(came), found


ALL = "file", "blob", "segment", "blocked"


class Files(unittest.TestCase):
    def test_no_change_is_sent_without_its_file_in_silence(self):
        for b in READER, COPY:
            for faults in (), ("bare",), ALL, ALL + ("bare",):
                with self.subTest(b=b, faults=faults):
                    self.assertEqual({}, explore(b, faults, tell="any")[1])

    def test_controls(self):
        self.assertIn("silent", explore(READER, ALL, tell="own")[1])
        self.assertIn("silent", explore(READER, ALL, tell="any",
                                        hold=False)[1])
        self.assertIn("silent", explore(COPY, ("bare",))[1])
        self.assertIn("evicted", explore(READER, ALL, tell="any",
                                         ask=False)[1])
        self.assertIn("evicted", explore(READER, tell="any", ask=False,
                                         spare=False)[1])
        self.assertIn("left behind", explore(READER, tell="any",
                                             look=False)[1])

    def test_asking_is_enough_before_evicting(self):
        for b in READER, COPY:
            self.assertEqual({}, explore(b, ALL + ("bare",), tell="any",
                                         spare=False)[1])


if __name__ == "__main__":
    unittest.main()
