#!/usr/bin/env python3
"""The first step of a repair, and which engine takes a request for one.

The rules are those of docs/storage-sync-next/rebuilding-and-recovery.md (The
repair, Moving a graph). This visits every state of two small worlds.

Repairs. Devices share a bucket, and a segment holds one change. A listing
goes from segment to segment, and what it shows is read at once. Meanwhile
others upload, segments are lost, engines crash, and users ask again. Several
devices can repair at once, also two copies that share a device id. An upload
puts the segment, then replaces the status it started from, or starts again.
It fails if a repair ends while the bucket lacks a change that the device held
at the last request. What is lost once the last listing has shown it, or once
the device has uploaded it, doesn't count: only a new request can help then.

Requests. A user changes the entry in the configuration and asks for a repair
of the bucket that it names. Later, an engine for the new entry takes the place
of the one before. It fails if an engine ends a request for another bucket that
the entry still names, or if from some state no steps lead to its end.

Options, on in the design
  again    a request during the first step starts it again
  added    added segments don't hold up the first step. Off: two listings in
           a row must be the same
  lost     a segment that is gone since the last listing does
  entry    an engine reads the entry when a request names another bucket
  recheck  it also does when the first step starts again
  waits    an engine that isn't of the entry's bucket reads the entry again in
           each cycle. Off: it stops for good
"""
import unittest
from collections import deque, namedtuple

OPTIONS = dict(again=True, added=True, lost=True, entry=True, recheck=True,
               waits=True)

# stage: None, 1 (read) or 2 (send). key: the report that step 1 begins with.
# at: the last segment that the listing has passed. put: a change whose segment
# is there, with the status count that it started from. must: what the bucket
# has to hold at the end. gone: what was lost since the last request, after the
# listing had shown it.
Device = namedtuple(
    "Device", "log held unsent stage key before now at put must gone listings")
World = namedtuple("World", "devices bucket counts budget")
Budget = namedtuple("Budget", "asks losses crashes")
START = (-1, 0, "")


def device(log, held, unsent=""):
    return Device(log, frozenset(held), tuple(unsent), None, False, None,
                  frozenset(), None, None, frozenset(), frozenset(), 0)


def world(devices, bucket, asks, losses, crashes):
    logs = 1 + max(d.log for d in devices)
    counts = tuple(max([p for log, p, _ in bucket if log == n], default=0)
                   for n in range(logs))
    return World(tuple(devices), frozenset(bucket), counts,
                 Budget(asks, losses, crashes))


def changes(segments):
    return frozenset(change for _, _, change in segments)


def steps(w, o):
    """Yields the name of each step, the world after it, and what is wrong."""
    for i, d in enumerate(w.devices):
        def to(bucket=w.bucket, counts=w.counts, budget=w.budget, **new):
            devices = list(w.devices)
            devices[i] = d._replace(**new)
            return World(tuple(devices), bucket, counts, budget)
        name = f"d{i}"
        if w.budget.asks:
            yield f"{name} is asked", to(
                budget=w.budget._replace(asks=w.budget.asks - 1), stage=1,
                key=False, must=d.held, gone=frozenset(), **(
                    dict(at=None, before=None, now=frozenset(), put=None)
                    if d.stage != 1 else {})), None
        if w.budget.crashes and (d.at or d.put):
            yield f"{name} crashes", to(
                budget=w.budget._replace(crashes=w.budget.crashes - 1),
                at=None, before=None, now=frozenset(), put=None), None
        if d.stage == 1:
            if d.at is None:
                yield f"{name} begins", to(
                    key=True, before=None, now=frozenset(), at=START,
                    gone=frozenset(), listings=1), None
                continue
            rest = [s for s in w.bucket if s > d.at]
            if rest:
                s = min(rest)
                yield f"{name} lists {s}", to(
                    at=s, now=d.now | {s}, held=d.held | {s[2]}), None
                continue
            same = d.before is not None and (
                not o["lost"] or d.before <= d.now) and (
                o["added"] or d.now <= d.before)
            if not same:
                yield f"{name} lists again", to(
                    before=d.now, now=frozenset(), at=START, gone=frozenset(),
                    listings=min(d.listings + 1, 9)), None
            elif o["again"] and not d.key:
                yield f"{name} starts again", to(at=None), None
            else:
                lacking = d.held - changes(d.now)
                yield f"{name} marks {sorted(lacking)}", to(
                    stage=2, at=None, before=None, now=frozenset(),
                    unsent=tuple(sorted(lacking)), must=d.must - d.gone,
                    gone=frozenset(), listings=0), None
        elif d.put:
            change, count = d.put
            if w.counts[d.log] != count:
                yield f"{name}'s status is refused", to(put=None), None
            else:
                counts = list(w.counts)
                counts[d.log] += 1
                yield f"{name} announces {change}", to(
                    counts=tuple(counts), put=None,
                    unsent=tuple(c for c in d.unsent if c != change)), None
        elif d.unsent:
            change, count = d.unsent[0], w.counts[d.log]
            yield f"{name} puts {change}", to(
                bucket=w.bucket | {(d.log, count + 1, change)},
                put=(change, count)), None
        elif d.stage == 2:
            lacking = d.must - changes(w.bucket)
            yield f"{name} is done", to(stage=None, must=frozenset()), (
                f"the bucket lacks {sorted(lacking)}" if lacking else None)
    if w.budget.losses:
        for s in w.bucket:
            bucket = w.bucket - {s}
            devices = w.devices
            if s[2] not in changes(bucket):
                # A device that has yet to list or to send it still has to.
                devices = tuple(
                    d._replace(gone=d.gone | {s[2]})
                    if d.stage == 1 and s in d.now else
                    d if d.stage == 1 or s[2] in d.unsent and not (
                        d.put and d.put[0] == s[2]) else
                    d._replace(must=d.must - {s[2]}) for d in devices)
            yield f"{s} is lost", w._replace(
                devices=devices, bucket=bucket,
                budget=w.budget._replace(losses=w.budget.losses - 1)), None


def explore(first, step, is_end, **options):
    """Returns the number of states, the first problem with its steps or None,
    and the steps to a state from which no end is reached or None."""
    o = OPTIONS | options
    came, back, todo = {first: None}, {first: []}, deque([first])

    def way(w):
        names = []
        while came[w]:
            name, w = came[w]
            names.append(name)
        return names[::-1]

    while todo:
        w = todo.popleft()
        for name, new, problem in step(w, o):
            if problem:
                return len(came), (problem, way(w) + [name]), None
            if new not in came:
                came[new], back[new] = (name, w), []
                todo.append(new)
            back[new].append(w)
    good = [w for w in came if is_end(w)]
    reach = set(good)
    while good:
        for w in back[good.pop()]:
            if w not in reach:
                reach.add(w)
                good.append(w)
    stuck = next((w for w in came if w not in reach), None)
    return len(came), None, stuck and way(stuck)


def is_quiet(w):
    return all(d.stage is None and not d.unsent for d in w.devices)


BUCKET = {(0, 1, "a"), (1, 1, "b")}
WORLDS = {
    "another device sends": world(
        [device(0, "ab"), device(1, "abcd", "cd")], BUCKET, 2, 1, 1),
    "two repairs": world(
        [device(0, "ab"), device(1, "abc", "c")], BUCKET, 3, 1, 0),
    "two losses": world([device(0, "ab"), device(1, "ab")], BUCKET, 2, 2, 0),
    "copies that share an id": world(
        [device(0, "abc", "c"), device(0, "abd", "d")],
        {(0, 1, "a"), (0, 2, "b")}, 2, 1, 1),
}


# Which engine takes a request. bucket: that of the engine that runs. step:
# None, "own" (repairs), "stopped". asked: the bucket that the request names.
# want: whether the entry has named that bucket ever since.
Setting = namedtuple(
    "Setting", "entry read remote asked fresh bucket step want edits asks")


def setting_steps(s, o):
    for new in "AB":
        if s.edits and new != s.entry:
            yield f"the entry names {new}", s._replace(
                entry=new, edits=s.edits - 1,
                want=s.want and new == s.asked), None
    if s.asks and s.read is None:
        yield "the command reads the entry", s._replace(
            read=s.entry, asks=s.asks - 1), None
    if s.read:
        yield f"the command asks for {s.read}", s._replace(
            asked=s.read, read=None, fresh=True, want=s.read == s.entry), None
    if s.bucket != s.entry:
        yield f"an engine for {s.entry} takes over", s._replace(
            bucket=s.entry, step=None), None
    if s.step is None and s.asked:
        if s.asked == s.bucket:
            yield f"{s.bucket}'s engine begins", s._replace(
                step="own", remote=s.bucket, fresh=False), None
        elif s.remote == s.bucket:
            if o["entry"] and s.entry != s.bucket:
                if not o["waits"]:
                    yield f"{s.bucket}'s engine stops", s._replace(
                        step="stopped"), None
            else:
                yield f"{s.bucket}'s engine takes {s.asked}'s request", (
                    s._replace(step="own", fresh=False)), None
    elif s.step == "own" and s.fresh:
        yield f"{s.bucket}'s engine starts again", s._replace(
            step=None if o["recheck"] else "own",
            fresh=o["recheck"]), None
    elif s.step == "own":
        yield f"{s.bucket}'s engine is done", s._replace(
            step=None, asked=None, want=False), (
            f"{s.bucket}'s engine ended the request for {s.asked}"
            if s.asked != s.bucket and s.want else None)


def is_served(s):
    # A request for a bucket that the entry doesn't name any more waits for the
    # user, unless the graph is still in the entry's bucket.
    return s.asked is None or s.entry not in (s.asked, s.remote)


SETTING = Setting("A", None, "A", None, False, "A", None, False, 3, 3)


class Repair(unittest.TestCase):
    def test_a_repair_leaves_nothing_out(self):
        for name, first in WORLDS.items():
            with self.subTest(name):
                _, found, stuck = explore(first, steps, is_quiet)
                self.assertIsNone(found)
                self.assertIsNone(stuck)

    def test_controls(self):
        self.assertIsNotNone(explore(
            WORLDS["another device sends"], steps, is_quiet, again=False)[1])

    def test_each_request_is_served_by_its_bucket(self):
        _, found, stuck = explore(SETTING, setting_steps, is_served)
        self.assertIsNone(found)
        self.assertIsNone(stuck)
        self.assertIsNotNone(explore(
            SETTING, setting_steps, is_served, waits=False)[2])
        for option in "entry", "recheck":
            with self.subTest(option):
                self.assertIsNotNone(explore(
                    SETTING, setting_steps, is_served, **{option: False})[1])


if __name__ == "__main__":
    unittest.main()
