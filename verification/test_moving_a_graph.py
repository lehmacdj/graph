#!/usr/bin/env python3
"""One device moves its graph to another bucket, or merges it into another
graph, while its programs stop at any step.

The rules are those of docs/storage-sync-next/rebuilding-and-recovery.md (The
repair, Merging graphs, Moving a graph). The configuration entry and the
database can't change in one step. The entry names a bucket, and whether the
graph is paused. The database holds sync_state.remote, repair and
merge_remote, and which changes aren't sent.

The user changes the entry by hand at any time, also to a wrong bucket, asks
for a repair, moves the graph, also to a wrong bucket, and merges. A move asks
for the repair first and then changes the entry. The engine reads the entry
when it starts, and can go on with the old one for a while. The bucket "new" holds the graph of
another device, and "old" the first half of this one's.

This visits every state. It fails if
- something is sent to a bucket that the user never asked for: by a repair
  while the entry named it, or by a merge
- a status names a change that its bucket lacks
- the device has nothing left to do, but its bucket lacks a change it holds
- from some state no steps lead to all changes in the new bucket, also if the
  user never changes the entry by hand again
- the graph goes to a bucket that the entry didn't name when it was asked for,
  and that no move was to go to

Options
  asked    a repair moves the graph only to the bucket that the entry named
           when the user asked. Off: to the one that it names now
  waits    nothing is sent and no status is written before the repair has
           marked what the bucket lacks
  marks    forgetting a bucket marks all changes as not sent
  carries  the merge's transaction records the bucket in merge_remote, and no
           engine starts before the entry names it
  corrects an engine whose bucket is still the entry's takes a request for
           another one as its own
  pending  no move or merge begins before an engine has begun the last move

Either of waits and marks is enough for these checks. Marks alone sends every
change again. Without carries, an interrupted merge loses nothing, since the
engine finds another bucket in the entry than in the database, and stops.
"""
import unittest
from collections import deque, namedtuple

# repair: 0, 1 or 2. wanted: what the entry named when the user asked, or
# where a move goes. moving: that too, while a program carries it out.
State = namedtuple("State", "entry paused remote repair wanted carried "
                            "unsent knows engine merging buckets status asked "
                            "edited merged moving")
MINE = frozenset({"sent", "unsent"})
START = State("old", False, "old", 0, None, None, frozenset({"unsent"}),
              MINE, None, None,
              (("new", frozenset({"theirs"})), ("old", frozenset({"sent"})),
               ("wrong", frozenset())), (), frozenset({"old"}), 2, False, None)


def steps(s, asked=True, waits=True, marks=True, carries=True, corrects=True,
          pending=True):
    buckets = dict(s.buckets)

    def forget(remote, **more):
        return s._replace(remote=remote, repair=1, wanted=None,
                          unsent=s.knows if marks else s.unsent, **more)

    # The user, and programs other than the engine
    begun = not (pending and s.repair == 1 and s.wanted == s.entry
                 and s.entry != s.remote)
    if s.merging is None and not s.paused and begun:
        for bucket in buckets:
            if bucket != s.remote:
                yield f"a move to {bucket} pauses the entry", s._replace(
                    paused=True, merging="move", moving=bucket)
    if s.merging == "move" and s.engine is None:
        yield "the move asks for the repair", s._replace(
            repair=1, wanted=s.moving, merging="asked",
            asked=s.asked | {s.moving})
    if s.merging == "asked":
        yield "the move changes the entry", s._replace(
            entry=s.moving, merging="named")
    if s.edited and s.merging is None:
        for bucket in buckets:
            if bucket != s.entry:
                yield f"the entry names {bucket}", s._replace(
                    entry=bucket, edited=s.edited - 1)
    if not s.paused and s.merging is None:
        yield "the user asks for a repair", s._replace(
            repair=1, wanted=s.entry, asked=s.asked | {s.entry})
    if not s.merged and s.merging is None and s.remote != "new" and \
            not s.paused and begun:
        yield "a merge pauses the entry", s._replace(
            paused=True, merging="paused")
    if s.merging == "paused" and s.engine is None:
        yield "the merge changes the database", forget(
            "new", carried="new" if carries else None, merging="changed",
            merged=True, asked=s.asked | {"new"})
    if s.merging == "changed":
        yield "the merge changes the entry", s._replace(
            entry="new", merging="named")
    if s.merging == "named":
        yield "the merge is done", s._replace(
            carried=None, paused=False, merging=None, moving=None)
    if s.merging:
        yield "it is interrupted", s._replace(merging=None, moving=None)
    if s.paused and s.merging is None:
        yield "the user resumes", s._replace(
            entry=s.carried or s.entry, carried=None, paused=False)

    # The engine, with the entry as it was when it started
    if s.engine is None:
        if not s.paused and not s.carried:
            yield "the engine starts", s._replace(engine=s.entry)
        return
    yield "the engine stops", s._replace(engine=None)
    if s.engine != s.remote:
        if s.repair and (s.wanted == s.engine or not asked):
            yield "the engine forgets the old bucket", forget(s.engine)
        return
    there = buckets[s.engine]
    other = s.repair == 1 and s.wanted not in (None, s.engine)
    if other and not (corrects and s.entry == s.engine):
        return
    if s.repair == 1:
        yield "the repair marks what is missing", s._replace(
            repair=2, wanted=None, knows=s.knows | there,
            unsent=s.knows - there)
    if s.repair != 1 or not waits:
        sent = s.knows - s.unsent
        if s.unsent:
            yield "the engine sends", s._replace(
                unsent=frozenset(), status=((s.engine, s.knows),),
                buckets=tuple(sorted(
                    {**buckets, s.engine: there | s.unsent}.items())))
        if s.status != ((s.engine, sent),):
            yield "the engine writes its status", s._replace(
                status=((s.engine, sent),))
    if s.repair == 2 and not s.unsent:
        yield "the repair is done", s._replace(repair=0)


def problem(s):
    buckets = dict(s.buckets)
    if any(buckets[b] & MINE and b not in s.asked for b in buckets):
        return "sent to a bucket that nobody asked for"
    if any(ids - buckets[b] for b, ids in s.status):
        return "a status names what its bucket lacks"
    if not s.repair and not s.unsent and s.engine == s.remote and \
            s.knows - buckets[s.remote]:
        return "the bucket lacks a change that counts as sent"
    return None


def explore(**options):
    """Returns the number of states, a problem with the steps to it or None,
    and the steps to a state without a way on or None."""
    came, back, todo = {START: None}, {START: []}, deque([START])

    def way(s):
        names = []
        while came[s]:
            name, s = came[s]
            names.append(name)
        return names[::-1]

    while todo:
        s = todo.popleft()
        if problem(s):
            return len(came), (problem(s), way(s)), None
        for name, new in steps(s, **options):
            if new not in came:
                came[new] = name, s
                back[new] = []
                todo.append(new)
            back[new].append(s)
    good = [s for s in came if MINE | {"theirs"} <= dict(s.buckets)["new"]]
    reach = set(good)
    while good:
        for s in back[good.pop()]:
            if s not in reach:
                reach.add(s)
                good.append(s)
    stuck = next((s for s in came if s not in reach), None)
    return len(came), None, stuck and way(stuck)


class Moving(unittest.TestCase):
    def test_all_changes_arrive_where_the_user_wants_them(self):
        _, found, stuck = explore()
        self.assertIsNone(found)
        self.assertIsNone(stuck)

    def test_controls(self):
        self.assertEqual("sent to a bucket that nobody asked for",
                         explore(asked=False)[1][0])
        self.assertEqual("a status names what its bucket lacks",
                         explore(waits=False, marks=False)[1][0])

    def test_what_these_checks_do_not_need(self):
        for option in "corrects", "pending":
            with self.subTest(option):
                self.assertEqual((None, None), explore(**{option: False})[1:])


if __name__ == "__main__":
    unittest.main()
