#!/usr/bin/env python3
"""Waiting changes that differ from the bucket's, in every order of events.

One reader has applied 1 to 3 of a device and lacks 4. History A's 5 and 6
wait on it. History B has another 5 and 6. Events upload or delete A, B or
B's 5 alone, let 4 arrive, start a discovery, or restart the engine. After
up to seven of them, 4 arrives and the reader discovers three times, in the
same run of the engine or after a restart. The rule is
hold-differing-waiting-changes in
docs/storage-sync-next/choices-made-by-agents.md.

  when   when the reader compares what waits with the bucket: in no
         discovery, once in each "run" of the engine, whenever the listed
         "segments" change, or in every "discovery"
  do     whether it takes the bucket's change ("replace") or applies
         nothing from there on ("hold"). "forget" is a control for "hold":
         a discovery that doesn't compare forgets where to stop
"""

import unittest
from collections import Counter, namedtuple

SEGMENTS = {"4": {4: "c4"}, "A": {5: "a5", 6: "a6"},
            "B": {5: "b5", 6: "b6"}, "B5": {5: "b5"}}
EVENTS = ("discover", "restart", "+4", "+A", "-A", "+B", "-B", "+B5")
HEAD = 6
Reader = namedtuple("Reader", "log waiting compared told stop",
                    defaults=(HEAD + 1,))


def contents(bucket):
    held = {}
    for name in bucket:
        for s, op in SEGMENTS[name].items():
            held.setdefault(s, set()).add(op)
    return held


def discover(reader, bucket, when, do):
    log, waiting, told = list(reader.log), dict(reader.waiting), reader.told
    if len(log) == HEAD:
        return reader
    held = contents(bucket)
    stop = min((s for s, ops in held.items()
                if len(ops) > 1 and s > len(log)), default=HEAD + 1)
    told |= stop <= HEAD
    hold = HEAD + 1 if do == "forget" else reader.stop
    if when == "discovery" or when == "segments" and \
            reader.compared != bucket or \
            when == "run" and reader.compared is None:
        hold = HEAD + 1
        for s, op in sorted(waiting.items()):
            if len(held.get(s, ())) == 1 and op not in held[s]:
                told = True
                if do == "replace":
                    waiting[s], = held[s]
                else:
                    hold = min(hold, s)
    stop = min(stop, hold)
    for s, ops in held.items():
        if len(log) < s < stop:
            waiting.setdefault(s, min(ops))
    while len(log) + 1 in waiting and (
            len(log) + 1 < stop or when is None):
        log.append(waiting.pop(len(log) + 1))
    return Reader(tuple(log), tuple(sorted(waiting.items())), bucket, told,
                  hold)


def restarted(reader):
    return reader._replace(compared=None, stop=HEAD + 1)


def happen(event, reader, bucket):
    if event == "restart":
        return restarted(reader), bucket
    change = {event[1:]}
    return reader, bucket | change if event[0] == "+" else bucket - change


def look(reader, bucket):
    """What is wrong in the end"""
    held = contents(bucket)
    fresh = ["c1", "c2", "c3"]  # What a new reader gets
    while len(held.get(len(fresh) + 1, ())) == 1:
        fresh += held[len(fresh) + 1]
    clash = any(len(ops) > 1 for ops in held.values())
    here = {*reader.log, *(op for _, op in reader.waiting)}
    if not clash and any(x != y for x, y in zip(reader.log, fresh)):
        yield "differs, told" if reader.told else "differs, silent"
    if {op[0] for op in reader.log[4:]} == {"a", "b"}:
        yield "mixed"
    if not clash and len(fresh) == HEAD > len(reader.log):
        yield "waits"
    if "a5" not in here and "a5" not in held.get(5, ()):
        yield "lost"


def explore(when, do=None, depth=7):
    start = frozenset("A")
    first = discover(Reader(("c1", "c2", "c3"), ((5, "a5"), (6, "a6")),
                            None, False), start, when, do)
    states = seen = {(first, start)}
    for _ in range(depth):
        states = {
            (discover(*state, when, do), state[1]) if event == "discover"
            else happen(event, *state)
            for state in states for event in EVENTS} - seen
        seen = seen | states
    found = Counter()
    for reader, bucket in seen:
        bucket |= {"4"}
        for restart in False, True:
            last = restarted(reader) if restart else reader
            for _ in range(3):
                last = discover(last, bucket, when, do)
            found.update(look(last, bucket))
    return found


class WaitingChanges(unittest.TestCase):
    def test_no_comparison(self):
        self.assertGreater(explore(None)["differs, silent"], 0)

    def test_replacing(self):
        for when in "run", "segments", "discovery":
            found = explore(when, "replace")
            self.assertGreater(found["lost"], 0)
            self.assertGreater(found["mixed"], 0)

    def test_holding(self):
        """What stays silent is a change that applied while the bucket held
        nothing at its seq. The other one came later."""
        for when in "segments", "discovery":
            found = explore(when, "hold")
            self.assertEqual(found["lost"] + found["mixed"], 0)
            self.assertGreater(found["waits"], 0)
            self.assertLess(found["differs, silent"],
                            explore("run", "hold")["differs, silent"])
            self.assertEqual(found["differs, told"],
                             explore("discovery", "hold")["differs, told"])
        self.assertGreater(explore("segments", "forget")["differs, told"],
                           explore("segments", "hold")["differs, told"])


if __name__ == "__main__":
    for rule in ((None,), ("run", "replace"), ("segments", "replace"),
                 ("discovery", "replace"), ("run", "hold"),
                 ("segments", "forget"), ("segments", "hold"),
                 ("discovery", "hold")):
        print(*rule, dict(sorted(explore(*rule).items())))
    unittest.main()
