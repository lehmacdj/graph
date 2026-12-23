#!/usr/bin/env python3
"""Two compactors merge one log of the design in test_change_sets.py.

A segment has a range of positions, which only serve to find it, and a set of
changes. A compactor lists the log, opens each segment, and writes the union
over the whole range. Then it deletes what it opened, one at a time: a
segment goes only if another one that this pass opened or wrote, and that is
still there, holds all its changes and has a higher rank.

This visits every state of two compactors over two or three segments, with
writes that land late and at most one loss from outside. Nobody repairs. It
fails when a compactor deletes the last segment that holds a change. Checking
that the other segment is still there and deleting are one step here. A loss
between the two can still cost a change.

Options, off in the controls
  contents  delete by contents, not by the range of positions
  union     keep every change at a position, not just one
  relist    ask again which segments are there before each deletion
  ranked    delete only in favour of a segment with a higher rank
"""
import unittest
from collections import deque


def rank(segment):
    first, last, changes = segment
    return len(changes), first, last, tuple(sorted(changes))


def positions(segments):
    return {p for first, last, _ in segments for p in range(first, last + 1)}


def left_after_a_quiet_pass(segments):
    first, last = min(s[0] for s in segments), max(s[1] for s in segments)
    if positions(segments) != set(range(first, last + 1)):
        return 0  # Nothing is merged across a loss.
    every = segments | {(first, last, frozenset().union(
        *[s[2] for s in segments]))}
    return sum(not any(s[2] <= t[2] and rank(s) < rank(t) for t in every)
               for s in every)


def explore(segments, late=(), losses=0, turns=1, contents=True, union=True,
            relist=True, ranked=True):
    """Returns the number of states, the steps to a lost change or None, and
    the most segments that one more quiet pass leaves."""
    idle = "idle", (), (), None
    start = (frozenset(segments), frozenset(late), (idle, idle), losses,
             (turns, turns))
    came, todo, most = {start: None}, deque([start]), 0
    while todo:
        state = todo.popleft()
        there, flying, compactors, loss, left = state
        after = []
        for s in flying:
            after.append((f"{s} lands", (
                there | {s}, flying - {s}, compactors, loss, left)))
        for s in there if loss else ():
            after.append((f"{s} is lost", (
                there - {s}, flying, compactors, loss - 1, left)))
        for i, (phase, rest, opened, wrote) in enumerate(compactors):
            def go(name, compactor, there=there, flying=flying, left=left):
                after.append((f"compactor {i} {name}", (
                    there, flying, compactors[:i] + (compactor,) +
                    compactors[i + 1:], loss, left)))
            if phase == "idle":
                if left[i] and len(there) > 1:
                    go("lists", ("open", tuple(sorted(there, key=rank)), (),
                                 None),
                       left=left[:i] + (left[i] - 1,) + left[i + 1:])
            elif phase == "open" and rest:
                s = rest[0]
                go(f"opens {s}", ("open", rest[1:], opened + (
                    (s,) if s in there else ()), None))
            elif phase == "open":
                if len(opened) < 2 or positions(opened) != set(range(
                        min(s[0] for s in opened),
                        max(s[1] for s in opened) + 1)):
                    go("stops", idle)
                    continue
                kept = opened if union else {s[0]: s for s in opened}.values()
                new = (min(s[0] for s in opened), max(s[1] for s in opened),
                       frozenset().union(*[s[2] for s in kept]))
                go(f"writes {new}", ("delete", opened, opened, new),
                   there | {new})
                if new not in there:
                    go(f"writes {new}, which lands late", idle,
                       flying=flying | {new})
            elif not rest:
                go("ends", idle)
            else:
                s = rest[0]
                better = [t for t in set(opened) | {wrote} if t != s and (
                    s[2] <= t[2] if contents else
                    t[0] <= s[0] and s[1] <= t[1]) and (
                    not ranked or rank(s) < rank(t)) and (
                    not relist or t in there)]
                gone = there - {s} if better else there
                go(f"deletes {s}" if better else f"keeps {s}",
                   (phase, rest[1:], opened, wrote), gone)
                if s in there and any(not any(c in t[2] for t in gone)
                                      for c in s[2]):
                    steps = [after[-1][0]]
                    while came[state]:
                        step, state = came[state]
                        steps.append(step)
                    return len(came), steps[::-1], None
        if not after and there:
            most = max(most, left_after_a_quiet_pass(there))
        for step, new in after:
            if new not in came:
                came[new] = step, state
                todo.append(new)
    return len(came), None, most


def segment(first, last, *changes):
    return first, last, frozenset(changes)


A, B, C = segment(1, 1, "a"), segment(2, 2, "b"), segment(3, 3, "c")
TWIN = segment(2, 2, "B")
CASES = {
    "three segments": ((A, B, C), ()),
    "two segments at one position": ((A, B, TWIN), ()),
    "a change that was sent twice": ((A, B, segment(3, 3, "b")), ()),
    "a late second segment at a position": ((A, B), (TWIN,)),
    "a late next segment": ((A, B), (C,)),
}


class Merging(unittest.TestCase):
    def test_nothing_is_lost(self):
        for name, (there, late) in CASES.items():
            for losses in 0, 1:
                with self.subTest(name, losses=losses):
                    _, steps, most = explore(there, late, losses)
                    self.assertIsNone(steps)
                    self.assertEqual(most, 1)

    def test_controls_lose_a_change(self):
        for name, there, late, losses, options in (
                ("ranges", (A, B, TWIN), (), 1, dict(contents=False)),
                ("ranges, late", (A, B), (TWIN,), 1, dict(contents=False)),
                ("one change for each position", (A, B, TWIN), (), 0,
                 dict(contents=False, union=False)),
                ("no new listing", (A, B, C), (), 1, dict(relist=False))):
            with self.subTest(name):
                self.assertIsNotNone(explore(
                    there, late, losses, **options)[1])


if __name__ == "__main__":
    unittest.main()
