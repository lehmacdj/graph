#!/usr/bin/env python3
"""What users see when a bucket loses objects and nobody restores it.

All other runs of whole engines end with restores. These use the engines
of test_protocol.py, end every fault, let the devices sync until nothing
changes, and only then look. After that the first device restores, and
then every device does, to see what that repairs.

  restart  whether every device restarts when the faults end. Otherwise
           an engine goes on, and doesn't check its own prefix again
"""

import unittest
from collections import Counter

from test_protocol import Broken, Run, World, shown


class Unrestored(Run):
    def __init__(self, seed, faults=(), restart=True, **options):
        super().__init__(seed, faults, restores="none", **options)
        self.restart, self.count = restart, Counter()

    def look(self, when, want):
        """What is wrong now, and whether anything tells the user"""
        w, count = self.w, self.count
        heads = {dev: s.head for dev, s in w.bucket.status.items()}
        there = {(dev, s) for dev, segs in w.bucket.segs.items()
                 for seg in segs for s, _ in seg.items()
                 if seg.hi <= heads.get(dev, 0)}
        ops = {k for d in self.devices for k in d.op}
        wrong = [d for d in self.devices if shown(d) != want]
        for d in wrong:
            # It lacks what a head announces, it knows an id that has no
            # status or a lower head than before, or it has own changes
            # that it can't publish.
            gap = any(h > d.vv.get(dev, 0) for dev, h in heads.items())
            fell = any(status.head > heads.get(dev, -1)
                       for dev, status in d.table.items())
            told = "gap" if gap else "status" if fell else \
                "pending" if d.owed or d.own(d.uploaded) else "nothing"
            count[when, "device shows", told] += 1
        if wrong:
            count[when, "runs"] += 1
            count[when, "runs that miss"] += any(
                want - shown(d) for d in wrong)
            count[when, "runs with extra"] += any(
                shown(d) - want for d in wrong)
            count[when, "hidden"] += max(
                len(want - shown(d)) for d in self.devices)
        stuck = sum(len(d.own(d.uploaded)) + sum(
            1 for dev, s in d.op if s <= d.owed.get(dev, 0))
            for d in self.devices)
        count[when, "pending"] += stuck
        count[when, "runs with pending"] += bool(stuck)
        count[when, "lost"] += len({k for k in ops if k[0] in heads and
                                    k not in there} if wrong else ())
        return not wrong

    def finish(self):
        w = self.w
        engines = dict(self.engines)
        kept = self.calm_down()
        if not self.restart:
            self.engines.update(engines)
        want = kept if {"outage", "invalid"} & set(self.faults) else \
            w.added - w.removed
        for turn in range(12):
            if all(shown(d) == want and not d.own(d.uploaded)
                   for d in self.devices):
                self.count["turns", turn] += 1
                break
            self.settle(1)
        self.look("before", want)
        self.restore(self.devices[0])
        self.settle(6)
        self.look("first", want)
        for d in self.devices:
            if d.full or w.options["partial"]:
                self.restore(d)
        self.settle()
        self.look("all", want)

    def restore(self, d):
        """It covers the device's own id too. In the engines that part is
        the own-remote check, which runs at a start."""
        d.restore = True
        self.engines.pop(d, None)


def look(runs, faults, restart=True, start=0, **options):
    count = Counter()
    for seed in range(start, start + runs):
        run = Unrestored(seed, faults, restart, **options)
        try:
            run.go()
        except Broken as e:
            count["broken", e.args[0]] += 1
        count.update(run.count)
        count.update({"lost objects": sum(
            1 for t in run.w.trace if t[0] in ("lost", "lost status"))})
    return count


RULES = dict(rejoin="keep", compare=True, flush="edits", known="all",
             partial=True, live=True)
WAIT = {**RULES, "patient": True}


class WithoutRestores(unittest.TestCase):
    def test_no_loss(self):
        """Without losses nobody has to restore anything."""
        count = look(400, ("rebuild", "retire", "copy", "outage", "export",
                           "wait"), pending=True, **RULES)
        self.assertEqual(count["before", "runs"], 0)
        # Every device has synced three times at most.
        self.assertEqual(sum(count["turns", n] for n in range(4)), 400)

    def test_losses(self):
        waits = look(1200, ("loss",), **WAIT)
        sends = look(1200, ("loss",), **RULES)
        for count in waits, sends:
            self.assertGreater(count["before", "runs that miss"], 50)
            # The first device's restore brings every edit back.
            self.assertEqual(count["first", "runs that miss"], 0)
        # Only the device whose changes wait can tell.
        self.assertGreater(waits["before", "device shows", "nothing"], 40)
        self.assertLess(sends["before", "device shows", "nothing"], 10)
        # What waited never comes back twice.
        self.assertEqual(waits["all", "runs"], 0)
        self.assertGreater(sends["all", "runs"], 0)

    def test_no_restart(self):
        """An engine that goes on doesn't look for its lost changes."""
        runs = [look(1200, ("loss",), restart, **RULES)
                for restart in (True, False)]
        self.assertGreater(runs[1]["before", "runs"],
                           1.3 * runs[0]["before", "runs"])


if __name__ == "__main__":
    unittest.main()
