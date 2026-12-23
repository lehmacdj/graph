#!/usr/bin/env python3
"""Whole engines while a graph moves to another bucket.

Uses the engines of test_protocol.py on two buckets. The rules are in
rebuilding-and-recovery.md, under Restoring a remote (Moving a graph).
The user pauses every other device, changes the entry of the first one,
which keeps the full log, and restores into the empty bucket. Later the
others change their entries one by one. Clients go on editing throughout.

  synced       whether the first device first downloads everything that the
               others had announced in the old bucket. "applied" also
               lets it wait until its log is complete, and no change
               waits for the clock or an upgrade there. "restored" also
               restores the old bucket first, which shows what is there
               under a lost status
  finished     whether the others change their entries only after the first
               restore has finished
  paused       whether the others are paused, or go on with the old bucket
  bookkeeping  what a device does with the statuses that it read in the
               old bucket: "clear" forgets them, "keep" keeps them

Left out: blobs, the directory, and all that test_protocol.py leaves out.
"""

import random
import unittest

from test_protocol import (
    OPTIONS, Run, World, survey)


class Move(Run):
    def __init__(self, seed, faults=(), **options):
        options = {**OPTIONS, "synced": True, "paused": True,
                   "bookkeeping": "keep", "finished": False,
                   "faults": faults, **options}
        super().__init__(seed, **options)
        self.faults = faults
        self.old, self.new = self.w, World(self.rng, options)
        self.new.first = self.old
        self.moving = False

    def step(self, d):
        self.w = d.world
        if self.moving and d.world is self.old and \
                self.old.options["paused"]:
            return "idle"
        return super().step(d)

    def switch(self, d):
        self.engines.pop(d, None)
        d.world, d.seen = self.new, None
        if self.old.options["bookkeeping"] == "clear":
            d.table, d.heads = {}, {}

    def behind(self, d):
        """Has the device yet to get something announced?"""
        return any(status.head > d.vv.get(dev, 0)
                   for dev, status in self.old.bucket.status.items()
                   if dev != d.id)

    def go(self):
        rng, first = self.rng, self.devices[0]
        for _ in range(rng.randint(50, 400)):
            self.w = self.old
            self.random_step()
        self.moving = True
        while self.old.late:
            self.old.land()
        self.old.calm = True
        applied = self.old.options["synced"] in ("applied", "restored")
        if applied:
            first.behind = False
        if self.old.options["synced"] == "restored":
            self.engines.pop(first, None)  # A whole restore, from here on.
            first.restore = True
        for _ in range(3000):
            # Only then does the user change its entry.
            if first.rebuilding or first.retired or first.copied or \
                    self.old.options["synced"] and self.behind(first) or \
                    applied and not first.complete() or \
                    self.old.options["synced"] == "restored" and \
                    first.restore:
                self.w = self.old
                self.old.options["paused"] = False
                first.rejoin = first.retired
                self.step(first)
                self.old.options["paused"] = self.new.options["paused"]
        self.old.calm = False
        # Both graphs count their facts and ids together.
        self.new.facts, self.new.ids = self.old.facts, self.old.ids
        self.new.new_id = self.old.new_id
        self.new.added, self.new.removed = self.old.added, self.old.removed
        self.new.seen = self.old.seen
        self.switch(first)
        first.restore = True
        for _ in range(rng.randint(50, 900)):
            d = rng.choice(self.devices)
            if rng.random() < 0.1:
                d.world.facts = max(self.old.facts, self.new.facts)
                d.edit(rng)
                self.old.facts = self.new.facts = d.world.facts
            elif rng.random() < 0.01 and d.world is self.old:
                if not (first.restore and self.old.options["finished"]):
                    self.switch(d)
            elif self.new.late and rng.random() < 0.02:
                self.new.land()
            else:
                self.step(d)
        self.jobs = []
        while self.old.late:
            self.old.land()
        for d in self.devices:
            if d.world is self.old:
                self.switch(d)
        self.w = self.new
        self.finish()
        return self


RULES = dict(rejoin="keep", patient=True, flush="edits", known="all",
             partial=True)


class Moving(unittest.TestCase):
    def failures(self, *faults, runs=400, **options):
        return survey(runs, faults, Move, **options)[0]

    def test_moving(self):
        self.assertEqual(self.failures("loss", runs=800, **RULES), [])
        self.assertEqual(self.failures("loss", bookkeeping="clear",
                                       **RULES), [])

    def test_changes_that_wait(self):
        """The first device has downloaded some that it can't apply yet."""
        rules = dict(RULES, live=True)
        self.assertGreater(len(self.failures("wait", **rules)), 20)
        self.assertEqual(self.failures(
            "wait", runs=800, synced="applied", **rules), [])
        self.assertEqual(self.failures(
            "wait", runs=800, waiting=True, **rules), [])

    def test_adopted_rules(self):
        """The others may change their entries at any time if changes
        behind a lost one wait, but not if they are renumbered."""
        rules = dict(RULES, live=True, pending=True, partial=False,
                     rebuild="catch up")
        faults = "loss", "copy", "retire", "rebuild"
        self.assertEqual(self.failures(runs=2000, **rules), [])
        self.assertEqual(self.failures(*faults, runs=800, **rules), [])
        self.assertGreater(len(self.failures(runs=2000, **{
            **rules, "patient": False, "compare": True})), 0)

    def test_lost_status_before_a_move(self):
        """The old bucket lost the status of another device. The first one
        can't tell that it lacks changes, unless it restores there."""
        rules = dict(RULES, live=True, pending=True, partial=False,
                     rebuild="catch up")
        self.assertGreater(len(self.failures(
            "loss", "fall", runs=2000, synced="applied", **rules)), 0)
        self.assertEqual(self.failures(
            "loss", "fall", runs=2000, synced="restored", **rules), [])

    def test_restore_first(self):
        """The others change their entries before the restore is done."""
        self.assertGreater(len(self.failures(runs=4000)), 0)
        self.assertEqual(self.failures(runs=4000, finished=True), [])

    def test_order(self):
        """The first device has to be up to date, and the others paused."""
        self.assertGreater(len(self.failures(synced=False)), 50)
        self.assertGreater(len(self.failures(synced=False, **RULES)), 50)
        self.assertGreater(len(self.failures(paused=False, **RULES)), 50)


if __name__ == "__main__":
    unittest.main()
