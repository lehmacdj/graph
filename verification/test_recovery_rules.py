#!/usr/bin/env python3
"""Rules that two agents settled by reading, now run by whole engines.

Uses the engines of test_protocol.py and test_merging.py with the options
that match the text (TEXT). Each rule also has a control without it. The
rules are in docs/storage-sync-next/choices-made-by-agents.md, under
rebuild-after-renumbering, restore-beside-writes, old-remote-bookkeeping
and history-upload-order.

`python3 verification/test_recovery_rules.py RUNS` repeats the longer
runs that the tracker counts.
"""

import random
import sys
import unittest
from collections import Counter

from test_merging import Graph, Member, Merge, merge
from test_protocol import (
    ALL, OPTIONS, Broken, Device, Op, Run, World, conflict, engine, shown)

TEXT = dict(rejoin="keep", patient=True, compare=True, flush="edits",
            known="all", partial=True, pending=True, live=True,
            rebuild="catch up", histories=True, first=True, needed="kept",
            own=True)
MERGE = dict(TEXT, order="others", heads="bucket", bookkeeping="delete",
             unread="wait")
CLONES = "copy", "unnoticed", "retire", "rebuild"


class PhoneRestores(Run):
    """The bucket loses changes. In the end nobody restores but a device
    without the full log, from an export of all that was ever written,
    while the others go on."""

    def __init__(self, seed, faults=(), **options):
        self.ever = {}
        super().__init__(seed, faults, restores="none", **options)

    def step(self, d):
        for key, op in d.op.items():
            self.ever.setdefault(key, op)
        return super().step(d)

    def finish(self):
        w = self.w
        self.calm_down()
        for d in self.devices:
            d.restore, d.source = False, None
        self.settle(4)
        phones = [d for d in self.devices if not d.full]
        if not phones:
            return
        phone = self.rng.choice(phones)
        phone.restore, phone.source = True, dict(self.ever)
        w.seen["phones"] += 1
        w.seen["phones that rebuild"] += phone.rebuilding
        for _ in range(60):
            d = self.rng.choice(self.devices)
            if self.rng.random() < 0.1:
                d.edit(self.rng)
            else:
                self.step(d)
        self.settle(8)
        for dev, status in w.bucket.status.items():
            held = {s for seg in w.bucket.list(dev)
                    if seg.hi <= status.head for s, _ in seg.items()}
            if not held.issuperset(range(1, status.head + 1)):
                raise Broken("a gap below the head", dev)
        new = self.device(w, True)
        new.behind = False
        self.devices.append(new)
        self.settle(4)
        want = w.added - w.removed
        for i, d in enumerate(self.devices):
            if shown(d) != want:
                raise Broken("device %d differs" % i, "missing",
                             want - shown(d), "extra", shown(d) - want)


def disagree(run):
    """Devices differ for good, and no conflict in the bucket says why."""
    try:
        run.go()
    except Broken:
        pass
    return len({frozenset(shown(d)) for d in run.devices}) > 1 and \
        not any(conflict(segs) for segs in run.w.bucket.segs.values())


def failures(kind, runs, faults, **options):
    bad, seen = [], Counter()
    for seed in range(runs):
        run = kind(seed, faults, **options)
        try:
            run.go()
        except Broken as e:
            bad.append((seed, e.args))
        seen.update(run.w.seen)
    return bad, seen


class RecoveryRules(unittest.TestCase):
    def test_all_rules_together(self):
        faults = ALL + ("copy", "export", "wait", "outage", "backup")
        self.assertEqual(failures(Run, 400, faults, **TEXT)[0], [])

    def test_mark_survives_a_crash(self):
        """rebuild_needed. The controls forget it in a crash, or at the end
        of the rebuild during which the change was renumbered."""
        for control, seeds in (("memory", (954, 2255, 2439)),
                               ("end", (3340, 8561, 12109))):
            for seed in seeds:
                for needed in "kept", control:
                    run = Run(seed, CLONES, **{**TEXT, "needed": needed})
                    self.assertEqual(disagree(run), needed == control)

    def test_waiting_changes_are_compared_first(self):
        """Without the rebuild, the comparison prevents these two."""
        for seed in 1229, 16500:
            for first in True, False:
                run = Run(seed, CLONES, **{
                    **TEXT, "needed": None, "first": first})
                self.assertEqual(disagree(run), not first)

    def world(self, kind=World, options=TEXT, *args):
        w = kind(random.Random(0), {**OPTIONS, **options}, *args)
        w.calm = True
        return w

    def settled(self, *devices):
        for _ in range(8):
            for d in devices:
                for step in engine(d.world, d):
                    if step == "idle":
                        break

    def write(self, d, fact):
        d.last += 1
        d.op[d.id, d.last] = Op(fact, frozenset())
        d.apply(d.id, d.last, d.op[d.id, d.last])

    def lose_the_second(self, w, phone):
        """The phone announces 1 to 5, and the bucket loses 2."""
        log = {}
        for fact in range(1, 6):
            self.write(phone, fact)
            log.update(phone.op)
            self.settled(phone)
        for seg in w.bucket.list(phone.id):
            if seg.covers(2):
                w.bucket.delete(seg)
        return log

    def test_restore_covers_its_own_id(self):
        for own in True, False:
            w = self.world(options={**TEXT, "own": own})
            phone = Device(w, False)
            self.settled(phone)
            log = self.lose_the_second(w, phone)
            self.write(phone, 6)  # Not announced, so ordinary upload has it.
            log.update(phone.op)
            phone.restore, phone.source = True, log
            self.settled(phone)
            new = Device(w, False)
            self.settled(new)
            self.assertEqual(shown(new), set(range(1, 7)) if own else {1})

    def test_restore_beside_a_rebuild(self):
        """A rebuild waits for the phone's own lost change. An export holds
        it, but the text refuses a restore while the phone rebuilds."""
        for beside in True, False:
            w = self.world(options={**TEXT, "beside": beside})
            phone = Device(w, False)
            self.settled(phone)
            log = self.lose_the_second(w, phone)
            phone.rebuilding, phone.rebuild_source = True, "snapshot"
            self.settled(phone)
            self.assertTrue(phone.rebuilding)
            phone.restore, phone.source = True, log
            self.settled(phone)
            self.assertEqual(phone.rebuilding, not beside)
            self.assertEqual(shown(phone),
                             set(range(1, 6)) if beside else {1})

    def test_phone_restores(self):
        for faults in ("loss", "export"), (
                "loss", "export", "retire", "copy", "wait", "outage"):
            bad, seen = failures(PhoneRestores, 300, faults, **TEXT)
            self.assertEqual(bad, [])
            self.assertGreater(seen["own changes restored"], 20)
        bad, _ = failures(PhoneRestores, 100, ("loss", "export"),
                          **{**TEXT, "own": False})
        self.assertGreater(len(bad), 5)

    def test_merges(self):
        faults = "move", "copy", "retire", "rebuild", "wait", "loss"
        bad, seen = failures(Merge, 500, faults, **MERGE)
        self.assertEqual(bad, [])
        self.assertGreater(seen["merges that wait"], 100)

    def test_merge_with_a_change_that_cannot_go_up(self):
        """The others get all the history. If the merging device's own
        changes went first, they would get none."""
        bad, seen = failures(Merge, 400, ("wait", "held"), **MERGE)
        self.assertEqual(bad, [])
        self.assertGreater(seen["merges that wait"], 100)
        bad, _ = failures(Merge, 100, ("wait", "held"),
                          **{**MERGE, "order": "blocked"})
        self.assertGreater(len(bad), 0)

    def test_silent_devices_stay_behind(self):
        """A device of the old graph has a status and never wrote anything.
        If its row outlives the merge, a restore writes it to the target."""
        for rows in "delete", "keep":
            options = {**MERGE, "retired": "refuse", "empty": True,
                       "bookkeeping": rows}
            target = self.world(Graph, options)
            source = self.world(Graph, options, target)
            a, b = Member(target, True), Member(source, True)
            silent = source.new_id()
            source.bucket.put_status(silent, 0, False, None)
            self.settled(a, b)
            self.write(a, 1)
            self.write(b, 2)
            self.settled(a, b)
            self.assertIn(silent, b.table)
            for _ in merge(b, target):
                pass
            self.settled(b, a)
            self.assertIsNone(b.union)
            b.restore = True
            self.settled(b, a)
            self.assertEqual(shown(a), {1, 2})
            self.assertEqual(shown(b), {1, 2})
            self.assertEqual(silent in target.bucket.status, rows == "keep")


if __name__ == "__main__":
    if len(sys.argv) == 1:
        unittest.main()
    n = int(sys.argv[1])
    every = ALL + ("copy", "export", "wait", "outage", "backup")
    merging = "move", "copy", "retire", "rebuild", "wait", "loss"
    for name, kind, faults, options in (
            ("every fault", Run, every, TEXT),
            ("phone", PhoneRestores, ("loss", "export"), TEXT),
            ("phone, rebuilds", PhoneRestores,
             ("loss", "export", "rebuild"), TEXT),
            ("phone, rebuilds, beside", PhoneRestores,
             ("loss", "export", "rebuild"), {**TEXT, "beside": True}),
            ("merges", Merge, merging, MERGE),
            ("held changes", Merge, ("wait", "held"), MERGE)):
        found, _ = failures(kind, n, faults, **options)
        print(name, len(found), "of", n, "fail", found[:2], flush=True)
    for needed in "kept", "memory", "end", None:
        print("needed", needed, sum(
            disagree(Run(seed, CLONES, **{**TEXT, "needed": needed}))
            for seed in range(n)), "of", n, "disagree", flush=True)
