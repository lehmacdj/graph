#!/usr/bin/env python3
"""An announced change that loses against another history, and the cleanup by
hand (docs/storage-sync-next/copies-and-device-identity.md, Two histories in
the bucket).

D announces its change 2. An older copy of the bucket comes back, and a copy
of D that nothing noticed announces its own change 2, and perhaps 3. D may
have written its change 3 meanwhile. Then every engine syncs, and the user
deletes D's segments of the other history and rebuilds every device from the
bucket, as steps 3 and 4 say. The deletion and the rebuild are simplified.

Rules for D's changes under its old id
  text   only the waiting ones move to the new id
  model  test_protocol.py also moves the announced ones that it still holds,
         from the first difference on
"""
import copy
import random
import unittest
from unittest import mock

from test_protocol import (OPTIONS, Device, Op, World, engine, shown)
from test_recovery_rules import TEXT

split = Device.split


def only_waiting(device, old, seq):
    split(device, old, max(seq, device.announced.get(old, 0) + 1))


class Clones(World):
    def shared_ids(self):
        return True


def sync(w, *devices):
    for _ in range(16):
        for d in devices:
            for step in engine(w, d):
                if step == "idle":
                    break


def edit(w, d, fact):
    d.last += 1
    d.op[d.id, d.last] = Op(fact, frozenset())
    d.apply(d.id, d.last, d.op[d.id, d.last])
    w.added.add(fact)


def lost_after_the_cleanup(rule, waiting, further):
    with mock.patch.object(Device, "split",
                           only_waiting if rule == "text" else split):
        w = Clones(random.Random(0), {**OPTIONS, **TEXT, "faults": ()})
        w.calm = True
        d, reader = Device(w, True), Device(w, True)
        edit(w, d, "shared")
        sync(w, d, reader)
        twin = copy.copy(d)
        vars(twin).update(d.state())
        older = copy.deepcopy((w.bucket.segs, w.bucket.status))
        edit(w, d, "X")
        sync(w, d)
        w.bucket.segs, w.bucket.status = older
        edit(w, twin, "Y")
        if further:
            edit(w, twin, "Z")
        sync(w, twin)
        if waiting:
            edit(w, d, "W")
        sync(w, d, reader, twin)
    kept = {s: op for (dev, s), op in twin.op.items() if dev == twin.id}
    for seg in w.bucket.list(twin.id):
        if any(kept.get(s) != op for s, op in seg.items()):
            w.bucket.delete(seg)
    for device in d, twin, reader:
        for dev in w.bucket.segs:
            for seg in w.bucket.list(dev):
                device.op.update({(dev, s): op for s, op in seg.items()})
        device.facts, device.dead, device.vv = {}, set(), {}
        for (dev, s), op in sorted(device.op.items()):
            device.apply(dev, s, op)
    return w.added - shown(d) - shown(twin) - shown(reader)


class AnnouncedDifference(unittest.TestCase):
    def test_the_edit_is_gone_everywhere(self):
        for waiting in False, True:
            for further in False, True:
                with self.subTest(waiting=waiting, further=further):
                    self.assertEqual({"X"}, lost_after_the_cleanup(
                        "text", waiting, further))
                    self.assertEqual(
                        set() if further else {"X"},
                        lost_after_the_cleanup("model", waiting, further))


if __name__ == "__main__":
    unittest.main()
