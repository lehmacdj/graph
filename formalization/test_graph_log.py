#!/usr/bin/env python3
"""graph_log.py against the vectors that both programs are tested with."""

import json
import pathlib
import random
import subprocess
import sys
import unittest

import graph_log as g

VECTORS = pathlib.Path(__file__).parent.parent / "docs/storage-sync-vectors"


def load(name):
    return json.loads((VECTORS / name).read_text())


def whole(vector):
    """Its bytes, which long ones have as pieces"""
    if "cbor" in vector:
        return bytes.fromhex(vector["cbor"])
    pattern = bytes(range(251))
    data = b""
    for p in vector["pieces"]:
        if "hex" in p:
            data += bytes.fromhex(p["hex"])
        elif "patternLength" in p:
            n = p["patternLength"]
            data += (pattern * (n // 251 + 1))[:n]
        else:
            data += bytes.fromhex(p["repeat"]) * p["count"]
    assert len(data) == vector["length"], vector["name"]
    return data


class Vectors(unittest.TestCase):
    def test_operations(self):
        vectors = load("operations.json")["operations"]
        self.assertGreater(len(vectors), 200)
        for v in vectors:
            with self.subTest(v["name"]):
                verdict, name, _ = g.classify(whole(v))
                self.assertEqual(verdict, v["outcome"])
                self.assertEqual(name and name.hex(), v.get("id"))

    def test_ids(self):
        vectors = load("change-ids.json")
        for v in vectors["changeIds"]:
            with self.subTest(v["name"]):
                _, name, _ = g.classify(bytes.fromhex(v["change"]))
                self.assertEqual(name.hex(), v["id"])
        for v in vectors["noId"]:
            with self.subTest(v["name"]):
                verdict, _, _ = g.classify(bytes.fromhex(v["change"]))
                self.assertEqual(verdict, "no-id")

    def test_generated(self):
        """The fixtures are what their generators give now."""
        for name in "merge", "system-nodes":
            with self.subTest(name):
                made = subprocess.run(
                    [sys.executable, VECTORS / ("generate-%s.py" % name)],
                    capture_output=True, text=True, check=True).stdout
                self.assertEqual(
                    made, (VECTORS / (name + ".json")).read_text())

    def test_round_trip(self):
        rng = random.Random(1)

        def value(depth):
            kind = rng.randrange(8 if depth < 5 else 5)
            some = range(rng.randrange(4))
            return [
                lambda: rng.randrange(2 ** rng.choice((4, 8, 16, 32, 64))),
                lambda: -rng.randrange(1, 2 ** rng.choice((4, 8, 40, 64))),
                lambda: rng.randbytes(rng.randrange(30)),
                lambda: chr(233) * rng.randrange(20),
                lambda: rng.choice((g.NULL, g.TRUE)),
                lambda: [value(depth + 1) for _ in some],
                lambda: g.Tagged((rng.randrange(99), value(depth + 1))),
                lambda: g.Map({g.encode(value(depth + 1)): value(depth + 1)
                               for _ in some})][kind]()
        for _ in range(2000):
            v = value(0)
            self.assertEqual(g.decode(g.encode(v)), v)


if __name__ == "__main__":
    unittest.main()
