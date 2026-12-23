#!/usr/bin/env python3
"""graph_log.py against the vectors that both programs are tested with."""

import json
import pathlib
import random
import unittest

import graph_log as g

VECTORS = pathlib.Path(__file__).parent.parent / "docs/storage-sync-vectors"


class Vectors(unittest.TestCase):
    def test_operations(self):
        vectors = json.loads((VECTORS / "operations.json").read_text())
        self.assertGreater(len(vectors["operations"]), 100)
        for v in vectors["operations"]:
            if "cbor" in v:
                verdict, _, _ = g.classify(bytes.fromhex(v["cbor"]))
                self.assertEqual(verdict, v["outcome"], v["name"])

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
