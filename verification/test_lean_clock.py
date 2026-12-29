"""The rules of lean/Clock.lean against the clock's vectors.

The chapter on the clock leaves the exact steps to the definitions `edit` and
`receive` there. The two programs are tested with the same vectors, so this
keeps all three together.
"""

import json
import pathlib
import subprocess
import unittest

HERE = pathlib.Path(__file__).parent
VECTORS = HERE.parent / "docs/storage-sync-vectors/cbor-and-clocks.json"


class LeanClock(unittest.TestCase):
    def test_vectors(self):
        vectors = json.loads(VECTORS.read_text())["hlc"]
        self.assertGreater(len(vectors), 50)
        self.assertEqual({v["event"] for v in vectors}, {"local", "receive"})
        run = subprocess.run(
            ["lean", "+v4.32.2", "--run", HERE / "lean/Clock.lean"],
            input=json.dumps(vectors), text=True, capture_output=True)
        self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
        results = json.loads(run.stdout)
        self.assertEqual(len(results), len(vectors))
        for v, result in zip(vectors, results):
            with self.subTest(v["name"]):
                self.assertEqual(result, v["result"])


if __name__ == "__main__":
    unittest.main()
