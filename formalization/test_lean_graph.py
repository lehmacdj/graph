"""The definitions of lean/Graph.lean against the vectors of merge.json.

The theorems there say that a device computes what the set of its changes
amounts to, by definitions of both. This test runs the same definitions, so a
rule that they state wrongly fails here, where the proofs would still pass.
"""

import importlib.util
import json
import pathlib
import random
import subprocess
import unittest

import graph_log as g

HERE = pathlib.Path(__file__).parent
VECTORS = HERE.parent / "docs/storage-sync-vectors"
RANDOM = 300


def arrival(data):
    """The bytes of a change as the program reads them"""
    outcome, name, change = g.classify(data)
    found = {"id": name.hex(), "outcome": outcome}
    if outcome != "valid":
        return found

    def listed(ts):
        return [[t[0].hex(), t[1]] for t in ts]

    def one(a):
        kind, thing, *rest = g.resolved(name, a)
        if kind == 1:
            return ["addEdge", *thing]
        if kind == 2:
            return ["removeEdge", *thing, listed(rest[0])]
        if kind == 3:
            return ["addNode", thing, rest[0]]
        if kind == 4:
            return ["removeNode", thing, listed(rest[0])]
        digest, size, _ = rest[0]
        return ["setData", thing, digest and [digest.hex(), size],
                listed(rest[1])]
    return {**found, "time": change.stamp, "import": change.imported,
            "actions": [one(a) for a in change.actions]}


def expected(v):
    """What the program must show for a vector"""
    rows = [[f["tag"], ["edge", f["source"], f["label"], f["sink"]]]
            for f in v["edges"]]
    rows += [[f["tag"], ["node", f["node"]]] for f in v["nodeTags"]]
    rows += [[f["tag"], ["data", f["node"],
                         f["hash"] and [f["hash"], f["size"]]]]
             for f in v["versions"]]
    contents = {}
    for f in v["versions"]:
        contents.setdefault(f["node"], set()).add(f["hash"])
    values = {n: True if len(hashes) > 1 else hashes[0]
              for n, hashes in v["values"].items()}
    return {"rows": sorted(rows), "tombstones": sorted(v["tombstones"]),
            "nodes": v["nodes"], "contents": contents, "values": values,
            "times": {n: t for n, t in v["times"].items()
                      if any(t.values())}}


def shown(result):
    times = {n: {"created": result["created"][n],
                 "modified": result["modified"][n]}
             for n in result["created"]}
    return {"rows": sorted(result["rows"]),
            "tombstones": sorted(result["tombstones"]),
            "nodes": sorted(result["nodes"]),
            "contents": {n: set(cs) for n, cs in result["contents"].items()
                         if cs},
            "values": {n: v for n, v in result["values"].items() if v},
            "times": {n: t for n, t in times.items() if any(t.values())}}


def random_vectors():
    spec = importlib.util.spec_from_file_location(
        "generate_merge", VECTORS / "generate-merge.py")
    made = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(made)
    for number in range(RANDOM):
        made.random_history("lean-%d" % number)
    return made.VECTORS


class LeanGraph(unittest.TestCase):
    maxDiff = None

    def check(self, vectors):
        rng = random.Random(1)
        cases = []
        for v in vectors:
            arrivals = [arrival(bytes.fromhex(c["cbor"]))
                        for c in v["changes"]]
            nodes = sorted({n for n in (
                *v["nodes"], *v["times"], *v["values"],
                *(x for a in arrivals for one in a.get("actions", ())
                  for x in one[1:4] if isinstance(x, str)))})
            # They arrive twice, and some first wait for a newer program.
            again = arrivals * 2
            rng.shuffle(again)
            again = [{"id": a["id"], "outcome": "waits"}
                     for a in rng.sample(arrivals, len(arrivals) // 2)
                     ] + again
            for order in arrivals, arrivals[::-1], again:
                cases.append((v, {"nodes": nodes, "arrivals": order}))
        run = subprocess.run(
            ["lean", "+v4.32.2", "--run", HERE / "lean/Graph.lean"],
            input=json.dumps([c for _, c in cases]), text=True,
            capture_output=True)
        self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
        results = json.loads(run.stdout)
        self.assertEqual(len(results), len(cases))
        for (v, _), result in zip(cases, results):
            wanted = expected(v)
            with self.subTest(v["name"]):
                self.assertEqual(shown(result), wanted)

    def test_vectors(self):
        vectors = json.loads((VECTORS / "merge.json").read_text())["vectors"]
        self.assertGreater(len(vectors), 50)
        self.check(vectors)

    def test_random(self):
        self.check(random_vectors())


if __name__ == "__main__":
    unittest.main()
