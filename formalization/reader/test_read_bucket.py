#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = ["cbor2==6.1.5", "cryptography==50.0.2"]
# ///
"""Checks read_bucket.py against the shared vectors, and with small buckets
that are whole, damaged or incomplete.

The package cryptography checks all vectors. Those that don't take long are
opened with the reader's own cipher too.
"""

import hashlib
import importlib.util
import io
import json
import os
import pathlib
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

sys.dont_write_bytecode = True
import read_bucket as reader  # noqa: E402

HERE = pathlib.Path(__file__).resolve().parent
VECTORS = HERE.parent.parent / "docs/storage-sync-vectors"
spec = importlib.util.spec_from_file_location(
    "generate_operations", VECTORS / "generate-operations.py")
ops = importlib.util.module_from_spec(spec)
spec.loader.exec_module(ops)
enc = ops.encryption
OUTCOMES = {"invalid-segment": "invalid", "another-key": 4}


def load(name):
    return json.loads((VECTORS / name).read_text())


ENCRYPTION, OPERATIONS = load("encryption.json"), load("operations.json")


def keys_of(graph):
    return reader.Keys(*(bytes.fromhex(graph[k]) for k in ("key", "id")))


KEYS = keys_of(ENCRYPTION["graph"])


def sealed(v):
    return enc.seal(enc.GRAPH, v["kind"], bytes.fromhex(v["salt"]),
                    v["objectName"], content_of(v["content"]))


def content_of(v):
    return b"".join(map(piece, v["pieces"])) if "pieces" in v else piece(v)


def piece(p):
    if "from" in p:
        whole = sealed(next(v for v in ENCRYPTION["envelopes"]
                            if v["name"] == p["from"]))
        return whole[p["offset"]:][:p["length"]]
    return sealed(p["sealed"]) if "sealed" in p else enc.piece_bytes(p)


def plaintext(v):
    return bytes.fromhex(v["cbor"]) if "cbor" in v else content_of(v)


def opened(data, name):
    return b"".join(reader.opened(io.BytesIO(data), len(data), name, KEYS))


def step_of(data, name):
    """What refuses an object, or None"""
    try:
        if reader.kind_of(name) == reader.BLOB:
            digest = hashlib.sha256(opened(data, name)).digest()
            return None if KEYS.blob_name(digest) == name else 6
        reader.read_object(io.BytesIO(data), len(data), name, KEYS)
    except reader.Unreadable as error:
        return error.step


class Vectors(unittest.TestCase):
    case = None

    def each(self, vectors):
        self.assertTrue(vectors)
        for v in vectors:
            self.case = v["name"]
            yield v

    def shortDescription(self):
        """Names the vector at which a test fails"""
        return self.case

    def test_keys_and_names(self):
        for graph in [ENCRYPTION["graph"], *ENCRYPTION["otherGraphs"]]:
            keys = keys_of(graph)
            self.assertEqual(
                [keys.id.hex(), keys.encryption.hex(), keys.names.hex()],
                [graph[k] for k in ("keyId", "encryptionKey", "nameKey")])
        names = ENCRYPTION["names"]
        for v in names["contentTags"]:
            self.assertEqual(v["tag"], KEYS.content_tag(
                v["kind"], bytes.fromhex(v["content"])).hex())
        for v in names["blobTags"]:
            self.assertEqual("blobs/v1/" + v["tag"],
                             KEYS.blob_name(bytes.fromhex(v["hash"])))
        for v in self.each(names["segmentNames"]):
            self.assertEqual(
                reader.segment_place(v["objectName"]),
                (bytes.fromhex(v["device"]), v["first"], v["last"],
                 bytes.fromhex(v["tagPrefix"]))
                if v["outcome"] == "valid" else None)
        for n, padded in ENCRYPTION["padme"]:
            self.assertEqual(reader.padded(n), padded)

    def test_key_codes(self):
        codes = ENCRYPTION["keyCodes"]
        for code in [codes["code"], *(v["code"] for v in codes["accepted"])]:
            self.assertEqual(reader.read_key_code(code).hex(), codes["key"])
        for v in self.each(codes["refused"]):
            with self.assertRaises(ValueError):
                reader.read_key_code(v["code"])

    def check_envelopes(self, longest):
        kinds = set()
        for v in self.each(ENCRYPTION["envelopes"]):
            if v["length"] <= longest:
                data = sealed(v)
                self.assertEqual(hashlib.sha256(data).hexdigest(), v["sha256"])
                self.assertEqual(opened(data, v["objectName"]),
                                 content_of(v["content"]))
                kinds.add(v["kind"])
        self.assertEqual(len(kinds), 4)
        for v in self.each(ENCRYPTION["refused"]):
            data = content_of(v)
            if len(data) <= longest:
                self.assertEqual(step_of(data, v["objectName"]),
                                 v["step"] or OUTCOMES[v["outcome"]])

    def test_envelopes(self):
        self.assertTrue(reader.ChaCha20Poly1305, "the package is missing")
        self.check_envelopes(2 ** 30)

    def test_envelopes_with_the_own_cipher(self):
        with mock.patch.object(reader, "ChaCha20Poly1305", None):
            self.check_envelopes(70_000)

    def read(self, v, read):
        """What the reader takes from a plaintext, and its outcome"""
        try:
            return read(plaintext(v), v["objectName"], KEYS), "valid"
        except (reader.Malformed, reader.Wrong):
            return None, "invalid"
        except reader.Unreadable as error:
            return None, "invalid" if error.step == 6 else error.step

    def test_statuses_and_directories(self):
        for v in self.each(ENCRYPTION["statuses"]):
            found, outcome = self.read(v, reader.status)
            self.assertEqual(outcome, v["outcome"])
            if found:
                wanted = v["status"]
                ids = [i.to_bytes(16, "big").hex() for i in range(
                    wanted["lastIdsBelow"])] if "lastIdsBelow" in wanted \
                    else wanted["lastIds"]
                retired = found["retired"]
                self.assertEqual(
                    [found["count"], [i.hex() for i in found["last_ids"]],
                     found["name"], found["program"],
                     retired and [retired[0], retired[1].hex()]],
                    [wanted["count"], ids, wanted["name"], wanted["program"],
                     wanted["retired"]])
        for v in self.each(ENCRYPTION["directories"]):
            found, outcome = self.read(v, reader.directory)
            self.assertEqual(outcome, v["outcome"])
            if outcome == "valid":
                self.assertEqual([d.hex() for d in found],
                                 v["directory"]["devices"])

    def test_segments(self):
        for v in self.each(OPERATIONS["segments"]):
            found, outcome = self.read(v, reader.segment)
            self.assertEqual(outcome, v["outcome"])
            if "operations" in v:
                self.assertEqual(
                    [hashlib.sha256(data).hexdigest() for data in found],
                    [o["sha256"] for o in v["operations"]])
            elif found is not None:
                self.assertEqual(len(found), v["manyOperations"]["count"])

    def test_changes(self):
        for v in self.each(OPERATIONS["operations"]):
            verdict, name, _ = reader.classify(plaintext(v))
            self.assertEqual((verdict, name and name.hex()),
                             (v["outcome"], v.get("id")))

    def test_merge(self):
        def tags(found):
            return sorted([name.hex(), index, *rest]
                          for (name, index), *rest in found)

        for v in self.each(load("merge.json")["vectors"]):
            found = [reader.classify(bytes.fromhex(c["cbor"]))
                     for c in v["changes"]]
            graph = reader.Graph({name: change for verdict, name, change
                                  in found if verdict == "valid"})
            self.assertEqual(
                tags((t, *e) for t, e in graph.state.edges.items()),
                sorted([*e["tag"], e["source"], e["label"], e["sink"]]
                       for e in v["edges"]))
            self.assertEqual(sorted(graph.nodes), sorted(v["nodes"]))
            versions = sorted((t for tags in graph.current.values()
                               for t in tags), key=graph.order)
            self.assertEqual(
                [[[t[0].hex(), t[1]], *graph.versions[t][:3]]
                 for t in versions],
                [[w["tag"], w["node"], w["hash"] and bytes.fromhex(w["hash"]),
                  w["size"]] for w in v["versions"]])
            contents = {n: [h and h.hex() for h in graph.contents(n)]
                        for n in graph.current}
            self.assertEqual({n: c for n, c in contents.items() if len(c) > 1},
                             v.get("conflicts", {}))
            self.assertEqual({n: sorted(c, key=lambda h: h or "")
                              for n, c in contents.items() if c != [None]},
                             v["values"])
            self.assertEqual(
                {n: {"created": a and list(a), "modified": b and list(b)}
                 for n, (a, b) in graph.state.times.items()}, v["times"])


A, B, NODE, FILE = enc.DEV_A, enc.DEV_B, ops.N_A, b"a long text " * 9_000
LABEL_TEXT = "a\tb"
FIRST = ops.without(ops.operation(
    ops.add_edge(ops.ORIGIN, ops.LABEL, NODE),
    ops.add_edge(reader.PLAIN_LABELS, ops.LABEL, ops.LABEL),
    ops.set_data(ops.LABEL, LABEL_TEXT.encode()),
    ops.set_data(NODE, b"old")), 2)
OLD = enc.change_id(FIRST), 3
SECOND = ops.operation(ops.set_data(NODE, FILE, OLD, inline=False),
                       k2=OLD[0], counter=1)
OTHER = ops.without(ops.operation(ops.add_node(ops.N_Q), device=B), 2)
RIVAL = ops.operation(ops.set_data(NODE, None, OLD), device=B,
                      k2=enc.change_id(OTHER))
NEWER = ops.operation({0: 77}, device=B, k2=enc.change_id(OTHER))
BROKEN = ops.operation({0: 1}, device=B, k2=enc.change_id(OTHER))


class WholeBuckets(unittest.TestCase):
    """The program as a person runs it"""

    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.root = pathlib.Path(folder.name)
        self.graph = self.root / "copy/some/prefix" / KEYS.graph.hex()
        self.out = self.root / "out"
        self.first = self.put_segment(A, 1, FIRST)
        self.second = self.put_segment(A, 2, SECOND)
        self.other = self.put_segment(B, 1, OTHER)
        self.put(enc.status_name(A), enc.status(A, 2, [
            enc.change_id(SECOND), enc.change_id(OTHER)]))
        self.put(enc.status_name(B), enc.status(B, 1, [], retired=[0, A]))
        self.put(enc.DIRECTORY_NAME, enc.directory([A, B]))
        self.blob = self.put(enc.blob_name(FILE), FILE)

    def put(self, name, content, graph=enc.GRAPH):
        path = self.graph / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(enc.seal(graph, reader.kind_of(name), bytes(32), name,
                                  content))
        return path

    def put_segment(self, device, first, *changes):
        content = enc.segment(device, first, changes)
        return self.put(enc.segment_name(
            content, device, first, first + len(changes) - 1), content)

    def files(self, folder):
        return {str(p.relative_to(folder)): p.read_bytes()
                for p in folder.rglob("*") if p.is_file()}

    def run_it(self, code=None, options=(), copy=None, out=None):
        ran = subprocess.run(
            [sys.executable, "-B", *options, HERE / "read_bucket.py",
             copy or self.root / "copy", out or self.out],
            input=code or enc.key_code(enc.GRAPH.key), text=True,
            capture_output=True)
        return ran.returncode, ran.stdout + ran.stderr

    def test_everything_is_there(self):
        before = self.files(self.root)
        # Without site-packages there is no package cryptography.
        for options, slow in ((), False), (("-S",), True):
            out = self.root / ("out%d" % slow)
            status, said = self.run_it(options=options, out=out)
            self.assertEqual(status, 0, said)
            self.assertIn("Nothing is missing", said)
            self.assertEqual("so this is slow" in said, slow)
            files = self.files(out)
            digest = hashlib.sha256(FILE).hexdigest()
            self.assertEqual(files["data/" + digest], FILE)
            nodes = json.loads(files["nodes.json"])
            self.assertEqual(nodes.keys(), {
                ops.ORIGIN, ops.LABEL, NODE, ops.N_Q, reader.PLAIN_LABELS})
            data, = nodes[NODE]["data"]
            self.assertEqual(data["file"], "data/" + digest)
            earlier, = nodes[NODE]["earlier"]
            self.assertEqual(earlier["text"], "old")
            self.assertIn("%s\t%s\t%s\ta\\tb\n" % (
                ops.ORIGIN, ops.LABEL, NODE), files["edges.tsv"].decode())
            devices = json.loads(files["devices.json"])
            self.assertEqual(devices[B.hex()], {
                "name": "Test device", "changes": 1,
                "retired": "1970-01-01T00:00:00.000Z"})
        after = self.files(self.root)
        self.assertEqual({name: data for name, data in after.items()
                          if name.startswith("copy")}, before)
        self.assertEqual({name.split("/")[0] for name in after},
                         {"copy", "out0", "out1"})

    def problems(self, *wanted):
        status, said = self.run_it()
        self.assertEqual(status, 1, said)
        self.assertEqual((self.out / "report.txt").read_text(), said)
        for words in wanted:
            self.assertIn(words, said)
        self.assertEqual(said.count("\n- "), len(wanted), said)

    def flip(self, path):
        data = bytearray(path.read_bytes())
        data[-1] ^= 1
        path.write_bytes(data)

    def test_missing_segment(self):
        self.first.unlink()
        self.problems("positions 1 to 1", OLD[0].hex() + " is missing")

    def test_missing_last_segment(self):
        self.second.unlink()
        self.problems(
            "positions 2 to 2", enc.change_id(SECOND).hex() + " is missing",
            "data/%s is no node's data" % hashlib.sha256(FILE).hexdigest())

    def test_damaged_segment(self):
        self.flip(self.other)
        self.problems("The changes in it are missing",
                      enc.change_id(OTHER).hex() + " is missing")

    def test_missing_file(self):
        self.blob.unlink()
        self.problems("missing: the data of " + NODE)
        nodes = json.loads((self.out / "nodes.json").read_text())
        self.assertIsNone(nodes[NODE]["data"][0]["file"])

    def test_damaged_file(self):
        self.flip(self.blob)
        self.problems("can't be read: it is damaged",
                      "missing: the data of " + NODE)
        self.assertFalse((self.out / "data/unfinished").exists())

    def test_conflict_with_a_deletion(self):
        self.put_segment(B, 2, RIVAL)
        self.problems("The data of %s is in conflict" % NODE)
        nodes = json.loads((self.out / "nodes.json").read_text())
        self.assertTrue(nodes[NODE]["conflict"])
        self.assertEqual([v["deleted"] for v in nodes[NODE]["data"]],
                         [True, False])

    def test_changes_that_it_cannot_use(self):
        content = ops.cbor2.dumps([1, KEYS.graph, B, 2, 4, [
            *map(enc.cbor, (NEWER, BROKEN)), b"?"]], canonical=True)
        self.put(enc.segment_name(content, B, 2, 4), content)
        self.problems("only a newer program", "breaks a rule of the format",
                      "has a change that is damaged")

    def test_statuses_and_directory(self):
        (self.graph / enc.status_name(B)).unlink()
        self.flip(self.graph / enc.DIRECTORY_NAME)
        self.problems("The status of the device %s is missing" % B.hex(),
                      "directory can't be read", "The list of devices")

    def test_objects_that_it_does_not_know(self):
        other = self.graph / "ops/v2/x\n"
        other.parent.mkdir()
        other.write_bytes(b"")
        (self.graph / "linked").symlink_to(self.root)
        self.put(enc.blob_name(b"b"), b"b", enc.OTHER_KEY)
        newer = enc.cbor([2, "?"])
        self.put(enc.segment_name(newer, B, 2, 2), newer)
        (self.graph / "snapshots").mkdir()
        (self.graph / "snapshots/1").write_bytes(b"")
        self.problems(r"'ops/v2/x\n' wasn't read", "'linked' wasn't read",
                      "sealed with another key", "a newer program wrote it")

    def test_refusals(self):
        code = enc.key_code(enc.GRAPH.key)
        other = enc.key_code(enc.OTHER_KEY.key)
        full = self.root / "full"
        full.mkdir()
        (full / "x").touch()
        before = self.files(self.root)
        for words, arguments in (
                ("isn't a key code", {"code": "gk1-" + "0" * 5}),
                ("typing mistake", {"code": code[:-1] + (
                    "0" if code[-1] != "0" else "8")}),
                ("key of another graph", {"code": other}),
                ("isn't an empty folder", {"out": full}),
                ("can't be inside", {"out": self.graph / "out"}),
                ("folder of one graph", {"copy": self.graph / "ops"})):
            status, said = self.run_it(**arguments)
            self.assertEqual(status, 1)
            self.assertIn(words, said)
            self.assertNotIn(arguments.get("code", code), said)
        self.assertEqual(self.files(self.root), before)
        self.assertFalse(self.out.exists())
        os.makedirs(self.root / "copy" / ("0" * 32) / "ops")
        self.assertIn("These are here", self.run_it()[1])


if __name__ == "__main__":
    unittest.main()
