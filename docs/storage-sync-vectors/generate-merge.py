#!/usr/bin/env python3
"""Generate merge.json, the shared test vectors of
docs/storage-sync-next/merge-semantics.md: what a set of changes amounts to.

The results come from formalization/graph_log.py, a model that was written from
the specification alone, independent of both implementations. For each vector
except the random ones, this file also says by hand what has to come out, and
the generator fails if the model gives something else. It also fails if the
result depends on the order in which the changes are applied. Run:
./generate-merge.py > merge.json
"""

import hashlib
import importlib.util
import itertools
import json
import sys
from pathlib import Path

sys.dont_write_bytecode = True
_spec = importlib.util.spec_from_file_location(
    "graph_log",
    Path(__file__).resolve().parents[2] / "formalization/graph_log.py")
g = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(g)

WALL = 1_760_000_000_000
DEVICES = {c: bytes([ord(c)]) * 16 for c in "ABC"}
# Far enough apart that any use of them in an order or a time shows
ZONES = {"A": 540, "B": -300, "C": 0}
O = g.ORIGIN
N, M, P, L, K = ("%s%011d" % (c, 1) for c in "NMPLK")
# The id of a change that never arrives
ABSENT = bytes.fromhex("505152535455565758595a5b5c5d5e5f")


def sha(data):
    return hashlib.sha256(data).digest()


# Actions. A tag is the index of an action in the same change, or
# (name of the change, index).

def edge(s, l, o):
    return {0: 1, 1: s, 2: l, 3: o}


def unedge(s, l, o, *tags):
    return {0: 2, 1: s, 2: l, 3: o, 4: tags}


def node(n, created=None, modified=None):
    return {0: 3, 1: n, **({5: list(created)} if created else {}),
            **({6: modified} if modified is not None else {})}


def unnode(n, *tags):
    return {0: 4, 1: n, 4: tags}


def data(n, content, *replaces):
    """content is a text, or None for a deletion"""
    if content is None:
        return {0: 5, 1: n, 2: g.NULL, 5: replaces}
    raw = content.encode()
    return {0: 5, 1: n, 2: sha(raw), 3: len(raw), 4: raw, 5: replaces}


def stored(n, content, size):
    """content travels as a file, and the change gives this size"""
    action = data(n, content)
    del action[4]
    return {**action, 3: size}


class History:
    """Changes by name, each made after those that it names"""

    def __init__(self, vector):
        self.vector, self.ids, self.bytes = vector, {}, {}
        self.last = {}

    def add(self, name, actions, device="A", at=None, imported=False,
            zone=None, program="ge 1.4.2", twin=False, more={}, end=b""):
        """at is the wall time after WALL, or that and a counter. Twins have
        the same random bytes and no previous change. more are other fields
        of the change, and end is what follows it."""
        at = len(self.ids) * 1000 if at is None else at
        wall, counter = at if isinstance(at, tuple) else (at, 0)
        fields = {
            0: 1, 1: DEVICES[device], 3: WALL + wall, 4: counter,
            5: [self.full(a) for a in actions],
            7: sha(("%s/%s" % (self.vector, "" if twin else name))
                   .encode())[:8],
            8: program, 9: ZONES[device] if zone is None else zone}
        if device in self.last and not twin:
            fields[2] = self.last[device]
        if imported:
            fields[6] = g.TRUE
        encoded = g.encode({**fields, **more}) + end
        verdict, id, _ = g.classify(encoded)
        self.ids[name], self.bytes[name] = id, (encoded, verdict)
        self.last[device] = id

    def full(self, action):
        def tag(t):
            if isinstance(t, int):
                return t
            name, index = t
            return [ABSENT if name is None else self.ids[name], index]
        return {k: sorted((tag(t) for t in v), key=g.encode)
                if isinstance(v, tuple) else v for k, v in action.items()}

    def state(self, order):
        """What the changes amount to if they are applied in this order"""
        state = g.State()
        for name in order:
            encoded, verdict = self.bytes[name]
            if verdict == "valid":
                state.apply(self.ids[name], g.classify(encoded)[2])
        settled = {self.ids[n] for n, (_, v) in self.bytes.items()
                   if v in ("valid", "invalid")}
        return state, state.tombstones(settled)


def result(history, state, tombstones):
    """The expected state as JSON"""
    stamps = {}
    for name, (encoded, verdict) in history.bytes.items():
        if verdict == "valid":
            stamps[history.ids[name]] = g.classify(encoded)[2].stamp

    def tag(t):
        return [t[0].hex(), t[1]]
    known = {n for e in state.edges.values() for n in e}
    known |= set(state.nodes.values()) | set(state.times) | {O}
    known |= {d[0] for d in state.data.values()}
    versions = sorted(state.data, key=lambda t: (*stamps[t[0]], *t))
    values = {}
    for n in sorted(known):
        contents = {d[1] for d in state.versions(n).values()}
        if contents - {None}:
            values[n] = sorted((c.hex() if c else "" for c in contents))
    # By the earliest current version of each content
    in_order = {n: list(dict.fromkeys(
        state.data[t][1] for t in versions if state.data[t][0] == n))
        for n in values}
    conflicts = {n: [c and c.hex() for c in contents]
                 for n, contents in in_order.items() if len(contents) > 1}
    return {
        "edges": [{"tag": tag(t), "source": e[0], "label": e[1],
                   "sink": e[2]} for t, e in sorted(state.edges.items())],
        "nodeTags": [{"tag": tag(t), "node": n}
                     for t, n in sorted(state.nodes.items())],
        "versions": [{
            "tag": tag(t), "node": state.data[t][0],
            "hash": state.data[t][1] and state.data[t][1].hex(),
            "size": state.data[t][2]} for t in versions],
        "values": {n: [c or None for c in v] for n, v in values.items()},
        "nodes": [n for n in sorted(known) if state.exists(n)],
        "tombstones": [tag(t) for t in sorted(tombstones)],
        "times": {n: {"created": c and list(c), "modified": m and list(m)}
                  for n, (c, m) in sorted(state.times.items())},
        **({"conflicts": conflicts} if conflicts else {}),
    }


VECTORS = []


def vector(name, note, changes, edges=(), nodes=(), values={}, times={},
           tombstones=0, versions=None):
    """changes are (name, actions, options). The rest is what must come out:
    the live edges, the nodes that exist besides the origin, the contents of
    each node that has data in the order in which programs list them, some
    times after WALL as (created, modified), how many tombstones there are,
    and the versions in their order."""
    history = History(name)
    for change, actions, options in changes:
        history.add(change, actions, **options)
    expected = finish(history, name, note)

    def same(what, found, wanted):
        if found != wanted:
            sys.exit("%s: the %s are %s, not %s" % (name, what, found, wanted))
    same("edges", sorted((e["source"], e["label"], e["sink"])
                         for e in expected["edges"]), sorted(edges))
    same("nodes", set(expected["nodes"]), {O, *nodes})
    values = {n: [c if c is None else sha(c.encode()).hex() for c in v]
              for n, v in values.items()}
    same("values", expected["values"], {
        n: sorted(v, key=lambda c: c or "") for n, v in values.items()})
    same("conflicts", expected.get("conflicts", {}),
         {n: v for n, v in values.items() if len(v) > 1})
    same("tombstones", len(expected["tombstones"]), tombstones)
    for n, wanted in times.items():
        found = expected["times"][n]
        same("times of " + n, tuple(
            t and (t[0] - WALL, t[1]) for t in found.values()), tuple(
                t if t is None or isinstance(t, tuple) else (t, 0)
                for t in wanted))
    if versions is not None:
        back = {i.hex(): n for n, i in history.ids.items()}
        same("versions", [(back[v["tag"][0]], v["tag"][1])
                          for v in expected["versions"]], versions)


def finish(history, name, note):
    names = list(history.ids)
    orders = itertools.permutations(names) if len(names) < 6 else [
        names, names[::-1], sorted(names, key=lambda n: sha(n.encode())),
        sorted(names, key=lambda n: history.ids[n])]
    found = [result(history, *history.state(o)) for o in orders]
    if any(f != found[0] for f in found):
        sys.exit(name + ": the order matters")
    expected = {
        "name": name, "note": note,
        "changes": [{"id": history.ids[n].hex(), "outcome": verdict,
                     "cbor": encoded.hex()}
                    for n, (encoded, verdict) in history.bytes.items()],
        **found[0]}
    VECTORS.append(expected)
    return expected


def edges():
    e = (N, L, M)
    ends = {N, M, L}
    vector("edge", "An edge makes its ends and its label exist.",
           [("add", [edge(*e)], {})], [e], ends)
    vector("edge-removed", "Without node tags, nothing is left.", [
        ("add", [edge(*e)], {}), ("remove", [unedge(*e, ("add", 0))], {})])
    vector("ends-stay", "Their node tags keep the ends of a removed edge.", [
        ("add", [node(N), node(M), edge(*e)], {}),
        ("remove", [unedge(*e, ("add", 2))], {})], [], {N, M})
    vector("concurrent-add-survives",
           "A removal kills only the tags that it lists.", [
               ("one", [edge(*e)], {}),
               ("two", [edge(*e)], {"device": "B"}),
               ("remove", [unedge(*e, ("one", 0))], {})], [e], ends)
    vector("both-tags-removed", "A removal can list several tags.", [
        ("one", [edge(*e)], {}), ("two", [edge(*e)], {"device": "B"}),
        ("remove", [unedge(*e, ("one", 0), ("two", 0))], {})])
    vector("two-tags-of-one-edge", "One change adds an edge twice.",
           [("add", [edge(*e), edge(*e)], {}),
            ("remove", [unedge(*e, ("add", 1))], {})], [e], ends)
    vector("own-tag-removed", "A change removes what it added itself, and "
           "adds it again.",
           [("add", [edge(*e), unedge(*e, 0), edge(*e)], {})], [e], ends)
    vector("tag-of-another-edge", "A removal kills the tags that it lists, "
           "whatever edge it names.", [
               ("add", [edge(*e), edge(P, L, M)], {}),
               ("remove", [unedge(*e, ("add", 1))], {})], [e], ends)
    vector("tag-of-a-node", "A remove-edge kills a node tag, and a "
           "remove-node kills the tag of an edge.", [
               ("add", [node(P), edge(*e)], {}),
               ("one", [unedge(*e, ("add", 0))], {}),
               ("two", [unnode(P, ("add", 1))], {})])
    vector("tag-that-never-arrives", "It stays as a tombstone.", [
        ("remove", [unedge(*e, (None, 0), (None, 3))], {})], tombstones=2)
    vector("index-that-does-not-exist", "A tag of a change that has no such "
           "action needs no tombstone once the change is there.", [
               ("add", [edge(*e)], {}),
               ("remove", [unedge(*e, ("add", 7))], {})], [e], ends)
    vector("concurrent-renames", "Both new edges stay.", [
        ("add", [edge(*e)], {}),
        ("one", [unedge(*e, ("add", 0)), edge(N, K, M)], {}),
        ("two", [unedge(*e, ("add", 0)), edge(N, P, M)], {"device": "B"})],
        [(N, K, M), (N, P, M)], {N, M, K, P})
    vector("concurrent-moves", "The same for its ends.", [
        ("add", [edge(*e)], {}),
        ("one", [unedge(*e, ("add", 0)), edge(P, L, M)], {}),
        ("two", [unedge(*e, ("add", 0)), edge(N, L, K)], {"device": "B"})],
        [(P, L, M), (N, L, K)], {N, M, L, P, K})
    vector("loop", "An edge whose source, label and sink are one node.",
           [("add", [edge(N, N, N)], {})], [(N, N, N)], {N})


def nodes():
    vector("node", "A node tag alone makes a node exist.",
           [("add", [node(N)], {})], [], {N}, times={N: (0, 0)})
    vector("node-removed", "Its times stay.", [
        ("add", [node(N)], {}), ("remove", [unnode(N, ("add", 0))], {})],
        times={N: (0, 1000)})
    vector("concurrent-node-tag", "Another node tag survives.", [
        ("one", [node(N)], {}), ("two", [node(N)], {"device": "B"}),
        ("remove", [unnode(N, ("one", 0))], {})], [], {N})
    vector("deleted-node-with-a-new-edge", "A concurrent edge survives the "
           "deletion of a node, and the node with it.", [
               ("add", [node(N), node(M), edge(N, L, M), data(N, "a")], {}),
               ("delete", [unedge(N, L, M, ("add", 2)),
                           unnode(N, ("add", 0)),
                           data(N, None, ("add", 3))], {}),
               ("edge", [edge(M, K, N)], {"device": "B"})],
           [(M, K, N)], {N, M, K})
    vector("deleted-before-all-arrived", "The deleting device lacked an "
           "earlier change, which brings the node back.", [
               ("add", [node(N), node(M)], {}),
               ("edge", [node(N), edge(N, L, M), data(N, "a")], {}),
               ("later", [edge(N, K, M)], {}),
               ("delete", [unedge(N, K, M, ("later", 0)),
                           unnode(N, ("add", 0))], {"device": "B"})],
           [(N, L, M)], {N, M, L}, {N: ["a"]})
    vector("deleted-label", "A node that is only a label exists while an edge "
           "has it.", [
               ("add", [edge(N, L, M), edge(N, K, M)], {}),
               ("delete", [unedge(N, L, M, ("add", 0))], {})],
           [(N, K, M)], {N, K, M})


def versions():
    vector("data", "A node with data exists without a node tag.",
           [("set", [data(N, "a")], {})], [], {N}, {N: ["a"]})
    vector("data-of-the-origin", "The origin can have data.",
           [("set", [data(O, "a")], {})], [], (), {O: ["a"]})
    vector("data-replaced", "The later version is the only one.", [
        ("one", [data(N, "a")], {}), ("two", [data(N, "b", ("one", 0))], {})],
        [], {N}, {N: ["b"]})
    vector("deletion", "It stays as a version. The node doesn't exist.", [
        ("one", [data(N, "a")], {}),
        ("two", [data(N, None, ("one", 0))], {})], versions=[("two", 0)])
    vector("conflict", "Two devices set the data concurrently.", [
        ("first", [data(N, "a")], {}),
        ("one", [data(N, "b", ("first", 0))], {}),
        ("two", [data(N, "c", ("first", 0))], {"device": "B"})],
        [], {N}, {N: ["b", "c"]}, versions=[("one", 0), ("two", 0)])
    vector("conflict-with-a-deletion", "An edit and a deletion conflict.", [
        ("first", [data(N, "a")], {}),
        ("one", [data(N, "b", ("first", 0))], {}),
        ("two", [data(N, None, ("first", 0))], {"device": "B"})],
        [], {N}, {N: ["b", None]})
    vector("equal-contents", "Two versions, but one value.", [
        ("one", [data(N, "a")], {}), ("two", [data(N, "a")], {"device": "B"})],
        [], {N}, {N: ["a"]}, versions=[("one", 0), ("two", 0)])
    vector("equal-contents-of-other-sizes", "The hash alone tells contents "
           "apart. A wrong size is a writer's mistake.", [
               ("one", [stored(N, "a", 1)], {}),
               ("two", [stored(N, "a", 2)], {"device": "B"})],
           [], {N}, {N: ["a"]}, versions=[("one", 0), ("two", 0)])
    vector("equal-deletions", "Two deletions are no conflict.", [
        ("first", [data(N, "a")], {}),
        ("one", [data(N, None, ("first", 0))], {}),
        ("two", [data(N, None, ("first", 0))], {"device": "B"})],
        versions=[("one", 0), ("two", 0)])
    vector("conflict-resolved", "One version replaces both.", [
        ("one", [data(N, "a")], {}), ("two", [data(N, "b")], {"device": "B"}),
        ("both", [data(N, "b", ("one", 0), ("two", 0))], {})],
        [], {N}, {N: ["b"]}, versions=[("both", 0)])
    vector("resolved-twice", "Two devices resolve a conflict in opposite "
           "ways, which is a conflict again.", [
               ("one", [data(N, "a")], {}),
               ("two", [data(N, "b")], {"device": "B"}),
               ("a", [data(N, "a", ("one", 0), ("two", 0))], {}),
               ("b", [data(N, "b", ("one", 0), ("two", 0))],
                {"device": "B"})],
           [], {N}, {N: ["a", "b"]}, versions=[("a", 0), ("b", 0)])
    # The hash of "b" is smaller than that of "a".
    vector("content-written-again", "One device writes b, and replaces it "
           "with a. Another writes b again without having seen that. The "
           "first b is gone, so a is listed first.", [
               ("b", [data(N, "b")], {}),
               ("a", [data(N, "a", ("b", 0))], {}),
               ("again", [data(N, "b")], {"device": "B"})],
           [], {N}, {N: ["a", "b"]}, versions=[("a", 0), ("again", 0)])
    vector("content-twice-current", "Three devices write a, b and a again. "
           "The earliest version of a content decides its place, so a is "
           "listed first.", [
               ("a", [data(N, "a")], {}),
               ("b", [data(N, "b")], {"device": "B"}),
               ("again", [data(N, "a")], {"device": "C"})],
           [], {N}, {N: ["a", "b"]},
           versions=[("a", 0), ("b", 0), ("again", 0)])
    vector("conflict-with-an-import", "The time of an import counts for no "
           "node's times, but for the order of the contents, like that of any "
           "other change.", [
               ("late", [data(N, "a")], {"at": 3000}),
               ("import", [data(N, "b")],
                {"device": "B", "at": 2000, "imported": True}),
               ("early", [data(N, "c")], {"device": "C", "at": 1000})],
           [], {N}, {N: ["c", "b", "a"]}, {N: (None, 3000)},
           versions=[("early", 0), ("import", 0), ("late", 0)])
    vector("replaces-another-node", "A replaces list kills the version of "
           "another node. No writer does this. The other node isn't "
           "touched.", [
               ("one", [data(N, "a"), node(M), data(M, "m")], {}),
               ("two", [data(N, "b", ("one", 0), ("one", 2))], {})],
           [], {N, M}, {N: ["b"]}, {N: (None, 1000), M: (0, 0)})
    vector("replaces-an-edge", "A replaces list kills the tag of an edge.", [
        ("one", [edge(N, L, M), node(N)], {}),
        ("two", [data(N, "a", ("one", 0))], {})], [], {N}, {N: ["a"]})
    vector("removal-kills-a-version", "A remove-node kills a version.", [
        ("one", [data(N, "a"), node(M)], {}),
        ("two", [unnode(M, ("one", 0))], {})], [], {M})


def order():
    same = {"at": 5}
    vector("order-by-time", "Versions are listed by the time of their change, "
           "not by the order of arrival.", [
               ("late", [data(N, "a")], {"at": 9}),
               ("early", [data(N, "b")], {"device": "B", "at": 3})],
           [], {N}, {N: ["b", "a"]}, versions=[("early", 0), ("late", 0)])
    vector("order-by-counter", "The counter decides between equal times, as a "
           "number.", [
               ("ten", [data(N, "a")], {"at": (5, 10)}),
               ("nine", [data(N, "b")], {"device": "B", "at": (5, 9)}),
               ("large", [data(N, "c")], {"device": "C", "at": (5, 300)})],
           [], {N}, {N: ["b", "a", "c"]},
           versions=[("nine", 0), ("ten", 0), ("large", 0)])
    # The ids decide, whatever the devices are.
    trial = History("order-by-id")
    for c in "ABC":
        trial.add(c, [data(N, c)], device=c, **same)
    by_id = sorted("ABC", key=lambda c: trial.ids[c])
    if by_id == list("ABC") or by_id == list("CBA"):
        sys.exit("order-by-id: the ids are in the order of the devices")
    vector("order-by-id", "The ids of the changes decide between equal "
           "clocks, bytewise.",
           [(c, [data(N, c)], {"device": c, **same}) for c in "ABC"],
           [], {N}, {N: by_id}, versions=[(c, 0) for c in by_id])
    vector("order-by-index", "The index decides within a change, as a "
           "number.",
           [("one", [data(N, "v%d" % i) for i in range(11)], {})],
           [], {N}, {N: ["v%d" % i for i in range(11)]},
           versions=[("one", i) for i in range(11)])
    vector("order-with-zones", "A zone changes no order. Sorted by the time "
           "that each device showed, or by the time less the zone, these are "
           "in another order.",
           [(c, [data(N, c)], {"at": at, "zone": zone}) for c, at, zone in (
               ("a", 3000, 330), ("b", 1000, 540), ("c", 2000, -300))],
           [], {N}, {N: ["b", "c", "a"]},
           versions=[("b", 0), ("c", 0), ("a", 0)])
    vector("order-with-the-opposite-zones", "The same with zones of the "
           "other sign.",
           [(c, [data(N, c)], {"at": at, "zone": zone}) for c, at, zone in (
               ("a", 3000, -330), ("b", 1000, -540), ("c", 2000, 300))],
           [], {N}, {N: ["b", "c", "a"]},
           versions=[("b", 0), ("c", 0), ("a", 0)])
    twins("only-the-zones-differ", "zone", (-300, -210, 0, 330, 540))
    twins("only-the-programs-differ", "program", (
        "ge 1.4.2", "ge 1.4.3", "ge 48ab4576", "ge 48ab4576+", "nodal"))
    vector("order-before-1970", "Times are signed.", [
        ("old", [data(N, "a")], {"at": -WALL - 5}),
        ("new", [data(N, "b")], {"device": "B", "at": 0})],
        [], {N}, {N: ["a", "b"]}, versions=[("old", 0), ("new", 0)])


def twins(name, field, values):
    """Changes that are equal but for one field, given in ascending order"""
    trial = History(name)
    changes = [(str(v), [data(N, "a")], {field: v, "at": 5, "twin": True})
               for v in values]
    for change, actions, options in changes:
        trial.add(change, actions, **options)
    by_id = sorted(trial.ids, key=trial.ids.get)
    given = [str(v) for v in values]
    if by_id in (given, given[::-1]):
        sys.exit(name + ": the ids are in the order of the values")
    vector(name, "The ids decide, and each change counts.", changes,
           [], {N}, {N: ["a"]}, versions=[(c, 0) for c in by_id])


def times():
    vector("created-first", "The creation time is the earliest of all "
           "add-nodes, the modification time the latest change.", [
               ("two", [node(N)], {"at": 2000}),
               ("one", [node(N)], {"device": "B", "at": 1000}),
               ("edge", [edge(N, L, M)], {"at": 3000})],
           [(N, L, M)], {N, L, M}, times={N: (1000, 3000), M: (None, 3000)})
    vector("created-given", "An add-node can give an earlier time.",
           [("add", [node(N, (WALL - 500, 7))], {})],
           [], {N}, times={N: ((-500, 7), 0)})
    vector("created-clamped", "A time after the change's counts as the "
           "change's.", [("add", [node(N, (WALL + 500, 0))], {"at": (0, 3)})],
           [], {N}, times={N: ((0, 3), (0, 3))})
    vector("created-clamped-by-its-counter", "The time is after the change's "
           "by its counter alone.",
           [("add", [node(N, (WALL, 9))], {"at": (0, 3)})],
           [], {N}, times={N: ((0, 3), (0, 3))})
    vector("import-without-times", "An import gives no times of its own.",
           [("add", [node(N), edge(N, L, M), data(N, "a")],
             {"imported": True})],
           [(N, L, M)], {N, L, M}, {N: ["a"]},
           {N: (None, None), M: (None, None)})
    vector("import-with-times", "The earliest time given is the creation, the "
           "latest the modification. The date of the file counts for "
           "nothing.",
           [("add", [node(N, (WALL - 900, 0)), node(N, (WALL - 300, 0)),
                     node(M, None, WALL - 700)], {"imported": True})],
           [], {N, M}, times={N: (-900, -300), M: (None, None)})
    file = {"at": 1000}
    vector("folder-date", "The date of a file counts for nothing in an "
           "ordinary change either. The add-node gives the change's time.",
           [("add", [node(N, None, WALL - 700)], file)],
           [], {N}, times={N: (1000, 1000)})
    vector("folder-date-before-creation", "Beside a creation time, a file's "
           "date that is earlier.",
           [("add", [node(N, (WALL - 500, 0), WALL - 900)], file)],
           [], {N}, times={N: (-500, 1000)})
    vector("import-date-after-creation", "In an import, one that is later.",
           [("add", [node(N, (WALL - 900, 0), WALL - 300)],
             {**file, "imported": True})],
           [], {N}, times={N: (-900, -900)})
    vector("import-clamped", "Times are clamped in an import too.",
           [("add", [node(N, (WALL + 900, 0))], {"imported": True})],
           [], {N}, times={N: (0, 0)})
    vector("edit-after-an-import", "An edit gives a modification time.", [
        ("add", [node(N)], {"imported": True}),
        ("set", [data(N, "a")], {})], [], {N}, {N: ["a"]},
        {N: (None, 1000)})
    vector("label-not-touched", "An edge touches its ends, not its label.", [
        ("add", [node(N), node(M), node(L)], {}),
        ("edge", [edge(N, L, M)], {}),
        ("remove", [unedge(N, L, M, ("edge", 0))], {})],
        [], {N, M, L}, times={N: (0, 2000), M: (0, 2000), L: (0, 0)})
    vector("killed-add-counts", "An action touches its nodes whatever happens "
           "to its tag, also if the tag was killed before.", [
               ("remove", [unedge(P, L, P, (None, 0))], {"at": 500}),
               ("add", [node(N), unnode(N, 0)], {"at": 700})],
           tombstones=1, times={N: (700, 700), P: (None, 500)})
    vector("times-with-zones", "A zone changes no node's times.", [
        ("one", [node(N)], {"at": 1000, "zone": 540}),
        ("two", [node(N)], {"at": 2000, "zone": -300}),
        ("three", [data(N, "a")], {"at": 3000, "zone": 0})],
        [], {N}, {N: ["a"]}, {N: (1000, 3000)})
    vector("given-times-with-zones", "Nor the times that add-nodes give, and "
           "how they are clamped.", [
               ("east", [node(N, (WALL + 500, 0)), node(M, (WALL - 500, 0))],
                {"at": 0, "zone": 540}),
               ("west", [node(P, (WALL + 500, 0)), node(K, (WALL - 500, 0))],
                {"at": 0, "zone": -300}),
               ("import", [node(L, (WALL + 500, 0))],
                {"at": 0, "zone": 540, "imported": True})],
           [], {N, M, P, K, L},
           times={N: (0, 0), M: (-500, 0), P: (0, 0), K: (-500, 0),
                  L: (0, 0)})
    vector("times-of-a-missing-node", "The creation time of a node that no "
           "add-node names is unknown.",
           [("set", [data(N, "a")], {})], [], {N}, {N: ["a"]},
           {N: (None, 0)})


def others():
    vector("invalid-change", "An invalid change applies as nothing: it adds "
           "nothing, kills nothing and gives no time. A tag of it needs no "
           "tombstone. The last id must be 12 characters long.", [
               ("add", [edge(N, L, M), node(P)], {}),
               ("bad", [unedge(N, L, M, ("add", 0)), node(K),
                        data(N, "a"), node("short")], {"at": 5000}),
               ("remove", [unnode(K, ("bad", 1))], {"at": 6000})],
           [(N, L, M)], {N, L, M, P}, times={N: (None, 0), K: (None, 6000)})
    vector("change-of-a-newer-program", "A change with an unknown action "
           "waits and applies as nothing until the program is updated. A tag "
           "of it is a tombstone until then.", [
               ("add", [edge(N, L, M)], {}),
               ("new", [unedge(N, L, M, ("add", 0)), {0: 6, 1: N}],
                {"at": 5000}),
               ("remove", [unnode(K, ("new", 1))], {"at": 6000})],
           [(N, L, M)], {N, L, M}, tombstones=1, times={N: (None, 0)})


ARRIVALS = []


def arrival(name, note, changes, clocks, state=(0, 0)):
    """What a device's clock is after each of these changes has arrived, from
    this state on and at WALL. Walls are given as the time after WALL."""
    history = History("arrival-" + name)
    for change, actions, options in changes:
        if change not in history.ids:
            history.add(change, actions, **{"device": "B", **options})
    given = [history.bytes[c] for c, _, _ in changes]
    store = g.Store(DEVICES["A"])
    store.clock = WALL + state[0], state[1]
    start = list(store.clock)
    clocks = [[WALL + w, c] for w, c in clocks]
    for (encoded, _), wanted in zip(given, clocks, strict=True):
        store.receive(encoded, WALL)
        if list(store.clock) != wanted:
            sys.exit("%s: the clock is %s, not %s" % (
                name, store.clock, wanted))
    ARRIVALS.append({
        "name": name, "note": note, "state": start, "now": WALL,
        "changes": [{"id": history.ids[c] and history.ids[c].hex(),
                     "outcome": history.bytes[c][1],
                     "cbor": history.bytes[c][0].hex()}
                    for c, _, _ in changes],
        "clocks": clocks})


def arrivals():
    ahead = {"at": (500, 3)}
    arrival("valid", "Its time counts, and its zone doesn't.",
            [("one", [node(N)], ahead)], [(500, 4)])
    arrival("import", "The import flag is about the times of nodes.",
            [("one", [node(N)], {**ahead, "imported": True})], [(500, 4)])
    arrival("no-actions", "A change without actions is one like any other.",
            [("one", [], ahead)], [(500, 4)])
    arrival("invalid", "The time of an invalid change counts for nothing.",
            [("one", [node("short")], ahead)], [(0, 0)])
    arrival("waits", "Nor does that of a change that waits for an update.",
            [("one", [node(N), {0: 6, 1: N}], ahead)], [(0, 0)])
    arrival("waits-for-a-version", "Nor that of one with a format version that "
            "isn't known, although its fields look like the known ones.",
            [("one", [node(N)], {**ahead, "more": {0: 2}})], [(0, 0)])
    arrival("waits-for-a-key", "Nor that of one with an unknown key.",
            [("one", [node(N)], {**ahead, "more": {10: 0}})], [(0, 0)])
    arrival("waits-twice", "It still waits the second time.",
            [("one", [node(N), {0: 6, 1: N}], ahead)] * 2, [(0, 0)] * 2)
    arrival("invalid-zone", "The time of a change with an invalid zone counts "
            "for nothing.", [("one", [node(N)], {**ahead, "zone": 1440})],
            [(0, 0)])
    arrival("no-id", "Bytes without an id are skipped. These are a change and "
            "one byte more.", [("one", [node(N)], {**ahead, "end": b"\0"})],
            [(0, 0)])
    arrival("twice", "The device has it already the second time.",
            [("one", [node(N)], ahead)] * 2, [(500, 4)] * 2)
    arrival("two-in-a-row", "The clock takes a step for each.", [
        ("one", [node(N)], {"at": (500, 9)}), ("two", [node(M)], ahead)],
        [(500, 10), (500, 11)])
    arrival("one-two-one", "The device has the first one still.", [
        ("one", [node(N)], ahead), ("two", [node(M)], {"at": (500, 9)}),
        ("one", [node(N)], ahead)], [(500, 4), (500, 10), (500, 10)])
    arrival("at-the-limit", "A minute ahead of the clock still counts.",
            [("one", [node(N)], {"at": 60_000})], [(60_000, 1)])
    arrival("far-ahead", "It applies like any other, and its time doesn't "
            "count.", [("one", [node(N)], {"at": 60_001}),
                       ("two", [node(M)], {"at": 315_576_000_000})],
            [(0, 1), (0, 2)])
    arrival("own-state-far-ahead", "The clock was set back. The old state "
            "doesn't count.", [("one", [node(N)], {"at": (-9, 5)})],
            [(0, 0)], state=(60_001, 7))


class Picks:
    """Choices that every version of Python makes alike"""

    def __init__(self, seed):
        self.seed, self.n = seed, 0

    def below(self, limit):
        self.n += 1
        raw = sha(("%s/%d" % (self.seed, self.n)).encode())
        return int.from_bytes(raw[:8], "big") % limit

    def of(self, values):
        return values[self.below(len(values))]


def random_history(name):
    """30 changes of three devices, each of which has seen some of the
    others' changes"""
    pick, history = Picks(name), History(name)
    some = [O, N, M, P, L, K]
    actions = {}
    for number in range(30):
        def seen(kinds):
            """Some tags, most of them of these kinds"""
            tags = [t for t, k in actions.items()
                    if k in kinds or pick.below(12) == 0]
            found = {pick.of(tags) for _ in range(pick.below(4))} \
                if tags else set()
            if pick.below(25) == 0:
                found.add((None, pick.below(3)))
            return tuple(found)
        change = []
        for _ in range(1 + pick.below(4)):
            kind = 1 + pick.below(5)
            s, l, o = (pick.of(some) for _ in "slo")
            created = (WALL + pick.below(9000) - 4000, pick.below(3)) \
                if pick.below(3) == 0 else None
            text = None if pick.below(4) == 0 else pick.of("abc")
            change.append(
                edge(s, l, o) if kind == 1 else
                unedge(s, l, o, *seen({1})) if kind == 2 else
                node(s, created) if kind == 3 else
                unnode(s, *seen({3})) if kind == 4 else
                data(s, text, *seen({5})))
        label = "c%02d" % number
        history.add(label, change, pick.of("ABC"),
                    (pick.below(5000), pick.below(3)), pick.below(5) == 0)
        for i, a in enumerate(change):
            actions[label, i] = a[0]
    finish(history, name, "30 changes at random.")


def main():
    for group in edges, nodes, versions, order, times, others:
        group()
    for n in range(1, 5):
        random_history("random-%d" % n)
    arrivals()
    names = [v["name"] for v in VECTORS]
    assert len(set(names)) == len(names)
    print(json.dumps({
        "_comment": "Generated by generate-merge.py. Don't edit it by hand.",
        "vectors": VECTORS, "arrivals": ARRIVALS}, indent=1, ensure_ascii=False))


if __name__ == "__main__":
    main()
